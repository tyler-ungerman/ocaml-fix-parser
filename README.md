# ocaml-fix-parser

A small, readable parser for [FIX](https://www.fixtrading.org/standards/) messages, the
tag=value protocol that brokers and exchanges use to send orders and fills.

It splits a raw message into fields, checks that it's well formed (field order,
BodyLength, CheckSum), and turns common messages into typed OCaml values. It also
includes a stream framer for TCP and a command-line tool, `fixparse`.

```
$ fixparse examples/session.fix

line 7  NewOrderSingle (35=D)  FIX.4.4  seq 2  CLIENT1 -> BROKER1
    ClOrdID        ORD-0001
    Order          Buy 100 AAPL
    Type           Limit @ 187.25
    Verified       body 104 bytes, checksum 229

line 9  ExecutionReport (35=8)  FIX.4.4  seq 3  BROKER1 -> CLIENT1
    OrderID        BRK-AAPL
    ExecID         EXE-2
    Event          Trade -> PartiallyFilled
    Order          Buy AAPL
    Filled         60 @ avg 187.24, 40 left
    Verified       body 152 bytes, checksum 108

line 21  OrderCancelReject (35=9)  FIX.4.4  seq 10  BROKER1 -> CLIENT1
    OrderID        BRK-MSFT
    Rejected       CancelRequest ORD-0005 (for ORD-0002)
    Order is       Filled
    Text           order already filled
    ...

line 28  INVALID: CheckSum says 000 but the message sums to 184
line 30  INVALID: BodyLength says 93 bytes but the body is 87 bytes
line 32  INVALID: required tag 44 (Price) is missing
```

## Quick start

You need OCaml 4.14+ and dune. The tests also use alcotest.

```sh
make deps    # opam install . --deps-only --with-test
make         # build and run every test
make demo    # explain examples/session.fix and run the streaming example
```

Or call dune directly: `dune build`, `dune test`, `dune exec fixparse -- examples/session.fix`.

`fixparse` reads files, or stdin if you give it none. It expects one message per line, with
`|` or the real SOH byte as the delimiter. Blank lines and `#` comments are skipped. It
exits with 1 if any message is invalid.

## A 30-second FIX primer

A FIX message is a list of `tag=value` fields separated by the invisible SOH byte
(`\x01`, shown here as `|`):

```
8=FIX.4.4|9=5|35=0|10=163|
│         │   │    └─ CheckSum: sum of all previous bytes mod 256
│         │   └─ MsgType: 0 = Heartbeat, D = NewOrderSingle, 8 = ExecutionReport…
│         └─ BodyLength: bytes between this field and CheckSum
└─ BeginString: protocol version
```

## Using the library

```ocaml
open Fix_parser

let describe wire_message =
  let ( let* ) = Result.bind in
  let* message = Message.parse wire_message in   (* structure, length, checksum *)
  let* decoded = Decode.decode message in        (* typed fields *)
  match decoded.body with
  | New_order_single { cl_ord_id; side; order_qty; symbol; _ } ->
      Ok (Printf.sprintf "%s: %s %g %s" cl_ord_id (Decode.side_to_string side) order_qty symbol)
  | other -> Ok (Decode.message_name other)

(* Errors are values, never exceptions: *)
let () =
  match describe some_bytes with
  | Ok text -> print_endline text
  | Error error -> prerr_endline (Errors.to_string error)
```

Building messages works too, from typed records or from raw fields. BodyLength and
CheckSum are always filled in for you:

```ocaml
let order =
  Encode.encode_message
    {
      header = { sender_comp_id = "CLIENT1"; target_comp_id = "BROKER1"; msg_seq_num = 1; sending_time = None };
      body =
        New_order_single
          {
            cl_ord_id = "ORD-1"; symbol = "AAPL"; side = Buy;
            order_qty = Decimal.of_int 100; order_type = Limit;
            price = Decimal.of_string "187.25"; parties = [];
          };
    }

let heartbeat = Encode.encode ~msg_type:"0" [ (49, "CLIENT1"); (56, "BROKER1"); (34, "2") ]
```

Every typed message survives `encode_message` → `parse` → `decode` unchanged; a property
test checks this for thousands of random messages of every type.

On a socket, use `Framer.extract` to split incoming bytes into whole messages.
[`examples/stream_example.ml`](examples/stream_example.ml) shows the full loop.

## How it works

Each stage is its own module, returns a `result`, and can be used on its own:

```
raw bytes ─► Framer ─► Field.split ─► Message.parse ─► Decode.decode
 (stream)   one msg    tag=value      order, length,   typed record
                       pairs          checksum
```

Prices and quantities are `Decimal.t`, an exact fixed-point type: `187.25` stays
`187.25`, `0.1 + 0.2` is exactly `0.3`, and arithmetic that would overflow raises
instead of wrapping. Floats never touch money.

Supported message types:

| Session | Orders |
|---|---|
| Logon `A`, Heartbeat `0`, TestRequest `1`, ResendRequest `2`, Reject `3`, SequenceReset `4`, Logout `5` | NewOrderSingle `D`, OrderCancelRequest `F`, OrderCancelReplaceRequest `G`, OrderCancelReject `9`, ExecutionReport `8` |

Anything else decodes to `Other` with its raw fields kept. Enumerated values (Side,
OrdType, OrdStatus, ExecType…) live in one table each in `values.ml`, so parsing,
encoding and printing can't drift apart.

### Repeating groups

Groups are described by data, not code: the count tag, the tag every entry starts
with, and the tags an entry may contain. Parties (453) is built in and decoded into
typed `party` records on orders, replaces and execution reports:

```
453=2 | 448=TYLER | 447=D | 452=11 | 448=CLIENT1-FUND | 447=D | 452=3
count   └──────── entry 1 ───────┘   └──────────── entry 2 ──────────┘
```

Any other group works the same way with your own `Group.definition`. Wrong counts and
entries that don't start with the right tag are reported as errors.

## Performance

`make bench` (or `dune exec --profile release bench/bench.exe`) times each stage over
200,000 realistic messages (orders with parties, fills, heartbeats; ~136 bytes each).
Numbers from a small 2-core cloud VM, OCaml 4.14 without flambda, best of 5 runs:

| Stage | v0.0.6 | v0.0.7 | Speed-up |
|---|---|---|---|
| `Message.parse` | ~550k msgs/s (1.8 µs) | ~1.25M msgs/s (0.8 µs) | ~2.3× |
| `parse` + `decode` | ~410k msgs/s (2.4 µs) | ~790k msgs/s (1.3 µs) | ~1.9× |
| `Framer` (4 KB reads) | ~4.5M msgs/s | ~4.5M msgs/s | — |

What changed: field splitting is one pass over the input that reads tags in place
and copies only the values (no `split_on_char`, no per-field substrings for tags);
BodyLength is checked with arithmetic instead of re-printing fields; field lookup is
a plain loop. Your numbers will differ, so run the benchmark on your own machine.

## Project layout

```
lib/                  the library (Fix_parser)
  tag.ml              tag numbers and names
  decimal.ml(i)       exact fixed-point prices and quantities
  field.ml            tag=value splitting
  checksum.ml         FIX checksum
  message.ml(i)       structural validation, field lookup
  values.ml           enumerated values (Side, OrdStatus...) as tables
  group.ml            repeating groups (Parties built in)
  decode.ml           typed messages
  encode.ml           build valid messages
  framer.ml(i)        split a byte stream into messages
  readable.ml         '|' <-> SOH conversion
  errors.ml           every error, with readable messages
bin/                  the fixparse CLI
test/                 alcotest suites per module + QCheck property tests
examples/             sample session (and its generator) + streaming example
bench/                throughput benchmark
docs/SPEC.md          design spec and scope
```

## Testing

Unit tests cover every module and error case. On top of that, property tests generate
thousands of random inputs per run and check that:

- encoding then parsing any message gives back the same fields,
- changing **any single byte** of a valid message is always detected,
- parsing, decoding and framing never raise, whatever bytes they're given,
- the framer recovers every message however a stream is cut into reads,
- `Decimal` arithmetic is exact (`(a × b) / b = a`, `(a + b) − b = a`).

## Scope and limitations

This covers the parsing side of FIX, not a full engine. It does **not** handle the
session layer (logon handshake, sequence gaps, resends), repeating groups (they parse as
flat fields), FIX 5.0/FIXT transport, or binary encodings like SBE. See
[`docs/SPEC.md`](docs/SPEC.md) for the full design.

## License

MIT
