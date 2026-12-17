# ocaml-fix-parser

A small, readable parser for [FIX](https://www.fixtrading.org/standards/) messages, the
tag=value protocol that brokers and exchanges use to send orders and fills.

It splits a raw message into fields, checks that it's well formed (field order,
BodyLength, CheckSum), and turns twelve common message types into typed OCaml values
with exact decimal prices. On top of that it has a stream framer for TCP, an encoder,
an order tracker that catches bad fills, a session-layer state machine, and a
command-line tool, `fixparse`.

```
$ fixparse examples/session.fix

line 7  NewOrderSingle (35=D)  FIX.4.4  seq 2  CLIENT1 -> BROKER1
    ClOrdID        ORD-0001
    Order          Buy 100 AAPL
    Type           Limit @ 187.25
    Parties        TYLER (role 11), CLIENT1-FUND (role 3)
    Verified       body 162 bytes, checksum 020

line 9  ExecutionReport (35=8)  FIX.4.4  seq 3  BROKER1 -> CLIENT1
    OrderID        BRK-AAPL
    ExecID         EXE-2
    Event          Trade -> PartiallyFilled
    Order          Buy AAPL
    This fill      60 @ 187.24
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
make demo    # run the CLI and every example
make bench   # throughput benchmark
```

Or call dune directly: `dune build`, `dune test`, `dune exec fixparse -- examples/session.fix`.

### The `fixparse` CLI

`fixparse` reads one message per line from files, or stdin if you give it none, with
`|` or the real SOH byte as the delimiter. Blank lines and `#` comments are skipped.

| Option | What it does |
|---|---|
| *(none)* | Explain every message, or say exactly why it's invalid |
| `--type D,8` | Only show these MsgTypes, by code or name (`--type NewOrderSingle,logon`) |
| `--json` | One JSON object per line instead of text: header, typed summary and every field with its name |
| `--stats` | Counts by message type, symbol, side and sender |
| `--orders` | Rebuild each order and report anything inconsistent (see [Order tracking](#order-tracking)) |

Invalid messages are always reported. The exit code is 1 if any message is invalid,
or, with `--orders`, if any order problem was found, so `fixparse` can gate a script.

```
$ fixparse --stats examples/session.fix
...
Messages    19 valid, 4 invalid
By type     ExecutionReport 7, Logon 2, Logout 2, NewOrderSingle 2, OrderCancelRequest 2, ...
By symbol   AAPL 8, MSFT 4
By side     Buy 8, Sell 4
By sender   BROKER1 11, CLIENT1 8
```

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
      header =
        { sender_comp_id = "CLIENT1"; target_comp_id = "BROKER1"; msg_seq_num = 1; sending_time = None; poss_dup = false };
      body =
        New_order_single
          {
            cl_ord_id = "ORD-1"; symbol = "AAPL"; side = Buy;
            order_qty = Decimal.of_int 100; order_type = Limit;
            price = Decimal.of_string "187.25"; time_in_force = None; parties = [];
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

## Order tracking

`Order_tracker` replays a log and rebuilds each order's life: new, fills, replaces (which
change the ClOrdID), cancels. It keeps its own running total of every fill (LastQty ×
LastPx) and checks the broker's numbers against it, flagging overfills, fills after an
order closed, CumQty or AvgPx that don't match the fills, CumQty + LeavesQty ≠ OrderQty,
unknown orders and reused ClOrdIDs.

```
$ fixparse --orders examples/session.fix
Orders (2)
  ORD-0001 -> ORD-0003   Buy 100 AAPL @ 187.10      Canceled         70 filled @ avg 187.22 in 2 fills
  ORD-0002               Sell 50 MSFT market        Filled           50 filled @ avg 411.10 in 1 fill

No problems found.

$ fixparse --orders examples/bad_fills.fix
...
Problems (5)
  BROKER1 #2     BAD-1      overfilled: 120 filled on an order for 100
  BROKER1 #4     BAD-2      fill received after the order was Canceled
  BROKER1 #6     BAD-3      AvgPx is 10.40 but the fills average 10.50
  BROKER1 #7     GHOST-1    refers to unknown order GHOST-1
  CLIENT1 #5     BAD-3      ClOrdID BAD-3 was already used
```

It's a pure fold over decoded messages (`Order_tracker.of_messages`), so it works the same
on a live stream as on a log file.

## Session layer

`Session` is the part of FIX that keeps two engines in step: logon and logout,
sequence numbers on every message, gap detection with ResendRequest, heartbeats, and
TestRequests when the other side goes quiet. It's written as a **pure state machine**:
you give it an event and the current time, and it returns a new state plus actions to
carry out. It never touches a socket or a clock, which makes every rule easy to test.

```ocaml
let state, actions = Session.handle config state ~now (Received message) in
List.iter
  (function
    | Session.Send_message wire -> write_to_socket wire
    | Deliver message -> handle_application_message message
    | Disconnect reason -> close_connection reason
    | Log note -> print_endline note)
  actions
```

[`examples/session_example.ml`](examples/session_example.ml) runs two sessions over a
network that loses a message:

```
An order, then two broker messages; the first is lost on the way:
     1.0s  CLIENT -> BROKER  #2 NewOrderSingle
     1.0s  BROKER delivers NewOrderSingle to the application
     1.5s  BROKER -> CLIENT  #2 Heartbeat                  ** lost in the network **
     2.0s  BROKER -> CLIENT  #3 Heartbeat
     2.0s  CLIENT: gap: expected 2, received 3
     2.0s  CLIENT -> BROKER  #3 ResendRequest
     2.0s  BROKER: answering ResendRequest from 2 with a GapFill
     2.0s  BROKER -> CLIENT  #2 SequenceReset
     2.0s  CLIENT: gap filled up to 4
```

It handles: initiator and acceptor logon (including a Logon that arrives with a higher
sequence number than expected), CompID checks, gaps, duplicates (PossDupFlag), numbers
that are too low, SequenceReset in both modes, heartbeats, TestRequest timeouts, and
logout with a timeout. It keeps no store of sent messages, so it answers every
ResendRequest with a GapFill, the usual choice for order entry, where replaying stale
orders would be dangerous.

## Trading against a real exchange

[`examples/exchange_client.ml`](examples/exchange_client.ml) is a complete FIX client:
two traders open TCP connections to an exchange, log on through `Session`, trade, and
log out. Then every message each one sent and received goes through `Order_tracker`,
which re-derives every fill, quantity and average price independently.

Its sparring partner is [fix-exchange](https://github.com/tyler-ungerman/fix-exchange),
a matching engine written in C++. From that repo, `scripts/trade_from_ocaml.sh` builds
both, starts the exchange and runs this client:

```
BUYER bids for 120 @ 187.30: takes all of S-1 and 20 of S-2
SELLER reprices the rest of S-2 to 187.40 (now S-3, 40 total)
BUYER sends an IOC for 50 @ 187.40: 20 fill, 30 are cancelled
...
BUYER's orders, rebuilt from 16 messages:
  B-1          Buy 120 AAPL    Filled     120 filled @ avg 187.2583
  B-2          Buy 50 AAPL     Canceled   20 filled @ avg 187.4
  B-3          Buy 10 AAPL     Canceled   0 filled @ avg 0

SELLER's orders, rebuilt from 11 messages:
  S-1          Sell 100 AAPL   Filled     100 filled @ avg 187.25
  S-2 -> S-3   Sell 40 AAPL    Filled     40 filled @ avg 187.35

Every fill, quantity and average price checks out.
```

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
  order_tracker.ml(i) rebuild orders from messages, flag bad fills
  session.ml(i)       session layer as a pure state machine
  readable.ml         '|' <-> SOH conversion
  errors.ml           every error, with readable messages
bin/                  the fixparse CLI (options, text/JSON output, stats)
test/                 alcotest suites per module, QCheck properties, CLI cram tests
examples/             sample logs (and their generator), streaming, session and exchange-client demos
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
- random typed messages of every kind, and random repeating groups, round-trip through
  encode → parse → decode unchanged,
- `Decimal` arithmetic is exact (`(a × b) / b = a`, `(a + b) − b = a`).

The property tests have already paid for themselves: they found an overflow in
`Decimal.div` that the hand-written tests missed. The order tracker and the session
layer each have scenario tests for every rule they enforce.

The CLI has end-to-end [cram tests](test/cli.t/run.t): real commands with their exact
expected output, which double as usage examples.

## Scope and limitations

This is a library and toolkit, not a complete FIX engine. Not included:

- **Networking and persistence.** `Session` decides what to send but you own the
  socket, the clock and any storage; it gap-fills rather than replaying old messages.
- **Nested repeating groups** (a group inside a group entry).
- **Other encodings and versions:** FIX 5.0 / FIXT transport, FIXML, FAST, SBE.
- **Data dictionaries.** Required fields are checked for the twelve typed messages;
  other message types are kept raw.

See [`docs/SPEC.md`](docs/SPEC.md) for the full design, and [`CHANGELOG.md`](CHANGELOG.md)
for how it was built, phase by phase.

## License

MIT
