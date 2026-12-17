# Spec: ocaml-fix-parser

## Goal

A small, dependency-light OCaml library and command-line tool that reads
[FIX](https://www.fixtrading.org/standards/) tag=value messages, checks they
are well formed, and turns the common ones into typed OCaml values.

It should be easy to read first and fast second. Someone who knows FIX but not
OCaml should be able to follow the code.

## Scope

**In scope**

- FIX 4.2 / 4.4 tag=value encoding, `SOH` (`\x01`) delimited.
- Human-readable logs that use `|` instead of `SOH` (converted before parsing).
- Structural validation:
  - `8` BeginString is the first field, `9` BodyLength the second,
    `35` MsgType the third, `10` CheckSum the last.
  - Every field is `tag=value`, where tag is a positive integer and value is non-empty.
  - BodyLength equals the byte count from just after the `9=…<SOH>` field up to and
    including the `<SOH>` before `10=`.
  - CheckSum equals the sum of every byte before `10=`, mod 256, written as three digits.
- Typed decoding of twelve message types plus a standard header:

  | MsgType | Name                      | Fields decoded                                      |
  |---------|---------------------------|-----------------------------------------------------|
  | `A`     | Logon                     | EncryptMethod (98), HeartBtInt (108)                |
  | `0`     | Heartbeat                 | TestReqID (112), optional                           |
  | `1`     | TestRequest               | TestReqID (112)                                     |
  | `2`     | ResendRequest             | BeginSeqNo (7), EndSeqNo (16; 0 = no limit)         |
  | `3`     | Reject                    | RefSeqNum (45); optional RefTagID, RefMsgType, SessionRejectReason, Text |
  | `4`     | SequenceReset             | NewSeqNo (36), GapFillFlag (123, default N)         |
  | `5`     | Logout                    | Text (58), optional                                 |
  | `D`     | NewOrderSingle            | ClOrdID, Symbol, Side, OrderQty, OrdType, Price*; optional TimeInForce |
  | `F`     | OrderCancelRequest        | ClOrdID, OrigClOrdID, Symbol, Side                  |
  | `G`     | OrderCancelReplaceRequest | ClOrdID, OrigClOrdID, Symbol, Side, OrderQty, OrdType, Price*; optional TimeInForce |
  | `9`     | OrderCancelReject         | OrderID, ClOrdID, OrigClOrdID, OrdStatus, CxlRejResponseTo; optional CxlRejReason, Text |
  | `8`     | ExecutionReport           | OrderID, ExecID, ExecType, OrdStatus, Symbol, Side, LeavesQty, CumQty, AvgPx; optional ClOrdID, OrigClOrdID, LastQty, LastPx |

  \* Price is required when OrdType is Limit and must be absent for Market.
  Header: SenderCompID (49), TargetCompID (56), MsgSeqNum (34), SendingTime (52),
  PossDupFlag (43, default N).
  Any other MsgType decodes to `Other` with its raw fields kept.
- Repeating groups described by data (count tag, first tag, member tags), with count
  and ordering checks. Parties (453) is decoded into typed records on D, G and 8.
- An encoder that fills in BodyLength and CheckSum, from raw fields or from typed
  `Decode.t` values (decode ∘ encode = identity for every typed message).
- A stream framer that pulls complete messages out of a byte buffer and returns the
  incomplete remainder, for use on a TCP stream.
- An order tracker that rebuilds each order (through replaces and cancels) from a
  message log and flags overfills, fills after close, CumQty/AvgPx that disagree with
  the fills, CumQty + LeavesQty ≠ OrderQty, unknown orders and reused ClOrdIDs.
- A session layer as a pure state machine: initiator/acceptor logon, CompID checks,
  sequence numbers, gap detection and ResendRequest, PossDupFlag duplicates,
  SequenceReset (both modes), heartbeats, TestRequest and logout timeouts.
- A CLI, `fixparse`, that reads messages one per line from files or stdin and prints
  a readable breakdown (or JSON, stats, or an order report), or a clear error with its
  line number.

**Out of scope**

- Networking, clocks and message persistence (the session layer is a pure state
  machine and gap-fills instead of replaying).
- Nested repeating groups (a group inside a group entry).
- FIX 5.0 / FIXT transport, FAST, SBE, FIXML.

## Design

```
raw bytes ─► Framer ─► Field.split ─► Message.parse ─► Decode.decode
 (stream)   (one msg)   (tag=value)   (structure,      (typed record)
                                       length, sum)
```

Each stage returns `result`, never raises on bad input, and reports one precise
error. Prices and quantities are exact `Decimal.t` values throughout. The order
tracker and session layer sit on top of decoded messages and are pure: state and an
input in, new state (and, for sessions, actions) out. Stages are separate modules so each can be used and tested alone.

| Module     | Responsibility                                               |
|------------|--------------------------------------------------------------|
| `Tag`      | Tag numbers as named constants, tag → name lookup            |
| `Decimal`  | Exact fixed-point prices and quantities (no floats)          |
| `Field`    | Split a message into `{ tag; value }` pairs                  |
| `Checksum` | Compute and format the FIX checksum                          |
| `Message`  | Validate structure, BodyLength and CheckSum; field lookup    |
| `Values`   | Enumerated field values, one table per enum                  |
| `Group`    | Repeating groups: definitions, extraction, validation        |
| `Decode`   | Typed header and message variants                            |
| `Encode`   | Build a valid message from raw fields or typed records       |
| `Framer`   | Extract whole messages from a stream buffer                  |
| `Order_tracker` | Rebuild order state from messages and check its numbers |
| `Session`  | Session-layer state machine: events in, actions out         |
| `Errors`   | One error type for every stage, with readable messages       |

## Errors

Every failure is a value of `Errors.t`, for example:

- `Malformed_field "35"` (no `=`)
- `Wrong_field_order { position; expected; found }`
- `Body_length_mismatch { declared; actual }`
- `Checksum_mismatch { declared; computed }`
- `Missing_field 55` / `Invalid_value { tag; value }`
- `Group_count_mismatch { count_tag; declared; found }`

`Errors.to_string` turns each into one readable line that names the tag.

## CLI

```
fixparse [--json] [--type TYPES] [--stats] [--orders] [FILE...]   # stdin when no files
```

- Blank lines and lines starting with `#` are skipped; `|` or SOH delimiters.
- `--type` filters by MsgType code or name; `--json` prints JSON Lines;
  `--stats` and `--orders` print summaries instead of each message.
- Invalid messages are always reported.
- Exit code 0 if every message is valid (and, with `--orders`, no order problems),
  1 otherwise.

## Testing

Alcotest suites, one per module, covering valid messages, each error variant,
encode→parse round trips, and framing of split and concatenated buffers. QCheck
property tests on random and corrupted input. Cram tests run the CLI end to end.

## Acceptance

- `dune build` and `dune test` pass with no warnings (warnings are errors in dev).
- `fixparse examples/session.fix` prints every message, including the deliberately
  broken ones, with the right error.
- `fixparse --orders examples/bad_fills.fix` reports every planted problem.
- `dune exec examples/session_example.exe` recovers from the lost message.
