# Changelog

Versions follow the build phases in the project plan.

## v0.1.1: trading against a real exchange
- `examples/exchange_client.ml`: two traders trade over TCP against an exchange
  (built for [fix-exchange](https://github.com/tyler-ungerman/fix-exchange)) and audit
  every report with `Order_tracker`.
- TimeInForce (59) on NewOrderSingle and OrderCancelReplaceRequest: Day, GTC, IOC, FOK.

## v0.1.0: session layer
- New `Session`: the FIX session layer as a pure state machine (events in, actions
  out). Initiator and acceptor logon, CompID checks, sequence numbers, gap detection
  with ResendRequest, GapFill answers, PossDupFlag duplicates, SequenceReset in both
  modes, heartbeats, TestRequests and logout, with timeouts.
- The typed header now carries PossDupFlag (43).
- `examples/session_example.ml`: two sessions recover from a lost message.
- The library now depends on `unix` (for SendingTime timestamps).

## v0.0.9: CLI upgrades
- `--json`: JSON Lines output (header, typed summary, every field with its name), also
  for `--stats` and `--orders`.
- `--type D,8`: filter by MsgType code or name.
- `--stats`: counts by type, symbol, side and sender.
- `--orders` now exits with 1 when it finds order problems.
- CLI split into `describe.ml`, `stats.ml` and `json.ml`; end-to-end cram tests.

## v0.0.8: order lifecycle tracker
- New `Order_tracker`: rebuilds every order from a log, following replaces and cancels,
  and flags overfills, fills after close, CumQty/AvgPx mismatches against the fills,
  CumQty + LeavesQty ≠ OrderQty, unknown orders and reused ClOrdIDs.
- ExecutionReport now decodes ClOrdID, OrigClOrdID, LastQty and LastPx.
- `fixparse --orders` prints an order summary and every problem found.
- `examples/bad_fills.fix` demonstrates each problem; `Decimal.scale` added.

## v0.0.7: performance
- `bench/bench.ml`: throughput benchmark for parse, parse + decode and framing.
- `Field.split` is now a single pass that reads tags in place: parsing ~2.3× faster,
  parse + decode ~1.9× faster (numbers in the README).
- BodyLength is checked with `Field.wire_length` instead of re-printing fields.
- Framer prefix checks no longer allocate.

## v0.0.6: typed encoding
- `Encode.encode_message` turns a typed `Decode.t` back into a wire message.
- Property test: random typed messages of every kind round-trip through
  encode → parse → decode unchanged.
- `Other` now holds only body fields (standard header fields are in `header`).
- The streaming example builds its orders as typed records.

## v0.0.5: repeating groups
- New `Group` module: groups are defined by count tag, first tag and member tags, with
  count and ordering validation.
- Parties (453) decoded into typed `party` records on NewOrderSingle,
  OrderCancelReplaceRequest and ExecutionReport, and shown by the CLI.
- Group round-trip property test.

## v0.0.4: more message types
- Decode TestRequest, ResendRequest, Reject, SequenceReset, Logout,
  OrderCancelReplaceRequest and OrderCancelReject (twelve types in total).
- Enumerated values moved to `Values`, one table per enum driving parsing and printing.
- CLI formatting moved to `bin/describe.ml`.
- `examples/generate_session.ml` regenerates a longer, more realistic `session.fix`.

## v0.0.3: property-based tests
- QCheck properties: encode→parse round trips, every single-byte corruption is rejected,
  parsing/decoding/framing never raise on garbage, the framer recovers messages from any
  chunking, and Decimal laws (print round trip, add/sub, mul/div, ordering).
- Fix: `Decimal.div` normalizes before rescaling, so trailing zeros no longer overflow
  (found by the new properties).

## v0.0.2: tooling
- Stricter compiler warnings across the whole project (`-w +a`, minus the noisy ones).
- `Makefile` with `build`, `test`, `demo`, `deps`, `fmt` and `clean` targets.
- `.ocamlformat` and `.editorconfig`.

## v0.0.1: exact decimal prices
- New `Decimal` module: fixed-point numbers with exact parsing, printing, comparison and
  overflow-checked arithmetic.
- Prices and quantities in decoded messages are `Decimal.t`, not `float`.

## v0.0.0: first release
- Field splitting, structural validation (order, BodyLength, CheckSum), typed decoding of
  five message types, encoding, stream framing and the `fixparse` CLI.
