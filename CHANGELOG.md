# Changelog

Versions follow the build phases in the project plan.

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
