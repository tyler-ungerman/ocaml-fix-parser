open Fix_parser
open Helpers

let wire = Readable.to_wire

let test_splits_fields () =
  match Field.split (wire "8=FIX.4.4|35=D|55=AAPL|") with
  | Ok fields ->
      let pairs = List.map (fun (field : Field.t) -> (field.tag, field.value)) fields in
      Alcotest.(check (list (pair int string))) "fields" [ (8, "FIX.4.4"); (35, "D"); (55, "AAPL") ] pairs
  | Error error -> Alcotest.fail (Errors.to_string error)

let test_value_may_contain_equals () =
  match Field.split (wire "58=a=b|") with
  | Ok [ field ] -> Alcotest.(check string) "value" "a=b" field.value
  | _ -> Alcotest.fail "expected one field"

let expect_split_error ~expected text =
  match Field.split text with
  | Ok _ -> Alcotest.fail "expected an error"
  | Error actual -> Alcotest.check error_testable "error" expected actual

let test_rejects_bad_input () =
  expect_split_error ~expected:Empty_message "";
  expect_split_error ~expected:Missing_trailing_delimiter (wire "8=FIX.4.4|35=D");
  expect_split_error ~expected:(Malformed_field "oops") (wire "oops|");
  expect_split_error ~expected:(Malformed_field "035=D") (wire "035=D|");
  expect_split_error ~expected:(Malformed_field "x=1") (wire "x=1|");
  expect_split_error ~expected:(Empty_value 55) (wire "55=|")

let tests =
  [
    Alcotest.test_case "splits tag=value pairs" `Quick test_splits_fields;
    Alcotest.test_case "value may contain '='" `Quick test_value_may_contain_equals;
    Alcotest.test_case "rejects malformed input" `Quick test_rejects_bad_input;
  ]
