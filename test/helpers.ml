open Fix_parser

(* Lets Alcotest compare and print our error values. *)
let error_testable = Alcotest.testable (fun formatter error -> Format.pp_print_string formatter (Errors.to_string error)) ( = )

let standard_header = [ (49, "CLIENT1"); (56, "BROKER1"); (34, "7"); (52, "20261217-14:30:00.000") ]

(* A valid wire message with the standard header plus [body_fields]. *)
let build ~msg_type body_fields = Encode.encode ~msg_type (standard_header @ body_fields)

let parse_ok wire_text =
  match Message.parse wire_text with
  | Ok message -> message
  | Error error -> Alcotest.failf "expected a valid message, got: %s" (Errors.to_string error)

let decode_ok wire_text =
  match Decode.decode (parse_ok wire_text) with
  | Ok decoded -> decoded
  | Error error -> Alcotest.failf "expected a decodable message, got: %s" (Errors.to_string error)

let check_parse_error ~expected wire_text =
  match Message.parse wire_text with
  | Ok _ -> Alcotest.fail "expected a parse error, but the message was accepted"
  | Error actual -> Alcotest.check error_testable "parse error" expected actual

let check_decode_error ~expected wire_text =
  match Decode.decode (parse_ok wire_text) with
  | Ok _ -> Alcotest.fail "expected a decode error, but the message was accepted"
  | Error actual -> Alcotest.check error_testable "decode error" expected actual

(* Decimals are compared by their exact printed form. *)
let check_decimal label expected_text actual = Alcotest.(check string) label expected_text (Decimal.to_string actual)
