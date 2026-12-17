open Fix_parser
open Helpers

(* A well-known reference message whose checksum was computed by hand. *)
let reference_heartbeat = Readable.to_wire "8=FIX.4.4|9=5|35=0|10=163|"

let test_parses_reference_message () =
  let message = parse_ok reference_heartbeat in
  Alcotest.(check string) "begin string" "FIX.4.4" message.begin_string;
  Alcotest.(check string) "msg type" "0" message.msg_type;
  Alcotest.(check int) "body length" 5 message.body_length;
  Alcotest.(check int) "checksum" 163 message.checksum

let test_find () =
  let message = parse_ok (build ~msg_type:"D" [ (55, "AAPL"); (58, "first"); (58, "second") ]) in
  Alcotest.(check (option string)) "symbol" (Some "AAPL") (Message.find message 55);
  Alcotest.(check (option string)) "absent" None (Message.find message 44);
  Alcotest.(check (list string)) "repeated" [ "first"; "second" ] (Message.find_all message 58)

let test_wrong_field_order () =
  check_parse_error
    ~expected:(Wrong_field_order { position = 1; expected = 8; found = 9 })
    (Readable.to_wire "9=5|8=FIX.4.4|35=0|10=163|");
  check_parse_error
    ~expected:(Wrong_field_order { position = 3; expected = 35; found = 49 })
    (Readable.to_wire "8=FIX.4.4|9=5|49=X|35=0|10=163|")

let test_body_length_mismatch () =
  check_parse_error
    ~expected:(Body_length_mismatch { declared = 6; actual = 5 })
    (Readable.to_wire "8=FIX.4.4|9=6|35=0|10=163|")

let test_checksum_mismatch () =
  check_parse_error
    ~expected:(Checksum_mismatch { declared = 162; computed = 163 })
    (Readable.to_wire "8=FIX.4.4|9=5|35=0|10=162|")

let test_bad_number_formats () =
  check_parse_error ~expected:(Invalid_body_length "five") (Readable.to_wire "8=FIX.4.4|9=five|35=0|10=163|");
  check_parse_error ~expected:(Invalid_checksum_format "63") (Readable.to_wire "8=FIX.4.4|9=5|35=0|10=63|")

let test_missing_checksum () =
  check_parse_error ~expected:(Missing_field 10) (Readable.to_wire "8=FIX.4.4|9=5|35=0|")

let tests =
  [
    Alcotest.test_case "parses a reference message" `Quick test_parses_reference_message;
    Alcotest.test_case "find and find_all" `Quick test_find;
    Alcotest.test_case "rejects wrong field order" `Quick test_wrong_field_order;
    Alcotest.test_case "rejects wrong BodyLength" `Quick test_body_length_mismatch;
    Alcotest.test_case "rejects wrong CheckSum" `Quick test_checksum_mismatch;
    Alcotest.test_case "rejects badly formatted numbers" `Quick test_bad_number_formats;
    Alcotest.test_case "rejects a missing CheckSum" `Quick test_missing_checksum;
  ]
