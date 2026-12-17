open Fix_parser
open Helpers

let test_matches_reference () =
  Alcotest.(check string) "heartbeat" "8=FIX.4.4|9=5|35=0|10=163|" (Readable.of_wire (Encode.encode ~msg_type:"0" []))

let test_round_trip () =
  let body_fields = [ (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25") ] in
  let message = parse_ok (build ~msg_type:"D" body_fields) in
  let parsed_pairs = List.map (fun (field : Field.t) -> (field.tag, field.value)) message.fields in
  Alcotest.(check (list (pair int string))) "fields survive" (standard_header @ body_fields) parsed_pairs

let test_custom_begin_string () =
  let message = parse_ok (Encode.encode ~begin_string:"FIX.4.2" ~msg_type:"0" []) in
  Alcotest.(check string) "version" "FIX.4.2" message.begin_string

let test_typed_order_matches_raw_fields () =
  let price = Decimal.of_string "187.25" in
  let typed_order =
    {
      Decode.header = { sender_comp_id = "CLIENT1"; target_comp_id = "BROKER1"; msg_seq_num = 7; sending_time = None; poss_dup = false };
      body =
        New_order_single
          {
            cl_ord_id = "ORD-1";
            symbol = "AAPL";
            side = Buy;
            order_qty = Decimal.of_int 100;
            order_type = Limit;
            price;
            time_in_force = None;
            parties = [];
          };
    }
  in
  let raw_order =
    Encode.encode ~msg_type:"D"
      [ (49, "CLIENT1"); (56, "BROKER1"); (34, "7"); (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25") ]
  in
  Alcotest.(check string) "same bytes" (Readable.of_wire raw_order) (Readable.of_wire (Encode.encode_message typed_order))

let tests =
  [
    Alcotest.test_case "matches a hand-checked message" `Quick test_matches_reference;
    Alcotest.test_case "encode then parse round-trips" `Quick test_round_trip;
    Alcotest.test_case "custom BeginString" `Quick test_custom_begin_string;
    Alcotest.test_case "typed order encodes to the expected bytes" `Quick test_typed_order_matches_raw_fields;
  ]
