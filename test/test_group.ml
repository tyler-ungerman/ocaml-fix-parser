open Fix_parser
open Helpers

let fields_of pairs = List.map (fun (tag, value) -> { Field.tag; value }) pairs
let entry_pairs entries = List.map (List.map (fun (field : Field.t) -> (field.tag, field.value))) entries

let check_entries expected fields =
  match Group.find Group.parties (fields_of fields) with
  | Ok entries -> Alcotest.(check (list (list (pair int string)))) "entries" expected (entry_pairs entries)
  | Error error -> Alcotest.fail (Errors.to_string error)

let check_group_error ~expected fields =
  match Group.find Group.parties (fields_of fields) with
  | Ok _ -> Alcotest.fail "expected a group error"
  | Error actual -> Alcotest.check error_testable "error" expected actual

let test_two_entries () =
  check_entries
    [ [ (448, "TRADER1"); (447, "D"); (452, "11") ]; [ (448, "CLIENT1"); (447, "D"); (452, "3") ] ]
    [ (55, "AAPL"); (453, "2"); (448, "TRADER1"); (447, "D"); (452, "11"); (448, "CLIENT1"); (447, "D"); (452, "3"); (38, "100") ]

let test_optional_members () =
  check_entries [ [ (448, "A") ]; [ (448, "B"); (452, "3") ] ] [ (453, "2"); (448, "A"); (448, "B"); (452, "3") ]

let test_absent_group () = check_entries [] [ (55, "AAPL"); (38, "100") ]
let test_empty_group () = check_entries [] [ (453, "0"); (55, "AAPL") ]

let test_stops_at_first_non_member () =
  (* 38 is not a party tag, so the group ends there even though 448 appears later. *)
  check_group_error
    ~expected:(Group_count_mismatch { count_tag = 453; declared = 2; found = 1 })
    [ (453, "2"); (448, "A"); (38, "100"); (448, "B") ]

let test_count_mismatch () =
  check_group_error
    ~expected:(Group_count_mismatch { count_tag = 453; declared = 3; found = 2 })
    [ (453, "3"); (448, "A"); (448, "B") ]

let test_entry_must_start_with_first_tag () =
  check_group_error
    ~expected:(Group_entry_out_of_order { count_tag = 453; expected = 448; found = 452 })
    [ (453, "1"); (452, "3"); (448, "A") ]

let test_bad_count () = check_group_error ~expected:(Invalid_value { tag = 453; value = "two" }) [ (453, "two") ]

let test_decoded_parties () =
  let fields =
    [ (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "1"); (453, "2"); (448, "TRADER1"); (447, "D");
      (452, "11"); (448, "CLIENT1"); (452, "3") ]
  in
  match (decode_ok (build ~msg_type:"D" fields)).body with
  | New_order_single { parties; _ } ->
      let summary = List.map (fun (party : Decode.party) -> (party.party_id, party.party_id_source, party.party_role)) parties in
      Alcotest.(check (list (triple string (option string) (option int))))
        "parties" [ ("TRADER1", Some "D", Some 11); ("CLIENT1", None, Some 3) ] summary
  | _ -> Alcotest.fail "expected NewOrderSingle"

let test_bad_party_role () =
  check_decode_error ~expected:(Invalid_value { tag = 452; value = "boss" })
    (build ~msg_type:"D" [ (11, "A"); (55, "X"); (54, "1"); (38, "1"); (40, "1"); (453, "1"); (448, "T"); (452, "boss") ])

let tests =
  [
    Alcotest.test_case "two entries" `Quick test_two_entries;
    Alcotest.test_case "optional members" `Quick test_optional_members;
    Alcotest.test_case "absent group" `Quick test_absent_group;
    Alcotest.test_case "empty group" `Quick test_empty_group;
    Alcotest.test_case "stops at first non-member" `Quick test_stops_at_first_non_member;
    Alcotest.test_case "count mismatch" `Quick test_count_mismatch;
    Alcotest.test_case "entries start with the first tag" `Quick test_entry_must_start_with_first_tag;
    Alcotest.test_case "bad count" `Quick test_bad_count;
    Alcotest.test_case "typed parties on an order" `Quick test_decoded_parties;
    Alcotest.test_case "invalid party role" `Quick test_bad_party_role;
  ]
