open Fix_parser
open Helpers

let test_header () =
  let decoded = decode_ok (build ~msg_type:"0" []) in
  Alcotest.(check string) "sender" "CLIENT1" decoded.header.sender_comp_id;
  Alcotest.(check string) "target" "BROKER1" decoded.header.target_comp_id;
  Alcotest.(check int) "seq" 7 decoded.header.msg_seq_num

let test_logon () =
  match (decode_ok (build ~msg_type:"A" [ (98, "0"); (108, "30") ])).body with
  | Logon { encrypt_method; heart_bt_int } ->
      Alcotest.(check int) "encrypt method" 0 encrypt_method;
      Alcotest.(check int) "heartbeat interval" 30 heart_bt_int
  | _ -> Alcotest.fail "expected Logon"

let test_limit_order () =
  let fields = [ (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25") ] in
  match (decode_ok (build ~msg_type:"D" fields)).body with
  | New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force = None; parties = [] } ->
      Alcotest.(check string) "id" "ORD-1" cl_ord_id;
      Alcotest.(check string) "symbol" "AAPL" symbol;
      Alcotest.(check bool) "buy" true (side = Buy);
      check_decimal "qty" "100" order_qty;
      Alcotest.(check bool) "limit" true (order_type = Limit);
      Alcotest.(check (option string)) "price" (Some "187.25") (Option.map Decimal.to_string price)
  | _ -> Alcotest.fail "expected NewOrderSingle"

let test_market_order_has_no_price () =
  let fields = [ (11, "ORD-2"); (55, "MSFT"); (54, "2"); (38, "50"); (40, "1") ] in
  match (decode_ok (build ~msg_type:"D" fields)).body with
  | New_order_single { order_type = Market; price = None; side = Sell; _ } -> ()
  | _ -> Alcotest.fail "expected a market sell with no price"

let test_order_price_rules () =
  check_decode_error ~expected:(Missing_field 44)
    (build ~msg_type:"D" [ (11, "A"); (55, "X"); (54, "1"); (38, "1"); (40, "2") ]);
  check_decode_error ~expected:(Invalid_value { tag = 44; value = "10" })
    (build ~msg_type:"D" [ (11, "A"); (55, "X"); (54, "1"); (38, "1"); (40, "1"); (44, "10") ])

let test_execution_report () =
  let fields =
    [ (37, "B-1"); (17, "E-2"); (150, "F"); (39, "1"); (55, "AAPL"); (54, "1"); (151, "40"); (14, "60"); (6, "187.24") ]
  in
  match (decode_ok (build ~msg_type:"8" fields)).body with
  | Execution_report { exec_type; order_status; leaves_qty; cum_qty; avg_px; _ } ->
      Alcotest.(check bool) "trade" true (exec_type = Exec_trade);
      Alcotest.(check bool) "partially filled" true (order_status = Partially_filled);
      check_decimal "leaves" "40" leaves_qty;
      check_decimal "cum" "60" cum_qty;
      check_decimal "avg px" "187.24" avg_px
  | _ -> Alcotest.fail "expected ExecutionReport"

let test_cancel_request () =
  let fields = [ (11, "ORD-3"); (41, "ORD-1"); (55, "AAPL"); (54, "1") ] in
  match (decode_ok (build ~msg_type:"F" fields)).body with
  | Order_cancel_request { orig_cl_ord_id; _ } -> Alcotest.(check string) "cancels" "ORD-1" orig_cl_ord_id
  | _ -> Alcotest.fail "expected OrderCancelRequest"

let test_unknown_type_is_kept () =
  match (decode_ok (build ~msg_type:"X" [ (58, "bye") ])).body with
  | Other { msg_type; fields } ->
      Alcotest.(check string) "type" "X" msg_type;
      Alcotest.(check bool) "raw fields kept" true (List.exists (fun (field : Field.t) -> field.tag = 58) fields)
  | _ -> Alcotest.fail "expected Other"

let test_invalid_values () =
  let order_with ~side ~quantity =
    build ~msg_type:"D" [ (11, "A"); (55, "X"); (54, side); (38, quantity); (40, "1") ]
  in
  check_decode_error ~expected:(Invalid_value { tag = 54; value = "9" }) (order_with ~side:"9" ~quantity:"1");
  (* OCaml's float_of_string would accept these; FIX does not. *)
  List.iter
    (fun quantity -> check_decode_error ~expected:(Invalid_value { tag = 38; value = quantity }) (order_with ~side:"1" ~quantity))
    [ "1e3"; "nan"; "1_000"; "."; "1.2.3"; "+1"; "0x10" ]

let test_missing_header_field () =
  let without_sender = Encode.encode ~msg_type:"0" [ (56, "BROKER1"); (34, "1") ] in
  check_decode_error ~expected:(Missing_field 49) without_sender

(* ---------- Session messages ---------- *)

let test_test_request () =
  match (decode_ok (build ~msg_type:"1" [ (112, "PING-1") ])).body with
  | Test_request { test_req_id } -> Alcotest.(check string) "id" "PING-1" test_req_id
  | _ -> Alcotest.fail "expected TestRequest"

let test_resend_request () =
  match (decode_ok (build ~msg_type:"2" [ (7, "5"); (16, "0") ])).body with
  | Resend_request { begin_seq_no; end_seq_no } ->
      Alcotest.(check (pair int int)) "range" (5, 0) (begin_seq_no, end_seq_no)
  | _ -> Alcotest.fail "expected ResendRequest"

let test_reject () =
  match (decode_ok (build ~msg_type:"3" [ (45, "4"); (371, "44"); (372, "D"); (373, "5"); (58, "bad price") ])).body with
  | Reject { ref_seq_num; ref_tag_id; ref_msg_type; session_reject_reason; text } ->
      Alcotest.(check int) "ref seq" 4 ref_seq_num;
      Alcotest.(check (option int)) "ref tag" (Some 44) ref_tag_id;
      Alcotest.(check (option string)) "ref type" (Some "D") ref_msg_type;
      Alcotest.(check (option int)) "reason" (Some 5) session_reject_reason;
      Alcotest.(check (option string)) "text" (Some "bad price") text
  | _ -> Alcotest.fail "expected Reject"

let test_sequence_reset () =
  (match (decode_ok (build ~msg_type:"4" [ (123, "Y"); (36, "12") ])).body with
  | Sequence_reset { new_seq_no; gap_fill } ->
      Alcotest.(check int) "new seq" 12 new_seq_no;
      Alcotest.(check bool) "gap fill" true gap_fill
  | _ -> Alcotest.fail "expected SequenceReset");
  (match (decode_ok (build ~msg_type:"4" [ (36, "12") ])).body with
  | Sequence_reset { gap_fill; _ } -> Alcotest.(check bool) "gap fill defaults to N" false gap_fill
  | _ -> Alcotest.fail "expected SequenceReset");
  check_decode_error ~expected:(Invalid_value { tag = 123; value = "maybe" })
    (build ~msg_type:"4" [ (123, "maybe"); (36, "12") ])

let test_logout () =
  match (decode_ok (build ~msg_type:"5" [ (58, "end of day") ])).body with
  | Logout { text } -> Alcotest.(check (option string)) "text" (Some "end of day") text
  | _ -> Alcotest.fail "expected Logout"

(* ---------- Order messages ---------- *)

let test_time_in_force () =
  let order time_in_force_code =
    build ~msg_type:"D" [ (11, "A"); (55, "X"); (54, "1"); (38, "5"); (40, "1"); (59, time_in_force_code) ]
  in
  (match (decode_ok (order "3")).body with
  | New_order_single { time_in_force = Some Immediate_or_cancel; _ } -> ()
  | _ -> Alcotest.fail "expected an IOC order");
  check_decode_error ~expected:(Invalid_value { tag = 59; value = "9" }) (order "9")

let test_cancel_replace_request () =
  let fields = [ (11, "ORD-2"); (41, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "150"); (40, "2"); (44, "186.50") ] in
  match (decode_ok (build ~msg_type:"G" fields)).body with
  | Order_cancel_replace_request { cl_ord_id; orig_cl_ord_id; order_qty; price; _ } ->
      Alcotest.(check string) "new id" "ORD-2" cl_ord_id;
      Alcotest.(check string) "replaces" "ORD-1" orig_cl_ord_id;
      check_decimal "qty" "150" order_qty;
      Alcotest.(check (option string)) "price" (Some "186.50") (Option.map Decimal.to_string price)
  | _ -> Alcotest.fail "expected OrderCancelReplaceRequest"

let test_replace_follows_price_rules () =
  check_decode_error ~expected:(Missing_field 44)
    (build ~msg_type:"G" [ (11, "B"); (41, "A"); (55, "X"); (54, "1"); (38, "1"); (40, "2") ])

let test_cancel_reject () =
  let fields = [ (37, "B-1"); (11, "ORD-3"); (41, "ORD-1"); (39, "2"); (434, "1"); (102, "0"); (58, "too late") ] in
  match (decode_ok (build ~msg_type:"9" fields)).body with
  | Order_cancel_reject { order_status; response_to; cancel_reject_reason; text; _ } ->
      Alcotest.(check bool) "already filled" true (order_status = Filled);
      Alcotest.(check bool) "rejected a cancel" true (response_to = Rejected_cancel);
      Alcotest.(check (option int)) "reason" (Some 0) cancel_reject_reason;
      Alcotest.(check (option string)) "text" (Some "too late") text
  | _ -> Alcotest.fail "expected OrderCancelReject"

let tests =
  [
    Alcotest.test_case "header" `Quick test_header;
    Alcotest.test_case "Logon" `Quick test_logon;
    Alcotest.test_case "limit NewOrderSingle" `Quick test_limit_order;
    Alcotest.test_case "market NewOrderSingle" `Quick test_market_order_has_no_price;
    Alcotest.test_case "price required only for limit" `Quick test_order_price_rules;
    Alcotest.test_case "ExecutionReport" `Quick test_execution_report;
    Alcotest.test_case "OrderCancelRequest" `Quick test_cancel_request;
    Alcotest.test_case "unknown MsgType kept as Other" `Quick test_unknown_type_is_kept;
    Alcotest.test_case "rejects invalid values" `Quick test_invalid_values;
    Alcotest.test_case "rejects missing header field" `Quick test_missing_header_field;
    Alcotest.test_case "TestRequest" `Quick test_test_request;
    Alcotest.test_case "ResendRequest" `Quick test_resend_request;
    Alcotest.test_case "Reject" `Quick test_reject;
    Alcotest.test_case "SequenceReset" `Quick test_sequence_reset;
    Alcotest.test_case "Logout" `Quick test_logout;
    Alcotest.test_case "TimeInForce" `Quick test_time_in_force;
    Alcotest.test_case "OrderCancelReplaceRequest" `Quick test_cancel_replace_request;
    Alcotest.test_case "replace follows price rules" `Quick test_replace_follows_price_rules;
    Alcotest.test_case "OrderCancelReject" `Quick test_cancel_reject;
  ]
