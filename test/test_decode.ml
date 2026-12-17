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
  | New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price } ->
      Alcotest.(check string) "id" "ORD-1" cl_ord_id;
      Alcotest.(check string) "symbol" "AAPL" symbol;
      Alcotest.(check bool) "buy" true (side = Buy);
      Alcotest.(check (float 1e-9)) "qty" 100.0 order_qty;
      Alcotest.(check bool) "limit" true (order_type = Limit);
      Alcotest.(check (option (float 1e-9))) "price" (Some 187.25) price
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
      Alcotest.(check (float 1e-9)) "leaves" 40.0 leaves_qty;
      Alcotest.(check (float 1e-9)) "cum" 60.0 cum_qty;
      Alcotest.(check (float 1e-9)) "avg px" 187.24 avg_px
  | _ -> Alcotest.fail "expected ExecutionReport"

let test_cancel_request () =
  let fields = [ (11, "ORD-3"); (41, "ORD-1"); (55, "AAPL"); (54, "1") ] in
  match (decode_ok (build ~msg_type:"F" fields)).body with
  | Order_cancel_request { orig_cl_ord_id; _ } -> Alcotest.(check string) "cancels" "ORD-1" orig_cl_ord_id
  | _ -> Alcotest.fail "expected OrderCancelRequest"

let test_unknown_type_is_kept () =
  match (decode_ok (build ~msg_type:"5" [ (58, "bye") ])).body with
  | Other { msg_type; fields } ->
      Alcotest.(check string) "type" "5" msg_type;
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
    [ "1e3"; "nan"; "1_000"; "."; "1.2.3" ]

let test_missing_header_field () =
  let without_sender = Encode.encode ~msg_type:"0" [ (56, "BROKER1"); (34, "1") ] in
  check_decode_error ~expected:(Missing_field 49) without_sender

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
  ]
