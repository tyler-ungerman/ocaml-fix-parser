open Fix_parser
open Helpers

(* Short builders so each scenario reads like a FIX log. *)
let order ?(price = "10") cl_ord_id quantity =
  decode_ok (build ~msg_type:"D" [ (11, cl_ord_id); (55, "AAPL"); (54, "1"); (38, quantity); (40, "2"); (44, price) ])

let replace ~cl_ord_id ~orig quantity price =
  decode_ok
    (build ~msg_type:"G"
       [ (11, cl_ord_id); (41, orig); (55, "AAPL"); (54, "1"); (38, quantity); (40, "2"); (44, price) ])

let cancel ~cl_ord_id ~orig = decode_ok (build ~msg_type:"F" [ (11, cl_ord_id); (41, orig); (55, "AAPL"); (54, "1") ])

(* exec_type / order_status codes: 0 new, F trade, 5 replaced, 4 canceled; 1 partial, 2 filled. *)
let report ?orig ?fill ~cl_ord_id ~exec_type ~status ~leaves ~cum ~avg () =
  let orig_field = match orig with Some id -> [ (41, id) ] | None -> [] in
  let fill_fields = match fill with Some (quantity, price) -> [ (32, quantity); (31, price) ] | None -> [] in
  decode_ok
    (build ~msg_type:"8"
       ([ (37, "BRK-1"); (11, cl_ord_id) ]
       @ orig_field
       @ [ (17, "EXE"); (150, exec_type); (39, status); (55, "AAPL"); (54, "1") ]
       @ fill_fields
       @ [ (151, leaves); (14, cum); (6, avg) ]))

let problems messages =
  Order_tracker.issues (Order_tracker.of_messages messages)
  |> List.map (fun (issue : Order_tracker.issue) -> Order_tracker.problem_to_string issue.problem)

let check_problems expected messages = Alcotest.(check (list string)) "problems" expected (problems messages)

let test_full_lifecycle_is_clean () =
  let messages =
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"0" ~status:"0" ~leaves:"100" ~cum:"0" ~avg:"0" ();
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"1" ~fill:("60", "10.02") ~leaves:"40" ~cum:"60" ~avg:"10.02" ();
      replace ~cl_ord_id:"A2" ~orig:"A1" "100" "9.95";
      report ~cl_ord_id:"A2" ~orig:"A1" ~exec_type:"5" ~status:"1" ~leaves:"40" ~cum:"60" ~avg:"10.02" ();
      report ~cl_ord_id:"A2" ~exec_type:"F" ~status:"1" ~fill:("10", "9.95") ~leaves:"30" ~cum:"70" ~avg:"10.01" ();
      cancel ~cl_ord_id:"A3" ~orig:"A2";
      report ~cl_ord_id:"A3" ~orig:"A2" ~exec_type:"4" ~status:"4" ~leaves:"0" ~cum:"70" ~avg:"10.01" ();
    ]
  in
  check_problems [] messages;
  match Order_tracker.orders (Order_tracker.of_messages messages) with
  | [ tracked ] ->
      Alcotest.(check string) "original id" "A1" tracked.original_cl_ord_id;
      Alcotest.(check string) "current id follows the replace" "A2" tracked.current_cl_ord_id;
      Alcotest.(check (option string)) "replaced price" (Some "9.95") (Option.map Decimal.to_string tracked.price);
      Alcotest.(check bool) "canceled" true (tracked.status = Canceled);
      Alcotest.(check int) "fills" 2 tracked.fill_count;
      check_decimal "filled qty" "70" tracked.filled_qty
  | _ -> Alcotest.fail "expected exactly one order"

let test_overfill () =
  check_problems
    [ "overfilled: 120 filled on an order for 100" ]
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"1" ~fill:("60", "10") ~leaves:"40" ~cum:"60" ~avg:"10" ();
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"2" ~fill:("60", "10") ~leaves:"0" ~cum:"120" ~avg:"10" ();
    ]

let test_fill_after_cancel () =
  check_problems
    [ "fill received after the order was Canceled" ]
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"4" ~status:"4" ~leaves:"0" ~cum:"0" ~avg:"0" ();
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"4" ~fill:("10", "10") ~leaves:"0" ~cum:"10" ~avg:"10" ();
    ]

let test_unknown_order () =
  check_problems
    [ "refers to unknown order GHOST"; "refers to unknown order NOPE" ]
    [
      report ~cl_ord_id:"GHOST" ~exec_type:"0" ~status:"0" ~leaves:"1" ~cum:"0" ~avg:"0" ();
      cancel ~cl_ord_id:"X" ~orig:"NOPE";
    ]

let test_duplicate_cl_ord_id () =
  check_problems [ "ClOrdID A1 was already used" ] [ order "A1" "100"; order "A1" "50" ]

let test_cum_qty_mismatch () =
  check_problems
    [ "CumQty is 50 but the fills add up to 60" ]
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"1" ~fill:("60", "10") ~leaves:"50" ~cum:"50" ~avg:"10" ();
    ]

let test_avg_px_mismatch () =
  (* 50 @ 10 and 50 @ 11 average 10.50, not 10.40. *)
  check_problems
    [ "AvgPx is 10.40 but the fills average 10.50" ]
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"1" ~fill:("50", "10") ~leaves:"50" ~cum:"50" ~avg:"10.00" ();
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"2" ~fill:("50", "11") ~leaves:"0" ~cum:"100" ~avg:"10.40" ();
    ]

let test_quantities_must_add_up () =
  check_problems
    [ "CumQty 60 + LeavesQty 50 does not equal OrderQty 100" ]
    [
      order "A1" "100";
      report ~cl_ord_id:"A1" ~exec_type:"F" ~status:"1" ~fill:("60", "10") ~leaves:"50" ~cum:"60" ~avg:"10" ();
    ]

let test_rejected_replace_keeps_old_terms () =
  let messages =
    [
      order "A1" "100";
      replace ~cl_ord_id:"A2" ~orig:"A1" "200" "11";
      decode_ok (build ~msg_type:"9" [ (37, "BRK-1"); (11, "A2"); (41, "A1"); (39, "0"); (434, "2") ]);
    ]
  in
  match Order_tracker.orders (Order_tracker.of_messages messages) with
  | [ tracked ] ->
      check_decimal "quantity unchanged" "100" tracked.order_qty;
      Alcotest.(check string) "id unchanged" "A1" tracked.current_cl_ord_id
  | _ -> Alcotest.fail "expected exactly one order"

let tests =
  [
    Alcotest.test_case "full lifecycle has no problems" `Quick test_full_lifecycle_is_clean;
    Alcotest.test_case "overfill" `Quick test_overfill;
    Alcotest.test_case "fill after cancel" `Quick test_fill_after_cancel;
    Alcotest.test_case "unknown order" `Quick test_unknown_order;
    Alcotest.test_case "duplicate ClOrdID" `Quick test_duplicate_cl_ord_id;
    Alcotest.test_case "CumQty mismatch" `Quick test_cum_qty_mismatch;
    Alcotest.test_case "AvgPx mismatch" `Quick test_avg_px_mismatch;
    Alcotest.test_case "CumQty + LeavesQty = OrderQty" `Quick test_quantities_must_add_up;
    Alcotest.test_case "rejected replace keeps old terms" `Quick test_rejected_replace_keeps_old_terms;
  ]
