(* Human-readable descriptions of decoded messages for the CLI. *)

open Fix_parser

let decimal = Decimal.to_string
let optional_text value = Option.value value ~default:"-"
let optional_int value = Option.fold value ~none:"-" ~some:string_of_int

let order_text side quantity symbol = Printf.sprintf "%s %s %s" (Decode.side_to_string side) (decimal quantity) symbol

let order_type_text order_type price time_in_force =
  let base =
    match price with
    | Some limit_price -> Printf.sprintf "%s @ %s" (Decode.order_type_to_string order_type) (decimal limit_price)
    | None -> Decode.order_type_to_string order_type
  in
  match time_in_force with
  | Some Decode.Day | None -> base
  | Some other -> Printf.sprintf "%s, %s" base (Decode.time_in_force_to_string other)

(* "TRADER1 (role 11), CLIENT1 (role 3)", or no row at all when there are no parties. *)
let party_rows (parties : Decode.party list) =
  let party_text (party : Decode.party) =
    match party.party_role with
    | Some role -> Printf.sprintf "%s (role %d)" party.party_id role
    | None -> party.party_id
  in
  if parties = [] then [] else [ ("Parties", String.concat ", " (List.map party_text parties)) ]

(* The typed fields worth showing for each message, as (label, value) rows. *)
let summary_rows (body : Decode.body) =
  match body with
  | Logon { encrypt_method; heart_bt_int } ->
      [ ("EncryptMethod", string_of_int encrypt_method); ("HeartBtInt", string_of_int heart_bt_int ^ "s") ]
  | Heartbeat { test_req_id } -> [ ("TestReqID", optional_text test_req_id) ]
  | Test_request { test_req_id } -> [ ("TestReqID", test_req_id) ]
  | Resend_request { begin_seq_no; end_seq_no } ->
      let range_end = if end_seq_no = 0 then "latest" else string_of_int end_seq_no in
      [ ("Resend", Printf.sprintf "seq %d to %s" begin_seq_no range_end) ]
  | Reject { ref_seq_num; ref_tag_id; ref_msg_type; session_reject_reason; text } ->
      [
        ("Rejects", Printf.sprintf "seq %d (35=%s)" ref_seq_num (optional_text ref_msg_type));
        ("RefTagID", optional_int ref_tag_id);
        ("Reason", optional_int session_reject_reason);
        ("Text", optional_text text);
      ]
  | Sequence_reset { new_seq_no; gap_fill } ->
      [ ("NewSeqNo", string_of_int new_seq_no); ("Mode", if gap_fill then "GapFill" else "Reset") ]
  | Logout { text } -> [ ("Text", optional_text text) ]
  | New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties } ->
      [
        ("ClOrdID", cl_ord_id);
        ("Order", order_text side order_qty symbol);
        ("Type", order_type_text order_type price time_in_force);
      ]
      @ party_rows parties
  | Order_cancel_request { cl_ord_id; orig_cl_ord_id; symbol; side } ->
      [
        ("ClOrdID", cl_ord_id);
        ("Cancels", orig_cl_ord_id);
        ("Order", Printf.sprintf "%s %s" (Decode.side_to_string side) symbol);
      ]
  | Order_cancel_replace_request
      { cl_ord_id; orig_cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties } ->
      [
        ("ClOrdID", cl_ord_id);
        ("Replaces", orig_cl_ord_id);
        ("New order", order_text side order_qty symbol);
        ("Type", order_type_text order_type price time_in_force);
      ]
      @ party_rows parties
  | Order_cancel_reject { order_id; cl_ord_id; orig_cl_ord_id; order_status; response_to; cancel_reject_reason; text } ->
      [
        ("OrderID", order_id);
        ("Rejected", Printf.sprintf "%s %s (for %s)" (Decode.cancel_reject_response_to_string response_to) cl_ord_id orig_cl_ord_id);
        ("Order is", Decode.order_status_to_string order_status);
        ("Reason", optional_int cancel_reject_reason);
        ("Text", optional_text text);
      ]
  | Execution_report
      { order_id; exec_id; exec_type; order_status; symbol; side; last_qty; last_px; leaves_qty; cum_qty; avg_px; parties; _ }
    ->
      let this_fill =
        match (last_qty, last_px) with
        | Some quantity, Some price -> [ ("This fill", Printf.sprintf "%s @ %s" (decimal quantity) (decimal price)) ]
        | _ -> []
      in
      [
        ("OrderID", order_id);
        ("ExecID", exec_id);
        ( "Event",
          Printf.sprintf "%s -> %s" (Decode.exec_type_to_string exec_type) (Decode.order_status_to_string order_status) );
        ("Order", Printf.sprintf "%s %s" (Decode.side_to_string side) symbol);
      ]
      @ this_fill
      @ [ ("Filled", Printf.sprintf "%s @ avg %s, %s left" (decimal cum_qty) (decimal avg_px) (decimal leaves_qty)) ]
      @ party_rows parties
  | Other { msg_type; fields } -> [ ("MsgType", msg_type); ("Fields", string_of_int (List.length fields)) ]

let print_message ~line_number (message : Message.t) (decoded : Decode.t) =
  let header = decoded.header in
  Printf.printf "line %d  %s (35=%s)  %s  seq %d  %s -> %s\n" line_number
    (Decode.message_name decoded.body)
    message.msg_type message.begin_string header.msg_seq_num header.sender_comp_id header.target_comp_id;
  List.iter (fun (label, value) -> Printf.printf "    %-14s %s\n" label value) (summary_rows decoded.body);
  Printf.printf "    %-14s body %d bytes, checksum %s\n\n" "Verified" message.body_length
    (Checksum.to_string message.checksum)

(* ---------- Order report (--orders) ---------- *)

let order_line (order : Order_tracker.order) =
  let ids =
    if order.current_cl_ord_id = order.original_cl_ord_id then order.original_cl_ord_id
    else Printf.sprintf "%s -> %s" order.original_cl_ord_id order.current_cl_ord_id
  in
  let terms =
    match order.price with
    | Some limit_price -> Printf.sprintf "%s @ %s" (order_text order.side order.order_qty order.symbol) (decimal limit_price)
    | None -> order_text order.side order.order_qty order.symbol ^ " market"
  in
  let fills_text =
    if order.fill_count = 0 then "no fills"
    else
      Printf.sprintf "%s filled @ avg %s in %d fill%s" (decimal order.cum_qty) (decimal order.avg_px) order.fill_count
        (if order.fill_count = 1 then "" else "s")
  in
  Printf.sprintf "  %-22s %-26s %-16s %s" ids terms (Decode.order_status_to_string order.status) fills_text

let print_order_report tracker =
  let orders = Order_tracker.orders tracker and issues = Order_tracker.issues tracker in
  Printf.printf "Orders (%d)\n" (List.length orders);
  List.iter (fun order -> print_endline (order_line order)) orders;
  print_newline ();
  if issues = [] then print_endline "No problems found."
  else begin
    Printf.printf "Problems (%d)\n" (List.length issues);
    List.iter
      (fun (issue : Order_tracker.issue) ->
        let message_label = Printf.sprintf "%s #%d" issue.sender_comp_id issue.msg_seq_num in
        Printf.printf "  %-14s %-10s %s\n" message_label issue.cl_ord_id (Order_tracker.problem_to_string issue.problem))
      issues
  end

(* ---------- JSON (--json) ---------- *)

let message_json ~line_number (message : Message.t) (decoded : Decode.t) =
  let field_json (field : Field.t) =
    Json.Object
      [
        ("tag", Json.Int field.tag);
        ("name", Json.optional (fun name -> Json.String name) (Tag.name field.tag));
        ("value", Json.String field.value);
      ]
  in
  let summary_json = List.map (fun (label, value) -> (label, Json.String value)) (summary_rows decoded.body) in
  Json.Object
    [
      ("line", Json.Int line_number);
      ("valid", Json.Bool true);
      ("msg_type", Json.String message.msg_type);
      ("name", Json.String (Decode.message_name decoded.body));
      ("begin_string", Json.String message.begin_string);
      ("sender", Json.String decoded.header.sender_comp_id);
      ("target", Json.String decoded.header.target_comp_id);
      ("seq", Json.Int decoded.header.msg_seq_num);
      ("sending_time", Json.optional (fun time -> Json.String time) decoded.header.sending_time);
      ("summary", Json.Object summary_json);
      ("fields", Json.List (List.map field_json message.fields));
    ]

let invalid_json ~line_number error =
  Json.Object
    [ ("line", Json.Int line_number); ("valid", Json.Bool false); ("error", Json.String (Errors.to_string error)) ]

let order_report_json tracker =
  let decimal_json value = Json.String (Decimal.to_string value) in
  let order_json (order : Order_tracker.order) =
    Json.Object
      [
        ("cl_ord_id", Json.String order.original_cl_ord_id);
        ("current_cl_ord_id", Json.String order.current_cl_ord_id);
        ("symbol", Json.String order.symbol);
        ("side", Json.String (Decode.side_to_string order.side));
        ("order_qty", decimal_json order.order_qty);
        ("price", Json.optional decimal_json order.price);
        ("status", Json.String (Decode.order_status_to_string order.status));
        ("cum_qty", decimal_json order.cum_qty);
        ("leaves_qty", decimal_json order.leaves_qty);
        ("avg_px", decimal_json order.avg_px);
        ("fills", Json.Int order.fill_count);
      ]
  in
  let issue_json (issue : Order_tracker.issue) =
    Json.Object
      [
        ("sender", Json.String issue.sender_comp_id);
        ("seq", Json.Int issue.msg_seq_num);
        ("cl_ord_id", Json.String issue.cl_ord_id);
        ("problem", Json.String (Order_tracker.problem_to_string issue.problem));
      ]
  in
  Json.Object
    [
      ("orders", Json.List (List.map order_json (Order_tracker.orders tracker)));
      ("problems", Json.List (List.map issue_json (Order_tracker.issues tracker)));
    ]
