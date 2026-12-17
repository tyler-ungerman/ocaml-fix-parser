module String_map = Map.Make (String)

type order = {
  original_cl_ord_id : string;
  current_cl_ord_id : string;
  symbol : string;
  side : Decode.side;
  order_qty : Decimal.t;
  price : Decimal.t option;
  status : Decode.order_status;
  cum_qty : Decimal.t;
  leaves_qty : Decimal.t;
  avg_px : Decimal.t;
  fill_count : int;
  filled_qty : Decimal.t;
  filled_notional : Decimal.t;
}

type problem =
  | Unknown_order of string
  | Duplicate_cl_ord_id of string
  | Overfill of { cum_qty : Decimal.t; order_qty : Decimal.t }
  | Fill_after_close of Decode.order_status
  | Cum_qty_mismatch of { reported : Decimal.t; computed : Decimal.t }
  | Avg_px_mismatch of { reported : Decimal.t; computed : Decimal.t }
  | Quantities_dont_add_up of { cum_qty : Decimal.t; leaves_qty : Decimal.t; order_qty : Decimal.t }

type issue = { sender_comp_id : string; msg_seq_num : int; cl_ord_id : string; problem : problem }

(* A replace the client asked for but the broker hasn't confirmed yet. *)
type pending_replace = { new_cl_ord_id : string; new_qty : Decimal.t; new_price : Decimal.t option }

type t = {
  orders : order String_map.t;  (** keyed by original ClOrdID *)
  creation_order : string list;  (** original ClOrdIDs, newest first *)
  owner_of : string String_map.t;  (** any ClOrdID in an order's chain -> original ClOrdID *)
  pending_replaces : pending_replace String_map.t;  (** keyed by original ClOrdID *)
  issues_newest_first : issue list;
}

let empty =
  {
    orders = String_map.empty;
    creation_order = [];
    owner_of = String_map.empty;
    pending_replaces = String_map.empty;
    issues_newest_first = [];
  }

let is_closed (status : Decode.order_status) =
  match status with
  | Filled | Canceled | Rejected -> true
  | New | Partially_filled | Replaced | Pending_cancel | Pending_new | Pending_replace -> false

(* [source] is the header of the message being processed. *)
let report ~(source : Decode.header) ~cl_ord_id problem tracker =
  let issue =
    { sender_comp_id = source.sender_comp_id; msg_seq_num = source.msg_seq_num; cl_ord_id; problem }
  in
  { tracker with issues_newest_first = issue :: tracker.issues_newest_first }

let owner tracker cl_ord_id = String_map.find_opt cl_ord_id tracker.owner_of
let link tracker ~cl_ord_id ~original = { tracker with owner_of = String_map.add cl_ord_id original tracker.owner_of }
let store tracker order = { tracker with orders = String_map.add order.original_cl_ord_id order tracker.orders }

(* ---------- Client requests ---------- *)

let new_order tracker ~source ~cl_ord_id ~symbol ~side ~order_qty ~price =
  if String_map.mem cl_ord_id tracker.owner_of then
    report ~source ~cl_ord_id (Duplicate_cl_ord_id cl_ord_id) tracker
  else
    let order =
      {
        original_cl_ord_id = cl_ord_id;
        current_cl_ord_id = cl_ord_id;
        symbol;
        side;
        order_qty;
        price;
        status = Pending_new;
        cum_qty = Decimal.zero;
        leaves_qty = order_qty;
        avg_px = Decimal.zero;
        fill_count = 0;
        filled_qty = Decimal.zero;
        filled_notional = Decimal.zero;
      }
    in
    let tracker = store tracker order in
    let tracker = link tracker ~cl_ord_id ~original:cl_ord_id in
    { tracker with creation_order = cl_ord_id :: tracker.creation_order }

(* Cancels and replaces name the order they target with OrigClOrdID and
   give themselves a fresh ClOrdID, which joins the order's chain. *)
let follow_up_request tracker ~source ~cl_ord_id ~orig_cl_ord_id ~on_found =
  match owner tracker orig_cl_ord_id with
  | None -> report ~source ~cl_ord_id:orig_cl_ord_id (Unknown_order orig_cl_ord_id) tracker
  | Some original -> on_found (link tracker ~cl_ord_id ~original) original

let replace_request tracker ~source ~cl_ord_id ~orig_cl_ord_id ~order_qty ~price =
  follow_up_request tracker ~source ~cl_ord_id ~orig_cl_ord_id ~on_found:(fun tracker original ->
      let pending = { new_cl_ord_id = cl_ord_id; new_qty = order_qty; new_price = price } in
      { tracker with pending_replaces = String_map.add original pending tracker.pending_replaces })

let cancel_request tracker ~source ~cl_ord_id ~orig_cl_ord_id =
  follow_up_request tracker ~source ~cl_ord_id ~orig_cl_ord_id ~on_found:(fun tracker _ -> tracker)

let cancel_reject tracker ~cl_ord_id ~(response_to : Decode.cancel_reject_response_to) =
  match (response_to, owner tracker cl_ord_id) with
  | Rejected_replace, Some original ->
      { tracker with pending_replaces = String_map.remove original tracker.pending_replaces }
  | _ -> tracker

(* ---------- Broker execution reports ---------- *)

(* The broker's average price, recomputed from our own fills and rounded to
   the number of decimal places the broker used. *)
let computed_avg_px order ~reported_avg_px =
  Decimal.div ~scale:(Decimal.scale reported_avg_px) order.filled_notional order.filled_qty

(* Every rule an order's numbers must satisfy after a report. *)
let problems_with order ~had_fill =
  let overfill =
    if Decimal.compare order.cum_qty order.order_qty > 0 then
      Some (Overfill { cum_qty = order.cum_qty; order_qty = order.order_qty })
    else None
  in
  let cum_qty_mismatch =
    if had_fill && not (Decimal.equal order.cum_qty order.filled_qty) then
      Some (Cum_qty_mismatch { reported = order.cum_qty; computed = order.filled_qty })
    else None
  in
  let avg_px_mismatch =
    match computed_avg_px order ~reported_avg_px:order.avg_px with
    | Some computed when had_fill && not (Decimal.equal computed order.avg_px) ->
        Some (Avg_px_mismatch { reported = order.avg_px; computed })
    | _ -> None
  in
  let quantities_dont_add_up =
    let open_order = not (is_closed order.status) in
    if open_order && not (Decimal.equal (Decimal.add order.cum_qty order.leaves_qty) order.order_qty) then
      Some (Quantities_dont_add_up { cum_qty = order.cum_qty; leaves_qty = order.leaves_qty; order_qty = order.order_qty })
    else None
  in
  List.filter_map Fun.id [ overfill; cum_qty_mismatch; avg_px_mismatch; quantities_dont_add_up ]

let check_order ~source order tracker =
  List.fold_left
    (fun tracker problem -> report ~source ~cl_ord_id:order.current_cl_ord_id problem tracker)
    tracker
    (problems_with order ~had_fill:(order.fill_count > 0))

let execution_report tracker ~source ~order_id ~cl_ord_id ~orig_cl_ord_id ~(exec_type : Decode.exec_type)
    ~order_status ~last_qty ~last_px ~leaves_qty ~cum_qty ~avg_px =
  let candidate_ids = List.filter_map Fun.id [ cl_ord_id; orig_cl_ord_id ] in
  match List.find_map (owner tracker) candidate_ids with
  | None ->
      let shown_id = Option.value cl_ord_id ~default:order_id in
      report ~source ~cl_ord_id:shown_id (Unknown_order shown_id) tracker
  | Some original ->
      let order = String_map.find original tracker.orders in
      let fill = match last_qty with Some quantity when not (Decimal.is_zero quantity) -> Some quantity | _ -> None in
      let tracker =
        match fill with
        | Some _ when is_closed order.status ->
            report ~source ~cl_ord_id:order.current_cl_ord_id (Fill_after_close order.status) tracker
        | _ -> tracker
      in
      (* An accepted replace brings in the new quantity, price and ClOrdID. *)
      let order, tracker =
        match (exec_type, String_map.find_opt original tracker.pending_replaces) with
        | Exec_replaced, Some pending ->
            ( {
                order with
                current_cl_ord_id = pending.new_cl_ord_id;
                order_qty = pending.new_qty;
                price = pending.new_price;
              },
              { tracker with pending_replaces = String_map.remove original tracker.pending_replaces } )
        | _ -> (order, tracker)
      in
      let order =
        match fill with
        | Some quantity ->
            let notional = Decimal.mul quantity (Option.value last_px ~default:Decimal.zero) in
            {
              order with
              fill_count = order.fill_count + 1;
              filled_qty = Decimal.add order.filled_qty quantity;
              filled_notional = Decimal.add order.filled_notional notional;
            }
        | None -> order
      in
      let order = { order with status = order_status; cum_qty; leaves_qty; avg_px } in
      let tracker = store tracker order in
      check_order ~source order tracker

(* ---------- Entry points ---------- *)

let apply tracker ({ header = source; body } : Decode.t) =
  match body with
  | New_order_single { cl_ord_id; symbol; side; order_qty; price; _ } ->
      new_order tracker ~source ~cl_ord_id ~symbol ~side ~order_qty ~price
  | Order_cancel_replace_request { cl_ord_id; orig_cl_ord_id; order_qty; price; _ } ->
      replace_request tracker ~source ~cl_ord_id ~orig_cl_ord_id ~order_qty ~price
  | Order_cancel_request { cl_ord_id; orig_cl_ord_id; _ } ->
      cancel_request tracker ~source ~cl_ord_id ~orig_cl_ord_id
  | Order_cancel_reject { cl_ord_id; response_to; _ } -> cancel_reject tracker ~cl_ord_id ~response_to
  | Execution_report
      { order_id; cl_ord_id; orig_cl_ord_id; exec_type; order_status; last_qty; last_px; leaves_qty; cum_qty; avg_px; _ }
    ->
      execution_report tracker ~source ~order_id ~cl_ord_id ~orig_cl_ord_id ~exec_type ~order_status ~last_qty
        ~last_px ~leaves_qty ~cum_qty ~avg_px
  | Logon _ | Heartbeat _ | Test_request _ | Resend_request _ | Reject _ | Sequence_reset _ | Logout _ | Other _ ->
      tracker

let of_messages messages = List.fold_left apply empty messages

let orders tracker =
  List.rev_map (fun original -> String_map.find original tracker.orders) tracker.creation_order

let issues tracker = List.rev tracker.issues_newest_first

let problem_to_string problem =
  let decimal = Decimal.to_string in
  match problem with
  | Unknown_order cl_ord_id -> Printf.sprintf "refers to unknown order %s" cl_ord_id
  | Duplicate_cl_ord_id cl_ord_id -> Printf.sprintf "ClOrdID %s was already used" cl_ord_id
  | Overfill { cum_qty; order_qty } -> Printf.sprintf "overfilled: %s filled on an order for %s" (decimal cum_qty) (decimal order_qty)
  | Fill_after_close status ->
      Printf.sprintf "fill received after the order was %s" (Decode.order_status_to_string status)
  | Cum_qty_mismatch { reported; computed } ->
      Printf.sprintf "CumQty is %s but the fills add up to %s" (decimal reported) (decimal computed)
  | Avg_px_mismatch { reported; computed } ->
      Printf.sprintf "AvgPx is %s but the fills average %s" (decimal reported) (decimal computed)
  | Quantities_dont_add_up { cum_qty; leaves_qty; order_qty } ->
      Printf.sprintf "CumQty %s + LeavesQty %s does not equal OrderQty %s" (decimal cum_qty) (decimal leaves_qty)
        (decimal order_qty)
