(* Enumerated FIX field values (Side, OrdType, OrdStatus...).

   Each enum is one table of (OCaml value, wire code, display name), so the
   parser, the encoder and the pretty-printer can never disagree. *)

type 'value table = ('value * string * string) list

let parse_code (table : 'value table) code =
  List.find_map (fun (value, wire_code, _) -> if wire_code = code then Some value else None) table

let wire_code (table : 'value table) value =
  match List.find_opt (fun (candidate, _, _) -> candidate = value) table with
  | Some (_, code, _) -> code
  | None -> invalid_arg "Values.wire_code: value missing from its table"

let display_name (table : 'value table) value =
  match List.find_opt (fun (candidate, _, _) -> candidate = value) table with
  | Some (_, _, name) -> name
  | None -> invalid_arg "Values.display_name: value missing from its table"

(* ---------- Side (54) ---------- *)

type side = Buy | Sell

let sides = [ (Buy, "1", "Buy"); (Sell, "2", "Sell") ]

(* ---------- OrdType (40) ---------- *)

type order_type = Market | Limit

let order_types = [ (Market, "1", "Market"); (Limit, "2", "Limit") ]

(* ---------- TimeInForce (59) ---------- *)

type time_in_force = Day | Good_till_cancel | Immediate_or_cancel | Fill_or_kill

let time_in_forces =
  [
    (Day, "0", "Day");
    (Good_till_cancel, "1", "GoodTillCancel");
    (Immediate_or_cancel, "3", "ImmediateOrCancel");
    (Fill_or_kill, "4", "FillOrKill");
  ]

(* ---------- OrdStatus (39) ---------- *)

type order_status =
  | New
  | Partially_filled
  | Filled
  | Canceled
  | Replaced
  | Pending_cancel
  | Rejected
  | Pending_new
  | Pending_replace

let order_statuses =
  [
    (New, "0", "New");
    (Partially_filled, "1", "PartiallyFilled");
    (Filled, "2", "Filled");
    (Canceled, "4", "Canceled");
    (Replaced, "5", "Replaced");
    (Pending_cancel, "6", "PendingCancel");
    (Rejected, "8", "Rejected");
    (Pending_new, "A", "PendingNew");
    (Pending_replace, "E", "PendingReplace");
  ]

(* ---------- ExecType (150) ---------- *)

type exec_type =
  | Exec_new
  | Exec_partial_fill  (** FIX 4.2 *)
  | Exec_fill  (** FIX 4.2 *)
  | Exec_canceled
  | Exec_replaced
  | Exec_pending_cancel
  | Exec_rejected
  | Exec_pending_new
  | Exec_pending_replace
  | Exec_trade  (** FIX 4.4 uses Trade for both partial and full fills *)

let exec_types =
  [
    (Exec_new, "0", "New");
    (Exec_partial_fill, "1", "PartialFill");
    (Exec_fill, "2", "Fill");
    (Exec_canceled, "4", "Canceled");
    (Exec_replaced, "5", "Replaced");
    (Exec_pending_cancel, "6", "PendingCancel");
    (Exec_rejected, "8", "Rejected");
    (Exec_pending_new, "A", "PendingNew");
    (Exec_pending_replace, "E", "PendingReplace");
    (Exec_trade, "F", "Trade");
  ]

(* ---------- CxlRejResponseTo (434) ---------- *)

type cancel_reject_response_to = Rejected_cancel | Rejected_replace

let cancel_reject_responses =
  [ (Rejected_cancel, "1", "CancelRequest"); (Rejected_replace, "2", "CancelReplaceRequest") ]

(* ---------- Booleans: GapFillFlag (123), PossDupFlag (43)... ---------- *)

let yes_no = [ (true, "Y", "Yes"); (false, "N", "No") ]

(* ---------- Convenience wrappers ---------- *)

let side_to_string = display_name sides
let order_type_to_string = display_name order_types
let time_in_force_to_string = display_name time_in_forces
let order_status_to_string = display_name order_statuses
let exec_type_to_string = display_name exec_types
let cancel_reject_response_to_string = display_name cancel_reject_responses
