(* Turn a validated Message.t into typed OCaml values. *)

type side = Buy | Sell
type order_type = Market | Limit

type order_status =
  | New
  | Partially_filled
  | Filled
  | Canceled
  | Replaced
  | Pending_cancel
  | Rejected
  | Pending_new

type exec_type =
  | Exec_new
  | Exec_partial_fill  (** FIX 4.2 *)
  | Exec_fill  (** FIX 4.2 *)
  | Exec_canceled
  | Exec_replaced
  | Exec_rejected
  | Exec_trade  (** FIX 4.4 replaces partial fill / fill with trade *)

type header = {
  sender_comp_id : string;
  target_comp_id : string;
  msg_seq_num : int;
  sending_time : string option;
}

type body =
  | Logon of { encrypt_method : int; heart_bt_int : int }
  | Heartbeat of { test_req_id : string option }
  | New_order_single of {
      cl_ord_id : string;
      symbol : string;
      side : side;
      order_qty : float;
      order_type : order_type;
      price : float option;  (** present exactly when order_type = Limit *)
    }
  | Order_cancel_request of {
      cl_ord_id : string;
      orig_cl_ord_id : string;
      symbol : string;
      side : side;
    }
  | Execution_report of {
      order_id : string;
      exec_id : string;
      exec_type : exec_type;
      order_status : order_status;
      symbol : string;
      side : side;
      leaves_qty : float;
      cum_qty : float;
      avg_px : float;
    }
  | Other of { msg_type : string; fields : Field.t list }

type t = { header : header; body : body }

let ( let* ) = Result.bind

(* ---------- Parsing individual values ---------- *)

let parse_side = function "1" -> Some Buy | "2" -> Some Sell | _ -> None
let parse_order_type = function "1" -> Some Market | "2" -> Some Limit | _ -> None

let parse_order_status = function
  | "0" -> Some New
  | "1" -> Some Partially_filled
  | "2" -> Some Filled
  | "4" -> Some Canceled
  | "5" -> Some Replaced
  | "6" -> Some Pending_cancel
  | "8" -> Some Rejected
  | "A" -> Some Pending_new
  | _ -> None

let parse_exec_type = function
  | "0" -> Some Exec_new
  | "1" -> Some Exec_partial_fill
  | "2" -> Some Exec_fill
  | "4" -> Some Exec_canceled
  | "5" -> Some Exec_replaced
  | "8" -> Some Exec_rejected
  | "F" -> Some Exec_trade
  | _ -> None

let parse_int text =
  if text <> "" && String.for_all Field.is_digit text then int_of_string_opt text else None

(* FIX decimals look like "100", "-0.5" or "101.25". We deliberately reject the
   extra forms OCaml's float_of_string accepts ("1e3", "nan", "0x1p3", "1_000"). *)
let parse_decimal text =
  let unsigned = if String.length text > 0 && text.[0] = '-' then String.sub text 1 (String.length text - 1) else text in
  let is_decimal_character c = Field.is_digit c || c = '.' in
  let dot_count = String.fold_left (fun count c -> if c = '.' then count + 1 else count) 0 unsigned in
  let is_well_formed =
    unsigned <> "" && unsigned <> "." && String.for_all is_decimal_character unsigned && dot_count <= 1
  in
  if is_well_formed then float_of_string_opt text else None

(* ---------- Looking up fields ---------- *)

let required message tag =
  match Message.find message tag with
  | Some value -> Ok value
  | None -> Error (Errors.Missing_field tag)

let required_as parse message tag =
  let* value = required message tag in
  match parse value with
  | Some parsed -> Ok parsed
  | None -> Error (Errors.Invalid_value { tag; value })

let optional_as parse message tag =
  match Message.find message tag with
  | None -> Ok None
  | Some value -> (
      match parse value with
      | Some parsed -> Ok (Some parsed)
      | None -> Error (Errors.Invalid_value { tag; value }))

(* ---------- Header and message bodies ---------- *)

let decode_header message =
  let* sender_comp_id = required message Tag.sender_comp_id in
  let* target_comp_id = required message Tag.target_comp_id in
  let* msg_seq_num = required_as parse_int message Tag.msg_seq_num in
  let sending_time = Message.find message Tag.sending_time in
  Ok { sender_comp_id; target_comp_id; msg_seq_num; sending_time }

let decode_logon message =
  let* encrypt_method = required_as parse_int message Tag.encrypt_method in
  let* heart_bt_int = required_as parse_int message Tag.heart_bt_int in
  Ok (Logon { encrypt_method; heart_bt_int })

let decode_heartbeat message =
  Ok (Heartbeat { test_req_id = Message.find message Tag.test_req_id })

let decode_new_order_single message =
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* symbol = required message Tag.symbol in
  let* side = required_as parse_side message Tag.side in
  let* order_qty = required_as parse_decimal message Tag.order_qty in
  let* order_type = required_as parse_order_type message Tag.ord_type in
  let* price = optional_as parse_decimal message Tag.price in
  (* A limit order needs a price; a market order must not have one. *)
  let* () =
    match (order_type, price) with
    | Limit, None -> Error (Errors.Missing_field Tag.price)
    | Market, Some _ ->
        let price_text = Option.value (Message.find message Tag.price) ~default:"" in
        Error (Errors.Invalid_value { tag = Tag.price; value = price_text })
    | Limit, Some _ | Market, None -> Ok ()
  in
  Ok (New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price })

let decode_order_cancel_request message =
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* orig_cl_ord_id = required message Tag.orig_cl_ord_id in
  let* symbol = required message Tag.symbol in
  let* side = required_as parse_side message Tag.side in
  Ok (Order_cancel_request { cl_ord_id; orig_cl_ord_id; symbol; side })

let decode_execution_report message =
  let* order_id = required message Tag.order_id in
  let* exec_id = required message Tag.exec_id in
  let* exec_type = required_as parse_exec_type message Tag.exec_type in
  let* order_status = required_as parse_order_status message Tag.ord_status in
  let* symbol = required message Tag.symbol in
  let* side = required_as parse_side message Tag.side in
  let* leaves_qty = required_as parse_decimal message Tag.leaves_qty in
  let* cum_qty = required_as parse_decimal message Tag.cum_qty in
  let* avg_px = required_as parse_decimal message Tag.avg_px in
  Ok
    (Execution_report
       { order_id; exec_id; exec_type; order_status; symbol; side; leaves_qty; cum_qty; avg_px })

let decode (message : Message.t) : (t, Errors.t) result =
  let* header = decode_header message in
  let* body =
    match message.msg_type with
    | "A" -> decode_logon message
    | "0" -> decode_heartbeat message
    | "D" -> decode_new_order_single message
    | "F" -> decode_order_cancel_request message
    | "8" -> decode_execution_report message
    | other_type -> Ok (Other { msg_type = other_type; fields = message.fields })
  in
  Ok { header; body }

(* ---------- Display names ---------- *)

let message_name = function
  | Logon _ -> "Logon"
  | Heartbeat _ -> "Heartbeat"
  | New_order_single _ -> "NewOrderSingle"
  | Order_cancel_request _ -> "OrderCancelRequest"
  | Execution_report _ -> "ExecutionReport"
  | Other _ -> "Other"

let side_to_string = function Buy -> "Buy" | Sell -> "Sell"
let order_type_to_string = function Market -> "Market" | Limit -> "Limit"

let order_status_to_string = function
  | New -> "New"
  | Partially_filled -> "PartiallyFilled"
  | Filled -> "Filled"
  | Canceled -> "Canceled"
  | Replaced -> "Replaced"
  | Pending_cancel -> "PendingCancel"
  | Rejected -> "Rejected"
  | Pending_new -> "PendingNew"

let exec_type_to_string = function
  | Exec_new -> "New"
  | Exec_partial_fill -> "PartialFill"
  | Exec_fill -> "Fill"
  | Exec_canceled -> "Canceled"
  | Exec_replaced -> "Replaced"
  | Exec_rejected -> "Rejected"
  | Exec_trade -> "Trade"
