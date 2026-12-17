(* Turn a validated Message.t into typed OCaml values. *)

(* Re-export Side, OrdType, OrdStatus... so callers can write Decode.Buy. *)
include Values

(* One entry of the Parties (453) group. *)
type party = {
  party_id : string;
  party_id_source : string option;  (** e.g. "D" proprietary, "B" BIC *)
  party_role : int option;  (** e.g. 1 executing firm, 3 client, 11 originating trader *)
}

type header = {
  sender_comp_id : string;
  target_comp_id : string;
  msg_seq_num : int;
  sending_time : string option;
  poss_dup : bool;  (** PossDupFlag (43): this is a resend of an earlier message *)
}

type body =
  (* ----- Session messages ----- *)
  | Logon of { encrypt_method : int; heart_bt_int : int }
  | Heartbeat of { test_req_id : string option }
  | Test_request of { test_req_id : string }
  | Resend_request of {
      begin_seq_no : int;
      end_seq_no : int;  (** 0 means "everything after begin_seq_no" *)
    }
  | Reject of {
      ref_seq_num : int;
      ref_tag_id : int option;
      ref_msg_type : string option;
      session_reject_reason : int option;
      text : string option;
    }
  | Sequence_reset of { new_seq_no : int; gap_fill : bool }
  | Logout of { text : string option }
  (* ----- Order messages ----- *)
  | New_order_single of {
      cl_ord_id : string;
      symbol : string;
      side : side;
      order_qty : Decimal.t;
      order_type : order_type;
      price : Decimal.t option;  (** present exactly when order_type = Limit *)
      time_in_force : time_in_force option;  (** absent means Day *)
      parties : party list;
    }
  | Order_cancel_request of {
      cl_ord_id : string;
      orig_cl_ord_id : string;
      symbol : string;
      side : side;
    }
  | Order_cancel_replace_request of {
      cl_ord_id : string;
      orig_cl_ord_id : string;
      symbol : string;
      side : side;
      order_qty : Decimal.t;
      order_type : order_type;
      price : Decimal.t option;
      time_in_force : time_in_force option;
      parties : party list;
    }
  | Order_cancel_reject of {
      order_id : string;
      cl_ord_id : string;
      orig_cl_ord_id : string;
      order_status : order_status;
      response_to : cancel_reject_response_to;
      cancel_reject_reason : int option;
      text : string option;
    }
  | Execution_report of {
      order_id : string;
      cl_ord_id : string option;  (** the client order this report is about *)
      orig_cl_ord_id : string option;  (** set on replace and cancel reports *)
      exec_id : string;
      exec_type : exec_type;
      order_status : order_status;
      symbol : string;
      side : side;
      last_qty : Decimal.t option;  (** size of this fill, if this report is a fill *)
      last_px : Decimal.t option;  (** price of this fill *)
      leaves_qty : Decimal.t;
      cum_qty : Decimal.t;
      avg_px : Decimal.t;
      parties : party list;
    }
  (* ----- Anything else, kept raw ----- *)
  | Other of { msg_type : string; fields : Field.t list  (** body fields, header excluded *) }

type t = { header : header; body : body }

let ( let* ) = Result.bind

(* ---------- Parsing single values ---------- *)

let parse_int text =
  if text <> "" && String.for_all Field.is_digit text then int_of_string_opt text else None

(* Prices and quantities are exact decimals, never floats. *)
let parse_decimal = Decimal.of_string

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

let optional message tag = Message.find message tag

(* ---------- Repeating groups ---------- *)

let decode_party (entry : Group.entry) =
  let* party_id =
    match Group.entry_value entry Tag.party_id with
    | Some party_id -> Ok party_id
    | None -> Error (Errors.Missing_field Tag.party_id)
  in
  let party_id_source = Group.entry_value entry Tag.party_id_source in
  let* party_role =
    match Group.entry_value entry Tag.party_role with
    | None -> Ok None
    | Some role_text -> (
        match parse_int role_text with
        | Some role -> Ok (Some role)
        | None -> Error (Errors.Invalid_value { tag = Tag.party_role; value = role_text }))
  in
  Ok { party_id; party_id_source; party_role }

let decode_parties (message : Message.t) =
  let* entries = Group.find Group.parties message.fields in
  List.fold_right
    (fun entry decoded_so_far ->
      let* rest = decoded_so_far in
      let* party = decode_party entry in
      Ok (party :: rest))
    entries (Ok [])

(* ---------- Header ---------- *)

let decode_header message =
  let* sender_comp_id = required message Tag.sender_comp_id in
  let* target_comp_id = required message Tag.target_comp_id in
  let* msg_seq_num = required_as parse_int message Tag.msg_seq_num in
  let sending_time = optional message Tag.sending_time in
  let* poss_dup_flag = optional_as (parse_code yes_no) message Tag.poss_dup_flag in
  let poss_dup = Option.value poss_dup_flag ~default:false in
  Ok { sender_comp_id; target_comp_id; msg_seq_num; sending_time; poss_dup }

(* ---------- Session messages ---------- *)

let decode_logon message =
  let* encrypt_method = required_as parse_int message Tag.encrypt_method in
  let* heart_bt_int = required_as parse_int message Tag.heart_bt_int in
  Ok (Logon { encrypt_method; heart_bt_int })

let decode_heartbeat message = Ok (Heartbeat { test_req_id = optional message Tag.test_req_id })

let decode_test_request message =
  let* test_req_id = required message Tag.test_req_id in
  Ok (Test_request { test_req_id })

let decode_resend_request message =
  let* begin_seq_no = required_as parse_int message Tag.begin_seq_no in
  let* end_seq_no = required_as parse_int message Tag.end_seq_no in
  Ok (Resend_request { begin_seq_no; end_seq_no })

let decode_reject message =
  let* ref_seq_num = required_as parse_int message Tag.ref_seq_num in
  let* ref_tag_id = optional_as parse_int message Tag.ref_tag_id in
  let* session_reject_reason = optional_as parse_int message Tag.session_reject_reason in
  let ref_msg_type = optional message Tag.ref_msg_type in
  let text = optional message Tag.text in
  Ok (Reject { ref_seq_num; ref_tag_id; ref_msg_type; session_reject_reason; text })

let decode_sequence_reset message =
  let* new_seq_no = required_as parse_int message Tag.new_seq_no in
  let* gap_fill_flag = optional_as (parse_code yes_no) message Tag.gap_fill_flag in
  Ok (Sequence_reset { new_seq_no; gap_fill = Option.value gap_fill_flag ~default:false })

let decode_logout message = Ok (Logout { text = optional message Tag.text })

(* ---------- Order messages ---------- *)

(* Quantity, type and price, shared by new orders and replaces.
   A limit order needs a price; a market order must not have one. *)
let decode_order_terms message =
  let* order_qty = required_as parse_decimal message Tag.order_qty in
  let* order_type = required_as (parse_code order_types) message Tag.ord_type in
  let* price = optional_as parse_decimal message Tag.price in
  match (order_type, price) with
  | Limit, None -> Error (Errors.Missing_field Tag.price)
  | Market, Some _ ->
      let price_text = Option.value (Message.find message Tag.price) ~default:"" in
      Error (Errors.Invalid_value { tag = Tag.price; value = price_text })
  | Limit, Some _ | Market, None -> Ok (order_qty, order_type, price)

let decode_new_order_single message =
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* symbol = required message Tag.symbol in
  let* side = required_as (parse_code sides) message Tag.side in
  let* order_qty, order_type, price = decode_order_terms message in
  let* time_in_force = optional_as (parse_code time_in_forces) message Tag.time_in_force in
  let* parties = decode_parties message in
  Ok (New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties })

let decode_order_cancel_request message =
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* orig_cl_ord_id = required message Tag.orig_cl_ord_id in
  let* symbol = required message Tag.symbol in
  let* side = required_as (parse_code sides) message Tag.side in
  Ok (Order_cancel_request { cl_ord_id; orig_cl_ord_id; symbol; side })

let decode_order_cancel_replace_request message =
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* orig_cl_ord_id = required message Tag.orig_cl_ord_id in
  let* symbol = required message Tag.symbol in
  let* side = required_as (parse_code sides) message Tag.side in
  let* order_qty, order_type, price = decode_order_terms message in
  let* time_in_force = optional_as (parse_code time_in_forces) message Tag.time_in_force in
  let* parties = decode_parties message in
  Ok
    (Order_cancel_replace_request
       { cl_ord_id; orig_cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties })

let decode_order_cancel_reject message =
  let* order_id = required message Tag.order_id in
  let* cl_ord_id = required message Tag.cl_ord_id in
  let* orig_cl_ord_id = required message Tag.orig_cl_ord_id in
  let* order_status = required_as (parse_code order_statuses) message Tag.ord_status in
  let* response_to = required_as (parse_code cancel_reject_responses) message Tag.cxl_rej_response_to in
  let* cancel_reject_reason = optional_as parse_int message Tag.cxl_rej_reason in
  let text = optional message Tag.text in
  Ok
    (Order_cancel_reject
       { order_id; cl_ord_id; orig_cl_ord_id; order_status; response_to; cancel_reject_reason; text })

let decode_execution_report message =
  let* order_id = required message Tag.order_id in
  let cl_ord_id = optional message Tag.cl_ord_id in
  let orig_cl_ord_id = optional message Tag.orig_cl_ord_id in
  let* exec_id = required message Tag.exec_id in
  let* exec_type = required_as (parse_code exec_types) message Tag.exec_type in
  let* order_status = required_as (parse_code order_statuses) message Tag.ord_status in
  let* symbol = required message Tag.symbol in
  let* side = required_as (parse_code sides) message Tag.side in
  let* last_qty = optional_as parse_decimal message Tag.last_qty in
  let* last_px = optional_as parse_decimal message Tag.last_px in
  let* leaves_qty = required_as parse_decimal message Tag.leaves_qty in
  let* cum_qty = required_as parse_decimal message Tag.cum_qty in
  let* avg_px = required_as parse_decimal message Tag.avg_px in
  let* parties = decode_parties message in
  Ok
    (Execution_report
       {
         order_id;
         cl_ord_id;
         orig_cl_ord_id;
         exec_id;
         exec_type;
         order_status;
         symbol;
         side;
         last_qty;
         last_px;
         leaves_qty;
         cum_qty;
         avg_px;
         parties;
       })

(* ---------- Entry point ---------- *)

let decode (message : Message.t) : (t, Errors.t) result =
  let* header = decode_header message in
  let* body =
    match message.msg_type with
    | "A" -> decode_logon message
    | "0" -> decode_heartbeat message
    | "1" -> decode_test_request message
    | "2" -> decode_resend_request message
    | "3" -> decode_reject message
    | "4" -> decode_sequence_reset message
    | "5" -> decode_logout message
    | "D" -> decode_new_order_single message
    | "F" -> decode_order_cancel_request message
    | "G" -> decode_order_cancel_replace_request message
    | "9" -> decode_order_cancel_reject message
    | "8" -> decode_execution_report message
    | other_type ->
        let body_fields = List.filter (fun (field : Field.t) -> not (Tag.is_standard_header field.tag)) message.fields in
        Ok (Other { msg_type = other_type; fields = body_fields })
  in
  Ok { header; body }

let message_name = function
  | Logon _ -> "Logon"
  | Heartbeat _ -> "Heartbeat"
  | Test_request _ -> "TestRequest"
  | Resend_request _ -> "ResendRequest"
  | Reject _ -> "Reject"
  | Sequence_reset _ -> "SequenceReset"
  | Logout _ -> "Logout"
  | New_order_single _ -> "NewOrderSingle"
  | Order_cancel_request _ -> "OrderCancelRequest"
  | Order_cancel_replace_request _ -> "OrderCancelReplaceRequest"
  | Order_cancel_reject _ -> "OrderCancelReject"
  | Execution_report _ -> "ExecutionReport"
  | Other _ -> "Other"
