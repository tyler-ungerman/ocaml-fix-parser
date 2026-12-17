(* Build valid wire messages. BodyLength (9) and CheckSum (10) are always
   computed for you. *)

(* ---------- From raw fields ---------- *)

let encode ?(begin_string = "FIX.4.4") ~msg_type (body_fields : (int * string) list) =
  let field_to_wire (tag, value) = Field.to_wire { tag; value } in
  let body = String.concat "" (List.map field_to_wire ((Tag.msg_type, msg_type) :: body_fields)) in
  let header =
    field_to_wire (Tag.begin_string, begin_string)
    ^ field_to_wire (Tag.body_length, string_of_int (String.length body))
  in
  let everything_before_checksum = header ^ body in
  let checksum_value =
    Checksum.compute ~length:(String.length everything_before_checksum) everything_before_checksum
  in
  everything_before_checksum ^ field_to_wire (Tag.checksum, Checksum.to_string checksum_value)

(* ---------- From typed messages ---------- *)

(* Small helpers so each message below reads like its field list. *)
let text tag value = [ (tag, value) ]
let int tag value = [ (tag, string_of_int value) ]
let decimal tag value = [ (tag, Decimal.to_string value) ]
let code table tag value = [ (tag, Values.wire_code table value) ]
let optional to_fields tag = function Some value -> to_fields tag value | None -> []

let header_fields (header : Decode.header) =
  text Tag.sender_comp_id header.sender_comp_id
  @ text Tag.target_comp_id header.target_comp_id
  @ int Tag.msg_seq_num header.msg_seq_num
  @ (if header.poss_dup then code Values.yes_no Tag.poss_dup_flag true else [])
  @ optional text Tag.sending_time header.sending_time

let party_fields (parties : Decode.party list) =
  let party_entry (party : Decode.party) =
    text Tag.party_id party.party_id
    @ optional text Tag.party_id_source party.party_id_source
    @ optional int Tag.party_role party.party_role
    |> List.map (fun (tag, value) -> { Field.tag; value })
  in
  Group.to_fields Group.parties (List.map party_entry parties)
  |> List.map (fun (field : Field.t) -> (field.tag, field.value))

let order_terms_fields ~order_qty ~order_type ~price ~time_in_force =
  decimal Tag.order_qty order_qty
  @ code Values.order_types Tag.ord_type order_type
  @ optional decimal Tag.price price
  @ optional (code Values.time_in_forces) Tag.time_in_force time_in_force

(* The MsgType and body fields for each kind of message. *)
let body_fields (body : Decode.body) =
  match body with
  | Logon { encrypt_method; heart_bt_int } ->
      ("A", int Tag.encrypt_method encrypt_method @ int Tag.heart_bt_int heart_bt_int)
  | Heartbeat { test_req_id } -> ("0", optional text Tag.test_req_id test_req_id)
  | Test_request { test_req_id } -> ("1", text Tag.test_req_id test_req_id)
  | Resend_request { begin_seq_no; end_seq_no } ->
      ("2", int Tag.begin_seq_no begin_seq_no @ int Tag.end_seq_no end_seq_no)
  | Reject { ref_seq_num; ref_tag_id; ref_msg_type; session_reject_reason; text = reject_text } ->
      ( "3",
        int Tag.ref_seq_num ref_seq_num
        @ optional int Tag.ref_tag_id ref_tag_id
        @ optional text Tag.ref_msg_type ref_msg_type
        @ optional int Tag.session_reject_reason session_reject_reason
        @ optional text Tag.text reject_text )
  | Sequence_reset { new_seq_no; gap_fill } ->
      ("4", code Values.yes_no Tag.gap_fill_flag gap_fill @ int Tag.new_seq_no new_seq_no)
  | Logout { text = logout_text } -> ("5", optional text Tag.text logout_text)
  | New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties } ->
      ( "D",
        text Tag.cl_ord_id cl_ord_id
        @ party_fields parties
        @ text Tag.symbol symbol
        @ code Values.sides Tag.side side
        @ order_terms_fields ~order_qty ~order_type ~price ~time_in_force )
  | Order_cancel_request { cl_ord_id; orig_cl_ord_id; symbol; side } ->
      ( "F",
        text Tag.orig_cl_ord_id orig_cl_ord_id
        @ text Tag.cl_ord_id cl_ord_id
        @ text Tag.symbol symbol
        @ code Values.sides Tag.side side )
  | Order_cancel_replace_request
      { cl_ord_id; orig_cl_ord_id; symbol; side; order_qty; order_type; price; time_in_force; parties } ->
      ( "G",
        text Tag.orig_cl_ord_id orig_cl_ord_id
        @ text Tag.cl_ord_id cl_ord_id
        @ party_fields parties
        @ text Tag.symbol symbol
        @ code Values.sides Tag.side side
        @ order_terms_fields ~order_qty ~order_type ~price ~time_in_force )
  | Order_cancel_reject
      { order_id; cl_ord_id; orig_cl_ord_id; order_status; response_to; cancel_reject_reason; text = reject_text } ->
      ( "9",
        text Tag.order_id order_id
        @ text Tag.cl_ord_id cl_ord_id
        @ text Tag.orig_cl_ord_id orig_cl_ord_id
        @ code Values.order_statuses Tag.ord_status order_status
        @ code Values.cancel_reject_responses Tag.cxl_rej_response_to response_to
        @ optional int Tag.cxl_rej_reason cancel_reject_reason
        @ optional text Tag.text reject_text )
  | Execution_report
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
      } ->
      ( "8",
        text Tag.order_id order_id
        @ optional text Tag.cl_ord_id cl_ord_id
        @ optional text Tag.orig_cl_ord_id orig_cl_ord_id
        @ text Tag.exec_id exec_id
        @ code Values.exec_types Tag.exec_type exec_type
        @ code Values.order_statuses Tag.ord_status order_status
        @ party_fields parties
        @ text Tag.symbol symbol
        @ code Values.sides Tag.side side
        @ optional decimal Tag.last_qty last_qty
        @ optional decimal Tag.last_px last_px
        @ decimal Tag.leaves_qty leaves_qty
        @ decimal Tag.cum_qty cum_qty
        @ decimal Tag.avg_px avg_px )
  | Other { msg_type; fields } -> (msg_type, List.map (fun (field : Field.t) -> (field.tag, field.value)) fields)

let encode_message ?begin_string ({ header; body } : Decode.t) =
  let msg_type, fields = body_fields body in
  encode ?begin_string ~msg_type (header_fields header @ fields)
