(* FIX tag numbers used by this library, with human-readable names. *)

(* Standard header and trailer *)
let begin_string = 8
let body_length = 9
let msg_type = 35
let sender_comp_id = 49
let target_comp_id = 56
let msg_seq_num = 34
let sending_time = 52
let poss_dup_flag = 43
let checksum = 10

(* Session *)
let begin_seq_no = 7
let end_seq_no = 16
let new_seq_no = 36
let ref_seq_num = 45
let encrypt_method = 98
let heart_bt_int = 108
let test_req_id = 112
let gap_fill_flag = 123
let ref_tag_id = 371
let ref_msg_type = 372
let session_reject_reason = 373

(* Orders and executions *)
let avg_px = 6
let cl_ord_id = 11
let cum_qty = 14
let last_px = 31
let last_qty = 32
let exec_id = 17
let order_id = 37
let order_qty = 38
let ord_status = 39
let ord_type = 40
let orig_cl_ord_id = 41
let price = 44
let side = 54
let symbol = 55
let text = 58
let time_in_force = 59
let transact_time = 60
let cxl_rej_reason = 102
let exec_type = 150
let leaves_qty = 151

(* Parties group *)
let party_id_source = 447
let party_id = 448
let party_role = 452
let no_party_ids = 453
let cxl_rej_response_to = 434

let names =
  [
    (begin_string, "BeginString");
    (body_length, "BodyLength");
    (msg_type, "MsgType");
    (sender_comp_id, "SenderCompID");
    (target_comp_id, "TargetCompID");
    (msg_seq_num, "MsgSeqNum");
    (sending_time, "SendingTime");
    (poss_dup_flag, "PossDupFlag");
    (checksum, "CheckSum");
    (begin_seq_no, "BeginSeqNo");
    (end_seq_no, "EndSeqNo");
    (new_seq_no, "NewSeqNo");
    (ref_seq_num, "RefSeqNum");
    (encrypt_method, "EncryptMethod");
    (heart_bt_int, "HeartBtInt");
    (test_req_id, "TestReqID");
    (gap_fill_flag, "GapFillFlag");
    (ref_tag_id, "RefTagID");
    (ref_msg_type, "RefMsgType");
    (session_reject_reason, "SessionRejectReason");
    (avg_px, "AvgPx");
    (cl_ord_id, "ClOrdID");
    (cum_qty, "CumQty");
    (last_px, "LastPx");
    (last_qty, "LastQty");
    (exec_id, "ExecID");
    (order_id, "OrderID");
    (order_qty, "OrderQty");
    (ord_status, "OrdStatus");
    (ord_type, "OrdType");
    (orig_cl_ord_id, "OrigClOrdID");
    (price, "Price");
    (side, "Side");
    (symbol, "Symbol");
    (text, "Text");
    (time_in_force, "TimeInForce");
    (transact_time, "TransactTime");
    (cxl_rej_reason, "CxlRejReason");
    (exec_type, "ExecType");
    (leaves_qty, "LeavesQty");
    (party_id_source, "PartyIDSource");
    (party_id, "PartyID");
    (party_role, "PartyRole");
    (no_party_ids, "NoPartyIDs");
    (cxl_rej_response_to, "CxlRejResponseTo");
  ]

let name tag = List.assoc_opt tag names

(* Header fields every typed message carries. *)
let is_standard_header tag =
  tag = sender_comp_id || tag = target_comp_id || tag = msg_seq_num || tag = sending_time || tag = poss_dup_flag
