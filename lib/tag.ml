(* FIX tag numbers used by this library, with human-readable names. *)

(* Standard header and trailer *)
let begin_string = 8
let body_length = 9
let msg_type = 35
let sender_comp_id = 49
let target_comp_id = 56
let msg_seq_num = 34
let sending_time = 52
let checksum = 10

(* Session *)
let encrypt_method = 98
let heart_bt_int = 108
let test_req_id = 112

(* Orders and executions *)
let avg_px = 6
let cl_ord_id = 11
let cum_qty = 14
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
let transact_time = 60
let exec_type = 150
let leaves_qty = 151

let names =
  [
    (begin_string, "BeginString");
    (body_length, "BodyLength");
    (msg_type, "MsgType");
    (sender_comp_id, "SenderCompID");
    (target_comp_id, "TargetCompID");
    (msg_seq_num, "MsgSeqNum");
    (sending_time, "SendingTime");
    (checksum, "CheckSum");
    (encrypt_method, "EncryptMethod");
    (heart_bt_int, "HeartBtInt");
    (test_req_id, "TestReqID");
    (avg_px, "AvgPx");
    (cl_ord_id, "ClOrdID");
    (cum_qty, "CumQty");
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
    (transact_time, "TransactTime");
    (exec_type, "ExecType");
    (leaves_qty, "LeavesQty");
  ]

let name tag = List.assoc_opt tag names
