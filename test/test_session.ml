open Fix_parser
open Helpers

let config ~us ~them = { Session.sender_comp_id = us; target_comp_id = them; heartbeat_interval = 30.0; begin_string = "FIX.4.4" }
let client_config = config ~us:"CLIENT" ~them:"BROKER"
let broker_config = config ~us:"BROKER" ~them:"CLIENT"

(* A message from BROKER to CLIENT, built directly as a typed value. *)
let from_broker ?(poss_dup = false) ?(sender = "BROKER") msg_seq_num body =
  { Decode.header = { sender_comp_id = sender; target_comp_id = "CLIENT"; msg_seq_num; sending_time = None; poss_dup }; body }

(* ---------- Reading actions ---------- *)

let sent_messages actions = List.filter_map (function Session.Send_message wire -> Some (decode_ok wire) | _ -> None) actions
let sent_names actions = List.map (fun (message : Decode.t) -> Decode.message_name message.body) (sent_messages actions)
let disconnect_reason actions = List.find_map (function Session.Disconnect reason -> Some reason | _ -> None) actions
let delivered actions = List.filter_map (function Session.Deliver message -> Some message | _ -> None) actions
let check_sent expected actions = Alcotest.(check (list string)) "sent" expected (sent_names actions)
let check_status expected (state : Session.state) =
  Alcotest.(check string) "status" (Session.status_to_string expected) (Session.status_to_string state.status)

(* Deliver every message one side sent to the other side. *)
let pass_messages receiver_config receiver_state ~now actions =
  List.fold_left
    (fun (state, received_actions) message ->
      let state, new_actions = Session.handle receiver_config state ~now (Received message) in
      (state, received_actions @ new_actions))
    (receiver_state, []) (sent_messages actions)

(* Both sides logged on at t = 0. *)
let logged_on_pair () =
  let client, logon = Session.handle client_config (Session.initial ~now:0.0) ~now:0.0 Connect in
  let broker, broker_reply = pass_messages broker_config (Session.initial ~now:0.0) ~now:0.0 logon in
  let client, _ = pass_messages client_config client ~now:0.0 broker_reply in
  (client, broker)

let new_order =
  Decode.New_order_single
    {
      cl_ord_id = "ORD-1";
      symbol = "AAPL";
      side = Buy;
      order_qty = Decimal.of_int 100;
      order_type = Market;
      price = None;
      time_in_force = None;
      parties = [];
    }

(* ---------- Tests ---------- *)

let test_logon_handshake () =
  let client, logon = Session.handle client_config (Session.initial ~now:0.0) ~now:0.0 Connect in
  check_sent [ "Logon" ] logon;
  check_status Awaiting_logon client;
  let broker, broker_reply = pass_messages broker_config (Session.initial ~now:0.0) ~now:0.0 logon in
  check_sent [ "Logon" ] broker_reply;
  check_status Active broker;
  let client, _ = pass_messages client_config client ~now:0.0 broker_reply in
  check_status Active client;
  Alcotest.(check (pair int int)) "client numbering" (2, 2) (client.next_outgoing_seq, client.next_incoming_seq)

let test_application_messages_flow () =
  let client, broker = logged_on_pair () in
  let _, order_actions = Session.handle client_config client ~now:1.0 (Send new_order) in
  let _, broker_actions = pass_messages broker_config broker ~now:1.0 order_actions in
  match delivered broker_actions with
  | [ { header; body = New_order_single { cl_ord_id; _ } } ] ->
      Alcotest.(check string) "order" "ORD-1" cl_ord_id;
      Alcotest.(check int) "seq" 2 header.msg_seq_num
  | _ -> Alcotest.fail "expected the order to be delivered"

let test_no_sending_before_logon () =
  let _, actions = Session.handle client_config (Session.initial ~now:0.0) ~now:0.0 (Send new_order) in
  check_sent [] actions

let test_first_message_must_be_logon () =
  let order_from_client =
    {
      Decode.header = { sender_comp_id = "CLIENT"; target_comp_id = "BROKER"; msg_seq_num = 1; sending_time = None; poss_dup = false };
      body = new_order;
    }
  in
  let broker, actions = Session.handle broker_config (Session.initial ~now:0.0) ~now:0.0 (Received order_from_client) in
  check_sent [ "Logout" ] actions;
  check_status Closed broker;
  Alcotest.(check (option string)) "reason" (Some "first message was not a Logon") (disconnect_reason actions)

let test_heartbeat_when_idle () =
  let client, _ = logged_on_pair () in
  let _, quiet = Session.handle client_config client ~now:10.0 Tick in
  check_sent [] quiet;
  let _, actions = Session.handle client_config client ~now:30.0 Tick in
  check_sent [ "Heartbeat" ] actions

let test_test_request_answered () =
  let client, broker = logged_on_pair () in
  (* 36 s of silence from the broker (1.2 x the 30 s interval). *)
  let client, probe = Session.handle client_config client ~now:36.0 Tick in
  (* Sending the TestRequest also counts as traffic, so no Heartbeat is due. *)
  check_sent [ "TestRequest" ] probe;
  let _, answer = pass_messages broker_config broker ~now:36.0 probe in
  (match sent_messages answer with
  | [ { body = Heartbeat { test_req_id = Some "TEST-1" }; _ } ] -> ()
  | _ -> Alcotest.fail "broker should answer with Heartbeat TEST-1");
  let client, _ = pass_messages client_config client ~now:37.0 answer in
  Alcotest.(check bool) "nothing pending" true (client.pending_test_request = None)

let test_unanswered_test_request_disconnects () =
  let client, _ = logged_on_pair () in
  let client, _ = Session.handle client_config client ~now:36.0 Tick in
  let client, actions = Session.handle client_config client ~now:66.0 Tick in
  check_status Closed client;
  Alcotest.(check (option string)) "reason" (Some "no answer to TestRequest") (disconnect_reason actions)

let test_gap_is_resent_as_gap_fill () =
  let client, broker = logged_on_pair () in
  (* The broker sends two messages; the first is lost on the way. *)
  let broker, _lost = Session.handle broker_config broker ~now:1.0 (Send (Heartbeat { test_req_id = None })) in
  let broker, arrives = Session.handle broker_config broker ~now:1.0 (Send (Heartbeat { test_req_id = None })) in
  let client, client_actions = pass_messages client_config client ~now:1.0 arrives in
  (match sent_messages client_actions with
  | [ { body = Resend_request { begin_seq_no = 2; end_seq_no = 0 }; _ } ] -> ()
  | _ -> Alcotest.fail "client should ask for everything from 2");
  let _, broker_actions = pass_messages broker_config broker ~now:1.0 client_actions in
  (match sent_messages broker_actions with
  | [ { header = { msg_seq_num = 2; poss_dup = true; _ }; body = Sequence_reset { new_seq_no = 4; gap_fill = true } } ] -> ()
  | _ -> Alcotest.fail "broker should gap-fill 2 up to 4");
  let client, _ = pass_messages client_config client ~now:1.0 broker_actions in
  Alcotest.(check int) "expects 4 next" 4 client.next_incoming_seq;
  Alcotest.(check bool) "gap closed" true (client.resend_requested_until = None)

let test_sequence_number_too_low () =
  let client, _ = logged_on_pair () in
  let _, duplicate = Session.handle client_config client ~now:1.0 (Received (from_broker ~poss_dup:true 1 (Heartbeat { test_req_id = None }))) in
  check_sent [] duplicate;
  let client, actions = Session.handle client_config client ~now:1.0 (Received (from_broker 1 (Heartbeat { test_req_id = None }))) in
  check_sent [ "Logout" ] actions;
  check_status Closed client

let test_logout_handshake () =
  let client, broker = logged_on_pair () in
  let client, logout = Session.handle client_config client ~now:5.0 (Request_logout (Some "done")) in
  check_status Awaiting_logout client;
  let broker, broker_actions = pass_messages broker_config broker ~now:5.0 logout in
  check_sent [ "Logout" ] broker_actions;
  check_status Closed broker;
  let client, client_actions = pass_messages client_config client ~now:5.0 broker_actions in
  check_status Closed client;
  Alcotest.(check (option string)) "reason" (Some "logout complete") (disconnect_reason client_actions)

let test_logout_times_out () =
  let client, _ = logged_on_pair () in
  let client, _ = Session.handle client_config client ~now:5.0 (Request_logout None) in
  let client, actions = Session.handle client_config client ~now:35.0 Tick in
  check_status Closed client;
  Alcotest.(check (option string)) "reason" (Some "Logout was not acknowledged") (disconnect_reason actions)

let test_wrong_comp_ids () =
  let client, _ = logged_on_pair () in
  let client, actions =
    Session.handle client_config client ~now:1.0 (Received (from_broker ~sender:"IMPOSTOR" 2 (Heartbeat { test_req_id = None })))
  in
  check_status Closed client;
  Alcotest.(check (option string)) "reason" (Some "wrong CompIDs: got IMPOSTOR -> CLIENT") (disconnect_reason actions)

let test_logon_from_further_ahead () =
  let logon_seq_5 =
    { Decode.header = { sender_comp_id = "CLIENT"; target_comp_id = "BROKER"; msg_seq_num = 5; sending_time = None; poss_dup = false };
      body = Logon { encrypt_method = 0; heart_bt_int = 30 } }
  in
  let broker, actions = Session.handle broker_config (Session.initial ~now:0.0) ~now:0.0 (Received logon_seq_5) in
  check_sent [ "Logon"; "ResendRequest" ] actions;
  check_status Active broker;
  Alcotest.(check int) "still expects 1" 1 broker.next_incoming_seq

let test_sending_time_format () =
  Alcotest.(check string) "epoch" "19700101-00:00:00.000" (Session.format_sending_time 0.0);
  Alcotest.(check string) "with millis" "20261217-14:30:00.250" (Session.format_sending_time 1797517800.25)

let tests =
  [
    Alcotest.test_case "logon handshake" `Quick test_logon_handshake;
    Alcotest.test_case "application messages flow" `Quick test_application_messages_flow;
    Alcotest.test_case "nothing is sent before logon" `Quick test_no_sending_before_logon;
    Alcotest.test_case "first message must be Logon" `Quick test_first_message_must_be_logon;
    Alcotest.test_case "heartbeat when idle" `Quick test_heartbeat_when_idle;
    Alcotest.test_case "TestRequest answered" `Quick test_test_request_answered;
    Alcotest.test_case "unanswered TestRequest disconnects" `Quick test_unanswered_test_request_disconnects;
    Alcotest.test_case "gap is resent as a GapFill" `Quick test_gap_is_resent_as_gap_fill;
    Alcotest.test_case "MsgSeqNum too low" `Quick test_sequence_number_too_low;
    Alcotest.test_case "logout handshake" `Quick test_logout_handshake;
    Alcotest.test_case "logout times out" `Quick test_logout_times_out;
    Alcotest.test_case "wrong CompIDs" `Quick test_wrong_comp_ids;
    Alcotest.test_case "Logon from further ahead" `Quick test_logon_from_further_ahead;
    Alcotest.test_case "SendingTime format" `Quick test_sending_time_format;
  ]
