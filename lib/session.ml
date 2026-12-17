type config = {
  sender_comp_id : string;
  target_comp_id : string;
  heartbeat_interval : float;
  begin_string : string;
}

type status = Disconnected | Awaiting_logon | Active | Awaiting_logout | Closed

type state = {
  status : status;
  next_outgoing_seq : int;
  next_incoming_seq : int;
  last_sent_at : float;
  last_received_at : float;
  pending_test_request : (string * float) option;
  resend_requested_until : int option;
  logout_sent_at : float option;
  test_requests_sent : int;
}

type event = Connect | Received of Decode.t | Send of Decode.body | Request_logout of string option | Tick
type action = Send_message of string | Deliver of Decode.t | Disconnect of string | Log of string

let initial ~now =
  {
    status = Disconnected;
    next_outgoing_seq = 1;
    next_incoming_seq = 1;
    last_sent_at = now;
    last_received_at = now;
    pending_test_request = None;
    resend_requested_until = None;
    logout_sent_at = None;
    test_requests_sent = 0;
  }

let status_to_string = function
  | Disconnected -> "Disconnected"
  | Awaiting_logon -> "AwaitingLogon"
  | Active -> "Active"
  | Awaiting_logout -> "AwaitingLogout"
  | Closed -> "Closed"

(* Silence for longer than this (a fifth over the interval, as is common)
   earns the counterparty a TestRequest. *)
let silence_allowance config = config.heartbeat_interval *. 1.2

let format_sending_time seconds_since_epoch =
  let time = Unix.gmtime seconds_since_epoch in
  let milliseconds = int_of_float (Float.rem seconds_since_epoch 1.0 *. 1000.0) in
  Printf.sprintf "%04d%02d%02d-%02d:%02d:%02d.%03d" (time.tm_year + 1900) (time.tm_mon + 1) time.tm_mday
    time.tm_hour time.tm_min time.tm_sec milliseconds

(* ---------- Sending ---------- *)

(* Stamp a body with the next sequence number and turn it into wire bytes. *)
let send config state ~now body =
  let header =
    {
      Decode.sender_comp_id = config.sender_comp_id;
      target_comp_id = config.target_comp_id;
      msg_seq_num = state.next_outgoing_seq;
      sending_time = Some (format_sending_time now);
      poss_dup = false;
    }
  in
  let wire = Encode.encode_message ~begin_string:config.begin_string { header; body } in
  ({ state with next_outgoing_seq = state.next_outgoing_seq + 1; last_sent_at = now }, Send_message wire)

let logon_body config =
  Decode.Logon { encrypt_method = 0; heart_bt_int = int_of_float config.heartbeat_interval }

(* Something is badly wrong: say why in a Logout, then hang up. *)
let fail config state ~now reason =
  let state, logout = send config state ~now (Decode.Logout { text = Some reason }) in
  ({ state with status = Closed }, [ logout; Disconnect reason ])

(* ResendRequest answer: we keep no message store, so skip the counterparty
   straight past everything they asked for. The SequenceReset reuses the first
   requested number and is marked as a possible duplicate. *)
let gap_fill config state ~now ~begin_seq_no =
  let header =
    {
      Decode.sender_comp_id = config.sender_comp_id;
      target_comp_id = config.target_comp_id;
      msg_seq_num = begin_seq_no;
      sending_time = Some (format_sending_time now);
      poss_dup = true;
    }
  in
  let body = Decode.Sequence_reset { new_seq_no = state.next_outgoing_seq; gap_fill = true } in
  ({ state with last_sent_at = now }, Send_message (Encode.encode_message ~begin_string:config.begin_string { header; body }))

(* ---------- Receiving ---------- *)

(* Move the expected incoming number forward, and stop waiting for a resend
   once the gap is filled. *)
let advance_incoming state ~next_incoming_seq =
  let resend_requested_until =
    match state.resend_requested_until with
    | Some gap_end when next_incoming_seq > gap_end -> None
    | still_waiting -> still_waiting
  in
  { state with next_incoming_seq; resend_requested_until }

(* A message arrived with exactly the number we expected. *)
let handle_in_sequence config state ~now (message : Decode.t) =
  let state = advance_incoming state ~next_incoming_seq:(state.next_incoming_seq + 1) in
  match (state.status, message.body) with
  | Disconnected, Logon _ ->
      (* We're the acceptor: answer their Logon with ours. *)
      let state, reply = send config state ~now (logon_body config) in
      ({ state with status = Active }, [ Log "logged on (accepted counterparty's Logon)"; reply ])
  | Awaiting_logon, Logon _ -> ({ state with status = Active }, [ Log "logged on" ])
  | (Disconnected | Awaiting_logon), _ -> fail config state ~now "first message was not a Logon"
  | _, Logon _ -> fail config state ~now "unexpected Logon during an active session"
  | _, Heartbeat { test_req_id = Some answered_id } -> (
      match state.pending_test_request with
      | Some (pending_id, _) when pending_id = answered_id -> ({ state with pending_test_request = None }, [])
      | _ -> (state, []))
  | _, Heartbeat { test_req_id = None } -> (state, [])
  | _, Test_request { test_req_id } ->
      let state, reply = send config state ~now (Decode.Heartbeat { test_req_id = Some test_req_id }) in
      (state, [ reply ])
  | _, Resend_request { begin_seq_no; _ } ->
      let state, reply = gap_fill config state ~now ~begin_seq_no in
      (state, [ Log (Printf.sprintf "answering ResendRequest from %d with a GapFill" begin_seq_no); reply ])
  | _, Sequence_reset { new_seq_no; _ } when new_seq_no > state.next_incoming_seq ->
      (advance_incoming state ~next_incoming_seq:new_seq_no, [ Log (Printf.sprintf "gap filled up to %d" new_seq_no) ])
  | _, Sequence_reset _ -> (state, [])
  | Awaiting_logout, Logout _ -> ({ state with status = Closed }, [ Disconnect "logout complete" ])
  | _, Logout _ ->
      let state, reply = send config state ~now (Decode.Logout { text = None }) in
      ({ state with status = Closed }, [ reply; Disconnect "counterparty logged out" ])
  | (Active | Awaiting_logout), _ -> (state, [ Deliver message ])
  | Closed, _ -> (state, [])

(* Ask for everything from the first missing number onwards, once per gap. *)
let request_resend config state ~now ~received_seq =
  let expected_seq = state.next_incoming_seq in
  let gap_note = Log (Printf.sprintf "gap: expected %d, received %d" expected_seq received_seq) in
  match state.resend_requested_until with
  | Some _ -> (state, [ gap_note ])
  | None ->
      let state, request =
        send config state ~now (Decode.Resend_request { begin_seq_no = expected_seq; end_seq_no = 0 })
      in
      ({ state with resend_requested_until = Some received_seq }, [ gap_note; request ])

let is_logged_on state = match state.status with Active | Awaiting_logout -> true | _ -> false

let handle_received config state ~now (message : Decode.t) =
  let state = { state with last_received_at = now } in
  let header = message.header in
  let received_seq = header.msg_seq_num and expected_seq = state.next_incoming_seq in
  let is_logon = match message.body with Logon _ -> true | _ -> false in
  if header.sender_comp_id <> config.target_comp_id || header.target_comp_id <> config.sender_comp_id then
    fail config state ~now (Printf.sprintf "wrong CompIDs: got %s -> %s" header.sender_comp_id header.target_comp_id)
  else
    match message.body with
    (* SequenceReset in reset mode ignores numbering altogether. *)
    | Sequence_reset { new_seq_no; gap_fill = false } ->
        if new_seq_no >= expected_seq then
          (advance_incoming state ~next_incoming_seq:new_seq_no, [ Log (Printf.sprintf "sequence reset to %d" new_seq_no) ])
        else (state, [ Log (Printf.sprintf "ignored SequenceReset backwards to %d" new_seq_no) ])
    | _ when received_seq = expected_seq -> handle_in_sequence config state ~now message
    | _ when received_seq < expected_seq ->
        if header.poss_dup then (state, [ Log (Printf.sprintf "ignored duplicate of %d" received_seq) ])
        else
          fail config state ~now
            (Printf.sprintf "MsgSeqNum too low, expected %d but received %d" expected_seq received_seq)
    | Logout _ ->
        (* They're leaving anyway; no point asking for the gap. *)
        handle_in_sequence config { state with next_incoming_seq = received_seq } ~now message
    | _ when is_logon && not (is_logged_on state) ->
        (* A Logon from further ahead than we expected: log on first, then ask
           for the gap, keeping our expected number where it was. *)
        let state, logon_actions = handle_in_sequence config state ~now message in
        let state = { state with next_incoming_seq = expected_seq } in
        let state, resend_actions = request_resend config state ~now ~received_seq in
        (state, logon_actions @ resend_actions)
    | _ ->
        (* Messages past a gap are dropped; the counterparty resends or gap-fills them. *)
        request_resend config state ~now ~received_seq

(* ---------- Timers ---------- *)

let handle_tick config state ~now =
  match state.status with
  | Awaiting_logout -> (
      match state.logout_sent_at with
      | Some sent_at when now -. sent_at >= config.heartbeat_interval ->
          ({ state with status = Closed }, [ Disconnect "Logout was not acknowledged" ])
      | _ -> (state, []))
  | Active -> (
      match state.pending_test_request with
      | Some (_, sent_at) when now -. sent_at >= config.heartbeat_interval ->
          fail config state ~now "no answer to TestRequest"
      | pending ->
          let state, test_request_actions =
            if pending = None && now -. state.last_received_at >= silence_allowance config then
              let test_req_id = Printf.sprintf "TEST-%d" (state.test_requests_sent + 1) in
              let state, request = send config state ~now (Decode.Test_request { test_req_id }) in
              ( {
                  state with
                  pending_test_request = Some (test_req_id, now);
                  test_requests_sent = state.test_requests_sent + 1;
                },
                [ request ] )
            else (state, [])
          in
          let state, heartbeat_actions =
            if now -. state.last_sent_at >= config.heartbeat_interval then
              let state, heartbeat = send config state ~now (Decode.Heartbeat { test_req_id = None }) in
              (state, [ heartbeat ])
            else (state, [])
          in
          (state, test_request_actions @ heartbeat_actions))
  | Disconnected | Awaiting_logon | Closed -> (state, [])

(* ---------- Entry point ---------- *)

let handle config state ~now event =
  match (event, state.status) with
  | Connect, Disconnected ->
      let state, logon = send config state ~now (logon_body config) in
      ({ state with status = Awaiting_logon }, [ logon ])
  | Connect, _ -> (state, [ Log "already connected" ])
  | Received message, _ -> handle_received config state ~now message
  | Send body, Active ->
      let state, message = send config state ~now body in
      (state, [ message ])
  | Send _, other_status ->
      (state, [ Log (Printf.sprintf "not sent: session is %s, not Active" (status_to_string other_status)) ])
  | Request_logout text, Active ->
      let state, logout = send config state ~now (Decode.Logout { text }) in
      ({ state with status = Awaiting_logout; logout_sent_at = Some now }, [ logout ])
  | Request_logout _, _ -> (state, [ Log "logout ignored: session is not Active" ])
  | Tick, _ -> handle_tick config state ~now
