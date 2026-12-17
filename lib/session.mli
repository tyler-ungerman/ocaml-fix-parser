(** The FIX session layer as a pure state machine.

    A session keeps two FIX engines in step: both sides number every message,
    notice gaps and ask for them again, prove they're alive with heartbeats,
    and log on and off politely. This module decides what to do; it never
    touches a socket or a clock. You feed it {!event}s with the current time,
    and it hands back a new state plus {!action}s for you to carry out.

    {[
      let state, actions = Session.handle config state ~now (Received message) in
      List.iter perform actions
    ]}

    It doesn't keep a store of sent application messages, so it answers every
    ResendRequest with a SequenceReset-GapFill (the usual choice for
    order-entry clients, where stale orders must not be replayed). *)

type config = {
  sender_comp_id : string;  (** us *)
  target_comp_id : string;  (** them *)
  heartbeat_interval : float;  (** seconds, sent in our Logon as HeartBtInt *)
  begin_string : string;  (** e.g. "FIX.4.4" *)
}

type status =
  | Disconnected  (** nothing sent or received yet *)
  | Awaiting_logon  (** we sent Logon and wait for theirs *)
  | Active  (** logged on: application messages flow *)
  | Awaiting_logout  (** we sent Logout and wait for theirs *)
  | Closed  (** finished; the connection should be dropped *)

type state = private {
  status : status;
  next_outgoing_seq : int;  (** MsgSeqNum our next message will carry *)
  next_incoming_seq : int;  (** MsgSeqNum we expect from them next *)
  last_sent_at : float;
  last_received_at : float;
  pending_test_request : (string * float) option;  (** TestReqID we sent, and when *)
  resend_requested_until : int option;  (** gap we're waiting to have filled *)
  logout_sent_at : float option;
  test_requests_sent : int;
}

type event =
  | Connect  (** initiator: start the session by sending Logon *)
  | Received of Decode.t  (** a message arrived from the counterparty *)
  | Send of Decode.body  (** the application wants to send this *)
  | Request_logout of string option  (** end the session, with optional Text *)
  | Tick  (** time has passed; check heartbeats and timeouts *)

type action =
  | Send_message of string  (** wire bytes to write to the socket *)
  | Deliver of Decode.t  (** an application message for your code *)
  | Disconnect of string  (** close the connection, with the reason *)
  | Log of string  (** something worth knowing that needs no action *)

val initial : now:float -> state

val handle : config -> state -> now:float -> event -> state * action list
(** Process one event. [now] is the current time in seconds (e.g.
    [Unix.gettimeofday ()]); it stamps SendingTime and drives timeouts. *)

val status_to_string : status -> string

val format_sending_time : float -> string
(** UTC timestamp in FIX format, e.g. "20261217-14:30:00.000". *)
