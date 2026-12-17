(* Two FIX sessions talking over a simulated network that loses one message.
   Watch the client notice the gap, ask for a resend, and recover.

   Run: dune exec examples/session_example.exe *)

open Fix_parser

let config ~us ~them = { Session.sender_comp_id = us; target_comp_id = them; heartbeat_interval = 30.0; begin_string = "FIX.4.4" }

(* Each side's configuration and current state. *)
type side = { name : string; config : Session.config; mutable state : Session.state }

let client = { name = "CLIENT"; config = config ~us:"CLIENT" ~them:"BROKER"; state = Session.initial ~now:0.0 }
let broker = { name = "BROKER"; config = config ~us:"BROKER" ~them:"CLIENT"; state = Session.initial ~now:0.0 }
let other side = if side == client then broker else client

(* Set to a sequence number to make the network drop that message from the broker. *)
let drop_broker_seq = ref None

let describe wire =
  match Result.bind (Message.parse wire) Decode.decode with
  | Ok decoded -> Printf.sprintf "#%d %s" decoded.header.msg_seq_num (Decode.message_name decoded.body)
  | Error error -> Errors.to_string error

(* Give an event to one side, print what it does, and pass its messages on. *)
let rec act side ~now event =
  let state, actions = Session.handle side.config side.state ~now event in
  side.state <- state;
  List.iter (perform side ~now) actions

and perform side ~now = function
  | Session.Send_message wire -> (
      let seq = Result.map (fun (decoded : Decode.t) -> decoded.header.msg_seq_num) (Result.bind (Message.parse wire) Decode.decode) in
      match (side == broker, seq, !drop_broker_seq) with
      | true, Ok seq, Some dropped when seq = dropped ->
          Printf.printf "  %6.1fs  %s -> %s  %-28s  ** lost in the network **\n" now side.name (other side).name (describe wire);
          drop_broker_seq := None
      | _ ->
          Printf.printf "  %6.1fs  %s -> %s  %s\n" now side.name (other side).name (describe wire);
          act (other side) ~now (Received (Result.get_ok (Result.bind (Message.parse wire) Decode.decode))))
  | Session.Deliver message -> Printf.printf "  %6.1fs  %s delivers %s to the application\n" now side.name (Decode.message_name message.body)
  | Session.Disconnect reason -> Printf.printf "  %6.1fs  %s disconnects: %s\n" now side.name reason
  | Session.Log note -> Printf.printf "  %6.1fs  %s: %s\n" now side.name note

let order cl_ord_id =
  Decode.New_order_single
    { cl_ord_id; symbol = "AAPL"; side = Buy; order_qty = Decimal.of_int 100; order_type = Market; price = None; time_in_force = None; parties = [] }

let () =
  print_endline "Logon:";
  act client ~now:0.0 Connect;

  print_endline "\nAn order, then two broker messages; the first is lost on the way:";
  act client ~now:1.0 (Send (order "ORD-1"));
  drop_broker_seq := Some 2;
  act broker ~now:1.5 (Send (Heartbeat { test_req_id = None }));
  act broker ~now:2.0 (Send (Heartbeat { test_req_id = None }));

  print_endline "\nThirty quiet seconds, so both sides heartbeat:";
  act client ~now:32.0 Tick;
  act broker ~now:32.5 Tick;

  print_endline "\nLogout:";
  act client ~now:40.0 (Request_logout (Some "end of day"));

  Printf.printf "\nFinal state: client %s, broker %s\n"
    (Session.status_to_string client.state.status)
    (Session.status_to_string broker.state.status)
