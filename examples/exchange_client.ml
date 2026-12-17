(* Trades against a real FIX exchange over TCP, then audits the results.

   Two traders, BUYER and SELLER, each open a FIX session to the exchange
   (for example github.com/tyler-ungerman/fix-exchange), run a scripted
   trading session (crossing orders, a replace, an IOC, a cancel, a cancel
   that's too late) and log out. Every message each trader sent and received
   then goes through Order_tracker, which checks the exchange's fills,
   quantities and average prices.

   Run: dune exec examples/exchange_client.exe -- [--host 127.0.0.1] [--port 9878]
   Exits with 1 if anything went wrong. *)

open Fix_parser

(* ---------- One trader: a socket, a session and a transcript ---------- *)

type trader = {
  name : string;
  socket : Unix.file_descr;
  config : Session.config;
  mutable session : Session.state;
  mutable unread : string;  (** bytes received but not yet framed *)
  mutable transcript : Decode.t list;  (** everything sent and received, newest first *)
  mutable reports_received : int;  (** ExecutionReports and OrderCancelRejects *)
  mutable connected : bool;
}

let now () = Unix.gettimeofday ()

let connect ~host ~port name =
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect socket (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
  Unix.setsockopt socket Unix.TCP_NODELAY true;
  let config = { Session.sender_comp_id = name; target_comp_id = "EXCHANGE"; heartbeat_interval = 30.0; begin_string = "FIX.4.4" } in
  {
    name;
    socket;
    config;
    session = Session.initial ~now:(now ());
    unread = "";
    transcript = [];
    reports_received = 0;
    connected = true;
  }

let decode_wire wire = Result.bind (Message.parse wire) Decode.decode

let record trader (message : Decode.t) =
  trader.transcript <- message :: trader.transcript;
  match message.body with
  | Execution_report _ | Order_cancel_reject _ when message.header.sender_comp_id = "EXCHANGE" ->
      trader.reports_received <- trader.reports_received + 1
  | _ -> ()

(* Carry out what the session decided. *)
let rec perform trader actions = List.iter (perform_one trader) actions

and perform_one trader = function
  | Session.Send_message wire ->
      ignore (Unix.write_substring trader.socket wire 0 (String.length wire));
      Result.iter (record trader) (decode_wire wire)
  | Deliver message -> record trader message
  | Disconnect reason ->
      Printf.printf "  %-6s disconnected: %s\n" trader.name reason;
      trader.connected <- false
  | Log note -> Printf.printf "  %-6s %s\n" trader.name note

let handle trader event =
  let session, actions = Session.handle trader.config trader.session ~now:(now ()) event in
  trader.session <- session;
  perform trader actions

(* Read what's arrived, frame it into messages and give them to the session. *)
let read_available trader =
  let buffer = Bytes.create 65536 in
  match Unix.read trader.socket buffer 0 (Bytes.length buffer) with
  | 0 -> trader.connected <- false
  | count ->
      let { Framer.messages; remainder } = Framer.extract (trader.unread ^ Bytes.sub_string buffer 0 count) in
      trader.unread <- remainder;
      List.iter
        (fun wire ->
          match decode_wire wire with
          | Ok message -> handle trader (Received message)
          | Error error -> Printf.printf "  %-6s ignored invalid message: %s\n" trader.name (Errors.to_string error))
        messages
  | exception Unix.Unix_error ((Unix.ECONNRESET | Unix.EPIPE), _, _) -> trader.connected <- false

(* Pump the network until [condition] holds, or give up after [timeout] seconds. *)
let wait_until ?(timeout = 3.0) traders ~what condition =
  let deadline = now () +. timeout in
  let rec loop () =
    if condition () then ()
    else if now () > deadline then failwith ("timed out waiting for " ^ what)
    else begin
      let open_sockets = List.filter_map (fun trader -> if trader.connected then Some trader.socket else None) traders in
      let readable, _, _ = Unix.select open_sockets [] [] 0.05 in
      List.iter (fun trader -> if List.memq trader.socket readable then read_available trader) traders;
      List.iter (fun trader -> handle trader Tick) traders;
      loop ()
    end
  in
  loop ()

(* ---------- The scripted session ---------- *)

let decimal text = Option.get (Decimal.of_string text)

let limit ?time_in_force cl_ord_id side quantity price =
  Decode.New_order_single
    {
      cl_ord_id;
      symbol = "AAPL";
      side;
      order_qty = decimal quantity;
      order_type = Limit;
      price = Some (decimal price);
      time_in_force;
      parties = [];
    }

let send trader body = handle trader (Send body)

(* Waits until each trader has had the given number of reports in total. *)
let expect_reports traders counts =
  wait_until traders ~what:"execution reports" (fun () ->
      List.for_all2 (fun trader count -> trader.reports_received >= count) traders counts)

let run_session buyer seller =
  let traders = [ buyer; seller ] in
  print_endline "Logging on";
  List.iter (fun trader -> handle trader Connect) traders;
  wait_until traders ~what:"logon" (fun () ->
      List.for_all (fun trader -> trader.session.status = Session.Active) traders);

  print_endline "SELLER offers 100 @ 187.25 and 50 @ 187.30";
  send seller (limit "S-1" Sell "100" "187.25");
  send seller (limit "S-2" Sell "50" "187.30");
  expect_reports traders [ 0; 2 ];

  print_endline "BUYER bids for 120 @ 187.30: takes all of S-1 and 20 of S-2";
  send buyer (limit "B-1" Buy "120" "187.30");
  expect_reports traders [ 3; 4 ];

  print_endline "SELLER reprices the rest of S-2 to 187.40 (now S-3, 40 total)";
  send seller
    (Order_cancel_replace_request
       {
         cl_ord_id = "S-3";
         orig_cl_ord_id = "S-2";
         symbol = "AAPL";
         side = Sell;
         order_qty = decimal "40";
         order_type = Limit;
         price = Some (decimal "187.40");
         time_in_force = None;
         parties = [];
       });
  expect_reports traders [ 3; 5 ];

  print_endline "BUYER sends an IOC for 50 @ 187.40: 20 fill, 30 are cancelled";
  send buyer (limit "B-2" Buy "50" "187.40" ~time_in_force:Immediate_or_cancel);
  expect_reports traders [ 5; 6 ];

  print_endline "BUYER rests 10 @ 180.00, then cancels it";
  send buyer (limit "B-3" Buy "10" "180.00");
  expect_reports traders [ 6; 6 ];
  send buyer (Order_cancel_request { cl_ord_id = "B-4"; orig_cl_ord_id = "B-3"; symbol = "AAPL"; side = Buy });
  expect_reports traders [ 7; 6 ];

  print_endline "BUYER tries to cancel B-1, which already filled";
  send buyer (Order_cancel_request { cl_ord_id = "B-5"; orig_cl_ord_id = "B-1"; symbol = "AAPL"; side = Buy });
  expect_reports traders [ 8; 6 ];

  print_endline "Logging out";
  List.iter (fun trader -> handle trader (Request_logout (Some "done"))) traders;
  wait_until traders ~what:"logout" (fun () -> List.for_all (fun trader -> not trader.connected) traders)

(* ---------- Audit ---------- *)

let audit trader =
  let tracker = Order_tracker.of_messages (List.rev trader.transcript) in
  Printf.printf "\n%s's orders, rebuilt from %d messages:\n" trader.name (List.length trader.transcript);
  List.iter
    (fun (order : Order_tracker.order) ->
      let ids =
        if order.current_cl_ord_id = order.original_cl_ord_id then order.original_cl_ord_id
        else order.original_cl_ord_id ^ " -> " ^ order.current_cl_ord_id
      in
      let terms =
        Printf.sprintf "%s %s %s" (Decode.side_to_string order.side) (Decimal.to_string order.order_qty) order.symbol
      in
      Printf.printf "  %-12s %-15s %-10s %s filled @ avg %s\n" ids terms
        (Decode.order_status_to_string order.status) (Decimal.to_string order.cum_qty)
        (Decimal.to_string order.avg_px))
    (Order_tracker.orders tracker);
  let issues = Order_tracker.issues tracker in
  List.iter
    (fun (issue : Order_tracker.issue) ->
      Printf.printf "  PROBLEM %s: %s\n" issue.cl_ord_id (Order_tracker.problem_to_string issue.problem))
    issues;
  issues = []

let () =
  let host = ref "127.0.0.1" and port = ref 9878 in
  Arg.parse
    [ ("--host", Arg.Set_string host, "HOST exchange address"); ("--port", Arg.Set_int port, "PORT exchange port") ]
    (fun _ -> ())
    "Usage: exchange_client [--host HOST] [--port PORT]";
  let buyer = connect ~host:!host ~port:!port "BUYER" and seller = connect ~host:!host ~port:!port "SELLER" in
  run_session buyer seller;
  let buyer_clean = audit buyer and seller_clean = audit seller in
  if buyer_clean && seller_clean then print_endline "\nEvery fill, quantity and average price checks out."
  else begin
    print_endline "\nThe exchange's reports did not add up.";
    exit 1
  end
