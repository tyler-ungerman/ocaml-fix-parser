(* Regenerates the sample logs in examples/.

   dune exec examples/generate_session.exe > examples/session.fix
   dune exec examples/generate_session.exe -- --bad-fills > examples/bad_fills.fix *)

open Fix_parser

(* Each side numbers its own messages and stamps them one second apart. *)
let make_sender ~sender ~target =
  let next_seq_num = ref 1 in
  fun msg_type body_fields ->
    let seq_num = !next_seq_num in
    incr next_seq_num;
    let sending_time = Printf.sprintf "20261217-14:30:%02d.000" (seq_num mod 60) in
    let header = [ (49, sender); (56, target); (34, string_of_int seq_num); (52, sending_time) ] in
    print_endline (Readable.of_wire (Encode.encode ~msg_type (header @ body_fields)))

let client = make_sender ~sender:"CLIENT1" ~target:"BROKER1"
let broker = make_sender ~sender:"BROKER1" ~target:"CLIENT1"
let comment text = print_endline ("# " ^ text)

let execution_report ~cl_ord_id ?orig_cl_ord_id ~exec_id ~exec_type ~order_status ~symbol ~side ~leaves ~cum
    ~avg_px ?last_fill () =
  let original = match orig_cl_ord_id with Some id -> [ (41, id) ] | None -> [] in
  let fill = match last_fill with Some (quantity, price) -> [ (32, quantity); (31, price) ] | None -> [] in
  broker "8"
    ([ (37, "BRK-" ^ symbol); (11, cl_ord_id) ]
    @ original
    @ [ (17, exec_id); (150, exec_type); (39, order_status); (55, symbol); (54, side) ]
    @ fill
    @ [ (151, leaves); (14, cum); (6, avg_px) ])

let write_session () =
  comment "A short trading session between CLIENT1 and BROKER1.";
  comment "Delimiters are shown as '|'; fixparse converts them to SOH before parsing.";
  comment "Regenerate with: dune exec examples/generate_session.exe > examples/session.fix";
  print_newline ();

  client "A" [ (98, "0"); (108, "30") ];
  broker "A" [ (98, "0"); (108, "30") ];

  (* Buy 100 AAPL at 187.25: acknowledged, then 60 fill. *)
  client "D"
    [ (11, "ORD-0001"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25");
      (453, "2"); (448, "TYLER"); (447, "D"); (452, "11"); (448, "CLIENT1-FUND"); (447, "D"); (452, "3") ];
  execution_report ~cl_ord_id:"ORD-0001" ~exec_id:"EXE-1" ~exec_type:"0" ~order_status:"0" ~symbol:"AAPL"
    ~side:"1" ~leaves:"100" ~cum:"0" ~avg_px:"0" ();
  execution_report ~cl_ord_id:"ORD-0001" ~exec_id:"EXE-2" ~exec_type:"F" ~order_status:"1" ~symbol:"AAPL"
    ~side:"1" ~leaves:"40" ~cum:"60" ~avg_px:"187.24" ~last_fill:("60", "187.24") ();

  (* A liveness check. *)
  client "1" [ (112, "PING-1") ];
  broker "0" [ (112, "PING-1") ];

  (* Sell 50 MSFT at market: filled in one go. *)
  client "D" [ (11, "ORD-0002"); (55, "MSFT"); (54, "2"); (38, "50"); (40, "1") ];
  execution_report ~cl_ord_id:"ORD-0002" ~exec_id:"EXE-3" ~exec_type:"0" ~order_status:"0" ~symbol:"MSFT"
    ~side:"2" ~leaves:"50" ~cum:"0" ~avg_px:"0" ();
  execution_report ~cl_ord_id:"ORD-0002" ~exec_id:"EXE-4" ~exec_type:"F" ~order_status:"2" ~symbol:"MSFT"
    ~side:"2" ~leaves:"0" ~cum:"50" ~avg_px:"411.10" ~last_fill:("50", "411.10") ();

  (* Reprice the AAPL remainder, then cancel it. *)
  client "G"
    [ (11, "ORD-0003"); (41, "ORD-0001"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.10") ];
  execution_report ~cl_ord_id:"ORD-0003" ~orig_cl_ord_id:"ORD-0001" ~exec_id:"EXE-5" ~exec_type:"5"
    ~order_status:"1" ~symbol:"AAPL" ~side:"1" ~leaves:"40" ~cum:"60" ~avg_px:"187.24" ();
  execution_report ~cl_ord_id:"ORD-0003" ~exec_id:"EXE-6" ~exec_type:"F" ~order_status:"1" ~symbol:"AAPL"
    ~side:"1" ~leaves:"30" ~cum:"70" ~avg_px:"187.22" ~last_fill:("10", "187.10") ();
  client "F" [ (11, "ORD-0004"); (41, "ORD-0003"); (55, "AAPL"); (54, "1") ];
  execution_report ~cl_ord_id:"ORD-0004" ~orig_cl_ord_id:"ORD-0003" ~exec_id:"EXE-7" ~exec_type:"4"
    ~order_status:"4" ~symbol:"AAPL" ~side:"1" ~leaves:"0" ~cum:"70" ~avg_px:"187.22" ();

  (* Too late to cancel the MSFT order: it already filled. *)
  client "F" [ (11, "ORD-0005"); (41, "ORD-0002"); (55, "MSFT"); (54, "2") ];
  broker "9" [ (37, "BRK-MSFT"); (11, "ORD-0005"); (41, "ORD-0002"); (39, "2"); (434, "1"); (58, "order already filled") ];

  client "5" [ (58, "end of day") ];
  broker "5" [];

  print_newline ();
  comment "Broken on purpose: each line below should be reported as INVALID.";
  print_newline ();
  comment "1. CheckSum edited by hand";
  print_endline "8=FIX.4.4|9=57|35=0|49=CLIENT1|56=BROKER1|34=7|52=20261217-14:30:07.000|10=000|";
  comment "2. A field (38=10) was deleted after BodyLength was written";
  print_endline "8=FIX.4.4|9=93|35=D|49=CLIENT1|56=BROKER1|34=8|52=20261217-14:30:08.000|11=ORD-0004|55=TSLA|54=1|40=1|10=213|";
  comment "3. Limit order with no Price";
  print_endline (Readable.of_wire (Encode.encode ~msg_type:"D"
    [ (49, "CLIENT1"); (56, "BROKER1"); (34, "9"); (11, "ORD-0006"); (55, "NVDA"); (54, "1"); (38, "25"); (40, "2") ]));
  comment "4. A chunk that is not tag=value";
  print_endline "8=FIX.4.4|9=12|35=0|oops|10=000|"

(* Every message here is valid FIX; the broker's numbers are what's wrong.
   Run `fixparse --orders examples/bad_fills.fix` to see each problem caught. *)
let write_bad_fills () =
  comment "Valid messages, inconsistent fills. Try: fixparse --orders examples/bad_fills.fix";
  print_newline ();
  client "A" [ (98, "0"); (108, "30") ];

  comment "Overfill: two fills of 60 on an order for 100.";
  client "D" [ (11, "BAD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25") ];
  execution_report ~cl_ord_id:"BAD-1" ~exec_id:"X-1" ~exec_type:"F" ~order_status:"1" ~symbol:"AAPL" ~side:"1"
    ~leaves:"40" ~cum:"60" ~avg_px:"187.25" ~last_fill:("60", "187.25") ();
  execution_report ~cl_ord_id:"BAD-1" ~exec_id:"X-2" ~exec_type:"F" ~order_status:"2" ~symbol:"AAPL" ~side:"1"
    ~leaves:"0" ~cum:"120" ~avg_px:"187.25" ~last_fill:("60", "187.25") ();

  comment "A fill arrives after the order was cancelled.";
  client "D" [ (11, "BAD-2"); (55, "MSFT"); (54, "2"); (38, "50"); (40, "1") ];
  execution_report ~cl_ord_id:"BAD-2" ~exec_id:"X-3" ~exec_type:"4" ~order_status:"4" ~symbol:"MSFT" ~side:"2"
    ~leaves:"0" ~cum:"0" ~avg_px:"0" ();
  execution_report ~cl_ord_id:"BAD-2" ~exec_id:"X-4" ~exec_type:"F" ~order_status:"4" ~symbol:"MSFT" ~side:"2"
    ~leaves:"0" ~cum:"10" ~avg_px:"411.10" ~last_fill:("10", "411.10") ();

  comment "AvgPx is wrong: 50 @ 10.00 and 50 @ 11.00 average 10.50.";
  client "D" [ (11, "BAD-3"); (55, "NVDA"); (54, "1"); (38, "100"); (40, "2"); (44, "11.00") ];
  execution_report ~cl_ord_id:"BAD-3" ~exec_id:"X-5" ~exec_type:"F" ~order_status:"1" ~symbol:"NVDA" ~side:"1"
    ~leaves:"50" ~cum:"50" ~avg_px:"10.00" ~last_fill:("50", "10.00") ();
  execution_report ~cl_ord_id:"BAD-3" ~exec_id:"X-6" ~exec_type:"F" ~order_status:"2" ~symbol:"NVDA" ~side:"1"
    ~leaves:"0" ~cum:"100" ~avg_px:"10.40" ~last_fill:("50", "11.00") ();

  comment "A report for an order nobody sent, and a reused ClOrdID.";
  execution_report ~cl_ord_id:"GHOST-1" ~exec_id:"X-7" ~exec_type:"0" ~order_status:"0" ~symbol:"TSLA" ~side:"1"
    ~leaves:"10" ~cum:"0" ~avg_px:"0" ();
  client "D" [ (11, "BAD-3"); (55, "NVDA"); (54, "1"); (38, "10"); (40, "1") ]

let () = if Array.mem "--bad-fills" Sys.argv then write_bad_fills () else write_session ()
