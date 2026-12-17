(* Throughput benchmark: how many messages per second each stage handles.

   Run: dune exec --profile release bench/bench.exe *)

open Fix_parser

let message_count = 200_000
let repetitions = 5

(* A realistic mix: orders with parties, fills, and heartbeats. *)
let sample_messages =
  let decimal text = Option.get (Decimal.of_string text) in
  let header msg_seq_num =
    {
      Decode.sender_comp_id = "CLIENT1";
      target_comp_id = "BROKER1";
      msg_seq_num;
      sending_time = Some "20261217-14:30:00.000";
      poss_dup = false;
    }
  in
  let order msg_seq_num =
    Decode.New_order_single
      {
        cl_ord_id = Printf.sprintf "ORD-%07d" msg_seq_num;
        symbol = "AAPL";
        side = Buy;
        order_qty = decimal "100";
        order_type = Limit;
        price = Some (decimal "187.25");
        time_in_force = None;
        parties = [ { party_id = "TRADER1"; party_id_source = Some "D"; party_role = Some 11 } ];
      }
  in
  let fill msg_seq_num =
    Decode.Execution_report
      {
        order_id = Printf.sprintf "BRK-%07d" msg_seq_num;
        cl_ord_id = Some (Printf.sprintf "ORD-%07d" msg_seq_num);
        orig_cl_ord_id = None;
        exec_id = Printf.sprintf "EXE-%07d" msg_seq_num;
        exec_type = Exec_trade;
        order_status = Partially_filled;
        symbol = "AAPL";
        side = Buy;
        last_qty = Some (decimal "60");
        last_px = Some (decimal "187.24");
        leaves_qty = decimal "40";
        cum_qty = decimal "60";
        avg_px = decimal "187.24";
        parties = [];
      }
  in
  Array.init message_count (fun index ->
      let msg_seq_num = index + 1 in
      let body =
        match index mod 3 with 0 -> order msg_seq_num | 1 -> fill msg_seq_num | _ -> Heartbeat { test_req_id = None }
      in
      Encode.encode_message { header = header msg_seq_num; body })

let total_bytes = Array.fold_left (fun total message -> total + String.length message) 0 sample_messages

(* Best of several runs, to reduce noise from the machine. *)
let time_best_of_runs work =
  let run_once () =
    let start = Unix.gettimeofday () in
    work ();
    Unix.gettimeofday () -. start
  in
  List.fold_left min infinity (List.init repetitions (fun _ -> run_once ()))

let report name seconds =
  Printf.printf "%-22s %9.0f msgs/s  %7.1f MB/s  (%.0f ns/msg)\n" name
    (float message_count /. seconds)
    (float total_bytes /. seconds /. 1e6)
    (seconds /. float message_count *. 1e9)

let expect_ok = function Ok _ -> () | Error error -> failwith (Errors.to_string error)

let () =
  Printf.printf "%d messages, %d bytes, avg %d bytes/msg, best of %d runs\n\n" message_count total_bytes
    (total_bytes / message_count) repetitions;

  report "Message.parse"
    (time_best_of_runs (fun () -> Array.iter (fun wire -> expect_ok (Message.parse wire)) sample_messages));

  report "parse + decode"
    (time_best_of_runs (fun () ->
         Array.iter (fun wire -> expect_ok (Result.bind (Message.parse wire) Decode.decode)) sample_messages));

  (* Feed the whole stream through the framer in 4 KB reads, like a socket would. *)
  let stream = String.concat "" (Array.to_list sample_messages) in
  let read_size = 4096 in
  report "Framer (4 KB reads)"
    (time_best_of_runs (fun () ->
         let framed_count = ref 0 in
         let rec feed offset leftover =
           if offset < String.length stream then begin
             let chunk_length = min read_size (String.length stream - offset) in
             let { Framer.messages; remainder } = Framer.extract (leftover ^ String.sub stream offset chunk_length) in
             framed_count := !framed_count + List.length messages;
             feed (offset + chunk_length) remainder
           end
         in
         feed 0 "";
         assert (!framed_count = message_count)))
