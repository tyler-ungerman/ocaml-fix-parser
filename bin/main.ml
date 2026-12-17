(* fixparse: read FIX messages (one per line) and explain each one.

   Usage: fixparse [FILE...]      reads stdin when no files are given *)

open Fix_parser

let ( let* ) = Result.bind

let format_decimal value = Printf.sprintf "%g" value

(* The typed fields worth showing for each message, as (label, value) rows. *)
let summary_rows (decoded : Decode.t) =
  match decoded.body with
  | Logon { encrypt_method; heart_bt_int } ->
      [ ("EncryptMethod", string_of_int encrypt_method); ("HeartBtInt", string_of_int heart_bt_int ^ "s") ]
  | Heartbeat { test_req_id } -> [ ("TestReqID", Option.value test_req_id ~default:"-") ]
  | New_order_single { cl_ord_id; symbol; side; order_qty; order_type; price } ->
      [
        ("ClOrdID", cl_ord_id);
        ("Order", Printf.sprintf "%s %s %s" (Decode.side_to_string side) (format_decimal order_qty) symbol);
        ( "Type",
          match price with
          | Some limit_price -> Printf.sprintf "%s @ %s" (Decode.order_type_to_string order_type) (format_decimal limit_price)
          | None -> Decode.order_type_to_string order_type );
      ]
  | Order_cancel_request { cl_ord_id; orig_cl_ord_id; symbol; side } ->
      [
        ("ClOrdID", cl_ord_id);
        ("Cancels", orig_cl_ord_id);
        ("Order", Printf.sprintf "%s %s" (Decode.side_to_string side) symbol);
      ]
  | Execution_report { order_id; exec_id; exec_type; order_status; symbol; side; leaves_qty; cum_qty; avg_px } ->
      [
        ("OrderID", order_id);
        ("ExecID", exec_id);
        ("Event", Printf.sprintf "%s -> %s" (Decode.exec_type_to_string exec_type) (Decode.order_status_to_string order_status));
        ("Order", Printf.sprintf "%s %s" (Decode.side_to_string side) symbol);
        ("Filled", Printf.sprintf "%s @ avg %s, %s left" (format_decimal cum_qty) (format_decimal avg_px) (format_decimal leaves_qty));
      ]
  | Other { msg_type; fields } ->
      [ ("MsgType", msg_type); ("Fields", string_of_int (List.length fields)) ]

let print_message ~line_number (message : Message.t) (decoded : Decode.t) =
  let header = decoded.header in
  Printf.printf "line %d  %s (35=%s)  %s  seq %d  %s -> %s\n" line_number
    (Decode.message_name decoded.body)
    message.msg_type message.begin_string header.msg_seq_num header.sender_comp_id header.target_comp_id;
  List.iter (fun (label, value) -> Printf.printf "    %-14s %s\n" label value) (summary_rows decoded);
  Printf.printf "    %-14s body %d bytes, checksum %s\n\n" "Verified" message.body_length
    (Checksum.to_string message.checksum)

let process_line ~line_number line =
  let* message = Message.parse (Readable.to_wire line) in
  let* decoded = Decode.decode message in
  print_message ~line_number message decoded;
  Ok ()

let is_skippable line =
  let trimmed = String.trim line in
  trimmed = "" || trimmed.[0] = '#'

(* Returns the number of invalid messages in the channel. *)
let process_channel channel =
  let rec loop line_number error_count =
    match In_channel.input_line channel with
    | None -> error_count
    | Some raw_line ->
        let line = String.trim raw_line in
        if is_skippable line then loop (line_number + 1) error_count
        else begin
          match process_line ~line_number line with
          | Ok () -> loop (line_number + 1) error_count
          | Error error ->
              Printf.printf "line %d  INVALID: %s\n\n" line_number (Errors.to_string error);
              loop (line_number + 1) (error_count + 1)
        end
  in
  loop 1 0

let () =
  let file_paths = List.tl (Array.to_list Sys.argv) in
  let error_count =
    match file_paths with
    | [] -> process_channel stdin
    | paths ->
        List.fold_left
          (fun total path ->
            match In_channel.with_open_text path process_channel with
            | errors_in_file -> total + errors_in_file
            | exception Sys_error reason ->
                Printf.eprintf "fixparse: %s\n" reason;
                total + 1)
          0 paths
  in
  exit (if error_count = 0 then 0 else 1)
