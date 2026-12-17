(* fixparse: read FIX messages (one per line) and explain each one.

   Usage: fixparse [OPTIONS] [FILE...]      reads stdin when no files are given *)

open Fix_parser

(* ---------- Options ---------- *)

type options = {
  json : bool;
  type_filter : string list;  (** MsgType codes or names; empty means everything *)
  show_stats : bool;
  show_orders : bool;
  file_paths : string list;
}

let parse_options () =
  let json = ref false and type_filter = ref [] and show_stats = ref false and show_orders = ref false in
  let file_paths = ref [] in
  let set_type_filter text = type_filter := List.map String.trim (String.split_on_char ',' text) in
  let specification =
    [
      ("--json", Arg.Set json, " Print JSON (one object per line) instead of text");
      ("--type", Arg.String set_type_filter, "TYPES Only show these MsgTypes, by code or name, e.g. D,8 or NewOrderSingle");
      ("--stats", Arg.Set show_stats, " Print counts by type, symbol, side and sender instead of each message");
      ("--orders", Arg.Set show_orders, " Rebuild each order and report inconsistencies instead of each message");
    ]
  in
  let usage =
    "Usage: fixparse [OPTIONS] [FILE...]\n\
     Reads one FIX message per line ('|' or SOH delimited) from files, or stdin.\n\
     Invalid messages are always reported. Exits with 1 if any message is invalid\n\
     (or, with --orders, if any order problem is found).\n\n\
     Options:"
  in
  Arg.parse (Arg.align specification) (fun path -> file_paths := path :: !file_paths) usage;
  {
    json = !json;
    type_filter = !type_filter;
    show_stats = !show_stats;
    show_orders = !show_orders;
    file_paths = List.rev !file_paths;
  }

let shows_each_message options = not (options.show_stats || options.show_orders)

let matches_filter options (message : Message.t) (decoded : Decode.t) =
  let name = String.lowercase_ascii (Decode.message_name decoded.body) in
  options.type_filter = []
  || List.exists
       (fun wanted -> wanted = message.msg_type || String.lowercase_ascii wanted = name)
       options.type_filter

(* ---------- Processing ---------- *)

(* Everything learned so far, across every file. *)
type progress = { stats : Stats.t; tracker : Order_tracker.t }

let print_json json = print_endline (Json.to_string json)

let handle_valid options progress ~line_number message decoded =
  (* The tracker sees every message, so filtering can't break order state. *)
  let tracker = Order_tracker.apply progress.tracker decoded in
  if matches_filter options message decoded then begin
    if shows_each_message options then
      if options.json then print_json (Describe.message_json ~line_number message decoded)
      else Describe.print_message ~line_number message decoded;
    { stats = Stats.add_valid progress.stats decoded; tracker }
  end
  else { progress with tracker }

let handle_invalid options progress ~line_number error =
  if options.json then print_json (Describe.invalid_json ~line_number error)
  else Printf.printf "line %d  INVALID: %s\n\n" line_number (Errors.to_string error);
  { progress with stats = Stats.add_invalid progress.stats }

let handle_line options progress ~line_number line =
  match Message.parse (Readable.to_wire line) with
  | Error error -> handle_invalid options progress ~line_number error
  | Ok message -> (
      match Decode.decode message with
      | Ok decoded -> handle_valid options progress ~line_number message decoded
      | Error error -> handle_invalid options progress ~line_number error)

let is_skippable line = line = "" || line.[0] = '#'

let process_channel options progress channel =
  let rec loop line_number progress =
    match In_channel.input_line channel with
    | None -> progress
    | Some raw_line ->
        let line = String.trim raw_line in
        let progress = if is_skippable line then progress else handle_line options progress ~line_number line in
        loop (line_number + 1) progress
  in
  loop 1 progress

let print_summaries options progress =
  if options.show_stats then
    if options.json then print_json (Stats.to_json progress.stats) else Stats.print progress.stats;
  if options.show_stats && options.show_orders && not options.json then print_newline ();
  if options.show_orders then
    if options.json then print_json (Describe.order_report_json progress.tracker)
    else Describe.print_order_report progress.tracker

let () =
  let options = parse_options () in
  let start = { stats = Stats.empty; tracker = Order_tracker.empty } in
  let progress, unreadable_file_count =
    match options.file_paths with
    | [] -> (process_channel options start stdin, 0)
    | paths ->
        List.fold_left
          (fun (progress, unreadable_count) path ->
            match In_channel.with_open_text path (process_channel options progress) with
            | progress_after_file -> (progress_after_file, unreadable_count)
            | exception Sys_error reason ->
                Printf.eprintf "fixparse: %s\n" reason;
                (progress, unreadable_count + 1))
          (start, 0) paths
  in
  print_summaries options progress;
  let order_problems_found = options.show_orders && Order_tracker.issues progress.tracker <> [] in
  let all_clean = progress.stats.invalid_count = 0 && unreadable_file_count = 0 && not order_problems_found in
  exit (if all_clean then 0 else 1)
