(* fixparse: read FIX messages (one per line) and explain each one.

   Usage: fixparse [--orders] [FILE...]      reads stdin when no files are given *)

open Fix_parser

type options = { show_orders : bool; file_paths : string list }

let parse_options () =
  let show_orders = ref false and file_paths = ref [] in
  let specification =
    [ ("--orders", Arg.Set show_orders, " Rebuild each order from the messages and report any inconsistencies") ]
  in
  let usage = "Usage: fixparse [OPTIONS] [FILE...]\nReads stdin when no files are given.\n\nOptions:" in
  Arg.parse (Arg.align specification) (fun path -> file_paths := path :: !file_paths) usage;
  { show_orders = !show_orders; file_paths = List.rev !file_paths }

(* What we've learned so far, across every file. *)
type progress = { invalid_count : int; tracker : Order_tracker.t }

let is_skippable line = line = "" || line.[0] = '#'

let handle_line options progress ~line_number line =
  let decoded =
    Result.bind (Message.parse (Readable.to_wire line)) (fun message ->
        Result.map (fun decoded -> (message, decoded)) (Decode.decode message))
  in
  match decoded with
  | Ok (message, decoded) ->
      if not options.show_orders then Describe.print_message ~line_number message decoded;
      { progress with tracker = Order_tracker.apply progress.tracker decoded }
  | Error error ->
      Printf.printf "line %d  INVALID: %s\n\n" line_number (Errors.to_string error);
      { progress with invalid_count = progress.invalid_count + 1 }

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

let () =
  let options = parse_options () in
  let start = { invalid_count = 0; tracker = Order_tracker.empty } in
  let progress =
    match options.file_paths with
    | [] -> process_channel options start stdin
    | paths ->
        List.fold_left
          (fun progress path ->
            match In_channel.with_open_text path (process_channel options progress) with
            | progress_after_file -> progress_after_file
            | exception Sys_error reason ->
                Printf.eprintf "fixparse: %s\n" reason;
                { progress with invalid_count = progress.invalid_count + 1 })
          start paths
  in
  if options.show_orders then Describe.print_order_report progress.tracker;
  exit (if progress.invalid_count = 0 then 0 else 1)
