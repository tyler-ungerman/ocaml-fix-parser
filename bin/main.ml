(* fixparse: read FIX messages (one per line) and explain each one.

   Usage: fixparse [FILE...]      reads stdin when no files are given *)

open Fix_parser

let ( let* ) = Result.bind

let process_line ~line_number line =
  let* message = Message.parse (Readable.to_wire line) in
  let* decoded = Decode.decode message in
  Describe.print_message ~line_number message decoded;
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
