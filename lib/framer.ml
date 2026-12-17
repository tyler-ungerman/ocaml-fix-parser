type extraction = { messages : string list; remainder : string }

(* Every FIX message starts with "8=FIX" (FIX.4.x or FIXT.1.1). *)
let message_start = "8=FIX"

(* "10=" + three digits + SOH *)
let checksum_field_length = 7

(* Does [text] contain [prefix] at [index]? Compares in place, no copying. *)
let starts_with_at ~index ~prefix text =
  let prefix_length = String.length prefix in
  let rec matches_from offset =
    offset = prefix_length || (text.[index + offset] = prefix.[offset] && matches_from (offset + 1))
  in
  index >= 0 && index + prefix_length <= String.length text && matches_from 0

(* Index of the first occurrence of [pattern] in [text] at or after [from]. *)
let find_substring ~from ~pattern text =
  let last_start = String.length text - String.length pattern in
  let rec search index =
    if index > last_start then None
    else if starts_with_at ~index ~prefix:pattern text then Some index
    else search (index + 1)
  in
  search from

(* What we learn about a message that starts at [start]. *)
type frame =
  | Complete of { end_index : int }  (** the message is bytes [start, end_index) *)
  | Incomplete  (** we need more bytes *)
  | Corrupt  (** not a real message start: skip ahead and resync *)

let inspect_frame buffer ~start =
  (* "8=FIX.4.4<SOH>" must be followed directly by "9=<digits><SOH>". *)
  match String.index_from_opt buffer start Field.soh with
  | None -> Incomplete
  | Some begin_string_end -> (
      let length_value_start = begin_string_end + 3 in
      if length_value_start > String.length buffer then Incomplete
      else if not (starts_with_at ~index:(begin_string_end + 1) ~prefix:"9=" buffer) then Corrupt
      else
        match String.index_from_opt buffer length_value_start Field.soh with
        | None -> Incomplete
        | Some length_value_end -> (
            let length_text = String.sub buffer length_value_start (length_value_end - length_value_start) in
            match int_of_string_opt length_text with
            | Some body_length when body_length >= 0 && String.for_all Field.is_digit length_text ->
                let end_index = length_value_end + 1 + body_length + checksum_field_length in
                if end_index <= String.length buffer then Complete { end_index } else Incomplete
            | _ -> Corrupt))

(* If the buffer ends partway through "8=FIX", keep those bytes for the next read. *)
let partial_start_at_end buffer ~from =
  let buffer_length = String.length buffer in
  let longest_possible = min (String.length message_start - 1) (buffer_length - from) in
  let rec try_length length =
    if length <= 0 then ""
    else
      let tail = String.sub buffer (buffer_length - length) length in
      if String.sub message_start 0 length = tail then tail else try_length (length - 1)
  in
  try_length longest_possible

let extract buffer =
  let rec loop position found_messages =
    match find_substring ~from:position ~pattern:message_start buffer with
    | None -> { messages = List.rev found_messages; remainder = partial_start_at_end buffer ~from:position }
    | Some start -> (
        match inspect_frame buffer ~start with
        | Complete { end_index } ->
            let message = String.sub buffer start (end_index - start) in
            loop end_index (message :: found_messages)
        | Incomplete ->
            let remainder = String.sub buffer start (String.length buffer - start) in
            { messages = List.rev found_messages; remainder }
        | Corrupt -> loop (start + 1) found_messages)
  in
  loop 0 []
