(* A single tag=value pair, and splitting raw text into them. *)

type t = { tag : int; value : string }

(* FIX's field delimiter: the ASCII "start of heading" byte. *)
let soh = '\001'

let is_digit character = character >= '0' && character <= '9'

(* Tags are positive integers written without leading zeros, e.g. "35" not "035". *)
let parse_tag tag_text =
  let is_well_formed =
    tag_text <> "" && String.for_all is_digit tag_text && tag_text.[0] <> '0'
  in
  if is_well_formed then int_of_string_opt tag_text else None

let parse_chunk chunk : (t, Errors.t) result =
  match String.index_opt chunk '=' with
  | None -> Error (Malformed_field chunk)
  | Some equals_index -> (
      let tag_text = String.sub chunk 0 equals_index in
      let value = String.sub chunk (equals_index + 1) (String.length chunk - equals_index - 1) in
      match parse_tag tag_text with
      | None -> Error (Malformed_field chunk)
      | Some tag when value = "" -> Error (Empty_value tag)
      | Some tag -> Ok { tag; value })

(* Split "8=FIX.4.4<SOH>9=5<SOH>...10=123<SOH>" into fields.
   Every field, including the last, is followed by a delimiter. *)
let split text : (t list, Errors.t) result =
  let text_length = String.length text in
  if text_length = 0 then Error Empty_message
  else if text.[text_length - 1] <> soh then Error Missing_trailing_delimiter
  else
    let without_final_delimiter = String.sub text 0 (text_length - 1) in
    let chunks = String.split_on_char soh without_final_delimiter in
    let rec parse_all parsed_so_far = function
      | [] -> Ok (List.rev parsed_so_far)
      | chunk :: remaining_chunks -> (
          match parse_chunk chunk with
          | Ok field -> parse_all (field :: parsed_so_far) remaining_chunks
          | Error error -> Error error)
    in
    parse_all [] chunks

(* The exact bytes this field occupies on the wire, delimiter included. *)
let to_wire { tag; value } = Printf.sprintf "%d=%s%c" tag value soh
