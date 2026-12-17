(* A single tag=value pair, and splitting raw text into them. *)

type t = { tag : int; value : string }

(* FIX's field delimiter: the ASCII "start of heading" byte. *)
let soh = '\001'

let is_digit character = character >= '0' && character <= '9'

(* Tags are positive integers written without leading zeros, e.g. "35" not "035".
   This reads the digits in text[start, stop) without copying them out, and
   returns None for an empty tag, a leading zero or a non-digit. *)
let parse_tag_in text ~start ~stop =
  if stop = start || stop - start > 9 || text.[start] = '0' then None
  else
    let rec accumulate index tag =
      if index = stop then Some tag
      else if is_digit text.[index] then accumulate (index + 1) ((tag * 10) + Char.code text.[index] - 48)
      else None
    in
    accumulate start 0

(* Split "8=FIX.4.4<SOH>9=5<SOH>...10=123<SOH>" into fields.
   Every field, including the last, is followed by a delimiter.

   This is the hot path, so it walks the text once and only copies out the
   values; tags are read in place. *)
let split text : (t list, Errors.t) result =
  let text_length = String.length text in
  let chunk_text ~start ~stop = String.sub text start (stop - start) in
  let rec scan position fields_so_far =
    if position = text_length then Ok (List.rev fields_so_far)
    else
      (* The final byte is a delimiter, so a delimiter is always found. *)
      let field_end = String.index_from text position soh in
      match String.index_from_opt text position '=' with
      | Some equals_index when equals_index < field_end -> (
          match parse_tag_in text ~start:position ~stop:equals_index with
          | None -> Error (Errors.Malformed_field (chunk_text ~start:position ~stop:field_end))
          | Some tag when equals_index + 1 = field_end -> Error (Errors.Empty_value tag)
          | Some tag ->
              let value = chunk_text ~start:(equals_index + 1) ~stop:field_end in
              scan (field_end + 1) ({ tag; value } :: fields_so_far))
      | _ -> Error (Errors.Malformed_field (chunk_text ~start:position ~stop:field_end))
  in
  if text_length = 0 then Error Errors.Empty_message
  else if text.[text_length - 1] <> soh then Error Errors.Missing_trailing_delimiter
  else scan 0 []

(* Number of decimal digits in a positive tag, e.g. 3 for 150. *)
let rec digit_count number = if number < 10 then 1 else 1 + digit_count (number / 10)

(* How many bytes "tag=value<SOH>" takes, without building the string. *)
let wire_length { tag; value } = digit_count tag + 1 + String.length value + 1

(* The exact bytes this field occupies on the wire, delimiter included. *)
let to_wire { tag; value } = Printf.sprintf "%d=%s%c" tag value soh
