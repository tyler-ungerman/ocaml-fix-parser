(* Every way a message can fail to parse or decode. *)

type t =
  | Empty_message
  | Malformed_field of string  (** a chunk with no '=' or a non-numeric tag *)
  | Empty_value of int  (** "55=" *)
  | Wrong_field_order of { position : int; expected : int; found : int }
  | Missing_trailing_delimiter
  | Invalid_body_length of string
  | Body_length_mismatch of { declared : int; actual : int }
  | Invalid_checksum_format of string
  | Checksum_mismatch of { declared : int; computed : int }
  | Missing_field of int
  | Invalid_value of { tag : int; value : string }
  | Group_count_mismatch of { count_tag : int; declared : int; found : int }
  | Group_entry_out_of_order of { count_tag : int; expected : int; found : int }

let tag_label tag =
  match Tag.name tag with
  | Some name -> Printf.sprintf "%d (%s)" tag name
  | None -> string_of_int tag

let to_string = function
  | Empty_message -> "empty message"
  | Malformed_field chunk -> Printf.sprintf "malformed field %S, expected tag=value" chunk
  | Empty_value tag -> Printf.sprintf "tag %s has an empty value" (tag_label tag)
  | Wrong_field_order { position; expected; found } ->
      Printf.sprintf "field %d should be tag %s but is tag %s" position (tag_label expected)
        (tag_label found)
  | Missing_trailing_delimiter -> "message does not end with a delimiter after the checksum"
  | Invalid_body_length text -> Printf.sprintf "BodyLength %S is not a number" text
  | Body_length_mismatch { declared; actual } ->
      Printf.sprintf "BodyLength says %d bytes but the body is %d bytes" declared actual
  | Invalid_checksum_format text -> Printf.sprintf "CheckSum %S is not three digits" text
  | Checksum_mismatch { declared; computed } ->
      Printf.sprintf "CheckSum says %03d but the message sums to %03d" declared computed
  | Missing_field tag -> Printf.sprintf "required tag %s is missing" (tag_label tag)
  | Invalid_value { tag; value } -> Printf.sprintf "tag %s has invalid value %S" (tag_label tag) value
  | Group_count_mismatch { count_tag; declared; found } ->
      Printf.sprintf "group %s declares %d entries but has %d" (tag_label count_tag) declared found
  | Group_entry_out_of_order { count_tag; expected; found } ->
      Printf.sprintf "group %s entries must start with tag %s, found tag %s" (tag_label count_tag)
        (tag_label expected) (tag_label found)
