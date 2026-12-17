(* Build a valid wire message: fills in BodyLength (9) and CheckSum (10). *)

let encode ?(begin_string = "FIX.4.4") ~msg_type (body_fields : (int * string) list) =
  let field_to_wire (tag, value) = Field.to_wire { tag; value } in
  let body = String.concat "" (List.map field_to_wire ((Tag.msg_type, msg_type) :: body_fields)) in
  let header =
    field_to_wire (Tag.begin_string, begin_string)
    ^ field_to_wire (Tag.body_length, string_of_int (String.length body))
  in
  let everything_before_checksum = header ^ body in
  let checksum_value =
    Checksum.compute ~length:(String.length everything_before_checksum) everything_before_checksum
  in
  everything_before_checksum ^ field_to_wire (Tag.checksum, Checksum.to_string checksum_value)
