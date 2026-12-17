type t = {
  begin_string : string;
  body_length : int;
  msg_type : string;
  fields : Field.t list;
  checksum : int;
}

let ( let* ) = Result.bind

(* Check that the field at a fixed position has the expected tag. *)
let expect_tag ~position ~expected (field : Field.t) =
  if field.tag = expected then Ok field.value
  else Error (Errors.Wrong_field_order { position; expected; found = field.tag })

let parse_body_length text =
  match int_of_string_opt text with
  | Some length when length >= 0 && String.for_all Field.is_digit text -> Ok length
  | _ -> Error (Errors.Invalid_body_length text)

let parse_checksum text =
  if String.length text = 3 && String.for_all Field.is_digit text then Ok (int_of_string text)
  else Error (Errors.Invalid_checksum_format text)

(* Split the field list into: first three, middle, last. *)
let split_frame (fields : Field.t list) =
  match fields with
  | first :: second :: third :: rest when rest <> [] ->
      let reversed_rest = List.rev rest in
      let last = List.hd reversed_rest in
      let middle = List.rev (List.tl reversed_rest) in
      Ok (first, second, third, middle, last)
  | _ -> Error (Errors.Missing_field Tag.checksum)

let parse wire_text =
  let* all_fields = Field.split wire_text in
  let* begin_field, length_field, type_field, middle_fields, checksum_field =
    split_frame all_fields
  in
  let* begin_string = expect_tag ~position:1 ~expected:Tag.begin_string begin_field in
  let* body_length_text = expect_tag ~position:2 ~expected:Tag.body_length length_field in
  let* msg_type = expect_tag ~position:3 ~expected:Tag.msg_type type_field in
  let* checksum_text =
    expect_tag ~position:(List.length all_fields) ~expected:Tag.checksum checksum_field
  in

  (* The body runs from just after "9=...<SOH>" up to the start of "10=". *)
  let body_start = Field.wire_length begin_field + Field.wire_length length_field in
  let checksum_start = String.length wire_text - Field.wire_length checksum_field in
  let actual_body_length = checksum_start - body_start in

  let* declared_body_length = parse_body_length body_length_text in
  let* () =
    if declared_body_length = actual_body_length then Ok ()
    else Error (Errors.Body_length_mismatch { declared = declared_body_length; actual = actual_body_length })
  in

  let* declared_checksum = parse_checksum checksum_text in
  let computed_checksum = Checksum.compute ~length:checksum_start wire_text in
  let* () =
    if declared_checksum = computed_checksum then Ok ()
    else Error (Errors.Checksum_mismatch { declared = declared_checksum; computed = computed_checksum })
  in

  Ok
    {
      begin_string;
      body_length = declared_body_length;
      msg_type;
      fields = middle_fields;
      checksum = declared_checksum;
    }

let find message tag =
  let rec search = function
    | [] -> None
    | (field : Field.t) :: rest -> if field.tag = tag then Some field.value else search rest
  in
  search message.fields

let find_all message tag =
  List.filter_map (fun (field : Field.t) -> if field.tag = tag then Some field.value else None) message.fields
