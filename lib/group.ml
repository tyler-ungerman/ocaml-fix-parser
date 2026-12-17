(* Repeating groups.

   FIX repeats a block of fields by first sending a count, then each entry in
   turn. Every entry starts with the same "first" tag, which is how a parser
   knows where one entry ends and the next begins:

     453=2 | 448=TRADER1 | 447=D | 452=11 | 448=CLIENT1 | 447=D | 452=3
     count   └──────── entry 1 ────────┘   └──────── entry 2 ────────┘ *)

type definition = {
  count_tag : int;  (** NoXxx, e.g. 453 NoPartyIDs *)
  first_tag : int;  (** every entry starts with this tag *)
  member_tags : int list;  (** every tag an entry may contain, first_tag included *)
}

type entry = Field.t list

(* Parties (453): who is behind an order, e.g. the trader and the client. *)
let parties =
  {
    count_tag = Tag.no_party_ids;
    first_tag = Tag.party_id;
    member_tags = [ Tag.party_id; Tag.party_id_source; Tag.party_role ];
  }

let ( let* ) = Result.bind

(* Drop fields up to and including the count field. *)
let rec fields_after_count count_tag = function
  | [] -> None
  | (field : Field.t) :: rest ->
      if field.tag = count_tag then Some (field.value, rest) else fields_after_count count_tag rest

(* Read entries until a field that can't belong to the group. A member tag
   that repeats inside one entry also ends the group: it's malformed. *)
let read_entries definition fields =
  let is_member tag = List.mem tag definition.member_tags in
  let rec loop finished_entries current_entry = function
    | (field : Field.t) :: rest when field.tag = definition.first_tag ->
        let finished_entries =
          if current_entry = [] then finished_entries else List.rev current_entry :: finished_entries
        in
        loop finished_entries [ field ] rest
    | (field : Field.t) :: rest
      when current_entry <> []
           && is_member field.tag
           && not (List.exists (fun (seen : Field.t) -> seen.tag = field.tag) current_entry) ->
        loop finished_entries (field :: current_entry) rest
    | _ ->
        let finished_entries =
          if current_entry = [] then finished_entries else List.rev current_entry :: finished_entries
        in
        List.rev finished_entries
  in
  loop [] [] fields

let find definition (fields : Field.t list) : (entry list, Errors.t) result =
  match fields_after_count definition.count_tag fields with
  | None -> Ok []
  | Some (count_text, following_fields) -> (
      let* declared_count =
        match int_of_string_opt count_text with
        | Some count when count >= 0 && String.for_all Field.is_digit count_text -> Ok count
        | _ -> Error (Errors.Invalid_value { tag = definition.count_tag; value = count_text })
      in
      match following_fields with
      | (first_field : Field.t) :: _ when declared_count > 0 && first_field.tag <> definition.first_tag ->
          Error
            (Errors.Group_entry_out_of_order
               { count_tag = definition.count_tag; expected = definition.first_tag; found = first_field.tag })
      | _ ->
          let entries = read_entries definition following_fields in
          let found_count = List.length entries in
          if found_count = declared_count then Ok entries
          else
            Error
              (Errors.Group_count_mismatch
                 { count_tag = definition.count_tag; declared = declared_count; found = found_count }))

let entry_value (entry : entry) tag =
  List.find_map (fun (field : Field.t) -> if field.tag = tag then Some field.value else None) entry

(* The wire fields for a group: the count, then every entry in order. *)
let to_fields definition (entries : entry list) =
  if entries = [] then []
  else
    { Field.tag = definition.count_tag; value = string_of_int (List.length entries) } :: List.concat entries
