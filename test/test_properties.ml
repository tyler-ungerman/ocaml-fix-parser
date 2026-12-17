(* Property-based tests: QCheck generates thousands of random inputs and
   checks that a rule holds for every one of them. *)

open Fix_parser
module Gen = QCheck2.Gen

(* Run a QCheck property as an Alcotest case. *)
let property ?(count = 500) name generator ~print rule =
  let qcheck_test = QCheck2.Test.make ~count ~name ~print generator rule in
  Alcotest.test_case name `Quick (fun () -> QCheck2.Test.check_exn qcheck_test)

(* ---------- Generators ---------- *)

(* Any printable ASCII text; FIX values can't contain the SOH delimiter. *)
let field_value = Gen.(string_size ~gen:(char_range ' ' '~') (int_range 1 20))

(* Body tags: anything except the framing tags 8, 9, 10 and 35. *)
let body_tag = Gen.map (fun tag -> if tag = Tag.msg_type then tag + 1 else tag) (Gen.int_range 11 9999)
let body_fields = Gen.(list_size (int_range 0 25) (pair body_tag field_value))
let msg_type = Gen.(string_size ~gen:(char_range 'A' 'Z') (int_range 1 2))
let encoded_message = Gen.map2 (fun msg_type fields -> Encode.encode ~msg_type fields) msg_type body_fields

(* Noise that looks a bit like FIX, so the parser's edge cases get exercised. *)
let fix_like_noise =
  Gen.(string_size ~gen:(oneofl [ '0'; '1'; '5'; '8'; '9'; '='; '\001'; '|'; 'F'; 'I'; 'X'; '.'; '4'; 'D' ]) (int_range 0 80))

let decimal_text =
  Gen.map3
    (fun is_negative whole_digits fraction_digits ->
      let sign = if is_negative then "-" else "" in
      if fraction_digits = "" then sign ^ whole_digits else sign ^ whole_digits ^ "." ^ fraction_digits)
    Gen.bool
    Gen.(string_size ~gen:numeral (int_range 1 9))
    Gen.(string_size ~gen:numeral (int_range 0 6))

let decimal = Gen.map (fun text -> Option.get (Decimal.of_string text)) decimal_text
let print_wire = Readable.of_wire
let print_decimal = Decimal.to_string
let print_decimal_pair (left, right) = Printf.sprintf "(%s, %s)" (Decimal.to_string left) (Decimal.to_string right)

(* ---------- Parsing ---------- *)

let encode_then_parse_round_trips =
  property "encode then parse returns the same fields" Gen.(pair msg_type body_fields)
    ~print:(fun (msg_type, fields) -> print_wire (Encode.encode ~msg_type fields))
    (fun (msg_type, fields) ->
      match Message.parse (Encode.encode ~msg_type fields) with
      | Ok message ->
          message.msg_type = msg_type
          && List.map (fun (field : Field.t) -> (field.tag, field.value)) message.fields = fields
      | Error _ -> false)

(* Changing any one byte changes the checksum (or breaks the structure),
   so every single-byte corruption must be rejected. *)
let every_single_byte_corruption_is_caught =
  property "any single-byte corruption is rejected"
    Gen.(triple encoded_message nat (char_range '\000' '\255'))
    ~print:(fun (message, position, replacement) ->
      Printf.sprintf "%s, byte %d -> %C" (print_wire message) (position mod String.length message) replacement)
    (fun (message, position, replacement) ->
      let index = position mod String.length message in
      QCheck2.assume (message.[index] <> replacement);
      let corrupted = Bytes.of_string message in
      Bytes.set corrupted index replacement;
      Result.is_error (Message.parse (Bytes.to_string corrupted)))

let nothing_raises_on_garbage =
  property ~count:2000 "parse, decode and frame never raise on garbage" fix_like_noise ~print:print_wire
    (fun noise ->
      let wire = Readable.to_wire noise in
      ignore (Framer.extract wire);
      match Message.parse wire with
      | Ok message -> ignore (Decode.decode message); true
      | Error _ -> true)

let framer_survives_any_chunking =
  property "framer recovers every message however the stream is chunked"
    Gen.(pair (list_size (int_range 1 5) encoded_message) (list_size (int_range 0 8) nat))
    ~print:(fun (messages, _) -> String.concat " + " (List.map print_wire messages))
    (fun (messages, cut_seeds) ->
      let stream = String.concat "" messages in
      let stream_length = String.length stream in
      let cut_points = List.sort_uniq compare (List.map (fun seed -> seed mod (stream_length + 1)) cut_seeds) in
      let chunk_boundaries = (0 :: cut_points) @ [ stream_length ] in
      let rec chunks = function
        | start :: (stop :: _ as rest) -> String.sub stream start (stop - start) :: chunks rest
        | _ -> []
      in
      let recovered, leftover =
        List.fold_left
          (fun (recovered_so_far, buffer) chunk ->
            let { Framer.messages = found; remainder } = Framer.extract (buffer ^ chunk) in
            (recovered_so_far @ found, remainder))
          ([], "") (chunks chunk_boundaries)
      in
      recovered = messages && leftover = "")

(* Random party lists: every entry has a PartyID, the other members are optional. *)
let party_entries =
  let party_value = Gen.(string_size ~gen:(char_range 'A' 'Z') (int_range 1 8)) in
  let entry =
    Gen.map3
      (fun party_id source role ->
        let optional tag = function Some value -> [ { Field.tag; value } ] | None -> [] in
        ({ Field.tag = Tag.party_id; value = party_id } :: optional Tag.party_id_source source)
        @ optional Tag.party_role (Option.map string_of_int role))
      party_value (Gen.opt (Gen.oneofl [ "B"; "C"; "D" ])) (Gen.opt (Gen.int_range 1 99))
  in
  Gen.list_size (Gen.int_range 0 6) entry

let groups_round_trip =
  property "repeating groups survive encode then parse" party_entries
    ~print:(fun entries -> string_of_int (List.length entries) ^ " entries")
    (fun entries ->
      let group_fields = Group.to_fields Group.parties entries in
      let wire = Encode.encode ~msg_type:"D" ((55, "AAPL") :: List.map (fun (field : Field.t) -> (field.tag, field.value)) group_fields) in
      match Message.parse wire with
      | Ok message -> Group.find Group.parties message.fields = Ok entries
      | Error _ -> false)

(* ---------- Decimals ---------- *)

let decimal_prints_back_to_itself =
  property "Decimal.of_string (to_string d) = d" decimal ~print:print_decimal (fun value ->
      match Decimal.of_string (Decimal.to_string value) with
      | Some reparsed -> Decimal.equal reparsed value && Decimal.to_string reparsed = Decimal.to_string value
      | None -> false)

let decimal_addition_commutes =
  property "a + b = b + a, and (a + b) - b = a" Gen.(pair decimal decimal) ~print:print_decimal_pair
    (fun (left, right) ->
      let sum = Decimal.add left right in
      Decimal.equal sum (Decimal.add right left) && Decimal.equal (Decimal.sub sum right) left)

let decimal_division_undoes_multiplication =
  property "(a * b) / b = a" Gen.(pair decimal decimal) ~print:print_decimal_pair (fun (left, right) ->
      QCheck2.assume (not (Decimal.is_zero right));
      let scale = String.length (Decimal.to_string left) in
      (* Products of two large random values can genuinely exceed 18 digits. *)
      match Decimal.div ~scale (Decimal.mul left right) right with
      | Some quotient -> Decimal.equal quotient left
      | None -> false
      | exception Decimal.Overflow -> QCheck2.assume_fail ())

let decimal_order_matches_float_order =
  property "compare agrees with float comparison" Gen.(pair decimal decimal) ~print:print_decimal_pair
    (fun (left, right) ->
      Decimal.compare left right = Float.compare (Decimal.to_float left) (Decimal.to_float right))

let tests =
  [
    encode_then_parse_round_trips;
    every_single_byte_corruption_is_caught;
    nothing_raises_on_garbage;
    framer_survives_any_chunking;
    groups_round_trip;
    decimal_prints_back_to_itself;
    decimal_addition_commutes;
    decimal_division_undoes_multiplication;
    decimal_order_matches_float_order;
  ]
