(* Counts for --stats: how many messages of each type, symbol, side and sender. *)

open Fix_parser
module String_map = Map.Make (String)

type t = {
  valid_count : int;
  invalid_count : int;
  by_type : int String_map.t;
  by_symbol : int String_map.t;
  by_side : int String_map.t;
  by_sender : int String_map.t;
}

let empty =
  {
    valid_count = 0;
    invalid_count = 0;
    by_type = String_map.empty;
    by_symbol = String_map.empty;
    by_side = String_map.empty;
    by_sender = String_map.empty;
  }

let increment key counts =
  String_map.update key (fun count -> Some (Option.value count ~default:0 + 1)) counts

let increment_optional key counts = match key with Some key -> increment key counts | None -> counts

(* The symbol and side a message is about, if it's about an order. *)
let symbol_and_side (body : Decode.body) =
  match body with
  | New_order_single { symbol; side; _ }
  | Order_cancel_request { symbol; side; _ }
  | Order_cancel_replace_request { symbol; side; _ }
  | Execution_report { symbol; side; _ } ->
      (Some symbol, Some (Decode.side_to_string side))
  | Logon _ | Heartbeat _ | Test_request _ | Resend_request _ | Reject _ | Sequence_reset _ | Logout _
  | Order_cancel_reject _ | Other _ ->
      (None, None)

let add_valid stats (decoded : Decode.t) =
  let symbol, side = symbol_and_side decoded.body in
  {
    valid_count = stats.valid_count + 1;
    invalid_count = stats.invalid_count;
    by_type = increment (Decode.message_name decoded.body) stats.by_type;
    by_symbol = increment_optional symbol stats.by_symbol;
    by_side = increment_optional side stats.by_side;
    by_sender = increment decoded.header.sender_comp_id stats.by_sender;
  }

let add_invalid stats = { stats with invalid_count = stats.invalid_count + 1 }

(* Most frequent first, ties alphabetical. *)
let sorted counts =
  String_map.bindings counts
  |> List.sort (fun (left_key, left_count) (right_key, right_count) ->
         match compare right_count left_count with 0 -> compare left_key right_key | different -> different)

let print stats =
  let print_counts label counts =
    if not (String_map.is_empty counts) then
      Printf.printf "%-11s %s\n" label
        (String.concat ", " (List.map (fun (key, count) -> Printf.sprintf "%s %d" key count) (sorted counts)))
  in
  Printf.printf "%-11s %d valid, %d invalid\n" "Messages" stats.valid_count stats.invalid_count;
  print_counts "By type" stats.by_type;
  print_counts "By symbol" stats.by_symbol;
  print_counts "By side" stats.by_side;
  print_counts "By sender" stats.by_sender

let to_json stats =
  let counts_json counts = Json.Object (List.map (fun (key, count) -> (key, Json.Int count)) (sorted counts)) in
  Json.Object
    [
      ("valid", Json.Int stats.valid_count);
      ("invalid", Json.Int stats.invalid_count);
      ("by_type", counts_json stats.by_type);
      ("by_symbol", counts_json stats.by_symbol);
      ("by_side", counts_json stats.by_side);
      ("by_sender", counts_json stats.by_sender);
    ]
