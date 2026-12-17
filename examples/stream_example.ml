(* Simulates a TCP connection that delivers two orders in awkward chunks,
   then frames, validates and decodes them.

   Run: dune exec examples/stream_example.exe *)

open Fix_parser

let ( let* ) = Result.bind

let header sequence_number = [ (49, "CLIENT1"); (56, "BROKER1"); (34, string_of_int sequence_number) ]

let limit_buy =
  Encode.encode ~msg_type:"D"
    (header 1 @ [ (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "2"); (44, "187.25") ])

let market_sell =
  Encode.encode ~msg_type:"D" (header 2 @ [ (11, "ORD-2"); (55, "MSFT"); (54, "2"); (38, "50"); (40, "1") ])

(* Cut the byte stream into three reads that don't line up with messages. *)
let network_reads =
  let stream = limit_buy ^ market_sell in
  let first_cut = 40 and second_cut = String.length limit_buy + 10 in
  [
    String.sub stream 0 first_cut;
    String.sub stream first_cut (second_cut - first_cut);
    String.sub stream second_cut (String.length stream - second_cut);
  ]

let describe_order wire_message =
  let* message = Message.parse wire_message in
  let* decoded = Decode.decode message in
  match decoded.body with
  | New_order_single { cl_ord_id; side; order_qty; symbol; price; _ } ->
      let price_text =
        match price with Some limit -> "at " ^ Decimal.to_string limit | None -> "at market"
      in
      Ok
        (Printf.sprintf "%s: %s %s %s %s" cl_ord_id (Decode.side_to_string side) (Decimal.to_string order_qty)
           symbol price_text)
  | other -> Ok (Decode.message_name other)

let () =
  let leftover_bytes =
    List.fold_left
      (fun buffer read ->
        let { Framer.messages; remainder } = Framer.extract (buffer ^ read) in
        Printf.printf "read %2d bytes -> %d complete message(s)\n" (String.length read) (List.length messages);
        List.iter
          (fun wire_message ->
            match describe_order wire_message with
            | Ok description -> Printf.printf "    %s\n" description
            | Error error -> Printf.printf "    invalid: %s\n" (Errors.to_string error))
          messages;
        remainder)
      "" network_reads
  in
  Printf.printf "bytes left over: %d\n" (String.length leftover_bytes)
