open Fix_parser
open Helpers

let first = build ~msg_type:"0" []
let second = build ~msg_type:"D" [ (11, "ORD-1"); (55, "AAPL"); (54, "1"); (38, "100"); (40, "1") ]

let check_extraction ~messages ~remainder buffer =
  let result = Framer.extract buffer in
  Alcotest.(check (list string)) "messages" messages result.messages;
  Alcotest.(check string) "remainder" remainder result.remainder

let test_two_whole_messages () = check_extraction ~messages:[ first; second ] ~remainder:"" (first ^ second)

let test_split_message () =
  let cut_point = String.length second / 2 in
  let partial = String.sub second 0 cut_point in
  check_extraction ~messages:[ first ] ~remainder:partial (first ^ partial);
  (* The next read completes it. *)
  let rest = String.sub second cut_point (String.length second - cut_point) in
  check_extraction ~messages:[ second ] ~remainder:"" (partial ^ rest)

let test_every_split_point () =
  (* Feed the stream in two reads, cut at every possible byte. *)
  let stream = first ^ second in
  for cut_point = 0 to String.length stream do
    let first_read = Framer.extract (String.sub stream 0 cut_point) in
    let second_read =
      Framer.extract (first_read.remainder ^ String.sub stream cut_point (String.length stream - cut_point))
    in
    Alcotest.(check (list string))
      (Printf.sprintf "cut at %d" cut_point)
      [ first; second ]
      (first_read.messages @ second_read.messages)
  done

let test_skips_leading_noise () = check_extraction ~messages:[ first ] ~remainder:"" ("garbage" ^ first)

let test_resyncs_after_corrupt_length () =
  check_extraction ~messages:[ first ] ~remainder:"" (Readable.to_wire "8=FIX.4.4|9=x|" ^ first)

let test_ignores_8_equals_inside_noise () =
  (* "38=100" contains "8=", which must not be mistaken for a message start. *)
  check_extraction ~messages:[ first ] ~remainder:"" (Readable.to_wire "38=100|" ^ first)

let test_rejects_start_without_body_length () =
  check_extraction ~messages:[ first ] ~remainder:"" (Readable.to_wire "8=FIX.4.4|35=0|" ^ first)

let tests =
  [
    Alcotest.test_case "two whole messages" `Quick test_two_whole_messages;
    Alcotest.test_case "message split across reads" `Quick test_split_message;
    Alcotest.test_case "every possible split point" `Quick test_every_split_point;
    Alcotest.test_case "skips bytes before a message" `Quick test_skips_leading_noise;
    Alcotest.test_case "resyncs after a corrupt BodyLength" `Quick test_resyncs_after_corrupt_length;
    Alcotest.test_case "ignores '8=' inside other fields" `Quick test_ignores_8_equals_inside_noise;
    Alcotest.test_case "needs 9= right after 8=" `Quick test_rejects_start_without_body_length;
  ]
