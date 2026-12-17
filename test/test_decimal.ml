open Fix_parser
open Helpers

let decimal text =
  match Decimal.of_string text with
  | Some value -> value
  | None -> Alcotest.failf "expected %S to parse as a decimal" text

let test_parse_and_print () =
  List.iter
    (fun (input, expected) -> check_decimal input expected (decimal input))
    [
      ("100", "100");
      ("187.25", "187.25");
      ("187.250", "187.250");
      ("-0.5", "-0.5");
      (".5", "0.5");
      ("0.000000000000000001", "0.000000000000000001");
      ("-0", "0");
    ]

let test_rejects_non_fix_numbers () =
  List.iter
    (fun input -> Alcotest.(check bool) input true (Decimal.of_string input = None))
    [ ""; "-"; "."; "1e3"; "nan"; "inf"; "1_000"; "+1"; "1.2.3"; "0x10"; " 1"; "1 "; "99999999999999999999" ]

let test_exact_arithmetic () =
  check_decimal "0.1 + 0.2" "0.3" (Decimal.add (decimal "0.1") (decimal "0.2"));
  check_decimal "1.5 - 2.25" "-0.75" (Decimal.sub (decimal "1.5") (decimal "2.25"));
  check_decimal "60 x 187.24" "11234.4" (Decimal.mul (decimal "60") (decimal "187.24"));
  check_decimal "normalize" "187.25" (Decimal.normalize (decimal "187.2500"))

let test_division_rounds_half_away_from_zero () =
  let divide ~scale numerator denominator =
    match Decimal.div ~scale (decimal numerator) (decimal denominator) with
    | Some quotient -> Decimal.to_string quotient
    | None -> "none"
  in
  Alcotest.(check string) "10 / 3" "3.3333" (divide ~scale:4 "10" "3");
  Alcotest.(check string) "2 / 3" "0.67" (divide ~scale:2 "2" "3");
  Alcotest.(check string) "-2 / 3" "-0.67" (divide ~scale:2 "-2" "3");
  Alcotest.(check string) "0.125 / 1" "0.13" (divide ~scale:2 "0.125" "1");
  Alcotest.(check string) "1.5 / 0.25" "6" (divide ~scale:0 "1.5" "0.25");
  Alcotest.(check string) "divide by zero" "none" (divide ~scale:2 "1" "0");
  (* Found by property testing: trailing zeros used to cause a needless overflow. *)
  Alcotest.(check string) "trailing zeros" "9.700" (divide ~scale:3 "4617200000" "476000000.000000")

let test_comparison_ignores_spelling () =
  Alcotest.(check bool) "1.50 = 1.5" true (Decimal.equal (decimal "1.50") (decimal "1.5"));
  Alcotest.(check int) "-1.5 < -1.25" (-1) (Decimal.compare (decimal "-1.5") (decimal "-1.25"));
  Alcotest.(check int) "-0.5 < 0.3" (-1) (Decimal.compare (decimal "-0.5") (decimal "0.3"));
  Alcotest.(check int) "2.01 > 2.009" 1 (Decimal.compare (decimal "2.01") (decimal "2.009"))

let test_overflow_is_reported () =
  let huge = decimal "999999999999999999" in
  Alcotest.check_raises "overflow" Decimal.Overflow (fun () -> ignore (Decimal.add huge (decimal "0.1")))

let tests =
  [
    Alcotest.test_case "parses and prints exactly" `Quick test_parse_and_print;
    Alcotest.test_case "rejects non-FIX numbers" `Quick test_rejects_non_fix_numbers;
    Alcotest.test_case "exact arithmetic" `Quick test_exact_arithmetic;
    Alcotest.test_case "division rounds half away from zero" `Quick test_division_rounds_half_away_from_zero;
    Alcotest.test_case "comparison ignores trailing zeros" `Quick test_comparison_ignores_spelling;
    Alcotest.test_case "overflow is reported, not wrapped" `Quick test_overflow_is_reported;
  ]
