(* value = units / 10^scale *)
type t = { units : int; scale : int }

exception Overflow

let max_scale = 18

(* ---------- Overflow-checked integer arithmetic ---------- *)

let checked_add left right =
  let sum = left + right in
  (* Overflow happened if both inputs share a sign and the sum does not. *)
  if (left >= 0) = (right >= 0) && (sum >= 0) <> (left >= 0) then raise Overflow else sum

let checked_mul left right =
  if left = 0 || right = 0 then 0
  else
    let product = left * right in
    if product / right <> left || (left = -1 && right = min_int) || (right = -1 && left = min_int) then
      raise Overflow
    else product

(* 10^0 .. 10^18, all of which fit in OCaml's 63-bit int. *)
let powers_of_ten =
  let table = Array.make (max_scale + 1) 1 in
  for exponent = 1 to max_scale do
    table.(exponent) <- table.(exponent - 1) * 10
  done;
  table

let pow10 exponent = if exponent < 0 || exponent > max_scale then raise Overflow else powers_of_ten.(exponent)

(* ---------- Construction and printing ---------- *)

let zero = { units = 0; scale = 0 }
let of_int whole_number = { units = whole_number; scale = 0 }

let of_string text =
  let length = String.length text in
  let is_negative = length > 0 && text.[0] = '-' in
  let digits_start = if is_negative then 1 else 0 in
  (* Walk the characters once, accumulating units and counting decimal places. *)
  let rec scan index units scale seen_point seen_digit =
    if index = length then if seen_digit then Some (units, scale) else None
    else
      match text.[index] with
      | '0' .. '9' as digit -> (
          let digit_value = Char.code digit - Char.code '0' in
          match checked_add (checked_mul units 10) digit_value with
          | new_units ->
              let new_scale = if seen_point then scale + 1 else scale in
              if new_scale > max_scale then None else scan (index + 1) new_units new_scale seen_point true
          | exception Overflow -> None)
      | '.' when not seen_point -> scan (index + 1) units scale true seen_digit
      | _ -> None
  in
  match scan digits_start 0 0 false false with
  | Some (units, scale) -> Some { units = (if is_negative then -units else units); scale }
  | None -> None

let to_string { units; scale } =
  let digits = string_of_int (abs units) in
  let sign = if units < 0 then "-" else "" in
  if scale = 0 then sign ^ digits
  else
    (* Pad with leading zeros so there is at least one digit before the point. *)
    let padded = String.make (max 0 (scale + 1 - String.length digits)) '0' ^ digits in
    let point_index = String.length padded - scale in
    Printf.sprintf "%s%s.%s" sign (String.sub padded 0 point_index) (String.sub padded point_index scale)

let scale decimal = decimal.scale

let normalize decimal =
  let rec strip units scale =
    if scale > 0 && units mod 10 = 0 then strip (units / 10) (scale - 1) else { units; scale }
  in
  strip decimal.units decimal.scale

(* ---------- Comparison ---------- *)

(* Rewrite a value at a larger scale: 1.5 at scale 3 is 1500 units. *)
let rescale ~target_scale { units; scale } = checked_mul units (pow10 (target_scale - scale))

let compare left right =
  (* Compare whole parts first, then fractional parts at a common scale.
     This never overflows, unlike rescaling the whole numbers. *)
  let whole decimal = decimal.units / pow10 decimal.scale in
  let fraction decimal = decimal.units mod pow10 decimal.scale in
  let sign decimal = Stdlib.compare decimal.units 0 in
  if sign left <> sign right then Stdlib.compare (sign left) (sign right)
  else
    match Stdlib.compare (whole left) (whole right) with
    | 0 ->
        let common_scale = max left.scale right.scale in
        let aligned_fraction decimal = fraction decimal * pow10 (common_scale - decimal.scale) in
        Stdlib.compare (aligned_fraction left) (aligned_fraction right)
    | different -> different

let equal left right = compare left right = 0
let is_zero decimal = decimal.units = 0
let is_negative decimal = decimal.units < 0

(* ---------- Arithmetic ---------- *)

let add left right =
  let common_scale = max left.scale right.scale in
  let left_units = rescale ~target_scale:common_scale left in
  let right_units = rescale ~target_scale:common_scale right in
  { units = checked_add left_units right_units; scale = common_scale }

let sub left right = add left { right with units = -right.units }

let mul left right =
  let product = { units = checked_mul left.units right.units; scale = left.scale + right.scale } in
  let normalized = normalize product in
  if normalized.scale > max_scale then raise Overflow else normalized

(* Integer division rounded half away from zero. *)
let divide_rounded numerator denominator =
  let quotient = numerator / denominator and remainder = numerator mod denominator in
  if 2 * abs remainder >= abs denominator then
    if (numerator < 0) <> (denominator < 0) then quotient - 1 else quotient + 1
  else quotient

let div ~scale numerator denominator =
  if is_zero denominator then None
  else if scale < 0 || scale > max_scale then raise Overflow
  else
    (* Dropping trailing zeros first keeps the rescaling below as small as possible. *)
    let numerator = normalize numerator and denominator = normalize denominator in
    (* result_units / 10^scale = (n / 10^ns) / (d / 10^ds)
       so result_units = n * 10^(scale + ds - ns) / d *)
    let exponent = scale + denominator.scale - numerator.scale in
    let scaled_numerator, scaled_denominator =
      if exponent >= 0 then (checked_mul numerator.units (pow10 exponent), denominator.units)
      else (numerator.units, checked_mul denominator.units (pow10 (-exponent)))
    in
    Some { units = divide_rounded scaled_numerator scaled_denominator; scale }

let to_float { units; scale } = float units /. float (pow10 scale)
