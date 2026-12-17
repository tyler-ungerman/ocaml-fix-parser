(* The FIX checksum: the sum of every byte before "10=", modulo 256. *)

let compute ~length text =
  let total = ref 0 in
  for index = 0 to length - 1 do
    total := !total + Char.code text.[index]
  done;
  !total mod 256

(* Checksums are always written as exactly three digits, e.g. "007". *)
let to_string checksum_value = Printf.sprintf "%03d" checksum_value
