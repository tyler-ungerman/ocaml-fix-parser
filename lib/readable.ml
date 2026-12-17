(* Logs and docs usually show FIX with '|' in place of the invisible SOH byte.
   Checksums are always computed over the real SOH bytes, so convert first. *)

let to_wire readable_text = String.map (fun c -> if c = '|' then Field.soh else c) readable_text

let of_wire wire_text = String.map (fun c -> if c = Field.soh then '|' else c) wire_text
