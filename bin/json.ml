(* Just enough JSON to print results, without pulling in a dependency. *)

type t = String of string | Int of int | Bool of bool | Null | List of t list | Object of (string * t) list

let escape text =
  let buffer = Buffer.create (String.length text + 2) in
  String.iter
    (fun character ->
      match character with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
          Buffer.add_string buffer (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.contents buffer

let rec to_string = function
  | String text -> "\"" ^ escape text ^ "\""
  | Int number -> string_of_int number
  | Bool flag -> string_of_bool flag
  | Null -> "null"
  | List items -> "[" ^ String.concat "," (List.map to_string items) ^ "]"
  | Object members ->
      let member (key, value) = to_string (String key) ^ ":" ^ to_string value in
      "{" ^ String.concat "," (List.map member members) ^ "}"

let optional to_json = function Some value -> to_json value | None -> Null
