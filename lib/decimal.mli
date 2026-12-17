(** Exact decimal numbers for prices and quantities.

    A value is stored as an integer number of units plus a scale, so
    [187.25] is [18725] units at scale 2. Nothing is ever rounded unless you
    ask for it with {!div}, so [0.1 + 0.2] is exactly [0.3].

    Values hold up to 18 significant digits and 18 decimal places. Arithmetic
    that would go beyond that raises {!Overflow} rather than silently wrapping. *)

type t

exception Overflow

val of_string : string -> t option
(** Parse a FIX decimal: an optional [-], digits, and an optional [.] with more
    digits, e.g. ["100"], ["-0.5"], ["187.25"], [".5"]. Rejects exponents,
    [nan], [inf], underscores and anything else [float_of_string] tolerates. *)

val to_string : t -> string
(** Prints with the scale it was written with: ["187.250"] stays ["187.250"]. *)

val of_int : int -> t
val zero : t

val scale : t -> int
(** Number of decimal places as written: 2 for ["187.25"]. *)

val normalize : t -> t
(** Drop trailing zeros after the point: [187.250] becomes [187.25]. *)

val equal : t -> t -> bool
(** Compares values, not spelling: [1.50] equals [1.5]. *)

val compare : t -> t -> int
val is_zero : t -> bool
val is_negative : t -> bool
val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t

val div : scale:int -> t -> t -> t option
(** [div ~scale a b] is [a / b] rounded half away from zero to [scale]
    decimal places, or [None] when [b] is zero. *)

val to_float : t -> float
(** For display or statistics only; the conversion may lose precision. *)
