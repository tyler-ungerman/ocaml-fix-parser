(** A structurally valid FIX message.

    Parsing checks that 8, 9 and 35 come first, 10 comes last, and that
    BodyLength and CheckSum match the bytes actually received. *)

type t = {
  begin_string : string;  (** tag 8, e.g. "FIX.4.4" *)
  body_length : int;  (** tag 9, already verified *)
  msg_type : string;  (** tag 35, e.g. "D" *)
  fields : Field.t list;  (** everything between 35 and 10, in order *)
  checksum : int;  (** tag 10, already verified *)
}

val parse : string -> (t, Errors.t) result
(** Parse one message in wire format (SOH-delimited). Use
    {!Readable.to_wire} first if your text uses '|'. *)

val find : t -> int -> string option
(** The first value for a tag, if present. *)

val find_all : t -> int -> string list
(** Every value for a tag, in order (repeated tags appear in groups). *)
