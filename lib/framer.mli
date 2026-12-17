(** Pull whole FIX messages out of a byte stream.

    TCP delivers bytes, not messages: one read can hold half a message, or
    three and a bit. Append each read to a buffer, call {!extract}, handle the
    complete messages, and keep [remainder] for the next read. *)

type extraction = {
  messages : string list;  (** complete messages, in order, still unvalidated *)
  remainder : string;  (** bytes of an incomplete message, to prepend to the next read *)
}

val extract : string -> extraction
(** A message starts at "8=FIX" followed directly by "9=", and its end is
    found from BodyLength. Bytes outside messages are skipped. Run
    {!Message.parse} on each message to validate it. *)
