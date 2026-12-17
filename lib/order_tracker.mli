(** Rebuild every order's life from a stream of messages, and flag anything
    that doesn't add up.

    Feed it decoded messages in the order they were sent or received. It
    follows orders through replaces and cancels (which change the ClOrdID),
    keeps its own running total of fills from LastQty/LastPx, and checks the
    broker's numbers against it. *)

type order = {
  original_cl_ord_id : string;  (** the ClOrdID the order was created with *)
  current_cl_ord_id : string;  (** changes when a replace is accepted *)
  symbol : string;
  side : Decode.side;
  order_qty : Decimal.t;
  price : Decimal.t option;
  status : Decode.order_status;
  cum_qty : Decimal.t;  (** as reported by the broker *)
  leaves_qty : Decimal.t;  (** as reported by the broker *)
  avg_px : Decimal.t;  (** as reported by the broker *)
  fill_count : int;
  filled_qty : Decimal.t;  (** our own total of every LastQty *)
  filled_notional : Decimal.t;  (** our own total of every LastQty x LastPx *)
}

type problem =
  | Unknown_order of string  (** a report or request for a ClOrdID never seen *)
  | Duplicate_cl_ord_id of string
  | Overfill of { cum_qty : Decimal.t; order_qty : Decimal.t }
  | Fill_after_close of Decode.order_status  (** a fill on a filled, cancelled or rejected order *)
  | Cum_qty_mismatch of { reported : Decimal.t; computed : Decimal.t }
  | Avg_px_mismatch of { reported : Decimal.t; computed : Decimal.t }
  | Quantities_dont_add_up of { cum_qty : Decimal.t; leaves_qty : Decimal.t; order_qty : Decimal.t }

type issue = {
  sender_comp_id : string;  (** who sent the message that revealed the problem... *)
  msg_seq_num : int;  (** ...and its sequence number *)
  cl_ord_id : string;
  problem : problem;
}

type t

val empty : t

val apply : t -> Decode.t -> t
(** Process one message. Messages that aren't about orders are ignored.
    Raises {!Decimal.Overflow} only for quantities or prices beyond 18 digits. *)

val of_messages : Decode.t list -> t

val orders : t -> order list
(** Every order seen, in the order they were created. *)

val issues : t -> issue list
(** Every problem found, oldest first. *)

val is_closed : Decode.order_status -> bool
(** Filled, cancelled or rejected: nothing more should happen to the order. *)

val problem_to_string : problem -> string
