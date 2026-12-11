(** The walks over a code tree that {!Print_rust} makes: its subterms, and the
    joins whose value is the function's. *)

module Ir = Wire_gen.Ir

val error_terms : Ir.error -> Ir.t list
(** [error_terms e] are the terms of the error [e]. *)

val children : Ir.t -> Ir.t list
(** [children e] are the subterms of [e]. *)

val iter : (Ir.t -> unit) -> Ir.t -> unit
(** [iter f e] calls [f] on [e] and on each of its subterms, outermost first. *)

val exists : (Ir.t -> bool) -> Ir.t -> bool
(** [exists p e] is [true] where [p] holds of [e] or of one of its subterms. *)

val results :
  string ->
  jump:(Ir.t list -> Ir.t) ->
  exit:(Ir.t -> Ir.t) ->
  Ir.t ->
  Ir.t option
(** [results j ~jump ~exit e] is [e] with each jump to the join [j] answering
    [jump] of its arguments and each other exit [exit] of its value, where every
    jump to [j] is an exit of [e]; a jump to a join [e] binds stays. It is
    [None] where [e] does not jump to [j] or jumps to it from elsewhere. *)

val tail_joins : Ir.t -> (string, unit) Hashtbl.t
(** [tail_joins e] are the joins of [e] whose value is [e]'s: the code after one
    is the last [e] runs. *)
