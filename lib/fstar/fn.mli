(** A function of the code tree as F*. *)

module Ir = Wire_gen.Ir

val body : Code.env -> Ir.fn -> string
(** [body env f] is the body of [f] as F*, its parameters bound by
    {!Code.binders}: of a function that {!Code.writes}, the buffer it leaves. *)

val print_fn : ox:bool -> Code.scope -> Ir.fn -> string
(** [print_fn ~ox sc f] is [f] as F*. A function that writes its buffer answers
    the bytes it leaves; one that may raise Invalid_argument is [Pure] and
    requires [<f>_pre], printed before it. One that calls a loop with a visitor
    that stops takes the predicate [stopped] first, and requires its laws. *)

val callees : Ir.fn -> string list
(** [callees f] is the functions [f] calls, by name. *)
