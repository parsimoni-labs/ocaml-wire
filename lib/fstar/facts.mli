(** What each value a walk binds holds in bytes of the buffer, read off its
    tree, as a lemma of the proof module that unfolds the walk. Internal to
    {!Wire_fstar}. *)

module Ir = Wire_gen.Ir

type fact
(** What one value holds: a load is the bytes it reads ([be]), a shift or a mask
    of a load the bytes or the bits ([P.bits64]) it keeps. *)

val call_args : Ir.fn -> (Ir.label * Ir.t) list -> (Ir.var * Ir.t) list
(** [call_args callee args] is each parameter of [callee] with its argument in a
    call of [args]. *)

val pp_facts : fact list Fmt.t
(** [pp_facts] prints each fact as a lemma Z3 proves on its own, for every
    position of the windows it reads, applied where the value occurs. *)

val fn_facts : ox:bool -> Code.scope -> Ir.fn -> fact list
(** [fn_facts ~ox sc f] is the facts of the values the body of [f] binds, and of
    those the functions it calls bind, its parameters bound as F* binds them,
    sorted and without duplicates. *)
