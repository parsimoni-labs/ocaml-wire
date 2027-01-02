(** The modules of a proof and the walks they are of: what the proofs of the
    step walk, of the walk of a frame and of the other members share. Internal
    to {!Wire_fstar}. *)

module Ir = Wire_gen.Ir

(** The target a module is lowered for: the stock compiler, or OxCaml. *)
type kind = Stock | Ox

val step_name : kind -> string
(** [step_name k] is the module that holds the functions of the scanner. *)

val step_proof_name : kind -> string
(** [step_proof_name k] is the module of the theorems of the step walk. *)

val scanner_name : kind -> string
(** [scanner_name k] names the scanner in a module's header. *)

val frame_name : kind -> string
(** [frame_name k] is the module of the theorem of the walk of a frame. *)

val back_name : kind -> string
(** [back_name k] is the module of the theorem of the walk of a record back to
    back. *)

val fold_name : kind -> string
(** [fold_name k] is the module checked after the checks' theorems. *)

val exit_name : kind -> string
(** [exit_name k] is the module of the loops with a visitor that stops, checked
    last. *)

val header : Format.formatter -> codec:string -> m:string -> string -> unit
(** [header ppf ~codec ~m what] prints the first lines of the module [m] of
    [codec], which holds [what]. *)

val fns_of : Ir.modl -> Ir.fn list
(** [fns_of m] is the functions of [m], those of its submodules left out. *)

val fn_named : Ir.modl -> string -> Ir.fn option
(** [fn_named m name] is the function [name] of [m]. *)

val fold_of : Ir.modl -> (Ir.fn option * Ir.fn) option
(** [fold_of m] is the fold with a visitor of [m], where the module holds it,
    and its walk of a window, [<fold>_within]. *)

val fold_app : ox:bool -> Ir.fn option * Ir.fn -> string -> string
(** [fold_app ~ox fw b] is the fold [fw] applied to the buffer [b] at offset 0,
    over its whole length. *)

val fold_lemma : ox:bool -> Ir.fn option * Ir.fn -> string -> string
(** [fold_lemma ~ox fw b] is the theorem of {!fold_app}, applied alike. *)

val ends_with : suffix:string -> string -> bool
(** [ends_with ~suffix s] is whether [s] ends with [suffix]. *)

val frame_walk : Ir.modl -> Ir.fn option
(** [frame_walk m] is the walk of a frame the loops of [m] call. *)

val param_names : Ir.fn -> string list
(** [param_names f] is the parameters of [f] a theorem quantifies over: all but
    the visitor's. *)

val length_of : ox:bool -> string -> string
(** [length_of ~ox buf] is the length of [buf] as a walk holds it. *)

val opens : codec:string -> runtime:bool -> string -> string
(** [opens ~codec ~runtime walk] opens the module [walk] of [codec] and names
    the modules a proof of it reads, [WireGen.Runtime] among them when
    [runtime]. *)

val called : Code.scope -> Ir.fn -> Ir.fn list
(** [called sc f] is the functions of [sc] that [f] calls, itself or through
    them, each after those it calls. *)
