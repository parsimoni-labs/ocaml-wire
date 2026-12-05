(** The plan written as code: every member of a module, every measured decision
    (cuts, joins, shared words, the loops' unrolling and read-ahead), made once
    for every language from what its {!Target.t} offers. Internal to
    {!Wire_gen}. *)

val modl : Target.t -> Decl.t -> Ir.modl
(** [modl target d] is every member of the module [d] declares, for [target]. *)

val lowered : Target.t -> Decl.t -> Ir.modl * (string * string) list
(** [lowered target d] is [modl target d] and the members it leaves out, each
    with the reason: a member by its name, the records' types and members as
    [records]. *)

(** What a walk answers: the offset or a negative [int] ([check']), the codec's
    error, the record, a fold's outputs, or where a view's field lies. *)
type mode =
  | Check
  | Refused
  | Decode
  | Fold of Plan.output list
  | Place of Lower_walk.target

val walk : Target.t -> Plan.t -> mode -> Ir.t
(** [walk target p mode] is the one walk of [p] that writes every checking
    function, in [mode]. *)

val size : Ir.t -> int
(** [size e] is the measure a cut is taken on, in place of the characters of
    text the OCaml emitter counts today. *)

val close : Ir.modl -> Ir.modl * (string * string) list
(** [close m] is [m] without the functions that call one it does not hold, and
    those that call them in turn, and each function left out with the first
    callee it lacks. *)
