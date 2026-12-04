(** The members a module checks records with, each from the one walk of
    {!Lower_walk}. Internal to {!Wire_gen}. *)

val lowered : ?left:(string -> unit) -> (unit -> 'a) -> 'a option
(** [lowered ~left f] is [Some (f ())], or [None] where [f] raises
    {!Plan.Unsupported}, whose reason [left] takes. *)

val check' : Target.t -> Plan.t -> size:int option -> Ir.fn
(** [check' t plan ~size] is [check' buf length ~off], with [~len] where [size]
    is [None]: [off] for a record the walk accepts, [-1] otherwise. Each member
    takes each input parameter of [plan] as an [int] labelled by its id. *)

val refused : Target.t -> codec:string -> Plan.t -> size:int -> Ir.fn
(** [refused t ~codec plan ~size] is [refused buf off], the error of the record
    of constant [size] at [off], written out of line. *)

val validate : Target.t -> Plan.t -> Ir.fn
(** [validate t plan] is [validate buf ~off], which calls the members
    {!val-check'} and {!val-refused} write. *)

val frame_only : Plan.t -> bool
(** [frame_only plan] is [true] iff only its frame refuses a record of [plan].
*)

val check : Target.t -> Plan.t -> size:int -> Ir.fn
(** [check t plan ~size] is [check buf ~off], the view of type [t] or the error:
    one test for a record only its frame refuses, otherwise a call to the member
    {!val-check'} writes, then to the one {!val-refused} writes. *)

val decode : Target.t -> Plan.t -> size:int -> Ir.fn
(** [decode t plan ~size] is [decode buf ~off], the value of type [record] or
    the error. *)

val arg : Target.t -> Lower_walk.w -> Parts.arg -> Ir.label * Ir.t
(** [arg t w a] is what a fold's [f] takes for [a] where the walk [w] accepts.
    Raises {!Plan.Unsupported} for the case of a union. *)

val arg_ty : Target.t -> Parts.arg -> Ir.label * Ir.ty
(** [arg_ty t a] is the type of [f]'s argument for [a]. *)

val fold_steps : Target.t -> Plan.t -> Parts.resolved -> Ir.fn list
(** [fold_steps t plan f] is the step of the fold [f] and the same step within a
    buffer of a given length. *)
