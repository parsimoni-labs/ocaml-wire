(** The members a module checks records with, each from the one walk of
    {!Lower_walk}. Internal to {!Wire_gen}. *)

val lowered : ?left:(string -> unit) -> (unit -> 'a) -> 'a option
(** [lowered ~left f] is [Some (f ())], or [None] where [f] raises
    {!Plan.Unsupported}, whose reason [left] takes. *)

type input = private { id : string; label : string; v : Ir.var; term : Ir.t }
(** The type for an input parameter of a record: the field [id] of its plan, the
    [label] its caller passes it by, the variable [v] that holds it in its
    carrier, and the [int] [term] the walks read. *)

val inputs : Target.t -> Plan.t -> input list
(** [inputs t plan] is a fresh variable for each input parameter of [plan], in
    its carrier for [t]. *)

val terms : input list -> Ir.t Plan.Smap.t
(** [terms ins] is the [int] term of each of [ins], by its id. *)

val formals : input list -> (Ir.label * Ir.var) list
(** [formals ins] is the parameters [ins] are, each labelled as [Param.input]
    names it, as every member takes the input parameters of its record. *)

val actuals : input list -> (Ir.label * Ir.t) list
(** [actuals ins] is [ins] passed on, as {!formals} takes them. *)

val call_refused : buf:Ir.var -> off:Ir.var -> input list -> Ir.t
(** [call_refused ~buf ~off ins] is the call of {!val-refused} for the record at
    [off] in [buf] of the input parameters [ins]. *)

val check' : Target.t -> Plan.t -> size:int option -> Ir.fn
(** [check' t plan ~size] is [check' buf length ~off], with [~len] where [size]
    is [None]: [off] for a record the walk accepts, [-1] otherwise. Each member
    takes each input parameter of [plan] as an [int] labelled by its id. *)

val refused :
  Target.t ->
  codec:string ->
  ?subs:Plan.sub list ->
  Plan.t ->
  size:int option ->
  min_size:int ->
  Ir.fn
(** [refused t ~codec plan ~size ~min_size] is [refused buf off], the error of
    the record at [off], of constant [size] or of variable size where [size] is
    [None], each record taking at least [min_size] bytes, written out of line.
    [subs] are the records [plan] keeps apart. *)

val validate : Target.t -> Plan.t -> size:int option -> Ir.fn
(** [validate t plan ~size] is [validate buf ~off], which calls the members
    {!val-check'} and {!val-refused} write, over the rest of [buf] for a record
    of variable size. *)

val frame_only : Plan.t -> bool
(** [frame_only plan] is [true] iff only its frame refuses a record of [plan].
*)

val check :
  Target.t ->
  Plan.t ->
  codec:string ->
  min_size:int ->
  size:int option ->
  stop:bool ->
  Ir.fn
(** [check t plan ~codec ~min_size ~size ~stop] is [check buf ~off], the view of
    type [t], which holds the end of [buf] where [stop], or the error: one test
    for a record of constant size only its frame refuses, otherwise a call to
    the member {!val-check'} writes, then to the one {!val-refused} writes. A
    record of variable size where windows are not slices is checked in a window,
    [check ?len buf ~off], whose end its view holds where [stop]; its error on a
    window is [validate]'s on the window's bytes ([Errors.window]), [min_size]
    bytes expected where [buf] does not hold it. *)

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
    buffer of a given length, on a target whose walk calls [f] at each leaf
    ({!Target.fused}). *)
