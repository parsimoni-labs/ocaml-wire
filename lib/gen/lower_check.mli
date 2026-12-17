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

val windowed : Target.t -> size:int option -> bool
(** [windowed t ~size] is [true] iff the members of a record of [size] take a
    window of their buffer: of variable size, where windows are not slices. *)

val call_refused :
  Target.t ->
  size:int option ->
  buf:Ir.var ->
  off:Ir.t ->
  ?len:Ir.t ->
  input list ->
  Ir.t
(** [call_refused t ~size ~buf ~off ~len ins] is the call of {!val-refused} for
    the record at [off] in [buf] of the input parameters [ins], in the [len]
    bytes there where {!windowed} (defaults to the rest of [buf]). *)

val in_slice :
  Target.t ->
  min_size:int ->
  buf:Ir.var ->
  off:Ir.var ->
  len:Ir.var ->
  (Ir.var -> Ir.t) ->
  Ir.t
(** [in_slice t ~min_size ~buf ~off ~len k] is [k w], [w] the bytes of [buf] up
    to the end of the [len] bytes at [off], where windows are slices: the error
    of a record of variable size in them is that of [w], at its offset in [buf].
    Where [buf] does not hold them, it is the end of input at [off], with
    [min_size] bytes expected. *)

val check' : Target.t -> Plan.t -> size:int option -> Ir.fn
(** [check' t plan ~size] is [check' buf length ~off], with [~len] where [size]
    is [None]: [off] for a record the walk accepts, [-1] otherwise. Each member
    takes each input parameter of [plan] as an [int] labelled by its id. *)

val refused :
  Target.t ->
  codec:string ->
  ?views:Records.t ->
  Plan.t ->
  size:int option ->
  min_size:int ->
  Ir.fn * (string * Ir.fn) list
(** [refused t ~codec ~views plan ~size ~min_size] is [refused buf off], the
    error of the record at [off], of constant [size] or of variable size where
    [size] is [None], each record taking at least [min_size] bytes, written out
    of line; [refused buf off ~len] in the [len] bytes at [off] where
    {!windowed}. Where [views] keeps the records a field holds apart, it walks
    the record alone and calls, where each record it holds starts, the member
    [refused buf off room] of that record's module, returned with the name of
    the module: where that record at [off] ends in the [room] bytes after it, or
    its first error, which the caller names through its field. Otherwise, or
    where those walks are not written, it walks [plan] with each record inline.
*)

val validate : Target.t -> Plan.t -> size:int option -> min_size:int -> Ir.fn
(** [validate t plan ~size ~min_size] is [validate buf ~off], which calls the
    members {!val-check'} and {!val-refused} write, over the rest of [buf] for a
    record of variable size; where windows are slices, [validate buf off len]
    for one, over the [len] bytes at [off], the end of input with [min_size]
    bytes expected where [buf] does not hold them. Public where windows are
    slices, whose {!val-check} answers no error, hidden otherwise. *)

val frame_only : Plan.t -> bool
(** [frame_only plan] is [true] iff only its frame refuses a record of [plan].
*)

val check :
  Target.t -> Plan.t -> min_size:int -> size:int option -> stop:bool -> Ir.fn
(** [check t plan ~min_size ~size ~stop] is [check buf ~off], the view of type
    [t], which holds the end of [buf] where [stop], or the error: one test for a
    record of constant size only its frame refuses, otherwise a call to the
    member {!val-check'} writes, then to the one {!val-refused} writes. A record
    of variable size where windows are not slices is checked in a window,
    [check ?len buf ~off], whose end its view holds where [stop]; its error on a
    window is {!val-refused}'s on the window, [min_size] bytes expected where
    [buf] does not hold it. *)

val decode : Target.t -> Plan.t -> size:int -> Ir.fn
(** [decode t plan ~size] is [decode buf ~off], the value of type [record] or
    the error. *)

(** {2 The views a fold hands out again}

    On OxCaml a fold makes, once, one view for the cases of a casetype whose
    body is a record, and the constructor of each such case around it: [f] takes
    the case [local] and the walk allocates nothing per record. *)

type shared
(** The view and the constructors a fold makes for the cases of one argument of
    [f]. *)

val shared : Target.t -> Parts.resolved -> shared list
(** [shared t f] is what [f] makes for each argument of [f] it hands out again:
    none but on OxCaml. *)

val handed_modules : Target.t -> Parts.resolved list -> string list
(** [handed_modules t folds] are the modules of the views [folds] hand out
    again, whose [t] is the one type with a mutable offset. *)

val with_views : buf:Ir.var -> shared -> Ir.t -> Ir.t
(** [with_views ~buf s k] is [k] where the view and the constructors of [s] are
    made on [buf]. *)

val walk_fty : Ir.ty -> shared list -> Ir.ty
(** [walk_fty fty views] is the type of the [f] a walk takes, from the caller's
    of type [fty]: it carries [views]. *)

val walk_f : Ir.var -> shared list -> Ir.t
(** [walk_f f views] is the [f] of a walk, from the caller's [f]. *)

val apply_f :
  f:Ir.var -> shared list -> (shared list -> (Ir.label * Ir.t) list) -> Ir.t
(** [apply_f ~f views args] calls the caller's [f] in the walk's [f] on the
    arguments [args] makes of [views], bound apart at each call. *)

val arg :
  Target.t -> ?views:shared list -> Lower_walk.w -> Parts.arg -> Ir.label * Ir.t
(** [arg t ?views w a] is what a fold's [f] takes for [a] where the walk [w]
    accepts, a case of [views] the constructor made once. Raises
    {!Plan.Unsupported} for the case of a union. *)

val arg_ty :
  Target.t -> maps:(string * string) list -> Parts.arg -> Ir.label * Ir.ty
(** [arg_ty t ~maps a] is the type of [f]'s argument for [a], that of its map
    where [maps] names it. *)

val fold_steps :
  Target.t ->
  maps:(string * string) list ->
  Plan.t ->
  Parts.resolved ->
  Ir.fn list
(** [fold_steps t ~maps plan f] is the step of the fold [f] and the same step
    within a buffer of a given length, on a target whose walk calls [f] at each
    leaf ({!Target.fused}). *)
