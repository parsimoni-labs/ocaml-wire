(** The loops over the records of a buffer that a module's folds and reductions
    run, as code trees. Internal to {!Wire_gen}. *)

(** {1 What a walk hands [f]} *)

(** What a walk does with a record it accepts. *)
type call =
  | Visit  (** [f acc ~fields]: the caller's [f], or a reduction's step. *)
  | Run of { state : Ir.ty; run : Ir.var -> (Ir.label * Ir.t) list -> Ir.t }
      (** A reduction's step in place, where no closure holds it
          ({!Target.inlines_closures}): [f] is the state, of type [state], and
          [run f fields] updates it. *)

type consumer = {
  name : string;  (** The fold's or the reduction's name. *)
  step : string;  (** The name of its walks, {!Parts.step_of}. *)
  plan : Plan.t;
  selected : Plan.output list;  (** The outputs its walk binds. *)
  params : (Ir.label * Ir.ty) list;  (** What [f] takes after [acc]. *)
  args : Lower_check.shared list -> Lower_walk.w -> (Ir.label * Ir.t) list;
      (** Those values, where the walk accepts, of the views bound there. *)
  fold : bool;
      (** A fold, whose steps {!Lower_check.fold_steps} writes, rather than a
          reduction. *)
  views : Lower_check.shared list;  (** The views it hands out again. *)
  call : call;
}
(** The consumer of a walk: a fold, or a reduction. *)

val of_fold :
  Target.t ->
  maps:(string * string) list ->
  Plan.t ->
  Parts.resolved ->
  consumer
(** [of_fold t ~maps plan f] is the consumer of the fold [f]: [f] takes the
    values of its fields as {!Lower_check.arg} hands them. *)

val of_reduce :
  Target.t ->
  Plan.t ->
  Parts.reduce * (string * (Plan.field * Plan.output)) list ->
  consumer
(** [of_reduce t plan (r, fields)] is the consumer of the reduction [r]: [f]
    takes the [int] of each field it reads, labelled by the field's label, or,
    where [t] does not inline a closure passed to a walk, is the state the walk
    updates in place. *)

val fty : consumer -> Ir.ty
(** [fty c] is the type of the [f] of [c]: from and to its accumulator, or its
    state. *)

val record :
  ?ahead:(string * Ir.t) list ->
  ?origin:Ir.var * Ir.t ->
  Target.t ->
  consumer ->
  win:Ir.var ->
  limit:Ir.t ->
  known:int ->
  fail:Ir.t ->
  accept:(Lower_walk.w -> Lower_walk.pos -> Ir.t) ->
  Ir.t * string list
(** [record t c ~win ~limit ~known ~fail ~accept] is the walk of the record of
    [c] in [win], [limit] bytes long of which [known] lie in the buffer:
    [accept w p] where it accepts, [fail] where it does not, and the fields of
    [ahead] given their values. [origin] is the buffer [win] lies in and where
    [win] starts in it ({!Lower_walk.run}). *)

val map : (Ir.t -> Ir.t) -> Ir.t -> Ir.t
(** [map f e] is [e] with each of its children through [f]. *)

val window_error_at : Ir.var -> Ir.t -> Ir.t -> Ir.t
(** [window_error_at buf at len] is the call of [window_error] on the [len]
    bytes at [at] of [buf]. *)

(** {1 The items} *)

val items :
  left:(string -> string -> unit) -> Target.t -> Decl.t -> Ir.item list
(** [items ~left target d] is, on a target with a fused walk, for each fold and
    reduction [d] declares whose walk {!Lower_walk} covers, its walks
    [<step>_frames] (over slots, unrolled four times, the fields that choose an
    optional field read ahead), [<step>_index] (over an index, pipelined one
    frame deep) and [<step>_back] (records of a constant size back to back) or
    [<step>_seq] (of variable size); a reduction's [<step>] and [<step>_within]
    too; then [window_error], [window_ok], [slot_error] and [frame_error], the
    errors a fold reports; then each fold and its iter ([<name>] and
    [<name>_iter]). [left name why] is called for each fold or reduction left
    out. It is [[]] on Rust, whose loops are {!Lower_loops_rust}'s. *)
