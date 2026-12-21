(** The reductions a module declares and the SIMD lanes of its records, as code
    trees. Internal to {!Wire_gen}. *)

val step :
  Target.t ->
  Parts.reduce ->
  (string * (Plan.field * Plan.output)) list ->
  Ir.ty * (Ir.var -> (Ir.label * Ir.t) list -> Ir.t)
(** [step target red fields] is, for a target that does not inline a closure
    passed to a walk ({!Target.inlines_closures}), the type of the state the
    walks of [red] take as [f], and [run f args], what one record they accept
    does to that state given the fields [fields] read, labelled as in [args]. *)

val folds : Parts.reduce -> bool
(** [folds red] is [true] iff [red] holds a {!Wire.Reduce.fold}, whose value
    needs a 63-bit [int]. *)

val items : Target.t -> Decl.t -> Ir.item list
(** [items target d] is a function for each reduction [d] declares, the
    {!Wire.View.reduce} of its codec: on a target with a fused walk, over the
    walks of the fold named after the reduction ([<name>_step_back], [_seq],
    [_frames] and [_index]), with [~simd] on a target with lanes sixteen records
    at a time in 8-bit lanes or four in 32-bit lanes where the ranges allow; on
    Rust, a loop over the records calling [<name>_frame]. With [~simd] on a
    target with lanes, a record of 4 bytes whose fields each sit in one byte
    also gets the submodule [X4], four records in the lanes of a register. *)
