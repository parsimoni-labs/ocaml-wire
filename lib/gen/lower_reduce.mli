(** The reductions a module declares and the SIMD lanes of its records, as code
    trees. Internal to {!Wire_gen}. *)

val items : Target.t -> Decl.t -> Ir.item list
(** [items target d] is a function for each reduction [d] declares, the
    {!Wire.View.reduce} of its codec: on a target with a fused walk, over the
    walks of the fold named after the reduction ([<name>_step_back], [_seq],
    [_frames] and [_index]), with [~simd] on a target with lanes sixteen records
    at a time in 8-bit lanes or four in 32-bit lanes where the ranges allow; on
    Rust, a loop over the records calling [<name>_frame]. With [~simd] on a
    target with lanes, a record of 4 bytes whose fields each sit in one byte
    also gets the submodule [X4], four records in the lanes of a register. *)
