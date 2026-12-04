(** The loops over the records of a buffer that a module's folds and reductions
    run, as code trees. Internal to {!Wire_gen}. *)

val items : Target.t -> Decl.t -> Ir.item list
(** [items target d] is, on a target with a fused walk, for each fold and
    reduction [d] declares whose walk {!Lower_walk} covers, its walks
    [<step>_frames] (over slots, unrolled four times, the fields that choose an
    optional field read ahead), [<step>_index] (over an index, pipelined one
    frame deep) and [<step>_back] (records of a constant size back to back) or
    [<step>_seq] (of variable size); a reduction's [<step>] and [<step>_within]
    too; then [window_error], [window_ok], [slot_error] and [frame_error], the
    errors a fold reports; then each fold and its iter ([<name>] and
    [<name>_iter]). It is [[]] on Rust. *)
