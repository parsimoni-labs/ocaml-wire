(** The loops over the records of a buffer that a module's folds and reductions
    run on Rust, as code trees. Internal to {!Wire_gen}. *)

val items :
  left:(string -> string -> unit) -> Target.t -> Decl.t -> Ir.item list
(** [items ~left target d] is, on a target whose walk answers its outputs
    (Rust), for each fold and reduction [d] declares whose walk {!Lower_walk}
    covers, [<name>_frame], which checks the record at the start of a frame and
    answers the values its [f] takes, with the bytes a fold's record takes;
    [end_at] for the records of a reduction of variable size back to back;
    [window_error], the error a refused record reports; then each fold's
    [<name>] and {!Parts.for_each_of}, over [Records]: the slots through
    [chunks_exact], the frames of an index through [zip], the records back to
    back. [left name why] is called for each fold or reduction left out. It is
    [[]] on a target with a fused walk. *)
