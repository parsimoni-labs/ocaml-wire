(** What F* answered of the modules test/diff/gen_fstar.exe --fstar writes,
    which make's F* lane verifies under BUILD_EVERPARSE=1. *)

val run : bool
(** [run] is whether F* ran. *)

val failed : string -> string option
(** [failed m] is [None] where F* verified the module [m] ([C12.StepProof.fst]),
    or the first error it gave, or why it did not check it. *)
