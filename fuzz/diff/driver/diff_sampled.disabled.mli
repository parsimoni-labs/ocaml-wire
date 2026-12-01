(** The EverParse C validators of the sampled shapes the OCaml scanner takes,
    when built with [BUILD_EVERPARSE=1]. A library apart from {!Diff_driver}, so
    a lane that compares only the structured cases, as the Hardcaml ones do,
    never waits for EverParse to verify these. *)

val enabled : bool
(** [enabled] is [true] when the validators are linked. *)

val oracle : string -> Diff_codecs.c_oracle option
(** [oracle label] is the validator of the sampled shape [label] when the
    validators are built. Fails when they are but [label] has none. *)
