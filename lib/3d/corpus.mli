(** The corpus of the standalone pipeline's [agree] test: inputs tagged with the
    OCaml codec's verdict, which [agree.c] checks the C validator gives too. *)

val pp : count:int -> Format.formatter -> 'a Wire.Codec.t -> unit
(** [pp ~count ppf c] prints [count] inputs of [c] as
    [<codec> <params> <hex> <verdict>] lines, [verdict] [1] when [c] accepts the
    bytes as a whole and [0] otherwise. The inputs are accepting seeds, boundary
    inputs around each constrained field's values, mutants of the seeds and
    uniform bytes. Raises [Failure] naming the codec when the inputs land on one
    side of the accept/reject boundary only. *)
