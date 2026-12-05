(** The modules test/ocaml generates, which its generator writes and
    fuzz/diff/fstar checks for every language. *)

val all : Wire_ocaml.t list
(** [all] is every module under test, in the order the generator lists them. *)
