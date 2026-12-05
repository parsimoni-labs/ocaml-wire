(** The F* a module is proved in and the OCaml it runs, printed from one code
    tree. *)

val suite : string * unit Alcotest.test_case list
(** The module of each codec of the corpus, for each target, printed from the
    tree its [Wire_gen.t] lowers to. *)
