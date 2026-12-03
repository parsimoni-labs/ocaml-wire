(** The fold of a generated module over a union: the case of each record of a
    stream framed back to back, against [View.iter], and the unions a fold
    refuses to hand. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the fold-of-a-union test suite. *)
