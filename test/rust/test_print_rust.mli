(** Tests of the Rust {!Wire_rust.print} writes of code trees built by hand: one
    per node, and the idioms of the generated modules. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the test suite. *)
