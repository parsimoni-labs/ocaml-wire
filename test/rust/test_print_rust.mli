(** Tests of the Rust {!Wire_rust_next.print} writes of code trees built by
    hand: one per node, and the idioms of today's generator. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the test suite. *)
