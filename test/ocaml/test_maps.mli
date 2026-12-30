(** Tests for the maps {!Wire_ocaml.make} reads with no [~maps]: [bit],
    [lookup], [variants] and the maps it reads as their value on the wire. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the test suite. *)
