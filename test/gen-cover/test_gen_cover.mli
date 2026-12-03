(** The coverage matrix of the code generators: every shape of the DSL that
    {!Wire.Codec} accepts and 3D expresses, against {!Wire_ocaml.v} and
    {!Wire_rust.v}. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the test suite. *)
