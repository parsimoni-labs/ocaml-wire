(** The coverage matrix of the code generators: every shape of the DSL that
    {!Wire.Codec} accepts and 3D expresses, against {!Wire_ocaml.make} and
    {!Wire_rust.make}. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the test suite. *)
