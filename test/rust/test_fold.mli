(** The fold tests: the fold of the module {!Wire_rust} writes hands its closure
    the fields its paths name, and refuses a path of no field. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the fold test suite. *)
