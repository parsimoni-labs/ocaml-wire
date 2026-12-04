(** The code tree. *)

val suite : string * unit Alcotest.test_case list
(** Variables are fresh; the checks raise until they are written. *)
