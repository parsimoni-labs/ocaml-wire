(** The declaration of a generated module. *)

val suite : string * unit Alcotest.test_case list
(** [Wire_gen.v] declares what [Wire_ocaml.v] generates and refuses what it
    refuses, with the same reason. *)
