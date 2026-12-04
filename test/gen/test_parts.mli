(** The parts of a generated module. *)

val suite : string * unit Alcotest.test_case list
(** [Wire_gen.Parts.v] keeps each part a codec has, and the reason of each it
    has not. *)
