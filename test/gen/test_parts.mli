(** The parts of a generated module. *)

val suite : string * unit Alcotest.test_case list
(** [Wire_gen.Parts.make] keeps each part a codec has, and the reason of each it
    has not. *)
