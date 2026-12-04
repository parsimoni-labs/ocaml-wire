(** The plan of a codec. *)

val suite : string * unit Alcotest.test_case list
(** The plan raises until it is written; a sum counts its terms. *)
