(** Fuzz tests for parameterised descriptions. *)

val suite : string * Alcobar.test_case list
(** [suite] validates registry codecs that bind a {!Wire.Param.env}. *)
