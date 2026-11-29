(** Fuzz tests for {!Wire.Cbor}. *)

val suite : string * Alcobar.test_case list
(** [suite] is the fuzz test suite for the deterministic CBOR codecs. *)
