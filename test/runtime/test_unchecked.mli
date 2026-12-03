(** Tests of the scans of {!Wire_runtime.Unchecked}. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the tests of [zeros] and [nul_end] against a loop over the bytes.
*)
