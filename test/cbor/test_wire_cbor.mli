(** {!Wire_cbor} against a stand-in for evercddl: the tool lookup, the arguments
    it is run with, the C copied from its output, and the runs it does not
    verify or compile. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the Wire_cbor test suite. *)
