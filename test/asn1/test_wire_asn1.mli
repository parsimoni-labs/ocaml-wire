(** {!Wire_asn1} against a stand-in for everparse-asn1: the tool lookup, the
    arguments and environment it is run with, what is copied from its output,
    and the runs it does not verify. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the Wire_asn1 test suite. *)
