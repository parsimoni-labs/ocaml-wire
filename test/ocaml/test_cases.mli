(** The casetypes and unions of a generated module: each case's view against
    [View.get], [decode] and [encode] against the codec, the errors of a tag no
    case has against [View.check], and the default case. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the casetype and union test suite. *)
