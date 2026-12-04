(** The F* proof printed from code trees built by hand. *)

val suite : string * unit Alcotest.test_case list
(** The layout of the proof's files, the guards, the facts, the members and the
    refusals of the trees of {!Trees}. *)
