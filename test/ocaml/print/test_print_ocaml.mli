(** Expect tests of the text [Print_ocaml] writes. *)

val suite : string * unit Alcotest.test_case list
(** [suite] checks the text of hand-built code trees, for OCaml and OxCaml. *)
