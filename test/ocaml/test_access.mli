(** The loads tests: each field of the code {!Wire_ocaml} writes is read with
    the load of its width and byte order, as the target holds integers. *)

val suite : string * unit Alcotest.test_case list
(** [suite] is the loads test suite. *)
