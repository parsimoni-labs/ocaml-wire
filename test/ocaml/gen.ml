(* The modules under test, {!Ocaml_modules.all}, as {!Wire_ocaml.main} reads
   its command line: one dune rule writes each. *)

let () = Wire_ocaml.main Ocaml_modules.all
