(* Differential fuzzer: the F* form of the OxCaml tree of each codec, over
   the OCaml form of {!Ocaml_index}, driven as every form is
   ({!Diff_backend.Make}). F* proves only under BUILD_EVERPARSE=1: without it
   the form drives nothing, as fuzz/diff/ocaml-ox does nothing on a compiler
   that is not OxCaml. *)

module Fuzz =
  Diff_backend.Make
    (Diff_fstar.Make (Ocaml_index) (Fstar_index)
       (struct
         let ox = true
       end))

let () =
  if Diff_fstar.proved then Fuzz.run ()
  else Fmt.pr "fstar-ox: skipped, F* runs only with BUILD_EVERPARSE=1@."
