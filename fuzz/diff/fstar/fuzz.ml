(* The F* proofs of each codec's OCaml tree, gating the OCaml form of
   {!Ocaml_index}, driven as every form is ({!Diff_backend.Make}). Without
   BUILD_EVERPARSE=1 no proof runs and the form drives nothing. *)

module Fuzz =
  Diff_backend.Make
    (Diff_fstar.Make (Ocaml_index) (Fstar_index)
       (struct
         let ox = false
       end))

let () =
  if Diff_fstar.proved then begin
    Diff_fstar.require_proved ~ox:false;
    Fuzz.run ()
  end
  else Fmt.pr "fstar: skipped, F* runs only with BUILD_EVERPARSE=1@."
