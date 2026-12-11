(** Differential fuzzer: the OCaml {!Wire_ocaml} generates from each codec of
    {!Diff_backend.codecs}, driven and compared with the codec as every other
    form is ({!Diff_backend.Make}). {!Ocaml_index} holds the module generated
    for each codec the generator accepts. *)

module Fuzz = Diff_backend.Make (Diff_backend.Ocaml (Ocaml_index))

let () = Fuzz.run ()
