(** The interpreted form driven as every generated form is
    ({!Diff_backend.Make}): every property on {!Wire.Codec} and {!Wire.View}
    alone, against itself. *)

module Fuzz = Diff_backend.Make (Diff_backend.Reference)

let () = Fuzz.run ()
