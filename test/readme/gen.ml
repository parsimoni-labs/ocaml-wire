(* Writes space_packet.ml and space_packet.mli, the module that the README's
   "Generating a module" section calls, from the codec of readme.ml. *)

open Wire
open Readme

(* $MDX part-begin=main *)
let () =
  Wire_ocaml.(main [ make ~folds:[ Wire_gen.fold Codec.[ apid ] ] packet ])
(* $MDX part-end *)
