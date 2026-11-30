(* Writes the 3D schema, the C validator and the dune rules of the README's
   "Verified C with EverParse" section from the codec of readme.ml. It needs
   everparse-3d.exe, so the build compiles it and does not run it. *)

open Readme

(* $MDX part-begin=main *)
let () = Wire_3d.main ~mode:`Ffi ~package:"space" [ Wire_3d.pack packet ]
(* $MDX part-end *)
