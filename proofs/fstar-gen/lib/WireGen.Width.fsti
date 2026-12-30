module WireGen.Width

(* The width of OCaml's [int] where a generated module is loaded
   ([Sys.int_size]): 63 bits on a 64-bit host, 31 on a 32-bit one and under
   wasm_of_ocaml, 32 under js_of_ocaml. It is declared and never defined, so
   what is proved of it holds at each of the three. *)

val int_size : n:pos{n == 31 \/ n == 32 \/ n == 63}
