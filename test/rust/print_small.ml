(* Prints the Rust of a hand-built module of {!Small_ir}: [small] or
   [nodes]. *)

let () =
  match Sys.argv with
  | [| _; "nodes" |] -> print_string (Wire_rust_next.print Small_ir.nodes)
  | _ -> print_string (Wire_rust_next.print Small_ir.small)
