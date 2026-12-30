(* The code generated for the benchmark, for the compiler that builds this
   generator: with [--rust DIR] the Rust modules in [DIR], otherwise the OCaml
   modules {!Flow_modules.all}. *)

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

(* The fixed header codecs, each written by [g name codec]. *)
type g = { g : 'r. string -> 'r Wire.Codec.t -> unit }

let headers { g } =
  g "eth" Headers.eth;
  g "ipv4" Headers.ipv4;
  g "ipv6" Headers.ipv6;
  g "tcp" Headers.tcp;
  g "udp" Headers.udp

let () =
  match Array.to_list Sys.argv with
  | [ _; "--rust"; dir ] ->
      let rs name m =
        write (Filename.concat dir (name ^ ".rs")) (Wire_rust.to_rs m)
      in
      rs "stack_selected"
        (Wire_rust.make ~name:"stack_selected" ~folds:[ Flow_modules.checksum ]
           Packet_stack.codec);
      rs "flow"
        (Wire_rust.make ~name:"flow" ~folds:[ Flow_modules.flow ]
           Packet_stack.capture);
      headers { g = (fun name c -> rs name (Wire_rust.make ~name c)) }
  | _ -> Wire_ocaml.main Flow_modules.all
