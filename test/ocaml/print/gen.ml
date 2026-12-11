(* Prints the module [Word] for the compiler it runs on: [gen.exe ml] its
   implementation, [gen.exe mli] its interface. *)

let target =
  match Sys.ocaml_release.extra with
  | Some (_, "ox") -> Wire_gen.Target.oxcaml
  | _ -> Wire_gen.Target.ocaml

let () =
  let target =
    if Array.exists (String.equal "--oxcaml") Sys.argv then
      Wire_gen.Target.oxcaml
    else target
  in
  match Array.to_list Sys.argv with
  | _ :: "ml" :: _ -> print_string (Wire_ocaml.Print.ml target Word.modl)
  | _ :: "mli" :: _ -> print_string (Wire_ocaml.Print.mli target Word.modl)
  | _ ->
      prerr_endline "usage: gen.exe (ml | mli) [--oxcaml]";
      exit 2
