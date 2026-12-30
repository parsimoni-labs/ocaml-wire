(* {1 The module of a codec} *)

type t = { gen : Wire_gen.t; rs : string }

let print = Print_rust.rs

(* A map's functions are OCaml's, which no Rust module can call. *)
let refuse_maps c = function
  | [] -> ()
  | m :: _ ->
      Fmt.kstr
        (Wire_gen.Parts.refuse ~by:"Wire_rust"
           ~codec:(Wire.Private.Gen.to_struct c).name)
        "the map %s, whose functions are OCaml code, which a Rust module \
         cannot call"
        (Wire_gen.map_path m)

(* What [Wire_gen.make] refuses, refused with the message of [Wire_ocaml.make],
   named after this generator. *)
let declare ?name ~folds ~reduces c =
  match Wire_gen.make ?name ~folds ~reduces c with
  | m -> m
  | exception Invalid_argument msg ->
      let prefix = "Wire_gen:" in
      if String.starts_with ~prefix msg then
        invalid_arg
          ("Wire_rust:"
          ^ String.sub msg (String.length prefix)
              (String.length msg - String.length prefix))
      else invalid_arg msg

let make ?name ?(folds = []) ?(reduces = []) ?(maps = []) codec =
  refuse_maps codec maps;
  let gen = declare ?name ~folds ~reduces codec in
  (* Refused when declared, not when printed. *)
  { gen; rs = print (Wire_gen.ir Wire_gen.Target.rust gen) }

let name t = Wire_gen.name t.gen
let to_rs t = t.rs

(* {2 The generator's command line} *)

let usage =
  "usage: gen.exe FILE...\nWrites each FILE, <name>.rs, the module <name>."

let fail fmt =
  Fmt.kstr
    (fun msg ->
      Fmt.epr "%s: %s@.%s@." Sys.executable_name msg usage;
      exit 2)
    fmt

let write file text =
  Out_channel.with_open_bin file (fun oc -> output_string oc text)

let main ts =
  let files = List.tl (Array.to_list Sys.argv) in
  if files = [] then fail "no file to write";
  let written =
    List.map
      (fun file ->
        let stem =
          match String.split_on_char '.' (Filename.basename file) with
          | stem :: "rs" :: _ -> stem
          | _ -> fail "%s: not a .rs file" file
        in
        match List.find_opt (fun t -> name t = stem) ts with
        | None ->
            fail "%s: no module %s among %s" file stem
              (String.concat ", " (List.map name ts))
        | Some t -> (file, t))
      files
  in
  List.iter (fun (file, t) -> write file (to_rs t)) written
