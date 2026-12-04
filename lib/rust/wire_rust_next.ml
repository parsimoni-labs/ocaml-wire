let print = Print_rust.rs
let to_rs m = print (Wire_gen.closed (Wire_gen.ir Wire_gen.Target.rust m))
(* {1 The generator's command line} *)

let usage =
  "usage: gen.exe FILE...\nWrites each FILE, <name>.rs, the module <name>."

let fail fmt =
  Fmt.kstr
    (fun msg ->
      Fmt.epr "%s: %s@.%s@." Sys.executable_name msg usage;
      exit 2)
    fmt

let main ms =
  let files = List.tl (Array.to_list Sys.argv) in
  if files = [] then fail "no file to write";
  let named =
    List.map
      (fun file ->
        let stem =
          match String.split_on_char '.' (Filename.basename file) with
          | stem :: "rs" :: _ -> stem
          | _ -> fail "%s: not a .rs file" file
        in
        match List.find_opt (fun m -> Wire_gen.name m = stem) ms with
        | None ->
            fail "%s: no module %s among %s" file stem
              (String.concat ", " (List.map Wire_gen.name ms))
        | Some m -> (file, m))
      files
  in
  List.iter
    (fun (file, m) ->
      Out_channel.with_open_bin file (fun oc -> output_string oc (to_rs m)))
    named
