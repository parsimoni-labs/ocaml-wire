(* Writes the .cddl module of each schema of Cbor_modules to the directory
   given as argument and runs evercddl on it, which verifies it in F* and
   extracts its C. *)

let () =
  let outdir = if Array.length Sys.argv > 1 then Sys.argv.(1) else "." in
  Wire_3d.Private.ensure_dir outdir;
  match Wire_cbor.run ~quiet:false ~outdir Cbor_modules.all with
  | Ok () -> ()
  | Error e ->
      prerr_endline e;
      exit 1
