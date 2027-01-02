(* Writes the .asn module of each schema of Asn1_modules to the directory given
   as argument and runs everparse-asn1 on it, which verifies it in F* and
   extracts its C. *)

let () =
  let outdir = if Array.length Sys.argv > 1 then Sys.argv.(1) else "." in
  Wire_3d.Private.ensure_dir outdir;
  match Wire_asn1.run ~quiet:false ~outdir Asn1_modules.all with
  | Ok () -> ()
  | Error e ->
      prerr_endline e;
      exit 1
