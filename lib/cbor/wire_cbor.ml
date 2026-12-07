(* The pipeline docs/cbor.md designs: run evercddl, EverParse's CDDL front
   end, on the .cddl modules of Wire.Cbor. *)

module P = Wire_3d.Private

let exe_name = "everparse-cddl.exe"
let tool () = P.tool exe_name

(* What F* prints after each module it verifies, and evercddl once it has
   compiled the C (Main.ml:283-425). *)
let discharged = "All verification conditions discharged"
let succeeded = "EverCDDL succeeded!"

let contains ~sub s =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  go 0

(* evercddl finds F*, KaRaMeL, Z3 and the verified libraries in the prefix it
   is installed in; the postlude, which defines int, tstr, any and the other
   prelude names, is one more input it is given (src/cose/Makefile:13-16). *)
let postlude exe =
  let home =
    match Sys.getenv_opt "EVERPARSE_HOME" with
    | Some h when h <> "" -> h
    | _ -> Filename.dirname (Filename.dirname exe)
  in
  List.fold_left Filename.concat home
    [ "lib"; "everparse"; "cddl"; "spec"; "postlude.cddl" ]

(* One schema in a {!Wire_3d.Private.pool} job, in [dir], a directory of its
   own, with no --admit: F* checks every proof of the module. The job copies
   the C into [outdir]. *)
let job ~exe ~postlude ~outdir s dir =
  let cddl = Wire.Cbor.filename s in
  let file = Filename.concat dir cddl in
  P.copy_file ~src:(Filename.concat outdir cddl) ~dst:file;
  let tmp = Filename.concat dir "tmp" in
  P.ensure_dir tmp;
  let m = Wire.Cbor.name s in
  let missing output =
    if not (contains ~sub:discharged output) then
      Fmt.kstr Option.some "not verified: no %S" discharged
    else if not (contains ~sub:succeeded output) then
      Fmt.kstr Option.some "not compiled: no %S" succeeded
    else None
  in
  P.verify ~outdir ~name:m ~input:cddl ~missing exe
    [ "--mname"; m; "--odir"; dir; "--tmpdir"; tmp; file; postlude ];
  List.iter
    (fun ext ->
      P.copy_file
        ~src:(Filename.concat dir (m ^ ext))
        ~dst:(Filename.concat outdir (m ^ ext)))
    [ ".c"; ".h" ]

let run_everparse ?quiet ~outdir ss =
  let exe = P.get_tool exe_name in
  let postlude = postlude exe in
  let outdir = P.absolute_path outdir in
  P.run_pool ?quiet
    (List.map (fun s -> (Wire.Cbor.name s, job ~exe ~postlude ~outdir s)) ss)

let run ?quiet ~outdir ss =
  Wire.Cbor.write ~outdir ss;
  run_everparse ?quiet ~outdir ss
