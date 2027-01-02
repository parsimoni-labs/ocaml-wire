module P = Wire_3d.Private

let exe_name = "everparse-asn1.exe"
let tool () = P.tool exe_name

(* What F* prints after each module it verifies. everparse-asn1 runs F* on the
   specification module and on the implementation module, and on the latter
   again to extract the C. *)
let discharged = "All verification conditions discharged"

let count_substrings ~sub s =
  let n = String.length sub in
  let rec go i acc =
    if i + n > String.length s then acc
    else if String.sub s i n = sub then go (i + n) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

(* everparse-asn1 finds F*, Z3 and the verified libraries under
   EVERPARSE_HOME, else under the parent of the directory it runs from
   (everparse-asn1/Main.ml, [everparse_home]). It is set to that prefix
   explicitly, so a tool reached through a link still finds its own. *)
let environment exe =
  match Sys.getenv_opt "EVERPARSE_HOME" with
  | Some h when h <> "" -> Unix.environment ()
  | _ ->
      let home = Filename.dirname (Filename.dirname exe) in
      let others =
        List.filter
          (fun v -> not (String.starts_with ~prefix:"EVERPARSE_HOME=" v))
          (Array.to_list (Unix.environment ()))
      in
      Array.of_list (("EVERPARSE_HOME=" ^ home) :: others)

(* The F* everparse-asn1 runs ([resolve_fstar_exe] in everparse-asn1/Main.ml),
   handed through Wire_3d's script, which raises Custard's budget for the C
   extraction of a large module. *)
let fstar_flags exe =
  P.custard_flags
    (match Sys.getenv_opt "FSTAR_EXE" with
    | Some f when f <> "" -> f
    | _ -> P.everparse_fstar exe)

(* One schema in a {!Wire_3d.Private.pool} job, in [dir], a directory of its
   own: F* writes its checked files beside the modules it verifies. The job
   copies the F* modules and the C into [outdir]. *)
let job ~exe ~env ~fstar ~outdir s dir =
  let asn = Wire.Asn1.filename s in
  let file = Filename.concat dir asn in
  P.copy_file ~src:(Filename.concat outdir asn) ~dst:file;
  let missing output =
    if count_substrings ~sub:discharged output < 2 then
      Fmt.kstr Option.some "not verified: no %S for its two modules" discharged
    else None
  in
  P.verify ~env ~outdir ~name:(Wire.Asn1.name s) ~input:asn ~missing exe
    (fstar
    @ [
        "--odir";
        dir;
        "--root";
        String.concat "," (Wire.Asn1.roots s);
        "--skip_compilation";
        file;
      ]);
  Array.iter
    (fun f ->
      if List.mem (Filename.extension f) [ ".c"; ".h"; ".fst" ] then
        P.copy_file ~src:(Filename.concat dir f) ~dst:(Filename.concat outdir f))
    (Sys.readdir dir)

let run_everparse ?quiet ~outdir ss =
  let exe = P.get_tool exe_name in
  let env = environment exe and fstar = fstar_flags exe in
  let outdir = P.absolute_path outdir in
  P.run_pool ?quiet
    (List.map (fun s -> (Wire.Asn1.name s, job ~exe ~env ~fstar ~outdir s)) ss)

let run ?quiet ~outdir ss =
  match
    Wire.Asn1.write ~outdir ss;
    run_everparse ?quiet ~outdir ss
  with
  | () -> Ok ()
  | exception Failure msg -> Error msg
