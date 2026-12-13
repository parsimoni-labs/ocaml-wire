let files ?codec m =
  let codec = Option.value ~default:(Wire_gen.name m) codec in
  (* The trees first: until Lower is written, this is where it raises. *)
  let modules =
    List.map (fun t -> (t, Wire_gen.ir t m)) Wire_gen.Target.[ ocaml; oxcaml ]
  in
  match Print_fstar.files ~codec (Wire_gen.struct_ m) modules with
  | Ok files -> files
  | Error why -> Fmt.invalid_arg "Wire_fstar.files: %s: %s" codec why

let write dir (file, text) =
  Out_channel.with_open_text (Filename.concat dir file) (fun oc ->
      output_string oc text)

let main ms =
  let dir =
    match Sys.argv with
    | [| _; dir |] -> dir
    | _ -> Fmt.failwith "usage: %s DIR" Sys.executable_name
  in
  List.iter
    (fun m ->
      let name = Wire_gen.name m in
      let files = files ~codec:name m in
      let s =
        Wire.Private.Everparse.Raw.project_struct ~mode:`Standalone
          (Wire_gen.struct_ m)
      in
      Wire.Everparse.write ~mode:(`Standalone name) ~outdir:dir [ s ];
      List.iter (write dir) files)
    ms

module Private = struct
  type status = Print_fstar.status = Proved of string list | Refused of string

  let coverage = Print_fstar.coverage
  let files = Print_fstar.files
  let refusals = List.map (fun r -> (Refusal.name r, Refusal.why r)) Refusal.all
end
