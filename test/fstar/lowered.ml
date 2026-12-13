(* lowered.exe prints what the F* proof covers of the modules Lower writes
   for the proved codecs Tiny, Ethernet, Gate, Region and Folded, each folding the
   fields their proofs read, for the OCaml and OxCaml targets, and the files
   of each proof: runtest
   compares it with lowered.expected. lowered.exe DIR writes their F* files
   and 3D in DIR, for F* to check; lowered.exe ir prints the trees. *)

let folds =
  [
    ("Tiny", [ "a"; "b" ]);
    ("Ethernet", [ "ether_type" ]);
    ("Gate", [ "tag"; "o.a"; "x" ]);
    ("Region", [ "tag"; "len"; "o.a"; "x" ]);
    ("Folded", [ "x"; "x_2" ]);
  ]

let modules () =
  List.filter_map
    (fun (Proved.Codec (name, c)) ->
      match List.assoc_opt name folds with
      | None -> None
      | Some paths ->
          Some
            ( name,
              ( Wire_gen.v ~folds:[ Wire_gen.fold_paths paths ] c,
                Wire.Private.Gen.to_struct c,
                Wire.Everparse.project ~mode:`Standalone c ) ))
    Proved.all

let dump () =
  List.iter
    (fun (name, (m, _, _)) ->
      List.iter
        (fun (tn, t) ->
          let modl = Wire_gen.ir t m in
          Fmt.pr "=== %s %s@." name tn;
          List.iter
            (function
              | Wire_gen.Ir.Fn f ->
                  Fmt.pr "--- %s@.%a@." f.name Wire_gen.Ir.pp f.body
              | _ -> ())
            modl.items)
        Wire_gen.Target.[ ("ocaml", ocaml); ("oxcaml", oxcaml) ])
    (modules ())

let write dir =
  List.iter
    (fun (name, (m, st, s)) ->
      let ms =
        List.map
          (fun t -> (t, Wire_gen.ir t m))
          Wire_gen.Target.[ ocaml; oxcaml ]
      in
      match Wire_fstar.Private.files ~codec:name st ms with
      | Error e -> Fmt.pr "%s: refused: %s@." name e
      | Ok files ->
          Wire.Everparse.write ~mode:(`Standalone name) ~outdir:dir [ s ];
          List.iter
            (fun (file, text) ->
              Out_channel.with_open_text (Filename.concat dir file) (fun oc ->
                  output_string oc text))
            files;
          Fmt.pr "%s: %s@." name (String.concat " " (List.map fst files)))
    (modules ())

let coverage () =
  List.iter
    (fun (name, (m, st, _)) ->
      let ms =
        List.map
          (fun t -> (t, Wire_gen.ir t m))
          Wire_gen.Target.[ ocaml; oxcaml ]
      in
      List.iter
        (fun (target, members) ->
          Fmt.pr "%s %s@." name target;
          List.iter
            (fun (f, (st : Wire_fstar.Private.status)) ->
              match st with
              | Proved [] -> Fmt.pr "  %s: printed@." f
              | Proved ts ->
                  Fmt.pr "  %s: printed, %s@." f (String.concat ", " ts)
              | Refused why -> Fmt.pr "  %s: refused, %s@." f why)
            members)
        (Wire_fstar.Private.coverage st ms);
      match Wire_fstar.Private.files ~codec:name st ms with
      | Ok files ->
          Fmt.pr "%s files: %s@." name (String.concat " " (List.map fst files))
      | Error why -> Fmt.pr "%s files: refused, %s@." name why)
    (modules ())

let () =
  match Sys.argv with
  | [| _ |] -> coverage ()
  | [| _; "ir" |] -> dump ()
  | [| _; dir |] -> write dir
  | _ -> Fmt.failwith "usage: %s [DIR]" Sys.executable_name
