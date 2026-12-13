(* print.exe writes the F* files Wire_fstar prints from the trees of Trees
   for the proved codecs: on stdout, which runtest compares with
   print.expected, or with DIR as an argument, each in DIR, with the codec's
   standalone 3D projection, for F* to check. *)

open Wire

let struct_of name =
  List.find_map
    (fun (Proved.Codec (n, c)) ->
      if n = name then
        Some (Private.Gen.to_struct c, Everparse.project ~mode:`Standalone c)
      else None)
    Proved.all
  |> Option.get

let modules =
  let open Wire_gen.Target in
  [
    (* Tiny's modules hold the members of Trees too: the loops, for F* to
       check their measures, and the arithmetic. *)
    ( "Tiny",
      [
        ( ocaml,
          let m = Trees.tiny ~ox:false in
          {
            m with
            items =
              m.items @ Trees.loops.items
              @ [ Trees.arith ~ox:false; Trees.tiny_check_len ];
          } );
        ( oxcaml,
          let m = Trees.tiny ~ox:true in
          { m with items = m.items @ [ Trees.arith ~ox:true ] } );
      ] );
    ("Ethernet", [ (ocaml, Trees.ethernet) ]);
    ("Gate", [ (ocaml, Trees.gate) ]);
    ("Region", [ (ocaml, Trees.region) ]);
  ]

let files (name, ms) =
  let s, _ = struct_of name in
  match Wire_fstar.Private.files ~codec:name s ms with
  | Ok files -> files
  | Error e -> Fmt.failwith "%s: %s" name e

let () =
  match Sys.argv with
  | [| _ |] ->
      List.iter
        (fun m ->
          List.iter
            (fun (file, text) -> Fmt.pr "=== %s@.%s@." file text)
            (files m))
        modules
  | [| _; dir |] ->
      List.iter
        (fun ((name, _) as m) ->
          let _, schema = struct_of name in
          Everparse.write ~mode:(`Standalone name) ~outdir:dir [ schema ];
          List.iter
            (fun (file, text) ->
              Out_channel.with_open_text (Filename.concat dir file) (fun oc ->
                  output_string oc text))
            (files m))
        modules
  | _ -> Fmt.failwith "usage: %s [DIR]" Sys.executable_name
