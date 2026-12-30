(* Writes the Rust module Wire_rust generates for each codec of [Schemas]
   and each structured case of [Diff_codecs.scan_cases], with a fold of
   every integer field, into the directory given as the first
   argument, and a [lib.rs] that compiles them as one [no_std] crate. *)

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

(* An optional field whose condition is the constant [present], under four
   others, so its outputs are mutable: always present, it overwrites their
   absent values; never present, it leaves them. Neither may warn. *)
let constant present =
  let open Wire in
  let rec under n =
    if n = 0 then
      Codec.make "Constant"
        (fun _ -> ())
        Codec.
          [
            ( Field.optional "x" ~present:(Expr.bool present) uint8 $ fun () ->
              None );
          ]
    else
      let tag = Field.make "tag" uint8 in
      Codec.make
        ("Under" ^ string_of_int n)
        (fun _ _ -> ())
        Codec.
          [
            (tag $ fun () -> UInt8.of_int 0);
            ( Field.optional "inner"
                ~present:Expr.(Field.ref tag = int 1)
                (codec (under (n - 1)))
            $ fun () -> None );
          ]
  in
  under 4

(* Fields whose names lower-case alike, which the module names [x] and [x_2],
   and an OCaml keyword beside its escape, [done] and [done_] in Rust. *)
let folded =
  let open Wire in
  Codec.make "Folded"
    (fun a b c d -> (a, b, c, d))
    Codec.
      [
        (Field.make "X" uint8 $ fun (a, _, _, _) -> a);
        (Field.make "x" uint8 $ fun (_, b, _, _) -> b);
        (Field.make "done" uint8 $ fun (_, _, c, _) -> c);
        (Field.make "done_" uint8 $ fun (_, _, _, d) -> d);
      ]

(* The path of every integer field of [c], as a fold names it. *)
let paths c =
  let rec go prefix (view : Wire_ocaml.Views.t) =
    List.concat_map
      (function
        | Wire_ocaml.Views.Int { name; _ } | Num { name; _ } ->
            [ prefix ^ name ]
        | Record { name; view; _ } -> go (prefix ^ name ^ ".") view
        | Bytes _ | Uint _ | Elements _ | Cases _ -> [])
      view.members
  in
  go "" (Wire_ocaml.Views.make c)

(* Each module, with a fold of every integer field, and the packet stack's
   with a fold of none too; the module of a codec with parameters with
   none. *)
let modules =
  let make n c =
    Wire_rust.make ~name:n ~folds:[ Wire_gen.fold_paths (paths c) ] c
  in
  [
    make "ipv4" Schemas.ipv4;
    Wire_rust.make ~name:"checked"
      ~folds:[ Wire_gen.fold_paths (paths Schemas.checked) ]
      ~reduces:[ Wire_gen.reduce ~name:"stats" Schemas.checked_stats ]
      Schemas.checked;
    make "mixed" Schemas.mixed;
    make "small" Schemas.small;
    make "eth" Schemas.eth;
    make "wide" Schemas.wide;
    make "signed" Schemas.signed;
    make "flags" Schemas.flags;
    make "unmapped" Schemas.mapped;
    make "defaults" Schemas.defaults;
    make "sized" Schemas.sized;
    make "overflow" Schemas.overflow;
    make "remainder" Schemas.remainder;
    make "gated" (Schemas.gated 8);
    make "nested" (Schemas.nested 8);
    make "shared" Schemas.shared;
    make "elems_where" Schemas.elems_where;
    make "elems_nested" Schemas.elems_nested;
    make "cases" Schemas.cases;
    make "wide_tags" Schemas.wide_tags;
    Wire_rust.make ~name:"framed"
      ~folds:[ Wire_gen.fold_paths [ "kind"; "body" ] ]
      Schemas.framed;
    Wire_rust.make ~name:"texts"
      ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
      Schemas.texts;
    Wire_rust.make ~name:"slices"
      ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
      Schemas.slices;
    make "stack" Packet_stack.codec;
    Wire_rust.make ~name:"stack_checks"
      ~folds:[ Wire_gen.fold_paths [] ]
      Packet_stack.codec;
    Wire_rust.make ~name:"literals"
      ~folds:[ Wire_gen.fold_paths [ "body" ] ]
      Schemas.literals;
    Wire_rust.make ~name:"cases_all"
      ~folds:[ Wire_gen.fold_paths [ "body"; "mode"; "extra" ] ]
      Schemas.cases;
    Wire_rust.make ~name:"late"
      ~folds:[ Wire_gen.fold_paths [ "body"; "extra"; "last" ] ]
      Schemas.late;
    (* A fold takes no input parameter. *)
    Wire_rust.make ~name:"sized_by" Schemas.sized_by;
    Wire_rust.make ~name:"params" Schemas.params;
    make "capture" Packet_stack.capture;
    make "always" (constant true);
    make "never" (constant false);
    make "folded" folded;
  ]
  @ List.map
      (fun (Diff_codecs.Scan c) ->
        make ("s_" ^ String.lowercase_ascii c.label) c.codec)
      Diff_codecs.scan_cases

let () =
  let dir = Sys.argv.(1) in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  List.iter
    (fun m ->
      write (Filename.concat dir (Wire_rust.name m ^ ".rs")) (Wire_rust.to_rs m))
    modules;
  write
    (Filename.concat dir "lib.rs")
    (String.concat ""
       ("#![no_std]\n"
       :: List.map (fun m -> Fmt.str "pub mod %s;\n" (Wire_rust.name m)) modules
       ))
