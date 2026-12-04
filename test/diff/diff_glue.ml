(* The glue between a module a generator writes and [Diff_ocaml], written as
   OCaml text: the visitor and the scanner of a fold, the fields a fold
   takes, and the shards the glue is split into. test/diff/gen_ocaml.ml writes
   it for the modules of [Wire_ocaml], test/next/gen.ml for those of
   [Wire_ocaml_next], which have only the walk of each fold. *)

(* The value of [l], bound to [x], as the outputs it gives. *)
let leaf_outputs (l : Fold_paths.leaf) x =
  let conv = l.conv in
  let some v = Fmt.str "(%S, %s %s)" l.output conv v
  and zero = Fmt.str "(%S, 0)" l.output in
  let present n = Option.map (fun p -> Fmt.str "(%S, %d)" p n) l.own in
  let list xs = "[ " ^ String.concat "; " xs ^ " ]" in
  let yes = list (some "x" :: Option.to_list (present 1))
  and no = list (zero :: Option.to_list (present 0)) in
  match (Option.is_some l.own, l.layered) with
  | false, false -> list [ some x ]
  | true, false | false, true ->
      Fmt.str "(match %s with Some x -> %s | None -> %s)" x yes no
  | true, true ->
      Fmt.str "(match %s with Some (Some x) -> %s | _ -> %s)" x yes no

(* The visitor of the fold of [ls]: it conses each record's outputs onto the
   accumulator. *)
let pp_visitor ppf ls =
  let xs = List.mapi (fun i l -> (l, Fmt.str "x%d" i)) ls in
  Fmt.pf ppf "(fun acc%s -> Some (List.concat [ %s ]) :: acc)"
    (String.concat ""
       (List.map
          (fun ((l : Fold_paths.leaf), x) -> Fmt.str " ~%s:%s" l.label x)
          xs))
    (String.concat "; " (List.map (fun (l, x) -> leaf_outputs l x) xs))

(* The scanner of the module [m], whose fold hands out [ls]: one frame of an
   index, the slots of a stride over a frame, and an index. With [step], a
   module that has only the walk [step] of its fold: one frame, which [step]
   walks from its offset and length. *)
let pp_backend ?reduce ?step ppf ~m ls =
  match step with
  | Some step ->
      Fmt.pf ppf
        "(let f = %a and invalid acc = None :: acc in@\n\
         { Diff_ocaml.scan_name = %S; scan_fields = [%a];@\n\
         scan = (fun b o n -> match %s.%s b o n ~init:[] ~f ~invalid with [ v \
         ] -> v | _ -> failwith \"%s\");@\n\
         scan_batch = None; scan_index = None; scan_back = None; scan_reduce = \
         None });@\n"
        pp_visitor ls
        (m ^ " " ^ step)
        Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
        (Fold_paths.outputs ls) m step step
  | None ->
      let reduce =
        match reduce with
        | None -> "None"
        | Some show ->
            Fmt.str
              "Some (fun stride b -> match %s.reduce ?stride b with Ok v -> Ok \
               (%s v) | Error (e, v) -> Error (e, %s v))"
              m show show
      in
      Fmt.pf ppf
        "(let f = %a and invalid acc = None :: acc in@\n\
         { Diff_ocaml.scan_name = %S; scan_fields = [%a];@\n\
         scan = (fun b o n -> match %s.fold b ~offs:[| o |] ~lens:[| n |] \
         ~invalid ~init:[] ~f with Ok [ v ] -> v | _ -> failwith \"fold\");@\n\
         scan_batch = Some (fun b o n stride -> if o < 0 || n < 0 || o > \
         Bytes.length b - n || stride <= 0 then None else match %s.fold \
         (Bytes.sub b o n) ~stride ~invalid ~init:[] ~f with Ok l -> Some \
         (List.rev l) | Error _ -> None);@\n\
         scan_index = Some (fun b offs lens -> match %s.fold b ~offs ~lens \
         ~invalid ~init:[] ~f with Ok l -> List.rev l | Error _ -> failwith \
         \"index\");@\n\
         scan_back = Some (fun b -> match %s.fold b ~init:[] ~f with Ok l -> \
         (List.rev l, None) | Error (e, l) -> (List.rev l, Some e));@\n\
         scan_reduce = %s });@\n"
        pp_visitor ls m
        Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
        (Fold_paths.outputs ls) m m m m reduce

(* The fields of [c] the module for [target] folds: every one, or those of
   the paths [selected], each kept where the generator takes it. *)
let fold_leaves target c selected =
  let all = Fold_paths.leaves c in
  let wanted =
    match selected with
    | None -> all
    | Some paths ->
        List.filter (fun (l : Fold_paths.leaf) -> List.mem l.path paths) all
  in
  Fold_paths.accepted
    (fun paths -> Wire_ocaml.(v ~target ~folds:[ fold_paths paths ] c))
    wanted

type def = { name : string; src : string }

(* The shard of each of [defs], out of [n]: the largest first, each to the
   lightest shard so far. *)
let assign n defs =
  let load = Array.make n 0 in
  let owner = Hashtbl.create 64 in
  let lightest () =
    let k = ref 0 in
    Array.iteri (fun i l -> if l < load.(!k) then k := i) load;
    !k
  in
  let size d = String.length d.src in
  List.stable_sort (fun a b -> Int.compare (size b) (size a)) defs
  |> List.iter (fun d ->
      let k = lightest () in
      load.(k) <- load.(k) + size d;
      Hashtbl.replace owner d.name k);
  Hashtbl.find owner

let module_name file =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename file))

(* The shard [file] of [defs], after [header]: each case binds its module
   locally and uses only part of it, so the [warnings] that would report it
   are off. *)
let write_shard ~header ~warnings file defs =
  Out_channel.with_open_text file (fun oc ->
      output_string oc header;
      output_string oc
        "(* Each case binds its module locally and uses only part of it: some \
         of its\n\
        \   values, types and record fields go unused. *)\n";
      output_string oc ("[@@@warning \"" ^ warnings ^ "\"]\n\n");
      List.iter (fun d -> output_string oc d.src) defs)

(* The list [name] of [entries], each value [qualify]'d, of type [typ]. *)
let pp_entries ~typ ~qualify ppf (list, entries) =
  Fmt.pf ppf "let %s : (string * %s) list =@\n  [@\n" list typ;
  List.iter
    (fun (label, v) -> Fmt.pf ppf "    (%S, %s);@\n" label (qualify v))
    entries;
  Fmt.pf ppf "  ]@\n@\n"

type any = Any : 'a Wire.Codec.t -> any

(* The scanned schemas of test/ocaml that {!Diff_backend.codecs} names, and
   the expression of each. *)
let schemas =
  [
    ("sized", Any Schemas.sized, "Schemas.sized");
    ("overflow", Any Schemas.overflow, "Schemas.overflow");
    ("shared", Any Schemas.shared, "Schemas.shared");
    ("skipped", Any Schemas.skipped, "Schemas.skipped");
  ]
