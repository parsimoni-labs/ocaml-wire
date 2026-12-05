(* The modules of the differential test of the loops Lower writes: for each
   module of test/ocaml, bench/apps and bench/rust whose folds or reductions
   the next form lowers, today's module ([o_<name>], by Wire_ocaml) and the
   next one ([n_<name>]): today's included, then the loops of the code tree,
   the walks of its folds and reductions, the errors they find, its folds,
   iters and reductions, which shadow today's. Today's [check'], [validate]
   and [min_size] stand in for those the tree may not hold yet.

   [gen.exe FILE...] writes each FILE: [o_<name>.ml], [n_<name>.ml], or
   [cases.ml], the test of every fold and reduction, which compares both
   modules on the same inputs. It fails unless Ir.wf holds of every tree and
   each module listed has the loops of each fold and reduction listed. *)

module Ir = Wire_gen.Ir

let lists = Ocaml_modules.all @ Apps_modules.all @ Flow_modules.all

(* The modules under test, with their folds and their reductions. *)
let modules =
  [
    ("g_checked", [ "fold" ], [ "stats" ]);
    ("g_lanes", [], [ "stats"; "byte"; "nibbles" ]);
    ("s_sized", [ "fold" ], []);
    ("s_cases", [ "fold" ], []);
    ("s_huge", [ "fold" ], []);
    ("s_capture_step", [ "fold"; "classify" ], []);
    ("g_whole_packet", [ "fold" ], []);
    ("g_tm_frame", [], [ "frame_loss" ]);
    ("g_selected", [ "fold" ], []);
    ("g_flow", [ "fold" ], []);
  ]

let target =
  match Sys.ocaml_release.extra with
  | Some (_, "ox") -> Wire_gen.Target.oxcaml
  | _ -> Wire_gen.Target.ocaml

let fail fmt =
  Fmt.kstr
    (fun s ->
      Fmt.epr "gen.exe: %s@." s;
      exit 1)
    fmt

let get name =
  match List.find_opt (fun m -> Wire_ocaml.name m = name) lists with
  | Some m -> m
  | None -> fail "no module %s" name

let step name = Wire_gen.Parts.step_of name
let helpers = [ "window_error"; "window_ok"; "slot_error"; "frame_error" ]

let starts ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* The loops of the tree of [name], and the tree's folds. *)
let loops name =
  let _, folds, reduces = List.find (fun (n, _, _) -> n = name) modules in
  let tree = Wire_gen.ir target (Wire_ocaml.gen (get name)) in
  (match Ir.wf tree with Ok () -> () | Error e -> fail "%s: Ir.wf: %s" name e);
  let names = folds @ reduces in
  let iters = List.map Wire_gen.Parts.iter_of folds in
  (* The functions Lower cuts out of a walk are named after it without
     [fold_]: [step_tcp] out of [fold_step_frames]. *)
  let cut n =
    let s = step n in
    if starts ~prefix:"fold_" s then String.sub s 5 (String.length s - 5) else s
  in
  let mine (f : Ir.fn) =
    List.mem f.name (names @ iters @ helpers)
    || List.exists
         (fun n ->
           starts ~prefix:(step n) f.name || starts ~prefix:(cut n ^ "_") f.name)
         names
  in
  let fns =
    List.concat_map
      (function Ir.Fn f when mine f -> [ f ] | _ -> [])
      tree.items
  in
  List.iter
    (fun n ->
      List.iter
        (fun f ->
          if not (List.exists (fun (g : Ir.fn) -> g.name = f) fns) then
            fail "%s: the tree has no %s" name f)
        [ n; step n ^ "_frames"; step n ^ "_index" ])
    names;
  (tree, fns)

(* The labels the fold [fold] of [fns] hands [f]. *)
let labels fns fold =
  let f = List.find (fun (g : Ir.fn) -> g.name = fold) fns in
  match List.find_opt (fun (l, _) -> l = Ir.Lab "f") f.params with
  | Some (_, { ty = Fun (_ :: args, _); _ }) ->
      List.map
        (function
          | Ir.Lab l, _ -> l | _ -> fail "%s: a field of f with no label" fold)
        args
  | _ -> fail "%s: no f" fold

let write file text =
  Out_channel.with_open_bin file (fun oc -> output_string oc text)

let modname n = String.capitalize_ascii n

(* {1 The test} *)

let fold_case ~m fns fold =
  let ls = labels fns fold in
  let o = modname ("o_" ^ m) and n = modname ("n_" ^ m) in
  let args = String.concat " " (List.map (fun l -> "~" ^ l) ls) in
  let ignored = String.concat " " (List.map (fun l -> "~" ^ l ^ ":_") ls) in
  let tuple =
    match ls with [] -> "()" | ls -> "(" ^ String.concat ", " ls ^ ")"
  in
  let iter = Wire_gen.Parts.iter_of fold in
  Fmt.str
    "  (let f acc %s = Some %s :: acc in\n\
    \   let g r %s = r := %s :: !r in\n\
    \   H.fold ~name:\"%s.%s\" ~min_size:%s.min_size\n\
    \     ~accepts:(fun buf -> %s.%s buf ~init:0 ~f:(fun n %s -> n + 1) = Ok 1)\n\
    \     ~today:{ H.run = (fun ?stride ?offs ?lens ?invalid buf -> %s.%s \
     ?stride ?offs ?lens ?invalid buf ~init:[] ~f) }\n\
    \     ~next:{ H.run = (fun ?stride ?offs ?lens ?invalid buf -> %s.%s \
     ?stride ?offs ?lens ?invalid buf ~init:[] ~f) }\n\
    \     ~iter_today:{ H.iter = (fun ?stride ?offs ?lens ?invalid buf -> let \
     r = ref [] in let e = %s.%s ?stride ?offs ?lens ?invalid buf ~f:(g r) in \
     (e, !r)) }\n\
    \     ~iter_next:{ H.iter = (fun ?stride ?offs ?lens ?invalid buf -> let r \
     = ref [] in let e = %s.%s ?stride ?offs ?lens ?invalid buf ~f:(g r) in \
     (e, !r)) });\n"
    args tuple args tuple m fold o o fold ignored o fold n fold o iter n iter

let reduce_case ~m red =
  let o = modname ("o_" ^ m) and n = modname ("n_" ^ m) in
  Fmt.str
    "  H.reduce ~name:\"%s.%s\" ~min_size:%s.min_size\n\
    \    ~accepts:(fun buf -> %s.validate buf ~off:0 = Ok ())\n\
    \    ~today:{ H.reduce = (fun ?stride ?offs ?lens buf -> %s.%s ?stride \
     ?offs ?lens buf) }\n\
    \    ~next:{ H.reduce = (fun ?stride ?offs ?lens buf -> %s.%s ?stride \
     ?offs ?lens buf) };\n"
    m red o o o red n red

let cases () =
  let b = Buffer.create 4096 in
  Buffer.add_string b
    "(* Generated by gen.exe: each fold and reduction of today's module and of \
     the next one, on the same inputs. *)\n\n\
     module H = Harness\n\n\
     let run () =\n";
  List.iter
    (fun (m, folds, reduces) ->
      let _, fns = loops m in
      List.iter (fun f -> Buffer.add_string b (fold_case ~m fns f)) folds;
      List.iter (fun r -> Buffer.add_string b (reduce_case ~m r)) reduces)
    modules;
  Buffer.add_string b "  ()\n";
  Buffer.contents b

let () =
  let files = List.tl (Array.to_list Sys.argv) in
  List.iter
    (fun file ->
      let base = Filename.remove_extension (Filename.basename file) in
      if base = "cases" then write file (cases ())
      else
        match String.index_opt base '_' with
        | Some 1 when base.[0] = 'o' ->
            let m = String.sub base 2 (String.length base - 2) in
            write file (Wire_ocaml.to_ml (get m))
        | Some 1 when base.[0] = 'n' ->
            let m = String.sub base 2 (String.length base - 2) in
            let tree, fns = loops m in
            write file
              (Fmt.str "include %s\n\n%s"
                 (modname ("o_" ^ m))
                 (Print_ocaml.ml target
                    { tree with items = List.map (fun f -> Ir.Fn f) fns }))
        | _ -> fail "%s: not o_<name>, n_<name> nor cases" file)
    files
