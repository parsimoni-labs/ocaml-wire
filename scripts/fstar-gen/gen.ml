(* gen.exe DIR writes, for each codec make prove proves, DIR/<Name>.3d (the
   standalone 3D projection), the F* modules Wire_fstar prints of the module
   Wire_gen declares for it, and DIR/<Name>.modules, those modules in the
   order Wire_fstar lists them, each after the ones it reads. For each mutant
   it writes the same of one target's tree with one node changed, and
   DIR/<Name>.refused, the module that must then fail to verify. *)

open Wire
module Ir = Wire_gen.Ir

(* The path of every scalar the views of [c] reach, each under the records
   that hold it: the fields of a fold that reads them all. *)
let paths c =
  let views = Wire_gen.Records.make c in
  let rec go prefix (r : Wire_gen.Records.record) =
    List.concat_map
      (function
        | Wire_gen.Records.Scalar { name; _ } -> [ prefix ^ name ]
        | Sub { name; sub; _ } ->
            go (prefix ^ name ^ ".") (Wire_gen.Records.record_of_sub views sub)
        | Bytes _ | Elements _ | Choice _ | Result _ -> [])
      r.members
  in
  go "" views.root

let declared name c =
  Wire_gen.make ~name ~folds:[ Wire_gen.fold_paths (paths c) ] c

let write dir (file, text) =
  Out_channel.with_open_text (Filename.concat dir file) (fun oc ->
      output_string oc text)

let emit dir name c files =
  let s = Everparse.project ~mode:`Standalone c in
  Everparse.write ~layout:(`Merged name) ~outdir:dir [ s ];
  List.iter (write dir) files;
  write dir (name ^ ".modules", String.concat "\n" (List.map fst files) ^ "\n")

(* {1 Mutants} *)

(* The functions [roots] of [m], and those they call when [calls]. *)
let reached (m : Ir.modl) ~calls roots =
  let fns =
    List.concat_map
      (function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [])
      m.items
  in
  let callees (f : Ir.fn) =
    let out = ref [] in
    let rec go (e : Ir.t) =
      (match e with Call (n, _) -> out := n :: !out | _ -> ());
      ignore
        (Ir.map
           (fun c ->
             go c;
             c)
           e)
    in
    go f.body;
    !out
  in
  let rec close seen = function
    | [] -> seen
    | n :: rest when List.mem n seen -> close seen rest
    | n :: rest ->
        let next =
          match List.find_opt (fun (f : Ir.fn) -> f.name = n) fns with
          | Some f when calls -> callees f
          | _ -> []
        in
        close (n :: seen) (next @ rest)
  in
  close [] roots

(* [m] with each node [site] rewrites in the functions [fns]; fails where it
   rewrites none, as the mutant would then be the codec itself. *)
let mutate ~what ~fns site (m : Ir.modl) =
  let n = ref 0 in
  let rec rewrite e =
    match site e with
    | Some e' ->
        incr n;
        e'
    | None -> Ir.map rewrite e
  in
  let fn (f : Ir.fn) =
    if List.mem f.name fns then { f with body = rewrite f.body } else f
  in
  let rec item = function
    | Ir.Fn f -> Ir.Fn (fn f)
    | Rec fs -> Rec (List.map fn fs)
    | Sub (s, items) -> Sub (s, List.map item items)
    | i -> i
  in
  let m = { m with items = List.map item m.items } in
  if !n = 0 then Fmt.failwith "%s: the mutation does not apply" what;
  m

(* A mutant [name] of the proved codec [of_]: the tree of [target] with
   [site] rewritten in the functions [roots] and, when [calls], those they
   call; [refused] is the module that must then fail to verify. *)
type mutant = {
  name : string;
  of_ : string;
  target : Wire_gen.Target.t;
  roots : string list;
  calls : bool;
  site : Ir.t -> Ir.t option;
  refused : string;
}

let mask ~from ~into : Ir.t -> Ir.t option = function
  | Op (r, And, x, Int (r', k)) when k = from ->
      Some (Op (r, And, x, Int (r', into)))
  | _ -> None

let shift ~from ~into : Ir.t -> Ir.t option = function
  | Op (r, Shr, x, Int (r', k)) when k = from ->
      Some (Op (r, Shr, x, Int (r', into)))
  | _ -> None

(* A 16-bit load at [from] moved to [into]. *)
let word ~from ~into : Ir.t -> Ir.t option = function
  | Load ({ at; width = W16; _ } as l) when at = from ->
      Some (Load { l with at = into })
  | _ -> None

(* A load of any width at [from] moved to [into]: a byte OxCaml reads as
   the low bits of a wider load. *)
let load ~from ~into : Ir.t -> Ir.t option = function
  | Load ({ at; _ } as l) when at = from -> Some (Load { l with at = into })
  | _ -> None

(* The values the visitor is handed as the outputs [a] and [b], swapped. *)
let swap a b : Ir.t -> Ir.t option = function
  | Apply (f, args)
    when List.mem_assoc (Ir.Lab a) args && List.mem_assoc (Ir.Lab b) args ->
      let x = List.assoc (Ir.Lab a) args and y = List.assoc (Ir.Lab b) args in
      Some
        (Apply
           ( f,
             List.map
               (function
                 | Ir.Lab l, _ when l = a -> (Ir.Lab l, y)
                 | Ir.Lab l, _ when l = b -> (Ir.Lab l, x)
                 | arg -> arg)
               args ))
  | _ -> None

(* The output [name] the visitor is handed, times [2^16]. *)
let scale name : Ir.t -> Ir.t option = function
  | Apply (f, args) when List.mem_assoc (Ir.Lab name) args ->
      Some
        (Apply
           ( f,
             List.map
               (function
                 | Ir.Lab l, x when l = name ->
                     (Ir.Lab l, Ir.Op (Int, Mul, x, Int (Int, 65536L)))
                 | arg -> arg)
               args ))
  | _ -> None

(* Mutants of the step walk. *)
let step_mutants =
  let walk = [ "fold_step_within" ] in
  [
    (* IPv4's step walk with ihl the low three bits of its byte, not four:
       the step proof must fail. *)
    {
      name = "IPv4Mutant";
      of_ = "IPv4";
      target = Wire_gen.Target.ocaml;
      roots = walk;
      calls = true;
      site = mask ~from:15L ~into:7L;
      refused = "StepProof.fst";
    };
    (* The CLCW's step walk with vcid shifted out of its word one bit too
       few: the step proof must fail. *)
    {
      name = "ClcwStepMutant";
      of_ = "Clcw";
      target = Wire_gen.Target.ocaml;
      roots = walk;
      calls = true;
      site = shift ~from:18L ~into:17L;
      refused = "StepProof.fst";
    };
    (* Tiny's OxCaml step walk with [a], the low byte of the load at 0,
       read from the byte after it: the OxCaml step proof must fail. *)
    {
      name = "TinyOxMutant";
      of_ = "Tiny";
      target = Wire_gen.Target.oxcaml;
      roots = walk;
      calls = true;
      site = load ~from:0 ~into:1;
      refused = "OxStepProof.fst";
    };
  ]

(* Mutants of the step walk that an [int] of 63 bits hides. *)
let narrow_mutants =
  [
    (* Tiny's step walk handing the visitor [b], 16 bits, times [2^16]: the
       product fits an [int] of 63 bits and the step module verifies, but
       it fits none of 31 or 32, so the narrow module must not. *)
    {
      name = "TinyNarrowMutant";
      of_ = "Tiny";
      target = Wire_gen.Target.ocaml;
      roots = [ "fold_step_within" ];
      calls = true;
      site = scale "b";
      refused = "NarrowStep.fst";
    };
  ]

(* Mutants of the walk of a frame the loops over slots and over an index
   share. *)
let frame_mutants =
  [
    (* The walk of a frame Region's OxCaml loops know to hold two bytes,
       its [tag] read ahead, with the 16-bit load [len] is the high byte of
       read past those two bytes: the walk itself must not verify. *)
    {
      name = "RegionFramesMutant";
      of_ = "Region";
      target = Wire_gen.Target.oxcaml;
      roots = [ "fold_step_index_frame" ];
      calls = false;
      site = word ~from:0 ~into:2;
      refused = "OxStep.fst";
    };
    (* The walk of a frame of Region's loops, where o is absent, handing
       the visitor tag as len and len as tag: the walk types, and the
       frame's proof must fail. *)
    {
      name = "RegionSwapMutant";
      of_ = "Region";
      target = Wire_gen.Target.ocaml;
      roots = [ "step_index_x" ];
      calls = false;
      site = swap "tag" "len";
      refused = "FramesProof.fst";
    };
  ]

(* A loop that runs while its index is at most a bound, ended one
   iteration early. *)
let early : Ir.t -> Ir.t option = function
  | While (Cmp (r, sign, Le, i, n), body) ->
      Some (While (Cmp (r, sign, Lt, i, n), body))
  | _ -> None

(* Mutants of what a loop answers. *)
let loop_mutants =
  [
    (* Tiny's loop over an index, which walks the frame before its index,
       ended before it walks the last frame: it stays in the buffer and in
       its arrays, and ends, so it types but for what it answers, the fold
       of every frame. *)
    {
      name = "TinyIndexMutant";
      of_ = "Tiny";
      target = Wire_gen.Target.ocaml;
      roots = [ "fold_step_index" ];
      calls = false;
      site = early;
      refused = "Step.fst";
    };
    (* Tiny's loop over records back to back, each of its loops ended one
       record early: it types but for what it answers, the fold of every
       record. *)
    {
      name = "TinyBackMutant";
      of_ = "Tiny";
      target = Wire_gen.Target.ocaml;
      roots = [ "fold_step_back" ];
      calls = false;
      site = early;
      refused = "Step.fst";
    };
    (* The walk of a record of that loop, handing the visitor a as b and b
       as a: the walk and its loop type, and the record's proof must
       fail. *)
    {
      name = "TinyRecordMutant";
      of_ = "Tiny";
      target = Wire_gen.Target.ocaml;
      roots = [ "step_back_record" ];
      calls = false;
      site = swap "a" "b";
      refused = "BackProof.fst";
    };
  ]

let emit_mutant dir m =
  let (Proved.Codec (_, codec)) =
    List.find (fun (Proved.Codec (n, _)) -> n = m.of_) Proved.all
  in
  let tree = Wire_gen.ir m.target (declared m.name codec) in
  let fns = reached tree ~calls:m.calls m.roots in
  let tree = mutate ~what:m.name ~fns m.site tree in
  match
    Wire_fstar.Private.files ~codec:m.name
      (Private.Gen.to_struct codec)
      [ (m.target, tree) ]
  with
  | Error why -> Fmt.failwith "%s: %s" m.name why
  | Ok files ->
      let refused = m.name ^ "." ^ m.refused in
      if not (List.mem_assoc refused files) then
        Fmt.failwith "%s: no module %s" m.name refused;
      emit dir m.name codec files;
      write dir (m.name ^ ".refused", refused ^ "\n")

let () =
  let dir = Sys.argv.(1) in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  List.iter
    (fun (Proved.Codec (name, c)) ->
      emit dir name c (Wire_fstar.files ~codec:name (declared name c)))
    Proved.all;
  List.iter (emit_mutant dir)
    (step_mutants @ narrow_mutants @ frame_mutants @ loop_mutants)
