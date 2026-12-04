module Ir = Wire_gen.Ir
module Target = Wire_gen.Target

let struct_ name =
  List.find_map
    (fun (Proved.Codec (n, c)) ->
      if n = name then Some (Wire.Private.Gen.to_struct c) else None)
    Proved.all
  |> Option.get

let files ?(codec = "Tiny") ms =
  Wire_fstar.Private.files ~codec (struct_ codec) ms

let get = function Ok x -> x | Error e -> Alcotest.failf "refused: %s" e

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

let file name fs =
  match List.assoc_opt name fs with
  | Some t -> t
  | None ->
      Alcotest.failf "no file %s among %s" name
        (String.concat ", " (List.map fst fs))

(* The OCaml and OxCaml trees of Tiny give the twenty-one files of the
   proof's layout, the Visitor and the Flat reading shared. *)
let test_layout () =
  let fs =
    get
      (files
         [
           (Target.ocaml, Trees.tiny ~ox:false);
           (Target.oxcaml, Trees.tiny ~ox:true);
         ])
  in
  let names = List.sort compare (List.map fst fs) in
  let expected =
    List.sort compare
      (List.map
         (fun m -> "Tiny." ^ m)
         [
           "Flat.fsti";
           "Flat.fst";
           "Visitor.fsti";
           "Step.fst";
           "StepProof.fsti";
           "StepProof.fst";
           "OxStep.fst";
           "OxStepProof.fsti";
           "OxStepProof.fst";
           "Frames.fst";
           "FramesProof.fsti";
           "FramesProof.fst";
           "Index.fst";
           "IndexProof.fsti";
           "IndexProof.fst";
           "OxFrames.fst";
           "OxFramesProof.fsti";
           "OxFramesProof.fst";
           "OxIndex.fst";
           "OxIndexProof.fsti";
           "OxIndexProof.fst";
         ])
  in
  Alcotest.(check (list string)) "files" expected names

(* A guard is the refinement of the window it binds; a load is the
   primitive of WireGen.OCaml at a position of the window. *)
let test_guard () =
  let fs = get (files [ (Target.ocaml, Trees.tiny ~ox:false) ]) in
  let step = file "Tiny.Step.fst" fs in
  List.iter
    (fun sub ->
      if not (contains ~sub step) then
        Alcotest.failf "Tiny.Step.fst lacks %S:\n%s" sub step)
    [
      "let base : (base:P.int{0 <= base /\\ base + len <= P.length buf}) = off \
       in";
      "let w : (w:P.int{0 <= w /\\ w + 3 <= P.length buf /\\ base <= w /\\ w + \
       3 <= base + len}) = base in";
      "(P.int64_of_int (P.u16be buf (P.add w 1)))";
      "(S.valid init f1_a f2_b)";
      "(fold_step_within buf (P.length buf) off len init)";
    ]

(* The facts of a walk are read off its loads. *)
let test_facts () =
  let fs = get (files [ (Target.ocaml, Trees.tiny ~ox:false) ]) in
  let proof = file "Tiny.StepProof.fst" fs in
  List.iter
    (fun sub ->
      if not (contains ~sub proof) then Alcotest.failf "lacks %S:\n%s" sub proof)
    [
      "(ensures ((P.int64_of_int (P.u8 buf o0)) == be buf (o0) 1))";
      "(ensures ((P.int64_of_int (P.u16be buf (P.add o0 1))) == be buf (o0 + \
       1) 2))";
    ]

(* What F* has no model for leaves the member out, named with the node. *)
let test_members () =
  let fs = get (files [ (Target.ocaml, Trees.tiny ~ox:false) ]) in
  let step = file "Tiny.Step.fst" fs in
  List.iter
    (fun sub ->
      if not (contains ~sub step) then Alcotest.failf "lacks %S:\n%s" sub step)
    [
      "   - set_a: Store: WireGen.OCaml has no primitive that writes the buffer";
      "let a (buf:P.buf) (v:P.int{0 <= v /\\ v + 3 <= P.length buf}) : P.int =";
      "type record = { a : P.int; b : P.int }";
    ];
  let iface = file "Tiny.StepProof.fsti" fs in
  if not (contains ~sub:"   - a" iface) then Alcotest.failf "lacks a:\n%s" iface

(* The fold refuses what F* has no model for, naming the node. *)
let test_refused () =
  let tiny = Trees.tiny ~ox:false in
  let swap f (m : Ir.modl) =
    {
      m with
      items =
        List.map
          (function
            | Ir.Fn (fn : Ir.fn) when fn.name = "fold_step_within" ->
                Ir.Fn { fn with body = f fn.body }
            | i -> i)
          m.items;
    }
  in
  let refused name m expected =
    match files [ (Target.ocaml, m) ] with
    | Ok _ -> Alcotest.failf "%s: accepted" name
    | Error e -> Alcotest.(check string) name expected e
  in
  refused "lanes"
    (swap (fun _ -> Ir.Lane (Sum, [])) tiny)
    "fold_step_within: Lane: F* has no model of a SIMD register";
  refused "runtime"
    (swap (fun _ -> Ir.Rt ("Errors.check_unsigned", [])) tiny)
    "fold_step_within: Rt Errors.check_unsigned: F* has no model of the runtime";
  refused "slices"
    (swap
       (function
         | Ir.Guard g -> Ir.Guard { g with rest = Some (Ir.var "rest" Window) }
         | e -> e)
       tiny)
    "fold_step_within: Guard.rest: F* has no model of a slice a guard splits";
  (match files [ (Target.rust, tiny) ] with
  | Ok _ -> Alcotest.fail "rust: accepted"
  | Error e ->
      Alcotest.(check string)
        "rust"
        "the Rust target: the F* proof covers the modules of the OCaml and \
         OxCaml targets"
        e);
  refused "no fold" { tiny with items = [] } "Tiny: no fold with a visitor"

(* A while loop and a join that jumps to itself are recursive functions
   with their measure. *)
let test_loops () =
  let tiny = Trees.tiny ~ox:false in
  let m = { tiny with items = tiny.items @ Trees.loops.items } in
  let step = file "Tiny.Step.fst" (get (files [ (Target.ocaml, m) ])) in
  List.iter
    (fun sub ->
      if not (contains ~sub step) then Alcotest.failf "lacks %S:\n%s" sub step)
    [
      "let rec loop_1 (c:P.int) (i:P.int) : Tot (P.int & P.int) (decreases (n \
       - i)) =";
      "let rec go (j:P.int) : Tot P.int (decreases (k - j)) =";
    ]

(* A loop without its measure is left out, named. *)
let test_no_measure () =
  let tiny = Trees.tiny ~ox:false in
  let loops =
    List.map
      (function Ir.Fn (f : Ir.fn) -> Ir.Fn { f with requires = [] } | i -> i)
      Trees.loops.items
  in
  let m = { tiny with items = tiny.items @ loops } in
  let step = file "Tiny.Step.fst" (get (files [ (Target.ocaml, m) ])) in
  List.iter
    (fun sub ->
      if not (contains ~sub step) then Alcotest.failf "lacks %S:\n%s" sub step)
    [
      "   - count: a While without a Decreases measure: F* cannot prove it ends";
      "   - last: the Join go, which jumps to itself, without a Decreases \
       measure: F* cannot prove it ends";
    ]

let suite =
  ( "wire_fstar",
    [
      Alcotest.test_case "layout" `Quick test_layout;
      Alcotest.test_case "guards" `Quick test_guard;
      Alcotest.test_case "facts" `Quick test_facts;
      Alcotest.test_case "members" `Quick test_members;
      Alcotest.test_case "refused" `Quick test_refused;
      Alcotest.test_case "loops" `Quick test_loops;
      Alcotest.test_case "no measure" `Quick test_no_measure;
    ] )
