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

(* The OCaml and OxCaml trees of Tiny give the files of the proof's layout,
   the Visitor and the Flat reading shared. *)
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
           "NarrowStep.fst";
           "StepProof.fsti";
           "StepProof.fst";
           "NarrowStepProof.fsti";
           "NarrowStepProof.fst";
           "OxStep.fst";
           "OxNarrowStep.fst";
           "OxStepProof.fsti";
           "OxStepProof.fst";
           "OxNarrowStepProof.fsti";
           "OxNarrowStepProof.fst";
           "FramesProof.fsti";
           "FramesProof.fst";
           "NarrowFramesProof.fsti";
           "NarrowFramesProof.fst";
           "OxFramesProof.fsti";
           "OxFramesProof.fst";
           "OxNarrowFramesProof.fsti";
           "OxNarrowFramesProof.fst";
           "WriteProof.fst";
           "OxWriteProof.fst";
           "CheckProof.fst";
           "OxCheckProof.fst";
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

let has ~what text subs =
  List.iter
    (fun sub ->
      if not (contains ~sub text) then
        Alcotest.failf "%s lacks %S:\n%s" what sub text)
    subs

(* A module that loads on every width of [int] has its step module again
   with the [int] of that width, each operation and bound the width decides
   named in WireGen.Narrow; one that holds an integer of more than 31 bits
   has none. *)
let test_narrow () =
  let tiny = Trees.tiny ~ox:false in
  let fs = get (files [ (Target.ocaml, tiny) ]) in
  let narrow = file "Tiny.NarrowStep.fst" fs in
  has ~what:"Tiny.NarrowStep.fst" narrow
    [
      "module Tiny.NarrowStep\n";
      "module N = WireGen.Narrow\n";
      "let base : (base:N.int{0 <= base /\\ base + len <= P.length buf}) = off \
       in";
      "(N.int64_of_int (P.u16be buf (N.add w 1)))";
    ];
  List.iter
    (fun sub ->
      if contains ~sub narrow then
        Alcotest.failf "Tiny.NarrowStep.fst holds %S:\n%s" sub narrow)
    [ "P.int{"; "P.buf)"; "P.add "; "(R.sub "; "144115188075855" ];
  let fs = get (files [ (Target.ocaml, { tiny with wide = true }) ]) in
  Alcotest.(check bool)
    "no narrow module" false
    (List.mem_assoc "Tiny.NarrowStep.fst" fs)

(* A member is printed beside the fold; one with a node F* has no model of
   is left out, named with the node. *)
let test_members () =
  let tiny = Trees.tiny ~ox:false in
  let lane =
    Ir.Fn
      {
        name = "lanes";
        params = [];
        requires = [];
        ret = Rep Int;
        attrs = [];
        body = Lane (Sum, []);
        doc = None;
      }
  in
  let fs =
    get (files [ (Target.ocaml, { tiny with items = lane :: tiny.items }) ])
  in
  let step = file "Tiny.Step.fst" fs in
  has ~what:"Tiny.Step.fst" step
    [
      "   - lanes: Lane: F* has no model of a SIMD register";
      "let a (buf:P.buf) (v:P.int{0 <= v /\\ v + 3 <= P.length buf}) : P.int =";
      "type record = { a : P.int; b : P.int }";
    ];
  let iface = file "Tiny.StepProof.fsti" fs in
  if not (contains ~sub:"   - a" iface) then Alcotest.failf "lacks a:\n%s" iface

(* A store answers the buffer it leaves; a writer threads it through the
   setters it calls; a raise of Invalid_argument is unreachable under the
   precondition read off its tests. *)
let test_stores () =
  let fs = get (files [ (Target.ocaml, Trees.tiny ~ox:false) ]) in
  has ~what:"Tiny.Step.fst" (file "Tiny.Step.fst" fs)
    [
      "let set_a_pre (buf:P.buf) (v:P.int{0 <= v /\\ v + 3 <= P.length buf}) \
       (x:P.int) : bool =";
      ": Pure (b:P.buf{P.length b == P.length buf}) (requires set_a_pre buf v \
       x) (ensures fun _ -> True) =";
      "(R.unreachable ())";
      "(R.set_u8 buf v x)";
      "(R.set_u16be buf (P.add v 1) x)";
      "let buf : (b:P.buf{P.length b == P.length buf}) = (set_a buf v a) in";
    ];
  let fs = get (files [ (Target.oxcaml, Trees.tiny ~ox:true) ]) in
  has ~what:"Tiny.OxStep.fst"
    (file "Tiny.OxStep.fst" fs)
    [ "(R.set_u16be_at buf (P.int64_add v 1) x)" ]

(* Each writer is proved to leave a record the fold reads with the values it
   wrote; each check and decoder to accept what the fold accepts. *)
let test_theorems () =
  let fs = get (files [ (Target.ocaml, Trees.tiny ~ox:false) ]) in
  has ~what:"Tiny.WriteProof.fst"
    (file "Tiny.WriteProof.fst" fs)
    [
      "(requires set_a_pre buf v x /\\ 3 <= len /\\ v + len <= P.length buf)";
      "(ensures fold_step (set_a buf v x) v len init ==";
      "Flat.flat_set_a x (fun () -> S.invalid init) (SP.visit init)";
      "Flat.flat_set_a_b a b (fun () -> S.invalid init) (SP.visit init)";
    ];
  has ~what:"Tiny.Flat.fsti" (file "Tiny.Flat.fsti" fs)
    [
      "let flat_set_b (#r:Type) (x0:P.int) (invalid:unit -> r)";
      "if not ((x0 >= 4)) then invalid () else\n  valid f_a1 x0";
    ];
  has ~what:"Tiny.CheckProof.fst"
    (file "Tiny.CheckProof.fst" fs)
    [
      "(ensures R.is_ok (check buf off) ==";
      "(0 <= off && off <= P.length buf && Flat.flat (fun () -> false) (fun x0 \
       x1 -> true) (Seq.slice buf off (P.length buf))))";
      "(ensures (match (decode buf off) with R.Ok r -> Some #(P.int & P.int) \
       ((r).a, (r).b) | R.Error _ -> None) ==";
      "(fun x0 x1 -> Some (x0, x1))";
    ]

(* A check of the [len] bytes at [off], the rest of the buffer by default,
   is proved over that window. *)
let test_check_len () =
  let tiny = Trees.tiny ~ox:false in
  let fs =
    get
      (files
         [
           ( Target.ocaml,
             { tiny with items = tiny.items @ [ Trees.tiny_check_len ] } );
         ])
  in
  has ~what:"Tiny.CheckProof.fst"
    (file "Tiny.CheckProof.fst" fs)
    [
      "let check_len_is_3d (len:option P.int) (buf:P.buf) (off:P.int)";
      "(ensures R.is_ok (check_len len buf off) ==";
      "(Seq.slice buf off (off + (match len with Some l -> l | None -> \
       P.length buf - off)))";
    ]

(* A function cut out of a walk takes as given what its caller holds: the
   bytes of a window it opens at its position, where a flag it takes is set
   if under one, and the range of a value it wraps in a carrier. *)
let test_cut_binders () =
  let tiny = Trees.tiny ~ox:false in
  let buf = Ir.var "buf" Window and known = Ir.var "known" Bool in
  let base = Ir.var "base" (Rep Int) and x = Ir.var "x" (Rep Int) in
  let g = Ir.var "g" Window in
  let off = Ir.var "off" (Rep Int) in
  let r = Ir.var "r" Window and h = Ir.var "h" Window in
  let u16 w : Ir.t =
    Load
      {
        win = w;
        at = 0;
        width = W16;
        endian = Big;
        sign = Unsigned;
        into = Int;
      }
  in
  let within win of_ known in_ : Ir.t =
    Within { win; of_ = Var of_; at = Var base; known; in_ }
  in
  let fn name params ret body =
    Ir.Fn { name; params; requires = []; ret; attrs = []; body; doc = None }
  in
  let items =
    [
      fn "frame"
        [ (Pos, buf); (Lab "known", known); (Pos, base) ]
        (Rep Int)
        (If (Var known, within g buf 2 (u16 g), Int (Int, 0L)));
      fn "wrapped" [ (Pos, x) ] (Carrier U8) (Wrap (U8, Var x));
      fn "nested"
        [ (Pos, buf); (Pos, off) ]
        (Rep Int)
        (Within
           {
             win = r;
             of_ = Var buf;
             at = Var off;
             known = 0;
             in_ =
               Within
                 {
                   win = h;
                   of_ = Var r;
                   at = Int (Int, 0L);
                   known = 2;
                   in_ = u16 h;
                 };
           });
    ]
  in
  let fs =
    get (files [ (Target.ocaml, { tiny with items = items @ tiny.items }) ])
  in
  has ~what:"Tiny.Step.fst" (file "Tiny.Step.fst" fs)
    [
      "(base:P.int{(known ==> (0 <= base /\\ base + 2 <= P.length buf))})";
      "let wrapped (x:R.uint8)";
      "let nested (buf:P.buf) (off:P.int{0 <= off /\\ off + 2 <= P.length buf})";
    ]

(* A cut that opens its window at the position it takes requires, where
   Lower states it, that the window spans the bytes a parameter counts; on
   OxCaml, where a position is an [int64], the position is not negative. *)
let test_entry_spans () =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let n = Ir.var "n" (Rep Int) and r = Ir.var "r" Window in
  let fn name =
    Ir.Fn
      {
        name;
        params = [ (Pos, buf); (Pos, off); (Pos, n) ];
        requires = (if name = "spans" then [ Spans (r, n) ] else []);
        ret = Rep Int;
        attrs = [];
        body =
          Within
            { win = r; of_ = Var buf; at = Var off; known = 0; in_ = Var n };
        doc = None;
      }
  in
  let step ~ox target =
    let tiny = Trees.tiny ~ox in
    let fs =
      get
        (files
           [
             (target, { tiny with items = fn "spans" :: fn "at" :: tiny.items });
           ])
    in
    file (if ox then "Tiny.OxStep.fst" else "Tiny.Step.fst") fs
  in
  has ~what:"Tiny.Step.fst"
    (step ~ox:false Target.ocaml)
    [
      "(n:P.int{0 <= n /\\ 0 <= off /\\ off + n <= P.length buf})";
      "let at (buf:P.buf) (off:P.int) (n:P.int)";
    ];
  has ~what:"Tiny.OxStep.fst"
    (step ~ox:true Target.oxcaml)
    [ "let at (buf:P.buf) (off:P.int{0 <= off}) (n:P.int)" ]

(* The refusals, each the node, type or shape F* has no model of and why,
   in one list. *)
let test_refusals () =
  Alcotest.(check (list string))
    "refusals"
    [
      "String";
      "Slice";
      "Array";
      "Ref";
      "List";
      "Fun";
      "Lane";
      "Checked";
      "Length of an array";
      "Index";
      "a Store in a function that answers a value";
      "Guard.rest";
      "Each";
      "Lambda";
      "Rt";
      "Extern";
      "Apply of a computed closure";
      "Make";
      "Match";
      "Fail";
      "Catch";
      "Return before the end of its function";
      "Invalid_arg";
      "a Join that assigns a mutable local";
      "a window of a computed term";
      "Rec";
      "Named";
      "Variant";
      "Sub";
      "the Rust target";
    ]
    (List.map fst Wire_fstar.Private.refusals)

(* A writer that answers a value is refused, named; a raise after a store
   is ruled out by a precondition that reads the stored bytes. *)
let test_refused_members () =
  let tiny = Trees.tiny ~ox:false in
  let with_member f =
    let fs =
      get (files [ (Target.ocaml, { tiny with items = f :: tiny.items }) ])
    in
    file "Tiny.Step.fst" fs
  in
  let buf = Ir.var "buf" Window and v = Ir.var "v" Window in
  let store : Ir.t =
    Store { win = v; at = 0; width = W8; endian = Big; value = Int (Int, 1L) }
  in
  let fn name ret body =
    Ir.Fn
      {
        name;
        params = [ (Pos, buf); (Pos, v) ];
        requires = [ Holds (v, 3) ];
        ret;
        attrs = [];
        body;
        doc = None;
      }
  in
  has ~what:"Tiny.Step.fst"
    (with_member (fn "answers" (Rep Int) (Seq [ store; Int (Int, 0L) ])))
    [
      "   - answers: a Store in a function that answers a value: F* models a \
       function that writes as the bytes it leaves";
    ];
  has ~what:"Tiny.Step.fst"
    (with_member (fn "late" Unit (Seq [ store; Invalid_arg "late" ])))
    [
      "let late_pre (buf:P.buf) (v:P.int{0 <= v /\\ v + 3 <= P.length buf}) : \
       bool =\n\
       let buf : (b:P.buf{P.length b == P.length buf}) = (R.set_u8 buf v 1) in";
      "let _ = (R.unreachable ()) in";
    ];
  has ~what:"Tiny.Step.fst"
    (with_member
       (fn "unread" Unit (Rt ("Errors.check_unsigned", [ (Pos, Var v) ]))))
    [
      "   - unread: Rt Errors.check_unsigned of no literal width: F* has no \
       model of the runtime";
    ]

(* A raise under a match on an option is unreachable where the match's case
   says so: the precondition is the match, each case's condition. *)
let test_option_match () =
  let tiny = Trees.tiny ~ox:false in
  let buf = Ir.var "buf" Window
  and len = Ir.var "len" (Option (Rep Int))
  and l = Ir.var "l" (Rep Int) in
  let body : Ir.t =
    Match
      ( Var len,
        [
          ( "Some",
            [ l ],
            If
              ( Cmp (Int, Signed, Lt, Var l, Int (Int, 0L)),
                Invalid_arg "pick",
                Var l ) );
          ("None", [], Int (Int, 0L));
        ] )
  in
  let pick =
    Ir.Fn
      {
        name = "pick";
        params = [ (Pos, buf); (Opt "len", len) ];
        requires = [];
        ret = Rep Int;
        attrs = [];
        body;
        doc = None;
      }
  in
  let fs =
    get (files [ (Target.ocaml, { tiny with items = pick :: tiny.items }) ])
  in
  has ~what:"Tiny.Step.fst" (file "Tiny.Step.fst" fs)
    [
      "let pick_pre (buf:P.buf) (len:(option P.int)) : bool =\n\
       (match len with\n\
       | Some l -> (\n\
       if (P.lt l 0) then false else\n\
       true\n\
       )\n\
       | None -> (\n\
       true\n\
       ))";
    ]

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
    (swap (fun _ -> Ir.Rt ("Errors.check_enum", [])) tiny)
    "fold_step_within: Rt Errors.check_enum: F* has no model of the runtime";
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

(* A value of a fold cut where it is handed, a mask of a shifted load, has
   the fact of each operation in it: the shift is the byte it keeps. *)
let test_cut_facts () =
  let rec subst (v : Ir.var) x (e : Ir.t) : Ir.t =
    match e with Var u when u.id = v.id -> x | e -> Ir.map (subst v x) e
  in
  let rec cut (e : Ir.t) : Ir.t =
    match e with
    | Let (t, Load l, b) ->
        let x : Ir.t =
          Op
            ( Int,
              And,
              Op
                ( Int,
                  Shr,
                  Load { l with endian = Little; into = Int },
                  Int (Int, 8L) ),
              Int (Int, 7L) )
        in
        subst t (Conv { from = Int; into = I64; sign = Unsigned; e = x }) b
    | e -> Ir.map cut e
  in
  let eth = Trees.ethernet in
  let m =
    {
      eth with
      items =
        List.map
          (function
            | Ir.Fn (f : Ir.fn) -> Ir.Fn { f with body = cut f.body } | i -> i)
          eth.items;
    }
  in
  let fs = get (files ~codec:"Ethernet" [ (Target.ocaml, m) ]) in
  has ~what:"Ethernet.StepProof.fst"
    (file "Ethernet.StepProof.fst" fs)
    [
      "(ensures ((P.lsr (R.u16le buf (P.add o0 12)) 8) == be buf (o0 + 13) 1))";
      "(ensures ((P.land (P.lsr (R.u16le buf (P.add o0 12)) 8) 7) == P.bits \
       (P.lsr (R.u16le buf (P.add o0 12)) 8) 0 3))";
    ]

(* A little-endian writer of a word of several values, the lowest first,
   reads each back at its bytes: little-endian, or as a byte; on OxCaml,
   each value as the bits of the bytes from its own up to the next's. *)
let test_le_stores () =
  let c =
    Wire.Codec.(
      make "Le"
        (fun x w y -> (x, w, y))
        [
          (Wire.Field.make "x" Wire.uint8 $ fun (x, _, _) -> x);
          ( Wire.Field.make "w" (Wire.bits ~width:15 Wire.U16) $ fun (_, w, _) ->
            w );
          (Wire.Field.make "y" Wire.uint8 $ fun (_, _, y) -> y);
        ])
  in
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths [ "x"; "w"; "y" ] ] c in
  let fs =
    get
      (Wire_fstar.Private.files ~codec:"Le"
         (Wire.Private.Gen.to_struct c)
         [
           (Target.ocaml, Wire_gen.ir Target.ocaml m);
           (Target.oxcaml, Wire_gen.ir Target.oxcaml m);
         ])
  in
  has ~what:"Le.WriteProof.fst"
    (file "Le.WriteProof.fst" fs)
    [
      "Pk.word32_fields_le x 0 [((P.lsl w 1), 8); (y, 24)];";
      "Pk.le_set_le_field s o 4";
      "be (R.set_le s o 4";
      "le (R.set_le s o 4";
      "Pk.word_fields 16 w 1 [];";
    ];
  has ~what:"Le.OxWriteProof.fst"
    (file "Le.OxWriteProof.fst" fs)
    [
      "Pk.tree_fields_le 32 (Pk.Node (Pk.Node (Pk.Leaf ((P.int64_of_int x), \
       0)) (Pk.Leaf ((P.int64_of_int w), 9))) (Pk.Leaf ((P.int64_of_int y), \
       24)));";
      "0 8 0 8;";
      "8 16 1 15;";
      "0 9 8 x;";
    ]

(* Two little-endian 32-bit values a writer stores as one 64-bit word are
   read back as the fields of their own bytes, though the word is wider
   than a [P.int]. *)
let test_le_word64 () =
  let c =
    Wire.Codec.(
      make "Le64"
        (fun x y -> (x, y))
        [
          (Wire.Field.make "x" Wire.uint32 $ fun (x, _) -> x);
          (Wire.Field.make "y" Wire.uint32 $ fun (_, y) -> y);
        ])
  in
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths [ "x"; "y" ] ] c in
  let fs =
    get
      (Wire_fstar.Private.files ~codec:"Le64"
         (Wire.Private.Gen.to_struct c)
         [
           (Target.ocaml, Wire_gen.ir Target.ocaml m);
           (Target.oxcaml, Wire_gen.ir Target.oxcaml m);
         ])
  in
  List.iter
    (fun name ->
      has ~what:name (file name fs)
        [
          "Pk.tree_fields_le 64 (Pk.Node (Pk.Leaf ((P.int64_of_int x), 0)) \
           (Pk.Leaf ((P.int64_of_int y), 32)));";
          "Pk.le_set_le_field s o 8";
        ])
    [ "Le64.WriteProof.fst"; "Le64.OxWriteProof.fst" ]

(* A big-endian word of bytes is read back by the lemma of its carrier: an
   [int32] word by [word32_fields], the OxCaml [int64] one stored in four
   bytes as a tree, each byte read as the value that fills it. *)
let test_be_stores () =
  let c =
    Wire.Codec.(
      make "Be"
        (fun a b c d -> (a, b, c, d))
        [
          (Wire.Field.make "a" Wire.uint8 $ fun (a, _, _, _) -> a);
          (Wire.Field.make "b" Wire.uint8 $ fun (_, b, _, _) -> b);
          (Wire.Field.make "c" Wire.uint8 $ fun (_, _, c, _) -> c);
          (Wire.Field.make "d" Wire.uint8 $ fun (_, _, _, d) -> d);
        ])
  in
  let m =
    Wire_gen.make ~folds:[ Wire_gen.fold_paths [ "a"; "b"; "c"; "d" ] ] c
  in
  let fs =
    get
      (Wire_fstar.Private.files ~codec:"Be"
         (Wire.Private.Gen.to_struct c)
         [
           (Target.ocaml, Wire_gen.ir Target.ocaml m);
           (Target.oxcaml, Wire_gen.ir Target.oxcaml m);
         ])
  in
  has ~what:"Be.WriteProof.fst"
    (file "Be.WriteProof.fst" fs)
    [ "Pk.word32_fields a 24 [(b, 16); (c, 8); (d, 0)];" ];
  let ox = file "Be.OxWriteProof.fst" fs in
  has ~what:"Be.OxWriteProof.fst" ox
    [ "Pk.tree_fields 32 "; "% 4294967296)) (o + 3) 1 == d" ];
  if contains ~sub:"Pk.word32_fields" ox then
    Alcotest.failf "an int64 word read as an int32 one:\n%s" ox

(* The F* files of the codec [c] whose fold hands out [paths], for both
   targets. *)
let codec_files name c paths =
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths paths ] c in
  get
    (Wire_fstar.Private.files ~codec:name
       (Wire.Private.Gen.to_struct c)
       [
         (Target.ocaml, Wire_gen.ir Target.ocaml m);
         (Target.oxcaml, Wire_gen.ir Target.oxcaml m);
       ])

(* A constraint's remainder and quotient read as F*'s on the unsigned
   values 3D reads, and the walk's checked ones answer their default where
   the divisor is zero, as OCaml does. *)
let test_div_rem () =
  let c0 =
    Wire.Field.make "c0" Wire.uint8 ~where:(fun r ->
        Wire.Expr.(Wire.Field.ref r mod Wire.int 2 = Wire.int 0))
  in
  let c1 =
    Wire.Field.make "c1" Wire.uint8 ~where:(fun r ->
        Wire.Expr.(Wire.Field.ref r / Wire.int 3 < Wire.int 50))
  in
  let c2 =
    Wire.Field.make "c2" Wire.uint8 ~where:(fun r ->
        Wire.Expr.(
          Wire.Field.ref c1 = Wire.int 0
          || Wire.Field.ref r = Wire.Field.ref c0 mod Wire.Field.ref c1))
  in
  let c =
    Wire.Codec.(
      make "Even"
        (fun a b c -> (a, b, c))
        [
          (c0 $ fun (a, _, _) -> a);
          (c1 $ fun (_, b, _) -> b);
          (c2 $ fun (_, _, c) -> c);
        ])
  in
  let fs = codec_files "Even" c [ "c0"; "c1"; "c2" ] in
  has ~what:"Even.Flat.fsti" (file "Even.Flat.fsti" fs)
    [
      "if not (((f_c01 % 2) = 0)) then invalid () else";
      "if not (((f_c12 / 3) < 50)) then invalid () else";
    ];
  has ~what:"Even.Step.fst" (file "Even.Step.fst" fs)
    [
      "(R.int64_rem f1_c0 2)";
      "(let x_1 = f1_c0 in let y_2 = f2_c1 in if y_2 = 0 then 0 else (R.rem \
       x_1 y_2))";
    ]

(* A float is read as its bits, which [P.<float>_of_bits] hands out and
   [P.<float>_bits] writes back. *)
let test_floats () =
  let c =
    Wire.Codec.(
      make "Floats"
        (fun a b -> (a, b))
        [
          (Wire.Field.make "a" Wire.float32be $ fun (a, _) -> a);
          (Wire.Field.make "b" Wire.float64 $ fun (_, b) -> b);
        ])
  in
  let fs = codec_files "Floats" c [ "a"; "b" ] in
  has ~what:"Floats.Flat.fsti"
    (file "Floats.Flat.fsti" fs)
    [ "valid (P.float32_of_bits f_a1) (P.float64_of_bits f_b2)" ];
  has ~what:"Floats.Visitor.fsti"
    (file "Floats.Visitor.fsti" fs)
    [ "val valid : t -> P.float32 -> P.float64 -> t" ];
  has ~what:"Floats.Step.fst"
    (file "Floats.Step.fst" fs)
    [
      "(S.valid init (P.float32_of_bits (R.int32_of_int (P.to_int f1_a))) \
       (P.float64_of_bits f2_b))";
      "(R.set_i32be buf w (P.float32_bits x))";
    ]

(* A writer that reads back a word of constrained bitfields unfolds the
   check of the bytes it wrote: on OxCaml the check loads two bytes and
   masks the low one, which the module states first as a fact; the OCaml
   check loads the byte itself. *)
let test_checked_back () =
  let bits name ~width hi =
    Wire.Field.make name (Wire.bits ~width Wire.U8) ~where:(fun r ->
        Wire.Expr.(Wire.Field.ref r <= Wire.int hi))
  in
  let c =
    Wire.Codec.(
      make "Bits"
        (fun a b c -> (a, b, c))
        [
          (bits "a" ~width:3 5 $ fun (a, _, _) -> a);
          (bits "b" ~width:5 20 $ fun (_, b, _) -> b);
          (Wire.Field.make "c" Wire.uint8 $ fun (_, _, c) -> c);
        ])
  in
  let fs = codec_files "Bits" c [ "a"; "b"; "c" ] in
  let ox = file "Bits.OxWriteProof.fst" fs in
  has ~what:"Bits.OxWriteProof.fst" ox
    [
      "let write_reads_back";
      "(ensures ((P.int64_logand (P.int64_of_int (P.u16le_at buf o0)) 255) == \
       be buf (o0) 1))";
    ];
  if contains ~sub:"let fact" (file "Bits.WriteProof.fst" fs) then
    Alcotest.failf "the OCaml reads-back states facts:\n%s"
      (file "Bits.WriteProof.fst" fs)

(* An optional field of a default hands out the bytes 3D reads where its
   condition holds and the default where it does not; one the codec never
   reads is its default, a unit in 3D. *)
let test_optional_or () =
  let gate = Wire.Field.make "gate" Wire.uint8 in
  let payload =
    Wire.Field.optional_or "payload"
      ~present:Wire.Expr.(Wire.Field.ref gate <> Wire.int 0)
      ~default:(Wire.UInt16.of_int 0xCAFE)
      Wire.uint16be
  in
  let c =
    Wire.Codec.(
      make "Gated"
        (fun g p -> (g, p))
        [ (gate $ fun (g, _) -> g); (payload $ fun (_, p) -> p) ])
  in
  let fs = codec_files "Gated" c [ "gate"; "payload" ] in
  has ~what:"Gated.Flat.fsti"
    (file "Gated.Flat.fsti" fs)
    [ "valid f_gate1 (if (f_gate1 <> 0) then f_payload2 else 51966)" ];
  has ~what:"Gated.Flat.fst" (file "Gated.Flat.fst" fs)
    [ "(if ((P.of_u8 c1) <> 0) then (P.of_u16 c2) else 51966)" ];
  let absent =
    Wire.Field.optional_or "v" ~present:(Wire.Expr.bool false)
      ~default:(Wire.UInt8.of_int 42) Wire.uint8
  in
  let c = Wire.Codec.(make "Absent" (fun v -> v) [ (absent $ fun v -> v) ]) in
  let fs = codec_files "Absent" c [ "v" ] in
  has ~what:"Absent.Flat.fsti" (file "Absent.Flat.fsti" fs) [ "  valid 42\n" ]

(* An optional field inside another is refused, named, since F* does not
   check 3d.exe's parser of such a codec in a usable time. *)
let test_nested_optional () =
  let tag = Wire.Field.make "tag" Wire.uint8 in
  let a = Wire.Field.make "a" Wire.uint8 in
  let inner =
    Wire.Codec.(
      make "Inner"
        (fun a _ -> a)
        [
          (a $ fun a -> a);
          ( Wire.Field.make "b" (Wire.byte_array ~size:(Wire.Field.ref a))
          $ fun _ -> "" );
        ])
  in
  let k = Wire.Field.make "k" Wire.uint8 in
  let mid =
    Wire.Codec.(
      make "Mid"
        (fun k o -> (k, o))
        [
          (k $ fun (k, _) -> k);
          ( Wire.Field.optional "i"
              ~present:Wire.Expr.(Wire.Field.ref k = Wire.int 1)
              (Wire.codec inner)
          $ fun (_, o) -> o );
        ])
  in
  let c =
    Wire.Codec.(
      make "Outer"
        (fun t o -> (t, o))
        [
          (tag $ fun (t, _) -> t);
          ( Wire.Field.optional "m"
              ~present:Wire.Expr.(Wire.Field.ref tag = Wire.int 1)
              (Wire.codec mid)
          $ fun (_, o) -> o );
        ])
  in
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths [ "tag" ] ] c in
  match
    Wire_fstar.Private.files ~codec:"Outer"
      (Wire.Private.Gen.to_struct c)
      [ (Target.ocaml, Wire_gen.ir Target.ocaml m) ]
  with
  | Ok _ -> Alcotest.fail "an optional inside an optional, read"
  | Error e ->
      if not (contains ~sub:"an optional field inside another" e) then
        Alcotest.failf "refused for %s" e

(* Each 3D type has a reading of its own, which a type that holds it calls
   once and goes on after: an optional codec is its casetype's reading of
   the codec's, and the lemma of each keeps the parsers of the types it
   holds folded, so that no lemma unfolds a type twice. *)
let test_per_type () =
  let tag = Wire.Field.make "tag" Wire.uint8 in
  let a = Wire.Field.make "a" Wire.uint8 in
  let inner =
    Wire.Codec.(
      make "Pair"
        (fun a b _ -> (a, b))
        [
          (a $ fun (a, _) -> a);
          (Wire.Field.make "b" Wire.uint8 $ fun (_, b) -> b);
          ( Wire.Field.make "c" (Wire.byte_array ~size:(Wire.Field.ref a))
          $ fun _ -> "" );
        ])
  in
  let c =
    Wire.Codec.(
      make "Once"
        (fun t o x -> (t, o, x))
        [
          (tag $ fun (t, _, _) -> t);
          ( Wire.Field.optional "o"
              ~present:Wire.Expr.(Wire.Field.ref tag = Wire.int 1)
              (Wire.codec inner)
          $ fun (_, o, _) -> o );
          (Wire.Field.make "x" Wire.uint8 $ fun (_, _, x) -> x);
        ])
  in
  let fs = codec_files "Once" c [ "tag"; "o.a"; "o.b"; "x" ] in
  let fsti = file "Once.Flat.fsti" fs in
  has ~what:"Once.Flat.fsti" fsti
    [
      "type pair_o = {\n  pair_a : P.int;\n  pair_b : P.int;\n}";
      "let read_opt_pair (q_present:bool) (s:bytes) : option (option pair_o & \
       nat) =\n\
      \  WireGen.Compose.opt_read q_present (read_pair s)";
      "  once'o : option pair_o;";
    ];
  let count text sub =
    let k = String.length sub in
    let rec go i n =
      if i + k > String.length text then n
      else go (i + 1) (if String.sub text i k = sub then n + 1 else n)
    in
    go 0 0
  in
  Alcotest.(check int)
    "the optional codec read once" 1
    (count fsti "match read_opt_pair");
  has ~what:"Once.Flat.fst" (file "Once.Flat.fst" fs)
    [
      "let node_opt_pair (k_present:FStar.Ghost.erased string) \
       (q_present:FStar.UInt8.t) (s:bytes)";
      "by (WireGen.Compose.unfold_node \"Once\" [`%Once.parser____WirePair; \
       `%Once.type____WirePair]";
      "  = if Seq.length s < 2 then";
      "by (WireGen.Compose.unfold_node \"Once\" []\n\
      \          [`%outs_pair; `%read_pair; `%to_pair])";
      "  node_once s;\n  flat_is_read invalid valid s";
    ]

(* The view of a byte string answers an OCaml string, the sequence of the
   bytes it copies out of the buffer; the empty one where it lies past the
   buffer. *)
let test_strings () =
  let c =
    Wire.Codec.(
      make "Str"
        (fun a s -> (a, s))
        [
          (Wire.Field.make "a" Wire.uint16 $ fun (a, _) -> a);
          ( Wire.Field.make "s" (Wire.byte_array ~size:(Wire.int 3))
          $ fun (_, s) -> s );
        ])
  in
  let fs = codec_files "Str" c [ "a" ] in
  List.iter
    (fun name ->
      has ~what:name (file name fs)
        [
          "let s (v:t{0 <= (v).off /\\ (v).off + 5 <= P.length (v).buf}) : \
           R.string =";
          "then R.empty_string else";
          "let s : (s:P.int{0 <= s /\\ s + 3 <= P.length buf}) =";
          "(R.sub_string buf s 3)";
        ])
    [ "Str.Step.fst"; "Str.OxStep.fst" ]

(* Where the module leaves the fold out, its loops calling the walk of a
   window itself, as for a codec with no output, the proof is of the walk
   alone. *)
let test_walk_alone () =
  let tiny = Trees.tiny ~ox:false in
  let items =
    List.filter
      (function Ir.Fn (f : Ir.fn) -> f.name <> "fold_step" | _ -> true)
      tiny.items
  in
  let fs = get (files [ (Target.ocaml, { tiny with items }) ]) in
  let proof = file "Tiny.StepProof.fsti" fs in
  has ~what:"Tiny.StepProof.fsti" proof [ "val fold_step_within_is_3d" ];
  if contains ~sub:"val fold_step_is_3d" proof then
    Alcotest.failf "a theorem of the fold the module leaves out:\n%s" proof

(* All the bytes left in the window, which 3D reads as [all_bytes], are
   read as taking them; their view, the string up to the end its check
   found, takes that end in the buffer, and so does each function that
   hands it the view. *)
let test_all_bytes () =
  let c =
    Wire.Codec.(
      make "Rest"
        (fun a r -> (a, r))
        [
          (Wire.Field.make "a" Wire.uint8 $ fun (a, _) -> a);
          (Wire.Field.make "r" Wire.all_bytes $ fun (_, r) -> r);
        ])
  in
  let fs = codec_files "Rest" c [ "a" ] in
  has ~what:"Rest.Flat.fst" (file "Rest.Flat.fst" fs) [ "let all_bytes_eq" ];
  has ~what:"Rest.Step.fst" (file "Rest.Step.fst" fs)
    [
      "let r (v:t{(v).off <= (v).stop /\\ (v).stop <= P.length (v).buf";
      "let of_view (v:t{(v).off <= (v).stop /\\ (v).stop <= P.length (v).buf";
    ];
  (* A fold of no field hands its visitor the accumulator alone, as its
     visitor declares [valid]. *)
  let fs = codec_files "Rest" c [] in
  has ~what:"Rest.Visitor.fsti"
    (file "Rest.Visitor.fsti" fs)
    [ "val valid : t -> t" ];
  has ~what:"Rest.Step.fst" (file "Rest.Step.fst" fs) [ "(S.valid init)" ]

(* A NUL-terminated string, alone in its window or in a region of its own,
   is read up to its first zero, as 3D's [zeroterm] is; the walk's scan is
   the same count. One past a byte the check does not load is refused: the
   check scans it at an offset whose sign it does not test. *)
let test_nul_terminated () =
  let one n t =
    Wire.Codec.make n
      (fun v -> v)
      Wire.Codec.[ (Wire.Field.make "v" t $ fun v -> v) ]
  in
  let past =
    Wire.Codec.make "Past"
      (fun tag s -> (tag, s))
      Wire.Codec.
        [
          Wire.Field.make "tag" Wire.uint8 $ fst;
          Wire.Field.make "s" (Wire.codec (one "PastS" Wire.zeroterm)) $ snd;
        ]
  in
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths [] ] past in
  (match
     Wire_fstar.Private.files ~codec:"Past"
       (Wire.Private.Gen.to_struct past)
       [ (Target.ocaml, Wire_gen.ir Target.ocaml m) ]
   with
  | Ok _ -> Alcotest.fail "a scan past a byte the check does not load proves"
  | Error e ->
      if not (contains ~sub:"a scan past the start of its record" e) then
        Alcotest.failf "refused for %s" e);
  let fs = codec_files "Zt" (one "Zt" Wire.zeroterm) [] in
  has ~what:"Zt.Flat.fsti" (file "Zt.Flat.fsti" fs)
    [ "module R = WireGen.Runtime"; "let q1 = R.nul_in s 0 (len - 0) in" ];
  has ~what:"Zt.Flat.fst" (file "Zt.Flat.fst" fs)
    [ "let rec string_parse"; "--ifuel 2" ];
  has ~what:"Zt.Step.fst" (file "Zt.Step.fst" fs) [ "(R.nul_end buf " ];
  let fs =
    codec_files "Ztm" (one "Ztm" (Wire.zeroterm_at_most ~size:(Wire.int 8))) []
  in
  has ~what:"Ztm.Flat.fsti" (file "Ztm.Flat.fsti" fs)
    [ "if len < 8 then invalid () else"; "if R.nul_in s 0 8 < 0 then" ]

(* The bytes left in a window, each zero, are tested as 3D's [all_zeros]
   reads them; the walk's scan is the same test. *)
let test_all_zeros () =
  let c =
    Wire.Codec.make "Zeros"
      (fun v -> v)
      Wire.Codec.[ (Wire.Field.make "v" Wire.all_zeros $ fun v -> v) ]
  in
  let fs = codec_files "Zeros" c [] in
  has ~what:"Zeros.Flat.fsti"
    (file "Zeros.Flat.fsti" fs)
    [ "module R = WireGen.Runtime"; "if not (R.zeros_in s 0 (len - 0))" ];
  has ~what:"Zeros.Flat.fst" (file "Zeros.Flat.fst" fs)
    [ "let rec zeros_parse"; "--ifuel 2" ];
  has ~what:"Zeros.Step.fst" (file "Zeros.Step.fst" fs) [ "(R.zeros buf " ]

(* A tail past a span and an optional field is cut into a function of its
   own, which counts the bytes left past the span: its binder states that
   the window holds the span's end, as the caller's test showed, so the
   count is not negative, in the check and in the walk of a frame. *)
let test_tail_reaches () =
  let gate = Wire.Field.make "gate" Wire.uint8 in
  let len = Wire.Field.make "len" Wire.uint8 in
  let span =
    Wire.Field.make "span" (Wire.byte_array ~size:(Wire.Field.ref len))
  in
  let payload =
    Wire.Field.optional "payload"
      ~present:Wire.Expr.(Wire.Field.ref gate <> Wire.int 0)
      Wire.uint16be
  in
  let tail = Wire.Field.make "tail" Wire.all_zeros in
  let c =
    Wire.Codec.make "Reach"
      (fun g _ s p t -> (g, s, p, t))
      Wire.Codec.
        [
          (gate $ fun (g, _, _, _) -> g);
          (len $ fun (_, s, _, _) -> Wire.UInt8.of_int (String.length s));
          (span $ fun (_, s, _, _) -> s);
          (payload $ fun (_, _, p, _) -> p);
          (tail $ fun (_, _, _, t) -> t);
        ]
  in
  let fs = codec_files "Reach" c [ "gate"; "len"; "payload" ] in
  has ~what:"Reach.Step.fst" (file "Reach.Step.fst" fs) [ "/\\ e <= len})" ];
  has ~what:"Reach.OxStep.fst" (file "Reach.OxStep.fst" fs) [ "/\\ e <= len})" ];
  has ~what:"Reach.Step.fst (frame)" (file "Reach.Step.fst" fs)
    [ "/\\ base + stop <= P.length buf}) (current:S.t)"; "/\\ e <= stop})" ]

(* A casetype is read as its tag, then the body of the case the tag
   selects, tested in order; the value 3D's parser builds of it holds each
   case as the casetype on its test, with a value in both cases. *)
let test_casetype () =
  let c =
    Fuzz_gen.(
      codec
        (casetype_u8 "Pay"
           [
             case ~index:1 uint16be
               ~inject:(fun v -> `A v)
               ~project:(function `A v -> Some v | _ -> None);
             default_case ~tag:0xFF uint8
               ~inject:(fun t v -> `B (t, v))
               ~project:(function `B (t, v) -> Some (t, v) | _ -> None);
           ]))
  in
  let fs = codec_files "Pay" c [ "v.case_1"; "v.default" ] in
  has ~what:"Pay.Flat.fsti" (file "Pay.Flat.fsti" fs)
    [
      "if f_v1 = 1 then (";
      "let f_case_12 = be s 1 2 in";
      "valid (if true then Some (f_case_12) else None) (if false then Some (0) \
       else None)";
    ];
  has ~what:"Pay.Flat.fst" (file "Pay.Flat.fst" fs)
    [ "(WireGen.Lib3d.ite_split b3 (fun _ y4 -> true) (fun _ y4 -> false))" ]

(* A casetype on a signed tag reads the tag unsigned, as 3D does, and
   selects each case by the bit pattern of its label, as 3D's switch does.
   The loop over an index carries the tag as an [int64], a 64-bit pattern,
   of which no range from below 0 is stated. *)
let signed_codec =
  let typ =
    Wire.casetype "Sig" Wire.int8
      [
        Wire.case ~index:(Wire.SInt8.of_int (-1)) Wire.uint16be
          ~inject:(fun v -> `A v)
          ~project:(function `A v -> Some v | _ -> None);
        Wire.case ~index:(Wire.SInt8.of_int (-2)) Wire.uint32be
          ~inject:(fun v -> `B v)
          ~project:(function `B v -> Some v | _ -> None);
      ]
  in
  Wire.Codec.make "Sig" Fun.id Wire.Codec.[ Wire.Field.make "v" typ $ Fun.id ]

let test_signed_casetype () =
  let fs = codec_files "Sig" signed_codec [ "v.case_m1"; "v.case_m2" ] in
  has ~what:"Sig.Flat.fsti" (file "Sig.Flat.fsti" fs)
    [ "let f_v1 = be s 0 1 in"; "if f_v1 = 255 then ("; "if f_v1 = 254 then (" ];
  let step = file "Sig.Step.fst" fs in
  has ~what:"Sig.Step.fst" step [ "(f1_anon_c:P.int64{True})" ];
  if contains ~sub:"(-128) <= f1_anon_c" step then
    Alcotest.failf "Sig.Step.fst states a signed range of a pattern:\n%s" step

(* The loop over an index is typed against the walk folded over its frames,
   which its loop keeps of the frames left, the frame it carries the one
   before [i]; the theorem states that fold as the walk of each window. *)
let test_index_loop () =
  let fs = codec_files "Sig" signed_codec [ "v.case_m1"; "v.case_m2" ] in
  let step = file "Sig.Step.fst" fs in
  has ~what:"Sig.Step.fst" step
    [
      "let rec fold_step_indexed (buf:P.buf) (offs lens:P.array) (n i:int) \
       (acc:S.t)";
      "(ensures fun r -> r == fold_step_indexed buf offs lens (P.array_length \
       offs) 0 init)";
      "fold_step_indexed buf offs lens (P.array_length offs) (i - 1) acc == \
       fold_step_indexed buf offs lens (P.array_length offs) 0 init /\\ (i <= \
       (P.array_length offs) ==> (base_c == (P.unsafe_get offs (i - 1))";
      "loop_1 acc base_c stop_c known_c f1_anon_c i ()";
    ];
  has ~what:"Sig.Fold.fst" (file "Sig.Fold.fst" fs)
    [
      "FP.frame_is_within buf (P.length buf) known base stop acc \
       (fold_step_index_ahead buf known base);";
      "(ensures fold_step_index buf offs lens init == frames buf offs lens 0 \
       init)";
    ];
  has ~what:"Sig.OxStep.fst" (file "Sig.OxStep.fst" fs)
    [
      "base_c == (P.int64_of_int (P.unsafe_get offs (i - 1)))";
      "known_c == fold_step_index_known (P.int64_of_int (P.length buf)) base_c \
       stop_c";
    ];
  has ~what:"Sig.OxStep.fst" (file "Sig.OxStep.fst" fs)
    [
      "(p:int{p == cursor}) (acc:S.t)\n  : Lemma (fold_step_slots_short buf";
      "fold_step_index_frame buf (P.length buf) true cursor (P.int64_of_int \
       stride) acc";
      "(stride < 3 ==> fold_step_slots_short buf stride (off + len - stride) \
       cursor acc == fold_step_slots_short buf stride (off + len - stride) off \
       init)";
      "/\\ not (if (P.lt stride 3) then (P.int64_le cursor last) else \
       (P.int64_le cursor last))";
    ];
  has ~what:"Sig.OxFold.fst" (file "Sig.OxFold.fst" fs)
    [
      "assert (P.offset (P.int64_of_int stride) == stride);";
      "(ensures fold_step_frames buf off len stride init ==";
      "module FP = Sig.OxFramesProof";
      "assert (P.offset base == P.unsafe_get offs i);";
      "(ensures fold_step_index buf offs lens init == frames buf offs lens 0 \
       init)";
    ]

(* The error of a refused window calls [validate]: where [validate] is not
   modelled it is refused by that name, and the functions that call it
   after it, so that no module names a function it does not hold. *)
let test_window_unmodelled () =
  let code =
    Wire.enum "WideCode"
      [ ("Zero", 0); ("One", 1); ("High", 0xBEEF) ]
      Wire.uint16be
  in
  let c =
    Wire.Codec.make "Codes" Fun.id
      Wire.Codec.
        [ Wire.Field.make "v" (Wire.array ~len:(Wire.int 2) code) $ Fun.id ]
  in
  let fs = codec_files "Codes" c [] in
  let step = file "Codes.Step.fst" fs in
  has ~what:"Codes.Step.fst" step
    [
      "- validate: Call of refused, which F* does not model";
      "- window_error: Call of validate, which F* does not model";
      "- slot_error: Call of window_error, which F* does not model";
      "- frame_error: Call of window_error, which F* does not model";
    ];
  List.iter
    (fun name ->
      match List.assoc_opt name fs with
      | Some text when contains ~sub:"validate" text ->
          Alcotest.failf "%s names validate:\n%s" name text
      | _ -> ())
    [ "Codes.Fold.fst"; "Codes.OxFold.fst" ]

(* A list of elements of a fixed width that any bytes fill is read as its
   bytes, its size a multiple of the width, as 3D's list of them is. *)
let test_lists () =
  let c = Fuzz_gen.(codec (repeat ~bytes:7 uint16be)) in
  let fs = codec_files "Rep" c [ "_total" ] in
  has ~what:"Rep.Flat.fsti" (file "Rep.Flat.fsti" fs)
    [
      "let p2 = 2 + f__total1 in"; "if f__total1 % 2 <> 0 then invalid () else";
    ];
  has ~what:"Rep.Flat.fst" (file "Rep.Flat.fst" fs)
    [ "let nlist_uint16be"; "fldata_list_total EP.parse____UINT16BE" ]

(* A list of records of words with no condition, which any bytes fill, is
   read as its bytes, as 3D's list of any parser that is total and of a
   constant size is; one of floats as that of their bits. *)
let test_record_lists () =
  let pair =
    Wire.Codec.make "Pair"
      (fun a b -> (a, b))
      Wire.Codec.
        [
          Wire.Field.make "a" Wire.uint8 $ fst;
          Wire.Field.make "b" Wire.uint16be $ snd;
        ]
  in
  let n = Wire.Field.make "n" Wire.uint8 in
  let c =
    Wire.Codec.make "Pairs"
      (fun n items -> (n, items))
      Wire.Codec.
        [
          n $ fst;
          Wire.Field.repeat "items" ~size:(Wire.Field.ref n) (Wire.codec pair)
          $ snd;
        ]
  in
  let fs = codec_files "Pairs" c [ "n" ] in
  has ~what:"Pairs.Flat.fsti"
    (file "Pairs.Flat.fsti" fs)
    [ "let p2 = 1 + f_n1 in"; "if f_n1 % 3 <> 0 then invalid () else" ];
  has ~what:"Pairs.Flat.fst" (file "Pairs.Flat.fst" fs)
    [ "let nlist_total_3"; "k.LP.parser_kind_low == 3"; "U32.v n % 3 == 0" ];
  let c =
    Wire.Codec.make "Floats"
      (fun v -> v)
      Wire.Codec.
        [
          ( Wire.Field.make "v" (Wire.array ~len:(Wire.int 5) Wire.float64be)
          $ fun v -> v );
        ]
  in
  let fs = codec_files "Floats" c [] in
  has ~what:"Floats.Flat.fst"
    (file "Floats.Flat.fst" fs)
    [ "let nlist_uint64be" ]

(* A list of elements with checks: the reading tests each with
   WireGen.Loop.all, which 3D's list is where each element's parser holds,
   and the scanner's loop over them is WireGen.Loop.elems. *)
let test_checked_lists () =
  let bounded =
    Wire.Codec.make "Bounded"
      (fun v -> v)
      Wire.Codec.
        [
          ( Wire.Field.make "x" Wire.uint8 ~where:(fun r ->
                Wire.Expr.(Wire.Field.ref r >= Wire.int 10))
          $ fun v -> v );
        ]
  in
  let checked name fs =
    has ~what:(name ^ ".Flat.fsti")
      (file (name ^ ".Flat.fsti") fs)
      [
        "if not (WireGen.Loop.all ";
        "if not ((f_x";
        ">= 10)) then invalid () else";
      ];
    has ~what:(name ^ ".Flat.fst")
      (file (name ^ ".Flat.fst") fs)
      [ "let nlist_all_1"; "WireGen.Loop.fldata_all p (U32.v n) s" ];
    has ~what:(name ^ ".Step.fst")
      (file (name ^ ".Step.fst") fs)
      [ "WireGen.Loop.elems " ]
  in
  let c =
    Wire.Codec.make "Boundeds"
      (fun v -> v)
      Wire.Codec.
        [
          ( Wire.Field.make "v"
              (Wire.array ~len:(Wire.int 3) (Wire.codec bounded))
          $ fun v -> v );
        ]
  in
  checked "Boundeds" (codec_files "Boundeds" c []);
  let n = Wire.Field.make "n" Wire.uint8 in
  let c =
    Wire.Codec.make "Bounds"
      (fun n items -> (n, items))
      Wire.Codec.
        [
          n $ fst;
          Wire.Field.repeat "items" ~size:(Wire.Field.ref n)
            (Wire.codec bounded)
          $ snd;
        ]
  in
  checked "Bounds" (codec_files "Bounds" c [ "n" ]);
  (* Where the bytes decide both the start and the size of the list, Z3
     does not take 3D's list for the test: refused. *)
  let k = Wire.Field.make "k" Wire.uint8 in
  let c =
    Wire.Codec.make "Late"
      (fun n k b items -> (n, k, b, items))
      Wire.Codec.
        [
          (n $ fun (n, _, _, _) -> n);
          (k $ fun (_, k, _, _) -> k);
          ( Wire.Field.make "b" (Wire.byte_array ~size:(Wire.Field.ref n))
          $ fun (_, _, b, _) -> b );
          ( Wire.Field.repeat "items" ~size:(Wire.Field.ref k)
              (Wire.codec bounded)
          $ fun (_, _, _, items) -> items );
        ]
  in
  let m = Wire_gen.make ~folds:[ Wire_gen.fold_paths [ "n"; "k" ] ] c in
  match
    Wire_fstar.Private.files ~codec:"Late"
      (Wire.Private.Gen.to_struct c)
      [ (Target.ocaml, Wire_gen.ir Target.ocaml m) ]
  with
  | Ok _ -> Alcotest.fail "a list read where Z3 does not prove it"
  | Error e ->
      if not (contains ~sub:"whose start and size the bytes decide" e) then
        Alcotest.failf "refused for %s" e

(* A 64-bit literal is its unsigned value, as 3D's [uL] one is, and a
   shift right and a mask of a power of two less one of 64 bits are a
   quotient and a remainder, each mask with its lemma. *)
let test_wide_literals () =
  let w =
    Wire.Field.make "v" Wire.uint64be ~where:(fun v ->
        Wire.Expr.(Wire.Field.int64 v <= Wire.Expr.int64 1000L))
  in
  let g = Wire.Field.make "g" ~where:Wire.is_finite Wire.float64 in
  let c =
    Wire.Codec.(
      make "Wide"
        (fun v g -> (v, g))
        [ (w $ fun (v, _) -> v); (g $ fun (_, g) -> g) ])
  in
  let fs = codec_files "Wide" c [ "v"; "g" ] in
  has ~what:"Wide.Flat.fsti" (file "Wide.Flat.fsti" fs)
    [
      "let logand_2047 (a:FStar.UInt.uint_t 64)";
      "if not ((f_v1 <= 1000)) then invalid () else";
      "if not ((((f_g2 / pow2 52) % 2048) <> 2047)) then invalid () else";
    ]

(* A shift right of a word by a constant is the quotient by its power of
   two, as 3D's [>>] is. *)
let test_shift_right () =
  let n = Wire.Field.make "n" Wire.uint32be in
  let hi = Wire.Expr.(Wire.Field.ref n lsr Wire.int 16) in
  let c =
    Wire.Codec.(
      make "Shift"
        (fun n body -> (n, body))
        [ n $ fst; Wire.Field.make "body" (Wire.byte_slice ~size:hi) $ snd ])
  in
  let fs = codec_files "Shift" c [ "n" ] in
  has ~what:"Shift.Flat.fsti"
    (file "Shift.Flat.fsti" fs)
    [ "let p2 = 4 + (f_n1 / pow2 16) in" ]

(* An optional integer is the list of none or one of it 3D reads: its
   bytes are read where its condition holds, which hands out its value,
   and [None] where it does not. *)
let test_optional_scalar () =
  let tag = Wire.Field.make "tag" Wire.uint8 in
  let c =
    Wire.Codec.(
      make "Maybe"
        (fun tag value -> (tag, value))
        [
          tag $ fst;
          Wire.Field.optional "value"
            ~present:Wire.Expr.(Wire.Field.ref tag = Wire.int 1)
            Wire.uint16
          $ snd;
        ])
  in
  let fs = codec_files "Maybe" c [ "tag"; "value" ] in
  has ~what:"Maybe.Flat.fsti"
    (file "Maybe.Flat.fsti" fs)
    [
      "let p2 = 1 + (if (f_tag1 = 1) then 2 else 0) in";
      "let f_value3 = (if (f_tag1 = 1) then le s 1 2 else 0) in";
      "valid f_tag1 (if (f_tag1 = 1) then Some (f_value3) else None)";
    ];
  has ~what:"Maybe.Flat.fst" (file "Maybe.Flat.fst" fs)
    [ "let nlist_one_uint16 "; "| [x3] -> P.of_u16 x3 | _ -> 0" ]

let suite =
  ( "wire_fstar",
    [
      Alcotest.test_case "layout" `Quick test_layout;
      Alcotest.test_case "guards" `Quick test_guard;
      Alcotest.test_case "narrow" `Quick test_narrow;
      Alcotest.test_case "facts" `Quick test_facts;
      Alcotest.test_case "members" `Quick test_members;
      Alcotest.test_case "stores" `Quick test_stores;
      Alcotest.test_case "theorems" `Quick test_theorems;
      Alcotest.test_case "check of a length" `Quick test_check_len;
      Alcotest.test_case "cut binders" `Quick test_cut_binders;
      Alcotest.test_case "entry spans" `Quick test_entry_spans;
      Alcotest.test_case "refusals" `Quick test_refusals;
      Alcotest.test_case "refused members" `Quick test_refused_members;
      Alcotest.test_case "option match" `Quick test_option_match;
      Alcotest.test_case "refused" `Quick test_refused;
      Alcotest.test_case "loops" `Quick test_loops;
      Alcotest.test_case "no measure" `Quick test_no_measure;
      Alcotest.test_case "cut facts" `Quick test_cut_facts;
      Alcotest.test_case "little-endian stores" `Quick test_le_stores;
      Alcotest.test_case "little-endian 64-bit word" `Quick test_le_word64;
      Alcotest.test_case "big-endian stores" `Quick test_be_stores;
      Alcotest.test_case "division and remainder" `Quick test_div_rem;
      Alcotest.test_case "floats" `Quick test_floats;
      Alcotest.test_case "optional of a default" `Quick test_optional_or;
      Alcotest.test_case "a reading per 3D type" `Quick test_per_type;
      Alcotest.test_case "nested optional" `Quick test_nested_optional;
      Alcotest.test_case "reads-back of a check" `Quick test_checked_back;
      Alcotest.test_case "strings" `Quick test_strings;
      Alcotest.test_case "walk alone" `Quick test_walk_alone;
      Alcotest.test_case "all bytes" `Quick test_all_bytes;
      Alcotest.test_case "NUL-terminated" `Quick test_nul_terminated;
      Alcotest.test_case "all zeros" `Quick test_all_zeros;
      Alcotest.test_case "tail reaches" `Quick test_tail_reaches;
      Alcotest.test_case "casetype" `Quick test_casetype;
      Alcotest.test_case "casetype on a signed tag" `Quick test_signed_casetype;
      Alcotest.test_case "loop over an index" `Quick test_index_loop;
      Alcotest.test_case "window of no validate" `Quick test_window_unmodelled;
      Alcotest.test_case "lists" `Quick test_lists;
      Alcotest.test_case "lists of records" `Quick test_record_lists;
      Alcotest.test_case "lists of checked elements" `Quick test_checked_lists;
      Alcotest.test_case "64-bit literals and shifts" `Quick test_wide_literals;
      Alcotest.test_case "shift right" `Quick test_shift_right;
      Alcotest.test_case "optional scalar" `Quick test_optional_scalar;
    ] )
