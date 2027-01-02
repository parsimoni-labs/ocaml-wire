(* Print the plans Wire_gen.Plan makes of the sampled codecs, the
   structured scan cases and the packet stack as Plan.Scan nodes, with an
   F* check that each is well formed: every variable bound once and read
   after it is bound, every run of prefixes no longer than
   Sys.max_string_length. These are the premises Plan.Proof.scanner_correct
   takes of the planner; F* evaluates them with its own integers.

   The conversion keeps what [wf] reads: the variables each expression and
   condition mentions, the size and field offsets of each prefix, the
   nesting of optional fields and regions. An expression keeps its
   variables, not its value; a field's width is its bytes, at most 7.

   Beside the plans, the model as F* extracts it judges what Wire_gen.Plan
   decides of them for the code Lower writes: the tree of each dispatch
   (Plan.decide) and the range one test of a shared word replaces the checks
   of two bitfields with (Plan.word_range). Where the code reads its bytes is
   Ir.wf's to check, on every module Wire_gen lowers, and F*'s on those make
   prove proves. *)

module P = Wire_gen.Plan
module T = Wire.Private.Types
module L = Wire.Private.Layout

let ids : (string, int) Hashtbl.t = Hashtbl.create 64
let next = ref 1

let fresh () =
  let v = !next in
  incr next;
  v

let var id =
  match Hashtbl.find_opt ids id with
  | Some v -> v
  | None ->
      let v = fresh () in
      Hashtbl.replace ids id v;
      v

(* The variables of an expression, as a sum the model can close over. *)
let rec vars : type a. a T.expr -> string list = function
  | T.Ref (_, id) -> [ id ]
  | T.Add (a, b)
  | T.Sub (a, b)
  | T.Mul (a, b)
  | T.Div (a, b)
  | T.Mod (a, b)
  | T.Land (a, b)
  | T.Lor (a, b)
  | T.Lxor (a, b)
  | T.Lsl (a, b)
  | T.Lsr (a, b) ->
      vars a @ vars b
  | T.Land64 (a, b) -> vars a @ vars b
  | T.Lsr64 (a, b) -> vars a @ vars b
  | T.Lnot a | T.Cast (_, a) -> vars a
  | T.Eq (a, b) -> vars a @ vars b
  | T.Ne (a, b) -> vars a @ vars b
  | T.Lt (a, b) -> vars a @ vars b
  | T.Le (a, b) -> vars a @ vars b
  | T.Gt (a, b) -> vars a @ vars b
  | T.Ge (a, b) -> vars a @ vars b
  | T.And (a, b) | T.Or (a, b) -> vars a @ vars b
  | T.Not a -> vars a
  | T.If_then_else (c, a, b) -> vars c @ vars a @ vars b
  | _ -> []

let sum = function
  | [] -> "Lit 0"
  | v :: vs ->
      List.fold_left
        (fun acc id -> Fmt.str "Add (%s) (V %d)" acc (var id))
        (Fmt.str "V %d" (var v))
        vs

let expr e = sum (vars e)

let width (f : P.field) =
  match f.store with
  | L.Int { width; _ } -> width / 8
  | L.Bits { base = T.U8; _ } -> 1
  | L.Bits { base = T.U16 _; _ } -> 2
  | L.Bits { base = T.U32 _; _ } -> 4
  | L.Bytes n -> min n 7
  | L.Num { bytes; _ } -> min bytes 7

let field (f : P.field) =
  match width f with
  | 0 -> None
  | w ->
      Fmt.kstr
        (fun s -> Some s)
        "{ id = %d; off = %d; width = %d }" (var f.id) f.offset w

(* The model has no tail whose bytes each pass a condition: a plan with one
   is refused. *)
let no_each () =
  invalid_arg "the plan model has no bytes that each pass a condition"

(* A tail as Plan.Scan names it. *)
let tail = function
  | P.All -> "TAll"
  | P.Zeros -> "TZeros"
  | P.Nul -> "TNul"
  | P.Each _ -> no_each ()

let rec node = function
  | P.Prefix (fields, size) ->
      let fs = List.filter_map field fields in
      let checks =
        List.concat_map
          (fun (f : P.field) ->
            List.map
              (fun (c : P.check) ->
                Fmt.str "Test (Ge (%s) (Lit 0))" (expr c.cond))
              f.checks)
          fields
      in
      Fmt.str "Prefix [ %s ] %d" (String.concat "; " fs) size :: checks
  | P.Span e ->
      let n = fresh () in
      let e' = fresh () in
      [ Fmt.str "Span %d %d (%s)" n e' (expr e) ]
  | P.Tail (kind, v) ->
      let n = fresh () in
      let e' = fresh () in
      [ Fmt.str "Tail %s %d %d %d" (tail kind) (var v) n e' ]
  | P.Test e -> [ Fmt.str "Test (Ge (%s) (Lit 0))" (expr e) ]
  | P.Gate (c, _, _, body) ->
      [
        Fmt.str "Test (Ge (%s) (Lit 0))" (expr c);
        Fmt.str "Gate 0 [ (0, %s) ] None" (nodes body);
      ]
  | P.Region (e, at_most, body) ->
      let n = fresh () in
      let e' = fresh () in
      [ Fmt.str "Region %d %d (%s) %b %s" n e' (expr e) at_most (nodes body) ]
  | P.Elems _ ->
      invalid_arg "Plans: an array or a repeat, which the model omits"
  | P.Act _ -> invalid_arg "Plans: an action, which the model omits"

and nodes ns = Fmt.str "[ %s ]" (String.concat "; " (List.concat_map node ns))

(* {1 The plan with its values}

   Here an expression keeps its value where the model's expressions can say
   it: literals, [sizeof] among them, which the planner writes as the
   constant it is, variables, [+], [-], [*], a shift left by a constant, a
   quotient, a remainder and a cast, that to 64 bits being the value it
   casts. Any other expression is a variable of its own, one per distinct
   expression, which the model knows nothing of and no node binds, so its
   plan is not well formed. Field ranges and constraints are tests after the
   prefix, as the plan's ranges and checks refine them. *)

module M = Plan_Expr
module S = Plan_Scan
module D = Plan_Decide

let z = Prims.of_int

let rec value (e : int T.expr) : M.expr =
  match e with
  | T.Int n -> M.Lit (z n)
  | T.Ref (T.I, id) -> M.V (z (var id))
  | T.Add (a, b) -> M.Add (value a, value b)
  | T.Sub (a, b) -> M.Sub (value a, value b)
  | T.Mul (a, b) -> M.Mul (value a, value b)
  | T.Lsl (a, T.Int k) when k >= 0 -> M.Shl (value a, z k)
  | T.Div (a, b) -> M.Div (value a, value b)
  | T.Mod (a, b) -> M.Rem (value a, value b)
  | T.Cast (`U8, a) -> M.Low (value a, z 8)
  | T.Cast (`U16, a) -> M.Low (value a, z 16)
  | T.Cast (`U32, a) -> M.Low (value a, z 32)
  | T.Cast (`U64, a) -> value a
  | e -> M.V (z (var ("opaque " ^ P.key e)))

let ge a b = [ S.Test (S.Ge (value a, value b)) ]

(* The tests [c] establishes, as the model reads them: [a >= b] and what
   reduces to it. *)
let rec tests (c : bool T.expr) =
  let ints a b =
    match (P.as_int a, P.as_int b) with
    | Some a, Some b -> Some (a, b)
    | _ -> None
  in
  match c with
  | T.And (a, b) -> tests a @ tests b
  | T.Ge (a, b) -> ( match ints a b with Some (a, b) -> ge a b | None -> [])
  | T.Le (a, b) -> ( match ints a b with Some (a, b) -> ge b a | None -> [])
  | T.Gt (a, b) -> (
      match ints a b with Some (a, T.Int n) -> ge a (T.Int (n + 1)) | _ -> [])
  | T.Lt (a, b) -> (
      match ints a b with Some (T.Int n, b) -> ge b (T.Int (n + 1)) | _ -> [])
  | _ -> []

let field_tests (f : P.field) =
  let upper w =
    [ S.Test (S.Ge (M.Lit (z ((1 lsl w) - 1)), M.V (z (var f.id)))) ]
  in
  let range =
    match f.store with
    | L.Bits { width; _ } -> upper width
    | L.Int { width; signed = false; _ } when width < 62 -> upper width
    | _ -> []
  in
  range @ List.concat_map (fun (c : P.check) -> tests c.cond) f.checks

let mfield (f : P.field) =
  match width f with
  | 0 -> None
  | w -> Some { S.id = z (var f.id); off = z f.offset; width = z w }

(* With [runs], a run of optional fields is one dispatch, the last case its
   default: some case always runs, which the hoisted bounds need. Without, a
   run may run none of its cases. The decisions of both readings are the
   model's: the emitter hoists only where no path runs none. A walk binds
   only the fields [live] keeps: the others are no fields of its plan. *)
let rec dnode ~runs ~live = function
  | P.Prefix (fields, size) ->
      let fields = List.filter (fun (f : P.field) -> live f.id) fields in
      S.Prefix (List.filter_map mfield fields, z size)
      :: List.concat_map field_tests fields
  | P.Span e ->
      let n = fresh () in
      let e' = fresh () in
      [ S.Span (z n, z e', value e) ]
  | P.Tail (kind, v) ->
      (* The model binds the tail's size, then a span of that size. *)
      let n = fresh () in
      let e' = fresh () in
      let kind =
        match kind with
        | P.All -> S.TAll
        | P.Zeros -> S.TZeros
        | P.Nul -> S.TNul
        | P.Each _ -> no_each ()
      in
      [ S.Tail (kind, z (var v), z n, z e') ]
  | P.Test e -> tests e
  | P.Gate _ -> assert false
  | P.Region (e, at_most, body) ->
      let n = fresh () in
      let e' = fresh () in
      [ S.Region (z n, z e', value e, at_most, dnodes ~runs ~live body) ]
  | P.Elems _ ->
      invalid_arg "Plans: an array or a repeat, which the model omits"
  | P.Act _ -> invalid_arg "Plans: an action, which the model omits"

and dnodes ~runs ~live ns =
  let rec go acc = function
    | [] -> List.rev acc
    | P.Gate _ :: _ as ns ->
        let rec gates bodies = function
          | P.Gate (_, _, _, body) :: rest -> gates (body :: bodies) rest
          | rest -> (List.rev bodies, rest)
        in
        let bodies, rest = gates [] ns in
        let case i b = (z i, dnodes ~runs ~live b) in
        let g =
          if runs then
            let cases = List.rev (List.tl (List.rev bodies)) in
            let dflt = List.hd (List.rev bodies) in
            S.Gate (z 0, List.mapi case cases, Some (dnodes ~runs ~live dflt))
          else S.Gate (z 0, List.mapi case bodies, None)
        in
        go (g :: acc) rest
    | n :: rest -> go (List.rev_append (dnode ~runs ~live n) acc) rest
  in
  go [] ns

(* {1 Dispatch trees}

   A condition as Plan.Tree reads it: [&&], [||] and [not] over atoms, each
   atom numbered by its text, as Wire_gen.Plan.decide tests them. *)

module Tr = Plan_Tree

let atoms : (string, int) Hashtbl.t = Hashtbl.create 16

let atom e =
  let k = P.key e in
  match Hashtbl.find_opt atoms k with
  | Some a -> a
  | None ->
      let a = Hashtbl.length atoms in
      Hashtbl.replace atoms k a;
      a

let rec formula (e : bool T.expr) : Tr.formula =
  match e with
  | T.Bool true -> Tr.FTrue
  | T.Bool false -> Tr.FFalse
  | T.And (a, b) -> Tr.FAnd (formula a, formula b)
  | T.Or (a, b) -> Tr.FOr (formula a, formula b)
  | T.Not a -> Tr.FNot (formula a)
  | e -> Tr.FAtom (z (atom e))

let rec tree (t : P.tree) : Tr.choice =
  match t.node with
  | P.Leaf i -> Tr.Run (Option.map z i)
  | P.Branch (e, yes, no) -> Tr.If (z (atom e), tree yes, tree no)

(* {1 Ranges of bitfields} *)

(* A Word_range of the fields [first] and [second] of the plan [p], as
   Plan.Decide.range_justified reads it: their layout in their word and
   the constants of their one check each. *)
let range_justified p ~first ~second ~lo ~hi =
  let fields = P.fields_of p.P.nodes in
  let find id = List.find_opt (fun (f : P.field) -> f.id = id) fields in
  let bits = function T.U8 -> 8 | T.U16 _ -> 16 | T.U32 _ -> 32 in
  match (find first, find second) with
  | Some f, Some g -> (
      match (f.store, g.store, f.checks, g.checks) with
      | ( L.Bits { base; shift; width },
          L.Bits { base = base'; shift = shift'; width = width' },
          [ { cond = T.Eq (T.Ref (T.I, x), T.Int c); _ } ],
          [ { cond = T.Ge (T.Ref (T.I, y), T.Int d); _ } ] )
        when base = base' && f.offset = g.offset && x = f.id && y = g.id
             && c >= 0 && d >= 0 && lo >= 0 && hi >= 0 ->
          D.range_justified
            (z (bits base))
            (z shift) (z width) (z shift') (z width') (z c) (z d) (z lo) (z hi)
      | _ -> false)
  | _ -> false

(* {1 The checks} *)

let planned = ref []
let refused = ref []
let not_wf = ref []

(* The plans with a decision the model does not justify. *)
let findings = ref []

(* The dispatch trees, those that hoist a bound, and the ranges checked. *)
let trees = ref 0
let hoisted = ref 0
let ranges = ref 0

(* The control: swap the branches of every tree and widen every range,
   which the model must refuse somewhere. *)
let fabricate = ref false

(* The plan as Plan.Scan nodes, and what Plan.Proof assumes of it, as F*
   extracts it: the plan of the fields every output reads, and that of the
   walks with no output and with all, with only the fields each binds
   (Wire_gen.Plan.live). *)
let well_formed name p =
  Hashtbl.reset ids;
  next := 1;
  let wf = nodes p.P.nodes in
  Hashtbl.reset ids;
  next := 1;
  let sc v = Prims.Z.compare v (z 0) = 0 in
  let ok live =
    S.wf sc (dnodes ~runs:true ~live p.P.nodes)
    && S.wf sc (dnodes ~runs:false ~live p.P.nodes)
  in
  if not (ok (fun _ -> true) && ok (P.live p []) && ok (P.live p p.P.outputs))
  then not_wf := name :: !not_wf;
  wf

(* The fields whose raw word Plan.Values masks or sign-extends: a signed
   integer of at most 64 bits, a bitfield inside its word. *)
let field_words ~found p =
  List.iter
    (fun (f : P.field) ->
      match f.store with
      | L.Bits { base; shift; width } ->
          let bits =
            match base with T.U8 -> 8 | T.U16 _ -> 16 | T.U32 _ -> 32
          in
          if shift + width > bits || width < 1 then
            Fmt.kstr found "bitfield %s past its word" f.id
      | L.Int { width; signed = true; _ } ->
          if width < 1 || width > 64 then
            Fmt.kstr found "signed field %s of %d bits" f.id width
      | _ -> ())
    (P.fields_of p.P.nodes)

(* Each range Plan.word_range gives two fields of a prefix, one after the
   other, against the constants of their checks; the control widens it. *)
let word_ranges ~found p =
  let rec pairs = function
    | f :: (g :: _ as rest) -> (f, g) :: pairs rest
    | _ -> []
  in
  let rec prefixes = function
    | [] -> []
    | P.Prefix (fs, _) :: r -> pairs fs @ prefixes r
    | (P.Gate (_, _, _, b) | P.Region (_, _, b)) :: r -> prefixes b @ prefixes r
    | P.Elems e :: r -> prefixes e.body @ prefixes r
    | (P.Span _ | P.Test _ | P.Tail _ | P.Act _) :: r -> prefixes r
  in
  List.iter
    (fun ((f : P.field), (g : P.field)) ->
      match P.word_range f g with
      | None -> ()
      | Some (_, lo, hi) ->
          incr ranges;
          let hi = if !fabricate then hi + 1 else hi in
          if not (range_justified p ~first:f.id ~second:g.id ~lo ~hi) then
            Fmt.kstr found "the range [%d, %d] of %s and %s" lo hi f.id g.id)
    (prefixes p.P.nodes)

(* The tree Plan.decide makes of each run of optional fields Plan.gates
   finds, against the conditions it decides, as Plan.Tree reads them; a run
   that hoists a bound before it (Wire_gen.Dispatch_tree.hoisted) must run a
   case on every path. The control swaps every test's branches. *)
let dispatch_trees ~found p =
  let rec swap (t : P.tree) =
    match t.node with
    | P.Leaf _ -> t
    | P.Branch (e, yes, no) -> { t with node = P.Branch (e, swap no, swap yes) }
  in
  let rec walk = function
    | [] -> ()
    | P.Gate _ :: _ as ns ->
        let gates, rest = P.gates P.no_facts ns in
        let conds = List.mapi (fun i (c, _, _, _) -> (i, c)) gates in
        let t = P.decide P.no_facts conds in
        let hoists = Option.is_some (Wire_gen.Dispatch_tree.hoisted gates t) in
        let t = if !fabricate then swap t else t in
        incr trees;
        if hoists then incr hoisted;
        if
          not
            (D.dispatch_justified
               (List.map (fun (_, c) -> formula c) conds)
               (tree t) hoists)
        then
          Fmt.kstr found "a tree that runs a case its conditions do not: %a"
            Fmt.(list ~sep:(any " | ") string)
            (List.map (fun (_, c) -> P.key c) conds);
        List.iter (fun (_, _, _, body) -> walk body) gates;
        walk rest
    | P.Region (_, _, body) :: rest ->
        walk body;
        walk rest
    | P.Elems e :: rest ->
        walk e.body;
        walk rest
    | _ :: rest -> walk rest
  in
  walk p.P.nodes

(* The plan [p] of [c] against the model. *)
let check name p =
  let wf = well_formed name p in
  let bad = ref [] in
  let found what = bad := what :: !bad in
  field_words ~found p;
  word_ranges ~found p;
  dispatch_trees ~found p;
  if !bad <> [] then findings := (name, List.rev !bad) :: !findings;
  planned := (name, wf) :: !planned

(* A codec the planner refuses, or whose plan holds what the model omits,
   is refused here. *)
let add : type a. string -> a Wire.Codec.t -> unit =
 fun name c ->
  match check name (P.make c) with
  | () -> ()
  | exception Invalid_argument why -> refused := (name, why) :: !refused

(* [add name (mk ())], or the refusal of [mk ()]: Wire refuses some codecs
   when they are built. *)
let build : type a. string -> (unit -> a Wire.Codec.t) -> unit =
 fun name mk ->
  match mk () with
  | c -> add name c
  | exception Invalid_argument why -> refused := (name, why) :: !refused

(* The control the check must refuse: 33 variable-size codecs nested in each
   other, each ending with a slice of 2^57 - 10 bytes, whose slices the
   planner fuses into one prefix longer than any record (Defect.PrefixWrap). *)
module Deep = struct
  open Wire

  type t = { inner : t option; big : Bytesrw.Bytes.Slice.t }

  let big = 144115188075855862

  let rec level k : t Codec.t =
    let slice = Field.make "big" (byte_slice ~size:(int big)) in
    if k = 0 then
      let len = Field.make "len" uint8 in
      let data = Field.make "data" (byte_slice ~size:(Field.ref len)) in
      Codec.make "L0"
        (fun _ _ big -> { inner = None; big })
        Codec.
          [
            (len $ fun _ -> UInt8.zero);
            (data $ fun r -> r.big);
            (slice $ fun r -> r.big);
          ]
    else
      let inner = Field.make "inner" (codec (level (k - 1))) in
      Codec.make (Fmt.str "L%d" k)
        (fun inner big -> { inner = Some inner; big })
        Codec.
          [ (inner $ fun r -> Option.get r.inner); (slice $ fun r -> r.big) ]

  type top = { body : t; tail : UInt8.t }

  let codec () =
    let body = Field.make "body" (codec (level 32)) in
    let tail = Field.make "tail" uint8 in
    Codec.make "Top"
      (fun body tail -> { body; tail })
      Codec.[ (body $ fun r -> r.body); (tail $ fun r -> r.tail) ]
end

let () =
  let module_name =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "Plans"
  in
  fabricate := Array.length Sys.argv > 2 && Sys.argv.(2) = "control";
  List.iter
    (fun (name, Fuzz_gen.Pack g) -> add name (Fuzz_gen.codec g))
    Diff_codecs.candidates;
  List.iter
    (fun (Diff_codecs.Scan { label; codec; _ }) -> add label codec)
    Diff_codecs.scan_cases;
  build "prefix wrap (Defect.PrefixWrap)" Deep.codec;
  add "packet stack" Packet_stack.codec;
  add "s_huge" Schemas.huge;
  build "s_deep" (fun () -> Schemas.deep 32 (Sys.max_string_length - 1));
  add "s_nested" (Schemas.nested 12);
  Fmt.pr "module %s@.@." module_name;
  Fmt.pr
    "(* Generated by scripts/fstar-plans/plans.exe: %d plans, %d codecs the@."
    (List.length !planned) (List.length !refused);
  Fmt.pr "   planner refuses. *)@.@.";
  Fmt.pr "open Plan.Expr@.open Plan.Scan@.open Plan.Proof@.@.";
  Fmt.pr "#set-options \"--fuel 0 --ifuel 0\"@.@.";
  List.iteri
    (fun i (name, wf) ->
      Fmt.pr "(* %s *)@.let p%d : list node = %s@." name i wf;
      Fmt.pr "let _ = assert_norm (wf (start 0).sc p%d)@.@." i)
    (List.rev !planned);
  List.iter
    (fun name -> Fmt.epr "%s: the plan is not what Plan.Proof assumes@." name)
    (List.rev !not_wf);
  List.iter
    (fun (name, bad) ->
      Fmt.epr "@[<v2>%s: the planner decides what the model does not:@,%a@]@."
        name
        Fmt.(list ~sep:cut string)
        bad)
    (List.rev !findings);
  Fmt.epr "plans: %d plans, %d not well formed@." (List.length !planned)
    (List.length !not_wf);
  Fmt.epr
    "checks: %d dispatch trees (%d hoisting a bound), %d atoms, %d ranges of \
     bitfields, %d plans with one the model does not justify@."
    !trees !hoisted (Hashtbl.length atoms) !ranges (List.length !findings)
