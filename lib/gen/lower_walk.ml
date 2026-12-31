(* The one walk over a plan that writes every function that checks a record,
   as a code tree: [check'], the walk that finds the codec's error, the
   decoder and the steps of the folds. *)

open Wire.Private
module T = Types
module Layout = Wire.Private.Layout
open Plan
open Lower_walk_terms
open Lower_walk_leaves
module Cuts = Lower_walk_cuts

type target = Lower_walk_terms.target =
  | Field of string
  | Case of string
  | Sub of string
  | Node of node
  | Assigned of string
  | End

type mode = Lower_walk_terms.mode =
  | Check
  | Refused
  | Decode
  | Fold of output list
  | Place of target

type failure = Lower_walk_terms.failure =
  | Bounds
  | Error of { at : Ir.t; field : string list; error : Ir.error }
  | Check of field * check
  | Where
  | Action of field
  | Found of Ir.t

type refuse = Lower_walk_terms.refuse
type w = Lower_walk_terms.w
type pos = Lower_walk_terms.pos

(* {2 Optional fields} *)

let rec copyable budget = function
  | [] -> budget >= 0
  | Gate _ :: _ -> false
  | Prefix (fields, _) :: rest -> copyable (budget - List.length fields) rest
  | (Span _ | Test _ | Tail _ | Elems _ | Act _) :: rest ->
      copyable (budget - 1) rest
  | Region (_, _, body) :: rest ->
      copyable (budget - 1) body && copyable (budget - 1) rest

let copyable = copyable 8
let max_copies = 16

let lower w cond =
  let c = T.subst_expr w.views (simplify w.facts cond) in
  simplify w.facts (Bit_tests.bit_predicate w.words c)

let dispatch_tree w nodes =
  let gates, rest = gates ~lower:(lower w) w.facts nodes in
  let tree = decide w.facts (List.mapi (fun i (c, _, _, _) -> (i, c)) gates) in
  (gates, rest, tree)

let checks_next w = function
  | Prefix _ :: _ as nodes -> ahead nodes > 0
  | (Span _ | Region _ | Elems _) :: _ -> true
  | Gate _ :: _ as nodes ->
      let gates, _, tree = dispatch_tree w nodes in
      Option.is_some (Dispatch_tree.hoisted gates tree)
  | (Test _ | Tail _ | Act _) :: _ | [] -> false

let rec reads_nothing w nodes =
  List.for_all
    (function
      | Prefix (fields, _) ->
          List.for_all (fun f -> not (Sset.mem f.id w.live)) fields
      | Test _ | Act _ -> true
      | Elems e -> reads_nothing w e.body
      | Span _ | Gate _ | Region _ | Tail _ -> false)
    nodes

let output_value w (o : output) =
  match List.assoc_opt o.id w.settled with
  | Some b when o.is_bool -> Ir.Bool b
  | Some _ -> int w.vr 0
  | None when o.is_bool -> (
      match Smap.find_opt o.id w.env with Some e -> e | None -> Ir.Bool false)
  | None -> (
      match (Smap.mem o.id w.env, lookup w o.id) with
      | true, `Term e -> e
      | _ -> int w.vr 0)

(* {2 Regions} *)

(* Where a region at [p] starts: a region that starts at one term plus a
   constant takes the term as its window and the constant in each of its
   loads. *)
let region_start w p =
  let whole = (pos_term w p, 0) in
  match p.var with
  | None -> whole
  | Some v -> (
      match Option.bind (List.assoc_opt v w.sums) sum_offset with
      | Some (e, c) when c + p.at > 0 && not (past_native w.ranges e) ->
          let s = to_pos w (expr w e) in
          let s =
            if w.disp = 0 then s else Ir.Op (w.pr, Add, s, int w.pr w.disp)
          in
          (s, w.disp + c + p.at)
      | _ -> whole)

(* [k] where the region of [n] bytes at [start] holds the [used] bytes its
   body takes, all of them unless [at_most], as positions are held; the end
   of input of the region's record [field] otherwise, as the codec names it
   where it measures the body against the region. *)
let fill w ~start ~n ~at_most ~field used k =
  let pr = w.pr in
  let fails = Ir.Cmp (pr, Signed, (if at_most then Gt else Ne), used, n) in
  let at = Ir.Op (pr, Add, start, Ir.Op (pr, Min, used, n)) in
  let int x = conv ~from:pr ~into:Int x in
  let failure = eof w ~at ~expected:(int n) ~got:(int used) ~field in
  Ir.If (fails, w.fail w failure, k)

(* The path of the field an array's elements are, as an error names it. *)
let elems_field (e : elems) =
  match fields_of e.body with
  | f :: _ when f.name = "" -> f.path
  | f :: _ -> record_of f
  | [] -> []

(* The path of the field a region holds, as an error names it: that of the
   first of its nodes that names one, a record kept apart that of the field
   that holds it. *)
let rec region_field w nodes =
  List.find_map
    (function
      | Prefix (f :: _, _) when f.name <> "" -> Some (record_of f)
      | Tail (_, v) -> Smap.find_opt v w.tails
      | Elems e -> Some (elems_field e)
      | Gate (_, _, _, body) | Region (_, _, body) -> region_field w body
      | Span (T.Ref (T.I, v)) when Option.is_some w.refuse ->
          List.find_map
            (fun (s : sub) -> if s.var = v then Some s.names else None)
            w.subs
      | Prefix _ | Span _ | Test _ | Act _ -> None)
    nodes

let outside w w'' =
  {
    w'' with
    win = w.win;
    disp = w.disp;
    limit = w.limit;
    guard = None;
    tail = w.tail;
    held = w.held;
    region = w.region;
    base = w.base;
    anchor = w.anchor;
  }

(* {2 Dispatch} *)

(* The name [w.env] binds, at a dispatch, to where the body of the case of
   presence [p] starts; no variable's name has a space. *)
let case_start_key (p : output) = "start " ^ p.id

(* [w] where the body of each of [gates] starts at [p]. *)
let case_starts w gates p =
  List.fold_left
    (fun w (_, (present : output), _, _) ->
      bind w (case_start_key present) (pos_term w p))
    w gates

(* The span a dispatch reads before its cases, checked once before them. *)
let hoist w gates tree p k' =
  match Dispatch_tree.hoisted gates tree with
  | Some size when not (w.eofs || List.mem (span_key w size p) w.bounded) ->
      span w size p (fun w' _ _ ->
          k'
            {
              w with
              bounded = span_key w size p :: w.bounded;
              env = w'.env;
              ranges = w'.ranges;
            })
  | _ -> k' w

let outputs_of (_, (present : output), children, _) = present :: children

(* The outputs a dispatch whose case [fired] fired hands its join point: its
   slots, the case assigns. *)
let join_args w w' indexed ~fired =
  let exported (o : output) =
    Sset.mem o.id w.exported && not (Smap.mem o.id w.slots)
  in
  List.concat_map
    (fun (i, gate) ->
      let _, present, _, _ = gate in
      List.filter_map
        (fun (o : output) ->
          if not (exported o) then None
          else if Some i = fired then
            Some (if o == present then Ir.Bool true else output_value w' o)
          else if o.is_bool then Some (Ir.Bool false)
          else Some (int w.vr 0))
        (outputs_of gate))
    indexed

(* What the case of [gate] assigns before it jumps to the join point: each
   of its slots it holds a value of its own for, its presence [true]. A slot
   a dispatch inside the case assigned is read from where it lies, and one
   of a field absent keeps the absent value it was bound to, since a walk
   reaches the case of a field once and no other assigns its slots. *)
let slot_sets w' gate =
  let _, present, _, _ = gate in
  List.filter_map
    (fun (o : output) ->
      match (Smap.find_opt o.id w'.slots, List.assoc_opt o.id w'.settled) with
      | None, _ -> None
      | Some x, _ when o == present -> Some (Ir.Set (x, Ir.Bool true))
      | Some x, Some true when o.is_bool -> Some (Ir.Set (x, Ir.Bool true))
      | Some _, Some _ -> None
      | Some x, None -> (
          match output_value w' o with
          | Ir.Var y when y.id = x.id -> None
          | e -> Some (Ir.Set (x, e))))
    (outputs_of gate)

(* The jump to the join point [j] of a dispatch whose case [fired] fired,
   at [p'] of [w'], after the slots the case assigns. *)
let jump w w' ~j indexed ~fired p' =
  let jump =
    Ir.Jump
      (j, join_args w w' indexed ~fired @ [ pos_term { w' with disp = 0 } p' ])
  in
  match Option.map (fun i -> slot_sets w' (List.assoc i indexed)) fired with
  | None | Some [] -> jump
  | Some sets -> Ir.Seq (sets @ [ jump ])

(* The outputs a copied case [fired] settles. *)
let settled_of w indexed ~fired =
  let exported (o : output) = Sset.mem o.id w.exported in
  List.concat_map
    (fun (i, gate) ->
      let _, present, _, _ = gate in
      List.filter_map
        (fun (o : output) ->
          if not (exported o) then None
          else if Some i = fired then
            if o == present then Some (o.id, true) else None
          else Some (o.id, false))
        (outputs_of gate))
    indexed

(* The join points of the subtrees of [tree] reached more than once. *)
let subtrees ~shared ~j ~emit tree =
  let defined = Hashtbl.create 16 in
  let rec define t acc =
    if Hashtbl.mem defined t.tid then acc
    else begin
      Hashtbl.replace defined t.tid ();
      match t.node with
      | Leaf _ -> acc
      | Branch (_, a, b) ->
          let acc = define b (define a acc) in
          if shared t then (Fmt.str "d%d_%s" t.tid j, fun () -> emit t) :: acc
          else acc
    end
  in
  List.rev (define tree [])

let joins ~shared ~case_shared ~j ~emit ~case indexed tree =
  let body =
    if shared tree then Ir.Jump (Fmt.str "d%d_%s" tree.tid j, []) else emit tree
  in
  let body =
    List.fold_right
      (fun (name, f) acc ->
        Ir.Join { name; params = []; body = f (); in_ = acc })
      (subtrees ~shared ~j ~emit tree)
      body
  in
  List.fold_right
    (fun (i, _) acc ->
      if case_shared i then
        Ir.Join
          { name = Fmt.str "c%d_%s" i j; params = []; body = case i; in_ = acc }
      else acc)
    indexed body

(* The name of the next join point of the walk. *)
let join_name w =
  incr w.joins;
  Fmt.str "j%d" !(w.joins)

(* The join point [j] the cases of a joined dispatch jump to, with its
   exported outputs and the position past it. *)
let join_point w ~j outputs k body =
  let slots, outputs =
    List.partition (fun (o : output) -> Smap.mem o.id w.slots) outputs
  in
  let params =
    List.map
      (fun (o : output) -> (o, var o.id (if o.is_bool then Bool else Rep w.vr)))
      outputs
  in
  let e = var "e" (Rep w.pr) in
  let ename = Fmt.str "e%d" e.id in
  let inner =
    List.fold_left
      (fun w ((o : output), (x : Ir.var)) -> bind w o.id (Ir.Var x))
      { w with guard = None; held = [] }
      params
  in
  let inner =
    List.fold_left
      (fun w (o : output) -> bind w o.id (Ir.Var (Smap.find o.id w.slots)))
      (bind inner ename (Ir.Var e))
      slots
  in
  Ir.Join
    {
      name = j;
      params = List.map snd params @ [ e ];
      body = k inner { var = Some ename; at = 0 };
      in_ = body;
    }

(* {2 Placing}

   A placing walk reads only the fields a size or a condition reads, tests
   each span and read against its window, and the conditions of the optional
   fields around its target, but makes no check of the record: the check
   that gave the view made them, and the bytes may have been written since.
   It answers [fail] where its target is absent, as where a read leaves the
   window. Its positions are those of the window it starts in: a region it
   enters ends the window, and opens no other. *)

let rec contains target node =
  match (target, node) with
  | Field id, Prefix (fields, _) ->
      List.exists (fun (f : field) -> f.id = id) fields
  | Node n, m when n == m -> true
  | Sub v, Span (T.Ref (T.I, x)) -> x = v
  | Case id, Gate (_, p, _, _) when p.id = id -> true
  | Assigned v, Act a -> List.mem v a.sets
  | _, (Gate (_, _, _, body) | Region (_, _, body)) ->
      List.exists (contains target) body
  | _ -> false

(* The variables a placing walk reads: no check reads one, and an action
   only where the walk finds what one assigns. *)
let rec placing_refs ~acts nodes =
  List.concat_map
    (function
      | Prefix _ | Test _ | Tail _ -> []
      | Span e -> T.collect_refs e
      | Gate (e, _, _, body) -> T.collect_refs e @ placing_refs ~acts body
      | Region (e, _, body) -> T.collect_refs e @ placing_refs ~acts body
      | Elems e -> T.collect_refs e.size
      | Act a -> if acts then stmt_refs a.body else [])
    nodes

let chosen_refs nodes = function
  | Field id ->
      List.concat_map
        (fun (f : field) ->
          match f.chosen with
          | Some (c, _) when f.id = id -> T.collect_refs c
          | _ -> [])
        (fields_of nodes)
  | _ -> []

let held w v = List.find_opt (fun (s : sub) -> s.var = v) w.subs

(* The bytes of [fields] a placing walk reads, up to the end of the last it
   binds. *)
let needed w fields =
  List.fold_left
    (fun a (f : field) ->
      if Sset.mem f.id w.live then max a (f.offset + Layout.width_bytes f.store)
      else a)
    0 fields

(* [k] where [c], a condition as the walk lowers it, holds; [fail]
   otherwise. *)
let holds w c k =
  match simplify w.facts c with
  | T.Bool true -> k w
  | T.Bool false -> w.fail w Bounds
  | c -> Ir.If (expr w c, k (refine w [ c ]), w.fail w Bounds)

(* The position past the record [s] of variable size at [p], which its own
   walk finds. *)
let sub_end w (s : sub) p k =
  match w.ends with
  | None -> unsupported "the end of %s, a record of variable size" s.codec_name
  | Some ends ->
      let e = var "e" (Rep w.pr) in
      let ename = Fmt.str "e%d" e.id in
      let limit = Smap.find w.limit w.env in
      let w' =
        {
          (bind w ename (Ir.Var e)) with
          ranges = Smap.add ename (0, max_int) w.ranges;
          guard = None;
        }
      in
      Ir.Let
        ( e,
          ends s ~at:(pos_term w p) ~limit,
          Ir.If
            ( Ir.Cmp (w.pr, Signed, Lt, Var e, int w.pr 0),
              w.fail w Bounds,
              k w' { var = Some ename; at = 0 } ) )

(* The field [id] of a prefix at [p], where the condition that chooses its
   value between its bytes and its default holds. *)
let place_field w fields size id p =
  let f = List.find (fun (f : field) -> f.id = id) fields in
  let found w = w.found w { p with at = extent p.at f.offset } in
  match f.chosen with
  | None -> found w
  | Some (c, _) -> (
      let reads = T.collect_refs c in
      let mine =
        List.filter
          (fun (g : field) -> List.mem g.id reads && not (Smap.mem g.id w.env))
          fields
      in
      let test w = holds w (lower w c) found in
      match needed w mine with
      | 0 -> test w
      | need -> prefix w mine size p ~need ~after:[] (fun w _ -> test w))

(* {2 Nodes} *)

let is_prefix = function Prefix _ -> true | _ -> false

(* Raises unless the walk that names the end of input covers the first of
   [nodes]: the codec names the fields of a record a field holds where they
   do not fit, which a plan that keeps it apart says only through the walk
   of that record, {!w.refuse}. *)
let eofs_cover w = function
  | Span (T.Ref (T.I, v)) :: _
    when Option.is_some (held w v) && Option.is_none w.refuse ->
      unsupported "the end of input of a record a field holds"
  | _ -> ()

(* The record [v] a field holds, kept apart, where the walk that finds the
   error calls the walk of that record. *)
let refused_sub w v =
  match (w.refuse, held w v) with Some _, Some s -> Some s | _ -> None

(* The nodes a record kept apart takes inline, which the codec measures a
   case or an optional field holding it by. *)
let inline_nodes (s : sub) = (Plan.of_struct s.codec).nodes

(* The bytes of a case's [body], where they are constant. *)
let case_size body =
  List.fold_left
    (fun n node ->
      match (n, node) with
      | Some n, Prefix (_, k) -> Some (n + k)
      | Some n, Test _ -> Some n
      | _ -> None)
    (Some 0) body

(* The frame of the record of constant size an optional field of
   [presence] holds kept apart, which the codec measures before it walks
   it, as {!Plan.frame} says of one planned inline. *)
let held_frame w (presence : output) = function
  | [ Span (T.Ref (T.I, v)) ] when not (Sset.mem presence.id w.switched) -> (
      match refused_sub w v with
      | Some ({ fixed_size = Some _; _ } as s) ->
          let min_size =
            Wire.Private.struct_min_size
              (Wire.Private.validator_of_struct s.codec)
          in
          if min_size = 0 then []
          else
            [
              { path = s.names; min_size; fixed = true; at = Body presence.id };
            ]
      | _ -> [])
  | _ -> []

(* [k ()] where the case of [presence] at [p] fits, in a walk that finds the
   error: the codec measures a case's body before it reads it, where its
   size is constant or a span's, and names the casetype or the union where
   it does not fit, from its tag on. *)
let case_fits w (presence : output) body p k =
  let arm (a : arm) = a.presence.id = presence.id in
  match
    List.find_opt (fun (sw : switch) -> List.exists arm sw.arms) w.switches
  with
  | None -> k ()
  | Some sw -> (
      let tw = if sw.own then Layout.width_bytes sw.tag.store else 0 in
      let at = Ir.Op (w.pr, Sub, pos_term w p, int w.pr tw) in
      let lr, room = room w p in
      let room = conv ~from:lr ~into:Int room in
      let got = Ir.Op (Int, Add, room, int Int tw) in
      let short ~fails ~expected =
        let failure = eof w ~at ~expected ~got ~field:sw.tag.path in
        Ir.If (fails, w.fail w failure, k ())
      in
      let cmp c a b = Ir.Cmp (Int, Signed, c, a, b) in
      let body =
        match body with
        | [ Span (T.Ref (T.I, v)) ] when Option.is_some (refused_sub w v) ->
            inline_nodes (Option.get (refused_sub w v))
        | body -> body
      in
      match (case_size body, body) with
      | Some 0, _ -> k ()
      | Some n, _ ->
          short ~fails:(cmp Lt room (int Int n)) ~expected:(int Int (tw + n))
      | None, [ Span size ] ->
          let s = var "s" (Rep Int) in
          let expected =
            Ir.If
              ( cmp Lt (Var s) (int Int 0),
                int Int 0,
                Ir.Op (Int, Add, int Int tw, Var s) )
          in
          Ir.Let
            ( s,
              conv ~from:w.vr ~into:Int (expr w size),
              short
                ~fails:(Ir.Or (cmp Lt (Var s) (int Int 0), cmp Gt (Var s) room))
                ~expected )
      | None, _ -> k ())

(* The element of [e] at [at] of [w]'s window, walked as [in_] in its
   window [ew]. *)
let in_element w ew e at in_ =
  Ir.Within { win = ew; of_ = Var w.win; at; known = e.stride; in_ }

(* Whether [e] calls a function of another module. *)
let rec calls_sub (e : Ir.t) =
  match e with
  | Call (name, _) when String.contains name '.' -> true
  | e ->
      let found = ref false in
      ignore
        (Ir.map
           (fun c ->
             if calls_sub c then found := true;
             c)
           e);
      !found

(* The window [rw] of a region of [n] bytes at [start], walked as [in_]: a
   slice is as long as its window, so a guard cuts the region's, which its
   span measured to fit, and the walk inside guards each read. Elsewhere a
   guard that tests nothing states the region's extent where a function of
   another module requires it ({!Ir.wf} checks the call against it); it
   prints nothing. *)
let region_window w ~rw ~start ~known ~n ~failure in_ =
  if not w.t.slices then
    let within at of_ = Ir.Within { win = rw; of_; at; known; in_ } in
    if not (calls_sub in_) then within start (Var w.win)
    else
      let sw = var "s" Window in
      Ir.Guard
        {
          win = sw;
          of_ = Var w.win;
          at = start;
          len = n;
          fails = Bool false;
          rest = None;
          ok = within (int Int 0) (Var sw);
          fail = w.fail w (failure (conv ~from:w.pr ~into:Int n));
        }
  else
    Ir.Guard
      {
        win = rw;
        of_ = Var w.win;
        at = start;
        len = n;
        fails = Bool false;
        rest = None;
        ok = in_;
        fail = w.fail w (failure (conv ~from:w.pr ~into:Int n));
      }

(* The width of the one scalar a region holds, if it holds one. *)
let region_scalar = function
  | [ Prefix ([ { store = Int _ | Bits _ | Num _; _ } ], width) ] -> Some width
  | _ -> None

(* The record [s] a field holds at [p], refused by its own module: [k]
   goes on at its end, and its error is the walk's. *)
let held_refused w (s : sub) p k =
  let call = Option.get w.refuse in
  let lr, room = room w p in
  call s
    ~at:(absolute w (pos_term w p))
    ~room:(conv ~from:lr ~into:Int room)
    ~ok:(fun q ->
      let e = var "e" (Rep w.pr) in
      let ename = Fmt.str "e%d" e.id in
      let q =
        match w.base with None -> q | Some b -> Ir.Op (Int, Sub, q, b)
      in
      let q = if w.disp = 0 then q else Ir.Op (Int, Sub, q, int Int w.disp) in
      let w' =
        {
          (bind w ename (Ir.Var e)) with
          ranges = Smap.add ename (0, max_int) w.ranges;
          guard = None;
        }
      in
      Ir.Let (e, conv ~from:Int ~into:w.pr q, k w' { var = Some ename; at = 0 }))
    ~error:(fun x -> w.fail w (Found x))

let rec walk w nodes p k =
  match (w.place, nodes) with
  | _, [] -> k w p
  | Some t, (Gate _ :: _ as nodes) -> (
      let gates, _ = gates ~lower:(lower w) w.facts nodes in
      match
        List.find_opt
          (fun (c, o, os, b) -> contains t (Gate (c, o, os, b)))
          gates
      with
      | Some gate -> place_gate w t gate p
      | None -> unplaced w nodes p k)
  | Some (Assigned _ as t), (Act a as node) :: rest when contains t node ->
      (* An output is read where the last action that binds it ends. *)
      act w a p (fun w ->
          if List.exists (contains t) rest then walk w rest p k else w.found w p)
  | Some t, node :: _ when contains t node -> place w t node p
  | Some _, _ -> unplaced w nodes p k
  | None, node :: _ ->
      let record = w.records && frame_starts w node <> [] in
      Cuts.mark ~record (node_label w node) (step w nodes p k)

(* The nodes before a placing walk's target: each span is tested, a region
   is its span, and no check is made. *)
and unplaced w nodes p k =
  match nodes with
  | Prefix (fields, size) :: rest -> (
      match needed w fields with
      | 0 -> walk w rest { p with at = extent p.at size } k
      | need ->
          prefix w fields size p ~need ~after:[] (fun w p -> walk w rest p k))
  | Span (T.Ref (T.I, v)) :: rest when Option.is_some (held w v) -> (
      let s = Option.get (held w v) in
      match s.fixed_size with
      | Some n -> walk w (Span (T.Int n) :: rest) p k
      | None -> sub_end w s p (fun w p -> walk w rest p k))
  | (Span size | Region (size, _, _) | Elems { size; _ }) :: rest ->
      span w size p (fun w _ p -> walk w rest p k)
  | Test _ :: rest -> walk w rest p k
  | Tail (kind, v) :: rest -> tail w kind v p (fun w p -> walk w rest p k)
  | Act a :: rest -> (
      match w.place with
      | Some (Assigned _) -> act w a p (fun w -> walk w rest p k)
      | _ -> walk w rest p k)
  | _ -> step w nodes p k

(* The walk at the node that holds its target. *)
and place w t node p =
  let absent w _ = w.fail w Bounds in
  match (node, t) with
  | Prefix (fields, size), Field id -> place_field w fields size id p
  | Span _, Sub _ | Tail _, Node _ -> w.found w p
  | (Span size | Elems { size; _ }), Node _ ->
      span w size p (fun w' n _ ->
          w.found { w' with placed = Some (Smap.find n w'.env) } p)
  | Region (size, _, body), _ ->
      span w size p (fun w' _ stop ->
          let limit = Option.get stop.var in
          walk { w' with limit; guard = None } body p absent)
  | _ -> invalid_arg "Lower_walk.place: a node that holds no target"

and place_gate w t (c, (present : output), _, body) p =
  match t with
  | Case id when present.id = id -> w.found w p
  | _ -> holds w c (fun w -> walk w body p (fun w _ -> w.fail w Bounds))

and step w nodes p k =
  if w.eofs then eofs_cover w nodes;
  match nodes with
  | node :: _ when w.short && not (is_prefix node) -> (
      match frame_starts w node with
      | [] -> stepped w nodes p k
      | frames -> enter w frames p (fun w -> stepped w nodes p k))
  | _ -> stepped w nodes p k

and stepped w nodes p k =
  match nodes with
  | [] -> k w p
  | Prefix (fields, size) :: (Gate _ :: _ as rest)
    when w.ranged && sinks fields rest ->
      let fields, rest = sink fields rest in
      prefix w fields size p
        ~need:(ahead (Prefix (fields, size) :: rest))
        ~after:rest
        (fun w p -> walk w rest p k)
  | Prefix (fields, size) :: rest ->
      prefix w fields size p ~need:(ahead nodes) ~after:rest (fun w p ->
          walk w rest p k)
  | Span (T.Ref (T.I, v)) :: rest when Option.is_some (refused_sub w v) ->
      held_refused w
        (Option.get (refused_sub w v))
        p
        (fun w p -> walk w rest p k)
  | Span size :: rest ->
      span ~implied:(checks_next w rest) ~field:w.record w size p (fun w _ p ->
          walk w rest p k)
  | Test cond :: rest ->
      check w Where cond (fun w -> walk (refine w [ cond ]) rest p k)
  | Region (size, at_most, body) :: rest -> region w size ~at_most body rest p k
  | Gate _ :: _ ->
      let gates, rest, tree = dispatch_tree w nodes in
      dispatch w gates tree p
        ~copy:(w.t.copies && w.tail && copyable rest)
        (fun w p -> walk w rest p k)
  | Tail (kind, v) :: rest -> tail w kind v p (fun w p -> walk w rest p k)
  | Act a :: rest -> act w a p (fun w -> walk w rest p k)
  | Elems e :: rest ->
      elems w e p ~implied:(checks_next w rest) (fun w p -> walk w rest p k)

(* The record [s] kept apart at [p], walked by the walk of its own that
   {!w.refuse} calls: the walk goes on where the record ends, or answers the
   error found in it. *)
(* The elements [e] at [p]: their bytes, a span checked as any is, whose
   check the next one covers with [implied] when no element is read; a whole
   number of elements; and the checks of each, by one loop over them that
   stops at the first that fails. The loop holds two mutable locals and
   closes over nothing, so no compiler allocates it. *)
and elems w e p ~implied k =
  let field = elems_field e in
  span
    ~implied:(implied && reads_nothing w e.body)
    ~field w e.size p
    (fun w' n stop ->
      let n = Smap.find n w'.env in
      let rest = k w' stop in
      let checked =
        if not (elems_checked e) then rest
        else
          let body at ~next ~stop:bad =
            let ew = var "el" Window in
            let inner = element w ew e ~bad in
            in_element w ew e at
              (walk inner e.body { var = None; at = 0 } (fun _ _ -> next))
          in
          let bad at =
            if finds_error w && w.naming then refused_element w e p at
            else w.fail w Bounds
          in
          while_all ~rep:w.pr ~first:(pos_term w p) ~n:(pos_term w' stop)
            ~step:e.stride body ~ok:rest ~bad
      in
      if elems_whole e then checked
      else
        (* Bytes that are not a whole number of elements are short before
           any element is read, as the codec finds them. *)
        let rem = Ir.Op (w.vr, Rem, as_rep w.vr n, int w.vr e.stride) in
        let failure =
          eof w
            ~at:(Ir.Op (w.pr, Sub, pos_term w' stop, to_pos w rem))
            ~expected:(int Int e.stride)
            ~got:(conv ~from:w.vr ~into:Int rem)
            ~field
        in
        Ir.If
          (Ir.Cmp (w.vr, Signed, Ne, rem, int w.vr 0), w.fail w failure, checked))

(* The element of [e] at [at] that fails, walked again by the walk that
   finds the error to name its error. *)
and refused_element w e p at =
  let ew = var "el" Window in
  let inner = element w ew e ~bad:(Ir.Bool false) in
  let checked =
    List.filter_map
      (fun (f : field) -> if f.checks = [] then None else Some f.id)
      (fields_of e.body)
  in
  let base = absolute w at in
  let inner =
    {
      inner with
      fail = w.fail;
      base = Some base;
      naming = true;
      live = Sset.union inner.live (Sset.of_list checked);
    }
  in
  let walked inner =
    walk inner e.body { var = None; at = 0 } (fun w _ -> w.found w p)
  in
  match w.origin with
  | None -> in_element w ew e at (walked inner)
  | Some (buf, off) ->
      (* The element's position in the buffer is bound once: its window
         opens there and its errors are counted from there. *)
      let pos = var "at" (Rep Int) in
      Ir.Let
        ( pos,
          Ir.Op (Int, Add, off, base),
          Ir.Within
            {
              win = ew;
              of_ = Var buf;
              at = Var pos;
              known = e.stride;
              in_ = walked { inner with anchor = Some (base, pos) };
            } )

(* A region is measured to fit first, the error naming it, or its record for
   a region of one scalar, which is then measured against the region before
   it is read; in a walk that finds the error, its contents are then walked
   in its window, an end of input in a region of one scalar naming the
   region; and they must fill it, or fit in it. *)
and region w size ~at_most body rest p k =
  let errors = finds_error w in
  let named = Option.value ~default:[] (region_field w body) in
  let record = match List.rev named with _ :: r -> List.rev r | [] -> [] in
  (* A record the region holds is named by its field, as its frame is. *)
  let holds_record =
    match body with n :: _ -> frame_starts w n <> [] | [] -> false
  in
  let scalar = if holds_record then None else region_scalar body in
  let field = if Option.is_some scalar then record else named in
  span
    ~implied:(reads_nothing w body && checks_next w rest)
    ~field w size p
    (fun w' n stop ->
      let lo, hi =
        Option.value ~default:(0, max_int) (Smap.find_opt n w'.ranges)
      in
      let rw = var "r" Window in
      let start, disp =
        if errors || w.t.slices then (pos_term w p, 0) else region_start w p
      in
      let fill =
        fill w ~start ~n:(to_pos w (Smap.find n w'.env)) ~at_most ~field:record
      in
      let known = if w.t.slices then 0 else disp + max 0 lo in
      let inner =
        {
          w' with
          win = rw;
          disp;
          limit = n;
          guard =
            (if known > 0 then Some (rw, { var = None; at = -disp }, known)
             else None);
          tail = w.tail && copyable rest;
          held = [];
          region =
            (if errors && Option.is_some scalar then Some named else None);
          base = (if errors then Some (absolute w start) else w'.base);
        }
      in
      let next w'' = walk (outside w w'') rest stop k in
      let in_ =
        walk inner body { var = None; at = 0 } (fun w'' cp ->
            let close =
              at_most || (cp.var = None && lo = cp.at && hi = cp.at)
            in
            if close then next w'' else fill (pos_term w'' cp) (next w''))
      in
      let within =
        region_window w ~rw ~start ~known
          ~n:(to_pos w (Smap.find n w'.env))
          ~failure:(fun expected -> short_at w p ~expected ~field)
          in_
      in
      match scalar with
      | Some width when errors -> fill (int w.pr width) within
      | _ -> within)

(* The case [gate] of a dispatch at [p], then [k]; measured to fit first in
   the walk that finds the error. *)
and dispatch_case w (cond, presence, _, body) p ~copies k =
  let go w =
    walk
      {
        (refine w [ cond ]) with
        tail = true;
        copies;
        section = case_label presence;
      }
      body p k
  in
  let frames = body_of w presence @ held_frame w presence body in
  let record = w.records && frames <> [] in
  let go () =
    Cuts.mark ~record (case_label presence) (enter w frames p (fun w -> go w))
  in
  if finds_error w then case_fits w presence body p go else go ()

and dispatch w gates tree p ~copy k =
  hoist w gates tree p @@ fun w ->
  let w = case_starts w gates p in
  let _, (first : output), _, _ = List.hd gates in
  Cuts.mark (case_label first ^ "_cases")
  @@
  let indexed = List.mapi (fun i g -> (i, g)) gates in
  let shared, case_shared, leaves = Dispatch_tree.reach tree in
  let copy = copy && w.copies * leaves <= max_copies in
  let j = join_name w in
  let finish ~fired w' p' =
    if copy then
      let settled = settled_of w indexed ~fired in
      k
        {
          w' with
          settled = settled @ w'.settled;
          tail = w.tail;
          copies = w.copies;
          guard = None;
        }
        p'
    else jump w w' ~j indexed ~fired p'
  in
  let copies = if copy then w.copies * leaves else 1 in
  let case i =
    let ((_, (present : output), _, _) as gate) = List.nth gates i in
    let case = dispatch_case w gate p ~copies (finish ~fired:(Some i)) in
    if copy then Cuts.mark (case_label present) case else case
  in
  let rec emit t =
    match t.node with
    | Leaf None -> finish ~fired:None w p
    | Leaf (Some i) ->
        if case_shared i then Ir.Jump (Fmt.str "c%d_%s" i j, []) else case i
    | Branch (atom, yes, no) ->
        let branch t =
          if shared t then Ir.Jump (Fmt.str "d%d_%s" t.tid j, []) else emit t
        in
        Ir.If (expr w atom, branch yes, branch no)
  in
  let body = joins ~shared ~case_shared ~j ~emit ~case indexed tree in
  if copy then body
  else
    let exported (o : output) = Sset.mem o.id w.exported in
    let outputs =
      List.concat_map (fun g -> List.filter exported (outputs_of g)) gates
    in
    join_point w ~j outputs k body

(* {1 Entry} *)

(* The variables a walk in [mode] reads: those a check, a size, a condition
   or an action reads, the outputs it hands out, and every field but bytes the
   decoder returns, which reads bytes from where they lie, and every checked
   field the error names; a placing walk's, those that place its target. *)
let live (plan : Plan.t) mode =
  let ids l = Sset.of_list (List.map (fun (f : field) -> f.id) l) in
  let fields = fields_of plan.nodes in
  match mode with
  | Place t ->
      let acts, own =
        match t with Assigned v -> (true, [ v ]) | _ -> (false, [])
      in
      Sset.of_list
        (own @ chosen_refs plan.nodes t @ placing_refs ~acts plan.nodes)
  | Decode ->
      let loaded (f : field) =
        match f.store with Layout.Bytes _ -> false | _ -> true
      in
      Sset.union
        (ids (List.filter loaded fields))
        (Sset.of_list (references plan.nodes))
  | Refused ->
      Sset.union
        (ids (List.filter (fun f -> f.checks <> []) fields))
        (Sset.of_list (references plan.nodes))
  | Check -> Sset.of_list (references plan.nodes)
  | Fold os ->
      Sset.of_list
        (references plan.nodes @ List.map (fun (o : output) -> o.id) os)

(* Raises unless the walk of [plan] in [mode], given the terms [inputs], is
   one the code tree writes. *)
let covers (plan : Plan.t) mode ~inputs =
  if List.exists (fun (f : field) -> not (Smap.mem f.id inputs)) plan.inputs
  then invalid_arg "Lower_walk.run: an input parameter with no term";
  match mode with
  | Place End -> ()
  | Place t ->
      if not (List.exists (contains t) plan.nodes) then
        invalid_arg "Lower_walk.run: a target the plan does not hold"
  | Fold _ | Check | Refused | Decode -> ()

(* The walk's parameters, where it starts: each input, which its caller passes as an [int], held as the walk holds
   values, or as the [int64] of a field of 8 bytes, held as the walk holds
   its word; and each output 0, as [Codec.env] sets it. *)
let params w (plan : Plan.t) ~inputs k =
  let input w (f : field) =
    let e = Smap.find f.id inputs in
    bind w f.id
      (match e with
      | Ir.Var { ty = Rep I64; _ } -> as_rep (word_rep w) e
      | _ -> conv ~from:Int ~into:w.vr e)
  in
  let w = List.fold_left input w plan.inputs in
  let result (f : field) k w =
    let x = var f.id (Rep w.vr) in
    Ir.Let (x, int w.vr 0, k (bind w f.id (Ir.Var x)))
  in
  List.fold_right result
    (List.filter (fun (f : field) -> Sset.mem f.id w.live) plan.results)
    k w

let values (t : Target.t) = function
  | Fold _ when t.pos = Ir.Int && not t.slices -> t.wide
  | _ -> t.pos

(* The scalars the cases of [plan]'s switches hold. *)
let case_scalars (plan : Plan.t) =
  let cases =
    List.concat_map
      (fun (sw : switch) -> List.map (fun (a : arm) -> a.presence.id) sw.arms)
      plan.switches
  in
  let rec go nodes =
    List.concat_map
      (function
        | Gate (_, p, _, [ Prefix ([ f ], _) ]) when List.mem p.id cases ->
            [ f.id ]
        | Gate (_, _, _, b) | Region (_, _, b) -> go b
        | _ -> [])
      nodes
  in
  go plan.nodes

(* The fields an end of input in [plan] names, {!w.named}: a scalar a case
   holds by the path of the field that holds the case. *)
let named (plan : Plan.t) =
  Sset.of_list
    (List.map
       (fun (f : field) -> f.id)
       (List.filter checked (fields_of plan.nodes))
    @ List.filter_map
        (fun (sw : switch) -> if sw.own then Some sw.tag.id else None)
        plan.switches
    @ case_scalars plan)

(* The presences of the cases of [plan]'s switches. *)
let switched (plan : Plan.t) =
  Sset.of_list
    (List.concat_map
       (fun (sw : switch) -> List.map (fun (a : arm) -> a.presence.id) sw.arms)
       plan.switches)

(* The outputs a walk in [mode] hands out. *)
let exported : mode -> Sset.t = function
  | Fold os -> Sset.of_list (List.map (fun (o : output) -> o.id) os)
  | Check | Refused | Decode | Place _ -> Sset.empty

(* Whether a walk in [mode] may test ranges of a shared word at once. *)
let ranged : mode -> bool = function
  | Check | Fold _ -> true
  | Refused | Decode | Place _ -> false

(* What a walk answers past its last node: [accept], but a placing walk
   that has not found its target fails. *)
let finish place accept =
  match place with
  | None | Some End -> accept
  | Some _ -> fun w _ -> w.fail w Bounds

(* The state a walk of [plan] in [mode] starts in. *)
let start ~short ~eofs ~subs ~ends ~refuse ~origin ~below (t : Target.t)
    (plan : Plan.t) mode ~win ~limit ~known ~fail ~accept =
  let place = match mode with Place t -> Some t | _ -> None in
  let lname = "limit" in
  {
    t;
    vr = values t mode;
    pr = t.pos;
    env = Smap.singleton lname limit;
    ranges =
      Smap.add lname
        (0, if below = max_int then max_int else below - 1)
        plan.ranges;
    planned = plan.ranges;
    facts = no_facts;
    sums = [];
    views = [];
    words = [];
    win;
    disp = 0;
    limit = lname;
    guard =
      (if known > 0 then Some (win, { var = None; at = 0 }, known) else None);
    bounded = [];
    tail = true;
    copies = 1;
    settled = [];
    live = live plan mode;
    exported = exported mode;
    ranged = ranged mode;
    held = [];
    short = short || eofs;
    eofs;
    named = named plan;
    switched = switched plan;
    switches = plan.switches;
    tails = plan.tails;
    region = None;
    base = None;
    anchor = None;
    naming = true;
    here = { var = None; at = 0 };
    origin;
    fail;
    place;
    found = accept;
    subs;
    ends;
    refuse;
    placed = None;
    section = "";
    frames = plan.frames;
    records = (match mode with Fold _ -> true | _ -> false);
    framed = [];
    record = [];
    joins = ref 0;
    slots = Smap.empty;
    raws = [];
  }

(* The slots of a walk of [plan] in [mode], {!w.slots}: the outputs it hands
   out under more than {!Plan.slot_depth} optional fields. *)
let slots w (plan : Plan.t) =
  List.filter_map
    (fun (o : output) ->
      if Sset.mem o.id w.exported then
        Some (o, var o.id (if o.is_bool then Bool else Rep w.vr))
      else None)
    (Plan.slots plan.nodes)

(* [k w] with the slots [slots] bound to their absent values. *)
let bind_slots w slots k =
  let w =
    {
      w with
      slots = Smap.of_list (List.map (fun ((o : output), x) -> (o.id, x)) slots);
    }
  in
  List.fold_right
    (fun ((o : output), x) body ->
      Ir.Mut (x, (if o.is_bool then Ir.Bool false else int w.vr 0), body))
    slots (k w)

let run ?(short = false) ?(eofs = false) ?(subs = []) ?ends ?refuse
    ?(inputs = Smap.empty) ?origin ?(below = max_int) t (plan : Plan.t) mode
    ~win ~limit ~known ~fail ~accept =
  covers plan mode ~inputs;
  let w =
    start ~short ~eofs ~subs ~ends ~refuse ~origin ~below t plan mode ~win
      ~limit ~known ~fail ~accept
  in
  (match t.sinks with Some s -> Lower_walk_tree.sink s | None -> Fun.id)
    (Cuts.mark ""
       (params w plan ~inputs (fun w ->
            bind_slots w (slots w plan) (fun w ->
                walk w plan.nodes { var = None; at = 0 } (finish w.place accept)))))

let unsupported = unsupported
let int = int
let conv = conv
let as_rep = as_rep
let pos_term = pos_term
let each_byte = each_byte
let size = Lower_walk_tree.size
let loads = Lower_walk_tree.loads
let answer = Lower_walk_tree.answer
let calls = Lower_walk_tree.calls
let callees = Lower_walk_tree.callees
let field_at = field_at
let in_buffer = in_buffer
let value w id = Smap.find id w.env
let values_rep w = w.vr
let position w p = pos_term w p

let offset w p =
  match Option.bind p.var (fun v -> List.assoc_opt v w.sums) with
  | Some s when w.disp = 0 -> (
      match sum_offset s with
      | Some (e, c) when c + p.at > 0 && not (past_native w.ranges e) ->
          Some (to_pos w (expr w e), c + p.at)
      | _ -> None)
  | _ -> None

let case_start w (p : output) =
  Option.map
    (conv ~from:w.pr ~into:Int)
    (Smap.find_opt (case_start_key p) w.env)

let room w p = snd (room w p)
let guard w p need k = bound w p need k
let placed w = w.placed
let origin w = w.origin
let term w e = expr w e
let test w c = expr w c
let word w e = wide w e
let word_rep = word_rep
