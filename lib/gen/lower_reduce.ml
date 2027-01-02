(* The reductions of a module and the SIMD lanes of its records, as code
   trees. A reduction runs on the walks of a fold of its own, named as a
   fold of its name ({!Parts.step_of}), which hand [f] the fields its
   expressions read as [int]s: [f] combines them into one accumulator per
   leaf of the reduction and keeps the values of the [previous] nodes for the
   next record. Rust, which has no closure the walk inlines, loops over the
   records itself and calls the walk of one record, [<name>_frame], which
   answers those fields. A minimum's identity is OCaml's [max_int], a
   maximum's [min_int], so the answers are [Wire.View.reduce]'s. *)

open Wire.Private
module T = Types
module R = Reduce

(* {1 Terms} *)

let int n : Ir.t = Int (Int, Int64.of_int n)
let op o a b : Ir.t = Op (Int, o, a, b)
let cmp c a b : Ir.t = Cmp (Int, Signed, c, a, b)
let unit : Ir.t = Seq []
let call f args : Ir.t = Call (f, args)

(* [max_int] and [min_int] of the target's int, whatever its width. *)
let max_int = op Shr (int (-1)) (int 1)
let min_int = op Sub (int (-1)) max_int

(* [Let]s of [binds], in order, around [body]. *)
let lets binds body =
  List.fold_right (fun (v, e) body -> Ir.Let (v, e, body)) binds body

(* {1 The leaves of a reduction} *)

type kind = Sum | Min | Max | Count | Any | All | Fold of int  (** [init]. *)

type leaf = {
  kind : kind;
  value : int T.expr option;
  cond : bool T.expr option;
}

let rec leaves : type a. a R.t -> leaf list = function
  | R.Sum e -> [ { kind = Sum; value = Some e; cond = None } ]
  | R.Min e -> [ { kind = Min; value = Some e; cond = None } ]
  | R.Max e -> [ { kind = Max; value = Some e; cond = None } ]
  | R.Count e -> [ { kind = Count; value = None; cond = Some e } ]
  | R.Any e -> [ { kind = Any; value = None; cond = Some e } ]
  | R.All e -> [ { kind = All; value = None; cond = Some e } ]
  | R.Fold { init; step; _ } ->
      [ { kind = Fold init; value = Some step; cond = None } ]
  | R.Pair (a, b) -> leaves a @ leaves b

let folds (red : Parts.reduce) =
  let (R r) = red.reduction in
  List.exists
    (fun l -> match l.kind with Fold _ -> true | _ -> false)
    (leaves r)

let rec ty : type a. a R.t -> Ir.ty = function
  | R.Sum _ | R.Min _ | R.Max _ | R.Count _ | R.Fold _ -> Rep Int
  | R.Any _ | R.All _ -> Bool
  | R.Pair (a, b) -> Tuple [ ty a; ty b ]

(* How the accumulator of [l] is held. A sum, a count and a fold wrap modulo
   [2^63] as OCaml's [int] does: Rust computes them in a wrapping word, whose
   low 63 bits are the answer. OxCaml holds a fold in an untagged word, so that
   no operation tags the value. *)
let acc_rep (t : Target.t) l : Ir.rep =
  match l.kind with
  | (Sum | Count) when not t.fused -> t.wide
  | Fold _ when t.inlines_closures -> t.wide
  | _ -> Int

let leaf_ty t l : Ir.ty =
  match l.kind with
  | Sum | Min | Max | Count | Fold _ -> Rep (acc_rep t l)
  | Any | All -> Bool

let conv ~from ~into (e : Ir.t) : Ir.t =
  if from = into then e else Conv { from; into; sign = Signed; e }

(* The value of [l] over no record, an [int] or a [bool]. *)
let identity l : Ir.t =
  match l.kind with
  | Sum | Count -> int 0
  | Fold init -> int init
  | Min -> max_int
  | Max -> min_int
  | Any -> Bool false
  | All -> Bool true

(* The value of [r] from its leaves' accumulators [accs], in order. *)
let result r accs =
  let rec go : type a. a R.t -> Ir.var list -> Ir.t * Ir.var list =
   fun r accs ->
    match (r, accs) with
    | R.Pair (a, b), _ ->
        let a, accs = go a accs in
        let b, accs = go b accs in
        (Tuple [ a; b ], accs)
    | _, ({ ty = Rep from; _ } as x) :: rest ->
        (conv ~from ~into:Int (Var x), rest)
    | _, x :: rest -> (Var x, rest)
    | _, [] -> invalid_arg "Lower_reduce.result: fewer accumulators than leaves"
  in
  fst (go r accs)

(* {1 Expressions over [int]s}

   Each field is [var n], the [k]-th [previous] node [prev k], numbered in
   the order {!Reduce.previous} lists them. *)

let rec int_ ~var ~prev k (e : int T.expr) : Ir.t =
  let r = int_ ~var ~prev k in
  let bin o a b =
    let a = r a in
    let b = r b in
    op o a b
  in
  match e with
  | T.Int n -> int n
  | T.Ref (T.I, n) -> var n
  | T.Add (a, b) -> bin Add a b
  | T.Sub (a, b) -> bin Sub a b
  | T.Mul (a, b) -> bin Mul a b
  | T.Div (a, b) | T.Mod (a, b) ->
      let o : Ir.op = match e with T.Div _ -> Div | _ -> Rem in
      let a = r a in
      let b = r b in
      Checked (Int, o, a, b, int 0)
  | T.Land (a, b) -> bin And a b
  | T.Lor (a, b) -> bin Or a b
  | T.Lxor (a, b) -> bin Xor a b
  | T.Lsl (a, b) -> bin Shl a b
  | T.Lsr (a, b) -> bin Shr a b
  | T.Cast (`U8, a) -> op And (r a) (int 0xFF)
  | T.Cast (`U16, a) -> op And (r a) (int 0xFFFF)
  | T.Cast (`U32, a) -> op And (r a) (int 0xFFFF_FFFF)
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (c, a, b) ->
      let c = bool_ ~var ~prev k c in
      let a = r a in
      let b = r b in
      If (c, a, b)
  | T.Previous _ ->
      let i = !k in
      incr k;
      prev i
  | _ -> Fmt.invalid_arg "Lower_reduce: the reduction reads %a" T.pp_expr e

and bool_ ~var ~prev k (e : bool T.expr) : Ir.t =
  let b = bool_ ~var ~prev k and r = int_ ~var ~prev k in
  let compare : type a. Ir.cmp -> a T.expr -> a T.expr -> Ir.t =
   fun c x y ->
    match (R.as_int x, R.as_int y, R.as_bool x, R.as_bool y) with
    | Some x, Some y, _, _ ->
        let x = r x in
        cmp c x (r y)
    | _, _, Some x, Some y ->
        let x = b x in
        cmp c x (b y)
    | _ -> invalid_arg "Lower_reduce: a comparison of an int and a bool"
  in
  match e with
  | T.Bool v -> Bool v
  | T.Eq (x, y) -> compare Eq x y
  | T.Ne (x, y) -> compare Ne x y
  | T.Lt (x, y) -> compare Lt x y
  | T.Le (x, y) -> compare Le x y
  | T.Gt (x, y) -> compare Gt x y
  | T.Ge (x, y) -> compare Ge x y
  | T.And (x, y) ->
      let x = b x in
      And (x, b y)
  | T.Or (x, y) ->
      let x = b x in
      Or (x, b y)
  | T.Not x -> Not (b x)
  | T.Ref _ -> .

(* The step [e] of a fold whose running value is [acc], held in [rep]: the
   operations on the running value in [rep], the parts that read none of it in
   [int]s. *)
let rec wrapping ~rep ~acc ~var ~prev k (e : int T.expr) : Ir.t =
  let r = wrapping ~rep ~acc ~var ~prev k in
  let bin o a b : Ir.t =
    let a = r a in
    Op (rep, o, a, r b)
  in
  match e with
  | T.Accumulator _ -> acc
  | T.Int n -> Int (rep, Int64.of_int n)
  | e when not (R.accumulates e) ->
      conv ~from:Int ~into:rep (int_ ~var ~prev k e)
  | T.Add (a, b) -> bin Add a b
  | T.Sub (a, b) -> bin Sub a b
  | T.Mul (a, b) -> bin Mul a b
  | T.Land (a, b) -> bin And a b
  | T.Lor (a, b) -> bin Or a b
  | T.Lxor (a, b) -> bin Xor a b
  | T.Lsl (a, T.Int n) -> Op (rep, Shl, r a, int n)
  | T.If_then_else (c, a, b) ->
      let c = bool_ ~var ~prev k c in
      let a = r a in
      If (c, a, r b)
  | _ -> invalid_arg "Lower_reduce: the fold reads its running value elsewhere"

(* {1 One record}

   The accumulators and carries of a reduction, and what one record does to
   them: each leaf combined, then each carry moved on. *)

type state = {
  target : Target.t;
  leaves : leaf list;
  accs : Ir.var list;  (** One a leaf. *)
  carries : Ir.var list;  (** One a [previous] node. *)
  lags : (int T.expr * int T.expr) list;
      (** Each carry's value before the first record and after a record. *)
}

let state target r =
  let leaves = leaves r in
  let accs =
    List.mapi (fun i l -> Ir.var (Fmt.str "r%d" i) (leaf_ty target l)) leaves
  in
  let lags = R.previous r in
  let carries =
    List.mapi (fun i _ -> Ir.var (Fmt.str "p%d" i) (Rep Int)) lags
  in
  { target; leaves; accs; carries; lags }

let prev s i = Ir.Var (List.nth s.carries i)

(* What a record does, each field [var n]: each leaf combined, then each
   carry moved on. Each call binds variables of its own. *)
let record s ~var : Ir.t list =
  let prev = prev s and k = ref 0 in
  let stmt (l, (a : Ir.var)) : Ir.t =
    let acc = Ir.Var a in
    match (l.kind, l.value, l.cond) with
    | Sum, Some e, _ ->
        let rep = acc_rep s.target l in
        Set
          (a, Op (rep, Add, acc, conv ~from:Int ~into:rep (int_ ~var ~prev k e)))
    | ((Min | Max) as m), Some e, _ ->
        let v = Ir.var "v" (Rep Int) in
        let c : Ir.cmp = if m = Min then Lt else Gt in
        Let
          (v, int_ ~var ~prev k e, If (cmp c (Var v) acc, Set (a, Var v), unit))
    | Count, _, Some c ->
        let rep = acc_rep s.target l in
        If
          ( bool_ ~var ~prev k c,
            Set (a, Op (rep, Add, acc, Int (rep, 1L))),
            unit )
    | Fold _, Some e, _ ->
        let rep = acc_rep s.target l in
        Set (a, wrapping ~rep ~acc ~var ~prev k e)
    | Any, _, Some c -> If (bool_ ~var ~prev k c, Set (a, Bool true), unit)
    | All, _, Some c ->
        If (Not (bool_ ~var ~prev k c), Set (a, Bool false), unit)
    | _ -> invalid_arg "Lower_reduce: a leaf without its expression"
  in
  let stmts = List.map stmt (List.combine s.leaves s.accs) in
  let nexts =
    List.mapi
      (fun i (_, e) ->
        (Ir.var (Fmt.str "n%d" i) (Rep Int), int_ ~var ~prev (ref 0) e))
      s.lags
  in
  stmts
  @ [
      lets nexts
        (Seq (List.map2 (fun p (n, _) -> Ir.Set (p, Var n)) s.carries nexts));
    ]

(* The leaves of the value [x] of [r], each bound to a variable named as its
   accumulator, then [k] of them. *)
let destruct r x ~k =
  let rec go : type a. a R.t -> Ir.var -> k:(Ir.var list -> Ir.t) -> Ir.t =
   fun r x ~k ->
    match r with
    | R.Pair (a, b) ->
        let xa = Ir.var "a" (ty a) and xb = Ir.var "b" (ty b) in
        Match
          ( Var x,
            [
              ( "",
                [ xa; xb ],
                go a xa ~k:(fun xs -> go b xb ~k:(fun ys -> k (xs @ ys))) );
            ] )
    | _ -> k [ x ]
  in
  go r x ~k

(* [k] of the first values of the accumulators of [r], from [init], the
   caller's value of [r] where it gives one. *)
let starts r s ~(init : Ir.var) ~k : Ir.t =
  let tuple = function [ x ] -> x | xs -> Ir.Tuple xs in
  let x = Ir.var "init" (ty r) in
  let first : Ir.t =
    Match
      ( Var init,
        [
          ( "Some",
            [ x ],
            destruct r x ~k:(fun xs -> tuple (List.map (fun v -> Ir.Var v) xs))
          );
          ("None", [], tuple (List.map identity s.leaves));
        ] )
  in
  match
    List.map
      (fun (a : Ir.var) ->
        Ir.var ("init_" ^ a.name)
          (match a.ty with Rep _ -> Rep Int | ty -> ty))
      s.accs
  with
  | [ v ] -> Let (v, first, k [ v ])
  | vs -> Let_tuple (vs, first, k vs)

(* [body] with the accumulators bound to [inits] and the carries to their
   first values. *)
let with_state s ~inits body =
  let none _ = invalid_arg "Lower_reduce: a first value reads a field" in
  let body =
    List.fold_right2
      (fun p (first, _) body ->
        Ir.Mut (p, int_ ~var:none ~prev:(prev s) (ref 0) first, body))
      s.carries s.lags body
  in
  List.fold_right2
    (fun (a : Ir.var) (i : Ir.var) body ->
      let first : Ir.t =
        match a.ty with Rep into -> conv ~from:Int ~into (Var i) | _ -> Var i
      in
      Ir.Mut (a, first, body))
    s.accs inits body

(* {1 The step in place}

   A compiler that does not inline a closure passed to a walk
   ({!Target.inlines_closures}) calls it through [caml_applyN] at each
   record, so no closure holds the step there. [f] is the state instead, a
   tuple of [ref]s, one an accumulator or a carry, that the walks bind and
   update in place at each record they accept. *)

(* The [ref]s that hold the state [s]: its accumulators, then its carries. *)
let refs s =
  List.map (fun (v : Ir.var) -> Ir.var v.name (Ref v.ty)) (s.accs @ s.carries)

let state_ty s : Ir.ty = Tuple (List.map (fun (r : Ir.var) -> r.ty) (refs s))

(* [e] with the state [s] held in [refs]: each of its variables bound, read
   and assigned through its [ref]. *)
let in_refs s refs e =
  let held = List.combine (s.accs @ s.carries) refs in
  let find (v : Ir.var) =
    List.find_map
      (fun ((a : Ir.var), r) -> if a.id = v.id then Some r else None)
      held
  in
  let rec go (e : Ir.t) : Ir.t =
    match e with
    | Var v -> (
        match find v with Some r -> Get (Var r, "contents") | None -> e)
    | Set (v, x) -> Set (Option.value ~default:v (find v), go x)
    | Mut (v, x, b) -> Mut (Option.value ~default:v (find v), go x, go b)
    | e -> Lower_walk_tree.map go e
  in
  go e

let step target (red : Parts.reduce) fields =
  let (R r) = red.reduction in
  let run f args =
    let s = state target r in
    let refs = refs s in
    let xs =
      List.map
        (fun (n, ((f : Plan.field), _)) ->
          (n, (f.label, Ir.var f.label (Rep Int))))
        fields
    in
    let var n = Ir.Var (snd (List.assoc n xs)) in
    let binds =
      List.map (fun (_, (l, x)) -> (x, List.assoc (Ir.Lab l) args)) xs
    in
    Ir.Let_tuple (refs, Var f, lets binds (in_refs s refs (Seq (record s ~var))))
  in
  (state_ty (state target r), run)

(* {1 Lanes}

   On OxCaml with [~simd], a reduction over records that every record of
   [min_size] bytes passes, whose fields each sit in a byte of the first
   four, reads many records per SIMD register: sixteen in 8-bit lanes when
   its fields share one byte ({!Ir.Gather8}), four in 32-bit lanes otherwise,
   the first four bytes of each ({!Ir.Gather}). Each expression becomes lane
   operations, each value a lane, each condition a lane of all bits set or
   none, which the leaf accumulates in lanes, combined once per block of
   records. The records left are reduced one at a time.

   A lane of [bits] bits holds a value modulo [2{^bits}]: additions,
   subtractions, bitwise operations and left shifts keep that, so a lane
   holds the value itself wherever its range lies in [\[0, 2{^bits})]. A
   comparison, a right shift, a minimum or maximum, a sum and the value a
   [previous] carries to the next record need that; a 32-bit minimum or
   maximum and a sum need the range below [2{^31}] too. *)

exception No_lanes

let need c = if not c then raise No_lanes

(* The byte order of a bitfield's word. *)
let bit_endian = function T.U8 -> T.Big | T.U16 e | T.U32 e -> e

(* The bits of a 4-byte record a field occupies in a lane, which holds the
   record's bytes in buffer order read as a little-endian word: [(shift,
   width)] when the field sits in one byte, unsigned, with no check, enum or
   map. Any other field keeps the record from having lanes. *)
let lane (f : Plan.field) =
  let in_byte ~byte ~bit ~width =
    if bit + width <= 8 then Some ((8 * byte) + bit, width) else None
  in
  match f with
  | { checks = _ :: _; _ } | { enum = Some _; _ } | { map = Some _; _ } -> None
  | { bit = true; _ } -> None
  | { store = Layout.Int { width = 8; signed = false; _ }; offset; _ } ->
      Some (8 * offset, 8)
  | { store = Layout.Bits { base; shift; width }; offset; _ } -> (
      let n = Bitfield.byte_size base in
      match bit_endian base with
      | T.Big ->
          in_byte ~byte:(offset + n - 1 - (shift / 8)) ~bit:(shift mod 8) ~width
      | T.Little ->
          in_byte ~byte:(offset + (shift / 8)) ~bit:(shift mod 8) ~width)
  | _ -> None

type lanes = {
  bits : int;  (** 8 or 32. *)
  lt : Ir.ty;  (** The lanes' type. *)
  consts : (int, Ir.var) Hashtbl.t;  (** The constants, bound once. *)
  field : string -> int * int;  (** A field's shift and width in its lane. *)
  range : int T.expr -> int * int;
}

(* The records in one register. *)
let count l = 128 / l.bits

let exact l e =
  let lo, hi = l.range e in
  lo >= 0 && hi < 1 lsl l.bits

let signed l e =
  let lo, hi = l.range e in
  lo >= 0 && hi < 1 lsl (l.bits - 1)

(* [x land m] holds the lane of [x] when [m] sets every bit of the lane. *)
let keeps l m =
  let all = (1 lsl l.bits) - 1 in
  m land all = all

let const l n : Ir.t =
  match Hashtbl.find_opt l.consts n with
  | Some v -> Var v
  | None ->
      let v = Ir.var (Fmt.str "c%d" (Hashtbl.length l.consts)) l.lt in
      Hashtbl.add l.consts n v;
      Var v

(* One group's body: the lanes [w] of its records, the carries' lanes [pvs]
   of the group before, the let-bindings it makes (last first), the next
   [previous] node and each carry's next lanes. *)
type group = {
  l : lanes;
  w : Ir.var;
  pvs : Ir.var list;
  mutable binds : (Ir.var * Ir.t) list;
  mutable lag : int;
  mutable updates : (int * Ir.t) list;
  taken : (string, Ir.t) Hashtbl.t;
}

let bind g e : Ir.t =
  let v = Ir.var "t" g.l.lt in
  g.binds <- (v, e) :: g.binds;
  Var v

let lop g o a b = bind g (Lane (Lop o, [ a; b ]))
let lnot g v = lop g Xor v (const g.l (-1))

let shift g o k v =
  need (k >= 0 && k < g.l.bits);
  if k = 0 then v else bind g (Lane (Lop o, [ v; int k ]))

let rec lane_int g (e : int T.expr) : Ir.t =
  let l = g.l in
  let r = lane_int g in
  let bin o a b =
    let a = r a in
    lop g o a (r b)
  in
  match e with
  | T.Int n -> const l n
  | T.Ref (T.I, n) -> (
      match Hashtbl.find_opt g.taken n with
      | Some v -> v
      | None ->
          let s, width = l.field n in
          let w = shift g Shr s (Var g.w) in
          let v =
            if s + width = l.bits then w
            else lop g And w (const l ((1 lsl width) - 1))
          in
          Hashtbl.add g.taken n v;
          v)
  | T.Add (a, b) -> bin Add a b
  | T.Sub (a, b) -> bin Sub a b
  (* A mask whose low [bits] bits are all set keeps a lane's value. *)
  | T.Land (a, T.Int m) when keeps l m -> r a
  | T.Land (T.Int m, a) when keeps l m -> r a
  | T.Land (a, b) -> bin And a b
  | T.Lor (a, b) -> bin Or a b
  | T.Lxor (a, b) -> bin Xor a b
  | T.Lsl (a, T.Int k) -> shift g Shl k (r a)
  | T.Lsr (a, T.Int k) ->
      need (exact l a);
      shift g Shr k (r a)
  | T.Cast (`U64, a) -> r a
  | T.Cast (w, a) ->
      let m = match w with `U8 -> 0xFF | `U16 -> 0xFFFF | _ -> 0xFFFF_FFFF in
      let a' = r a in
      if (exact l a && snd (l.range a) <= m) || m >= (1 lsl l.bits) - 1 then a'
      else lop g And a' (const l m)
  | T.If_then_else (c, a, b) ->
      let c = lane_bool g c in
      let a = r a in
      let b = r b in
      let a = lop g And c a in
      let nc = lnot g c in
      let b = lop g And nc b in
      lop g Or a b
  | T.Previous (_, inner) ->
      need (exact l inner);
      let k = g.lag in
      g.lag <- k + 1;
      let v = r inner in
      g.updates <- (k, v) :: g.updates;
      bind g (Lane (Before, [ Var (List.nth g.pvs k); v ]))
  | _ -> raise No_lanes

and lane_bool g (e : bool T.expr) : Ir.t =
  let l = g.l in
  let b = lane_bool g and i = lane_int g in
  (* An order compares lanes signed: values at or past [2{^(bits - 1)}] are
     compared with their top bit flipped, which orders them unsigned. *)
  let top = 1 lsl (l.bits - 1) in
  let flipped (e : int T.expr) =
    match e with
    | T.Int n -> const l (n lxor top)
    | _ -> lop g Xor (i e) (const l top)
  in
  let ints : type a. order:bool -> a T.expr -> a T.expr -> Ir.t * Ir.t =
   fun ~order x y ->
    match (R.as_int x, R.as_int y, R.as_bool x, R.as_bool y) with
    | Some x, Some y, _, _ ->
        need (exact l x && exact l y);
        let lane =
          if order && not (signed l x && signed l y) then flipped else i
        in
        let x = lane x in
        (x, lane y)
    | _, _, Some x, Some y ->
        (* {!Reduce.check} orders no condition. *)
        need (not order);
        let x = b x in
        (x, b y)
    | _ -> raise No_lanes
  in
  let lcmp c (x, y) = bind g (Lane (Lcmp c, [ x; y ])) in
  let eq x y = ints ~order:false x y and ord x y = ints ~order:true x y in
  match e with
  | T.Bool true -> const l (-1)
  | T.Bool false -> const l 0
  | T.Eq (x, y) -> lcmp Eq (eq x y)
  | T.Ne (x, y) -> lnot g (lcmp Eq (eq x y))
  | T.Gt (x, y) -> lcmp Gt (ord x y)
  | T.Lt (x, y) -> lcmp Lt (ord x y)
  | T.Le (x, y) -> lnot g (lcmp Gt (ord x y))
  | T.Ge (x, y) -> lnot g (lcmp Lt (ord x y))
  | T.And (x, y) ->
      let x = b x in
      lop g And x (b y)
  | T.Or (x, y) ->
      let x = b x in
      lop g Or x (b y)
  | T.Not x -> lnot g (b x)
  | T.Ref _ -> .

(* A condition, or its negation where that saves the complement: the lanes
   of [e] or of [not e], and which. *)
let lane_cond g (e : bool T.expr) =
  match e with
  | T.Ne (x, y) -> (lane_bool g (T.Eq (x, y)), true)
  | T.Not x -> (lane_bool g x, true)
  | _ -> (lane_bool g e, false)

(* The groups of a block: a count's byte lanes add at most one a group, up
   to 255; 32-bit lanes take at most [2{^28}] groups, and fewer for a sum,
   whose lanes may not pass [2{^31}]. *)
let block l leaves =
  if l.bits = 8 then 255
  else
    List.fold_left
      (fun b x ->
        match (x.kind, x.value) with
        | Sum, Some e ->
            Stdlib.min b
              (Stdlib.max 1 (0x7FFF_FFFF / (snd (l.range e) + 1) / 4))
        | _ -> b)
      (1 lsl 28) leaves

(* The leaves of [r] in lanes: each one's kind, lane value or condition,
   and whether the condition is negated. A byte lane holds no sum, and
   compares its minimum and maximum unsigned. *)
let lane_leaves g leaves =
  let l = g.l in
  let value e =
    need (if l.bits = 8 then exact l e else signed l e);
    lane_int g e
  in
  List.map
    (fun x ->
      match (x.kind, x.value, x.cond) with
      | Sum, Some e, _ ->
          need (l.bits = 32);
          (Sum, value e, false)
      (* Its value depends on the order of the records. *)
      | Fold _, _, _ -> raise No_lanes
      | ((Min | Max) as k), Some e, _ -> (k, value e, false)
      | k, _, Some c ->
          let m, neg = lane_cond g c in
          (k, m, neg)
      | _ -> raise No_lanes)
    leaves

(* The byte all of [fields] sit in, by their shifts in a 32-bit lane, if
   they share one. *)
let one_byte shifts =
  match List.sort_uniq Int.compare (List.map (fun (s, _) -> s / 8) shifts) with
  | [] -> Some 0
  | [ b ] -> Some b
  | _ -> None

(* The lanes of [bits] bits over [fields], and the byte their fields share
   in 8-bit lanes; [No_lanes] where none serves. *)
let lane_state ~bits fields ~range =
  let shifts =
    List.map
      (fun (n, ((f : Plan.field), _)) ->
        match lane f with
        | Some (s, w) when s + w <= 32 -> (n, (s, w))
        | _ -> raise No_lanes)
      fields
  in
  let byte =
    if bits = 32 then 0
    else
      match one_byte (List.map snd shifts) with
      | Some b -> b
      | None -> raise No_lanes
  in
  let field n =
    let s, w = List.assoc n shifts in
    (s - (8 * byte), w)
  in
  let lt : Ir.ty = if bits = 8 then Lanes (16, W8) else Lanes (4, W32) in
  ({ bits; lt; consts = Hashtbl.create 8; field; range }, byte)

(* The accumulators' initial lanes. *)
let lane_init l = function
  | Min -> if l.bits = 8 then 0xFF else 0x7FFF_FFFF
  | Sum | Max | Count | Any | All -> 0
  | Fold _ -> raise No_lanes

(* The loop over the first whole groups of [n] slots of [stride] bytes from
   offset [from] of [buf], which reduces them into the accumulators and carries
   of [s], then [k first] with [first] the records they hold. *)
type loop = {
  l : lanes;
  byte : int;
  leaves : leaf list;
  probe : (kind * bool) list;  (** Each leaf's kind and negation. *)
}

(* A group's body, its records at [off]: loaded, reduced into [accs], the
   carries moved on: each [previous] reads the lanes [pvs], stored back to
   [lvars] by the [last] group of a turn and bound for the next group
   otherwise, so no lanes move between the groups of a turn. [k] is what
   follows, given the carries' next lanes. *)
let group_body lp ~buf ~stride ~off ~step ~accs ~lvars ~pvs ~last ~k : Ir.t =
  let l = lp.l in
  let w = Ir.var "w" l.lt in
  let g =
    { l; w; pvs; binds = []; lag = 0; updates = []; taken = Hashtbl.create 8 }
  in
  let values = lane_leaves g lp.leaves in
  let acc (a : Ir.var) (kind, v, neg) : Ir.t =
    let up o v = Ir.Set (a, Lane (Lop o, [ Var a; v ])) in
    match (kind, neg) with
    | Sum, _ -> up Add v
    | Min, _ -> up Min v
    | Max, _ -> up Max v
    | Count, _ -> up Sub v
    (* [any e]: some lane of [e]; [all e]: no lane of [not e]. *)
    | Any, false | All, true -> up Or v
    | Any, true | All, false -> up Or (lnot g v)
    | Fold _, _ -> raise No_lanes
  in
  let accs = List.map2 acc accs values in
  let updates =
    List.sort (fun (a, _) (b, _) -> Int.compare a b) (List.rev g.updates)
  in
  let carried =
    if last then List.map2 (fun lv (_, v) -> Ir.Set (lv, v)) lvars updates
    else []
  in
  let moved = Ir.Set (off, op Add (Var off) (Var step)) in
  let next =
    if last then k []
    else
      let pvs' = List.map (fun (_, v) -> (Ir.var "pv" l.lt, v)) updates in
      lets pvs' (k (List.map fst pvs'))
  in
  let win = Ir.var "at" Window in
  let gather : Ir.lane = if l.bits = 8 then Gather8 else Gather in
  let at = if l.bits = 8 then op Add (Var off) (int lp.byte) else Var off in
  Within
    {
      win;
      of_ = Var buf;
      at;
      known = (if l.bits = 8 then 1 else 4);
      in_ =
        Let
          ( w,
            Lane (gather, [ Var win; stride ]),
            lets (List.rev g.binds) (Seq (accs @ carried @ [ moved; next ])) );
    }

(* Each accumulator of a block combined into its leaf's: [f] of the lanes
   [ks] of [a], in a balanced tree. *)
let rec fold_lanes f (a : Ir.var) = function
  | [ k ] -> Ir.Lane (Extract k, [ Var a ])
  | ks ->
      let n = List.length ks / 2 in
      let lo = List.filteri (fun j _ -> j < n) ks
      and hi = List.filteri (fun j _ -> j >= n) ks in
      op f (fold_lanes f a lo) (fold_lanes f a hi)

let combine lp ~start ~stop ~(s : state) ~accs : Ir.t =
  let l = lp.l in
  let records = Ir.var "records" (Rep Int) in
  let lanes f a = fold_lanes f a (List.init (count l) Fun.id) in
  let one (r : Ir.var) (a : Ir.var) (kind, neg) : Ir.t =
    let sum = Ir.Lane (Sum, [ Var a ]) in
    let some = Ir.Not (Lane (All_zero, [ Var a ])) in
    match (kind, neg) with
    | Sum, _ | Count, false -> Set (r, op Add (Var r) sum)
    | Count, true -> Set (r, op Sub (op Add (Var r) (Var records)) sum)
    | Min, _ -> Set (r, op Min (Var r) (lanes Min a))
    | Max, _ -> Set (r, op Max (Var r) (lanes Max a))
    | Any, _ -> If (some, Set (r, Bool true), unit)
    | All, _ -> If (some, Set (r, Bool false), unit)
    | Fold _, _ -> raise No_lanes
  in
  let stmts =
    List.map2 (fun (r, a) p -> one r a p) (List.combine s.accs accs) lp.probe
  in
  if List.mem (Count, true) lp.probe then
    Let
      ( records,
        op Mul (int (count l)) (op Sub (Var stop) (Var start)),
        Seq stmts )
  else Seq stmts

(* The variables of a loop of lanes over the slots of [stride] bytes of
   [buf]: the lanes [lvars] carry the reduction's previous values, [accs]
   accumulate a block, [gv] counts the groups and [off] is the first byte of
   the next one. *)
type lv = {
  lp : loop;
  buf : Ir.var;
  stride : Ir.t;
  s : state;
  lvars : Ir.var list;
  accs : Ir.var list;
  groups : Ir.var;
  gv : Ir.var;
  off : Ir.var;
  step : Ir.var;
}

(* One block of groups from [gv]: its accumulators start again, two groups
   a turn, then the group left, then the block goes into [v.s]. *)
let lanes_block v : Ir.t =
  let l = v.lp.l in
  let start = Ir.var "start" (Rep Int) and stop = Ir.var "stop" (Rep Int) in
  let carried () =
    let pvs = List.map (fun _ -> Ir.var "pv" l.lt) v.lvars in
    (List.map2 (fun pv lv -> (pv, Ir.Var lv)) pvs v.lvars, pvs)
  in
  let body ~pvs ~last ~k =
    group_body v.lp ~buf:v.buf ~stride:v.stride ~off:v.off ~step:v.step
      ~accs:v.accs ~lvars:v.lvars ~pvs ~last ~k
  in
  let advance n = Ir.Set (v.gv, op Add (Var v.gv) (int n)) in
  let turn =
    let binds, pvs = carried () in
    lets binds
      (body ~pvs ~last:false ~k:(fun pvs ->
           body ~pvs ~last:true ~k:(fun _ -> advance 2)))
  in
  let tail =
    let binds, pvs = carried () in
    lets binds (body ~pvs ~last:true ~k:(fun _ -> advance 1))
  in
  Let
    ( start,
      Var v.gv,
      Let
        ( stop,
          op Min (Var v.groups) (op Add (Var start) (int (block l v.lp.leaves))),
          List.fold_right2
            (fun a kind body ->
              Ir.Mut (a, Lane (Splat, [ int (lane_init l kind) ]), body))
            v.accs (List.map fst v.lp.probe)
            (Seq
               [
                 While (cmp Le (op Add (Var v.gv) (int 2)) (Var stop), turn);
                 If (cmp Lt (Var v.gv) (Var stop), tail, unit);
                 combine v.lp ~start ~stop ~s:v.s ~accs:v.accs;
               ]) ) )

(* The constants the groups of [l] spread over lanes, bound once. *)
let lane_consts l =
  Hashtbl.fold (fun n v acc -> (v, n) :: acc) l.consts []
  |> List.sort (fun ((a : Ir.var), _) ((b : Ir.var), _) ->
      Int.compare a.id b.id)
  |> List.map (fun (v, n) -> (v, Ir.Lane (Splat, [ int n ])))

(* The loop of [lp] over the [n] slots of [stride] bytes of [buf] from offset
   [from], then [k first]. *)
let lanes_loop lp ~buf ~from ~stride ~n ~(s : state) ~k : Ir.t =
  (* Each loop binds constants of its own. *)
  let lp = { lp with l = { lp.l with consts = Hashtbl.create 8 } } in
  let l = lp.l in
  let g = count l in
  let v =
    {
      lp;
      buf;
      stride;
      s;
      lvars = List.mapi (fun i _ -> Ir.var (Fmt.str "l%d" i) l.lt) s.carries;
      accs = List.mapi (fun i _ -> Ir.var (Fmt.str "a%d" i) l.lt) s.accs;
      groups = Ir.var "groups" (Rep Int);
      gv = Ir.var "g" (Rep Int);
      off = Ir.var "off" (Rep Int);
      step = Ir.var "step" (Rep Int);
    }
  in
  let inner = lanes_block v in
  let last =
    List.map2
      (fun p lv ->
        Ir.If
          ( cmp Gt (Var v.groups) (int 0),
            Set (p, Lane (Extract (g - 1), [ Var lv ])),
            unit ))
      s.carries v.lvars
  in
  let first = Ir.var "first" (Rep Int) in
  let loop =
    Ir.Seq
      ((Ir.While (cmp Lt (Var v.gv) (Var v.groups), inner) :: last)
      @ [ Ir.Let (first, op Mul (Var v.groups) (int g), k first) ])
  in
  lets (lane_consts l)
    (List.fold_right2
       (fun lv p body -> Ir.Mut (lv, Lane (Splat, [ Var p ]), body))
       v.lvars s.carries
       (Let
          ( v.groups,
            op Div n (int g),
            Mut
              ( v.gv,
                int 0,
                Mut (v.off, from, Let (v.step, op Mul (int g) stride, loop)) )
          )))

(* The lanes of [bits] bits of [r] over [fields], or [No_lanes]. A group is
   built once here to find out, then again for each place it runs. *)
let lanes_of ~bits r fields ~range =
  let l, byte = lane_state ~bits fields ~range in
  let leaves = leaves r in
  let g =
    {
      l;
      w = Ir.var "w" l.lt;
      pvs = List.map (fun _ -> Ir.var "pv" l.lt) (R.previous r);
      binds = [];
      lag = 0;
      updates = [];
      taken = Hashtbl.create 8;
    }
  in
  let probe = List.map (fun (k, _, neg) -> (k, neg)) (lane_leaves g leaves) in
  { l; byte; leaves; probe }

(* The lanes of [r]: in bytes where they serve, else in 32 bits, else
   [None]. *)
let lanes r fields ~range =
  let lanes bits =
    match lanes_of ~bits r fields ~range with
    | x -> Some x
    | exception No_lanes -> None
  in
  match lanes 8 with Some x -> Some x | None -> lanes 32

(* {1 The OCaml function} *)

let doc name =
  Fmt.str
    "[%s buf] is [Wire.View.reduce] of the module's codec and of the reduction \
     [%s] was generated from, starting at [init]: the records lie in the [len] \
     bytes at [off] (defaults to all of [buf]), back to back or in the whole \
     slots of [stride] bytes, or in the frames of [lens.(i)] bytes at \
     [offs.(i)]; a refused record stops it with [Error (e, acc)]. Raises \
     [Invalid_argument] as [Wire.View.reduce] does."
    name name

type ocaml = {
  fold : string;  (** The reduction's name in messages. *)
  step : string;  (** Its walks' name. *)
  buf : Ir.var;
  off : Ir.var;  (** The region that holds the records back to back, *)
  len : Ir.var;  (** or in slots. *)
  min_size : int;  (** The fewest bytes a record takes. *)
  f : Ir.var;
  ok : Ir.t;
  error : Ir.t -> Ir.t;
}

(* The [invalid] of a walk: it leaves the function with the error
   [refused]. *)
let invalid o refused : Ir.t =
  Lambda ([ (Pos, Ir.var "acc" Unit) ], Return (o.error refused))

(* The walk [walk] of the records, then [after]. *)
let walk o walk args ~refused ~after : Ir.t =
  Seq
    [
      call
        (o.step ^ "_" ^ walk)
        (((Ir.Pos, Ir.Var o.buf) :: args)
        @ [
            (Lab "init", unit);
            (Lab "f", Var o.f);
            (Lab "invalid", invalid o refused);
          ]);
      after;
    ]

let slot_error o stride =
  call "slot_error"
    [ (Pos, Var o.buf); (Lab "off", Var o.off); (Lab "stride", stride) ]

let window_error o at len =
  call "window_error" [ (Pos, Var o.buf); (Pos, at); (Pos, len) ]

(* [Ok] where the records of [size] bytes fill the region, the error of the
   bytes left after them otherwise. *)
let whole o ~size before : Ir.t =
  let whole = Ir.var "whole" (Rep Int) in
  Let
    ( whole,
      op Mul (op Div (Var o.len) (int size)) (int size),
      Seq
        [
          before (Ir.Var whole);
          If
            ( cmp Eq (Var whole) (Var o.len),
              o.ok,
              o.error
                (window_error o
                   (op Add (Var o.off) (Var whole))
                   (op Sub (Var o.len) (Var whole))) );
        ] )

(* The records back to back, of [size] bytes or of any. *)
let back o ~size : Ir.t =
  match size with
  | Some 0 -> Invalid_arg (o.fold ^ ": records of no bytes back to back")
  | Some n ->
      whole o ~size:n (fun whole ->
          call (o.step ^ "_back")
            [
              (Pos, Var o.buf);
              (Lab "off", Var o.off);
              (Lab "whole", whole);
              (Lab "init", unit);
              (Lab "f", Var o.f);
              (Lab "invalid", invalid o (slot_error o (int n)));
            ])
  | None ->
      let refused = Ir.var "refused" (Ref (Rep Int)) in
      let at = Ir.Get (Var refused, "contents") in
      let stop = op Add (Var o.off) (Var o.len) in
      Mut
        ( refused,
          int (-1),
          Seq
            [
              call (o.step ^ "_seq")
                [
                  (Pos, Var o.buf);
                  (Lab "off", Var o.off);
                  (Lab "stop", stop);
                  (Lab "refused", Var refused);
                  (Lab "init", unit);
                  (Lab "f", Var o.f);
                ];
              If
                ( cmp Lt at (int 0),
                  o.ok,
                  o.error (window_error o at (op Sub stop at)) );
            ] )

(* Every whole slot of [stride] bytes. *)
let all_slots o ~stride =
  let len = Ir.var "len" (Rep Int) in
  Ir.Let
    ( len,
      op Mul (op Div (Var o.len) stride) stride,
      walk o "frames"
        [ (Pos, Var o.off); (Pos, Var len); (Lab "stride", stride) ]
        ~refused:(slot_error o stride) ~after:o.ok )

(* The slots of [stride] bytes through the lanes [lp], then the walk of the
   slots after the first whole groups, then [after]: every slot of
   [min_size] bytes or more holds a record that passes its check. *)
let through_lanes o lp ~s ~stride ~after =
  let n = Ir.var "n" (Rep Int) in
  Ir.Let
    ( n,
      op Div (Var o.len) stride,
      lanes_loop lp ~buf:o.buf ~from:(Var o.off) ~stride ~n:(Var n) ~s
        ~k:(fun first ->
          walk o "frames"
            [
              (Pos, op Add (Var o.off) (op Mul (Var first) stride));
              (Pos, op Mul (op Sub (Var n) (Var first)) stride);
              (Lab "stride", stride);
            ]
            ~refused:(slot_error o stride) ~after) )

(* [body] with the region bound from [?off] and [?len], or the error of a
   region [buf] does not hold. *)
let region o ~off_o ~len_o body : Ir.t =
  let given (v : Ir.var) ~default : Ir.t =
    let x = Ir.var v.name (Rep Int) in
    Match (Var v, [ ("Some", [ x ], Var x); ("None", [], default) ])
  in
  let off = Ir.Var o.off and len = Ir.Var o.len in
  let length = Ir.Length o.buf in
  let held : Ir.t =
    And
      ( And (cmp Ge off (int 0), cmp Ge len (int 0)),
        cmp Le len (op Sub length off) )
  in
  let got : Ir.t =
    If (Or (cmp Lt off (int 0), cmp Gt off length), int 0, op Sub length off)
  in
  let eof : Ir.t =
    Err { at = off; field = []; error = Eof { expected = int o.min_size; got } }
  in
  Let
    ( o.off,
      given off_o ~default:(int 0),
      Let
        ( o.len,
          given len_o ~default:(op Sub (Length o.buf) off),
          If (held, body, o.error eof) ) )

(* The cases of [?stride], [?offs], [?lens], [?off] and [?len]. *)
(* The arms of a match on an option, and the match. *)
let some x = ("Some", [ x ])
let none = ("None", [])

let any (v : Ir.var) =
  match v.ty with
  | Option t -> some (Ir.var "x" t)
  | _ -> invalid_arg "Lower_reduce.any: not an option"

let on v arms = Ir.Match (Var v, List.map (fun ((c, vs), e) -> (c, vs, e)) arms)

(* Nothing where [?stride], [stride_o], is absent or positive. *)
let positive o stride_o =
  let s = Ir.var "x" (Rep Int) in
  on stride_o
    [
      ( some s,
        If
          ( cmp Le (Var s) (int 0),
            Invalid_arg (o.fold ^ ": ~stride is not positive"),
            unit ) );
      (none, unit);
    ]

(* [frames], or [Invalid_argument] where [?off] or [?len] is given. *)
let unplaced o ~off_o ~len_o frames =
  let placed = Ir.Invalid_arg (o.fold ^ ": ~off or ~len with ~offs") in
  on off_o
    [
      (any off_o, placed);
      (none, on len_o [ (any len_o, placed); (none, frames) ]);
    ]

let dispatch o ~back ~slots ~frames =
  let stride_o = Ir.var "stride" (Option (Rep Int))
  and offs_o = Ir.var "offs" (Option (Array (Rep Int)))
  and lens_o = Ir.var "lens" (Option (Array (Rep Int)))
  and off_o = Ir.var "off" (Option (Rep Int))
  and len_o = Ir.var "len" (Option (Rep Int)) in
  let stride = Ir.var "stride" (Rep Int) in
  let offs = Ir.var "offs" (Array (Rep Int))
  and lens = Ir.var "lens" (Array (Rep Int)) in
  let both = Ir.Invalid_arg (o.fold ^ ": ~stride with ~offs and ~lens") in
  let alone = Ir.Invalid_arg (o.fold ^ ": ~offs without ~lens") in
  let frames offs lens = unplaced o ~off_o ~len_o (frames offs lens) in
  (* [?off] and [?len] are bound once, around the two placements that read
     them. *)
  let placed_in_region =
    Ir.Seq
      [
        positive o stride_o;
        region o ~off_o ~len_o
          (on stride_o [ (some stride, slots (Ir.Var stride)); (none, back) ]);
      ]
  in
  let body =
    on offs_o
      [
        ( some offs,
          on stride_o
            [
              (any stride_o, both);
              (none, on lens_o [ (some lens, frames offs lens); (none, alone) ]);
            ] );
        ( none,
          on lens_o
            [
              (any lens_o, on stride_o [ (any stride_o, both); (none, alone) ]);
              (none, placed_in_region);
            ] );
      ]
  in
  ( [
      (Ir.Opt "stride", stride_o);
      (Opt "offs", offs_o);
      (Opt "lens", lens_o);
      (Opt "off", off_o);
      (Opt "len", len_o);
    ],
    body )

(* The records back to back and in slots, through the lanes [lp] where
   there are enough of them. *)
let places o lp ~size ~s =
  match (lp, size) with
  | Some lp, Some size ->
      (* Fewer records than a group go through the fold's own loop. *)
      let stride = int size in
      let back =
        Ir.If
          ( cmp Lt (Var o.len) (int (count lp.l * size)),
            back o ~size:(Some size),
            whole o ~size (fun _ -> through_lanes o lp ~s ~stride ~after:unit)
          )
      in
      let slots stride =
        Ir.If
          ( cmp Lt stride (int size),
            all_slots o ~stride,
            through_lanes o lp ~s ~stride ~after:o.ok )
      in
      (back, slots)
  | _ -> (back o ~size, fun stride -> all_slots o ~stride)

(* The records in the frames of [lens.(i)] bytes at [offs.(i)]. *)
let frames o offs lens =
  walk o "index"
    [ (Lab "offs", Var offs); (Lab "lens", Var lens) ]
    ~refused:
      (call "frame_error"
         [ (Pos, Var o.buf); (Lab "offs", Var offs); (Lab "lens", Var lens) ])
    ~after:o.ok

(* The parameters of the step over a record, its fields [xs], and the
   variable of the step: a closure where the target inlines closures, the
   tuple of the accumulators' references elsewhere. *)
let closure (t : Target.t) s xs =
  let params =
    (Ir.Pos, Ir.var "acc" Unit)
    :: List.map (fun (_, (l, x)) -> (Ir.Lab l, x)) xs
  in
  let f =
    Ir.var "f"
      (if t.inlines_closures then
         Fun (List.map (fun (l, (x : Ir.var)) -> (l, x.ty)) params, Unit)
       else state_ty s)
  in
  (params, f)

let ocaml_fn (t : Target.t) ~modname ~min_size ~size ~lanes:lp
    (red : Parts.reduce) fields : Ir.fn =
  let (R r) = red.reduction in
  let xs =
    List.map
      (fun (n, ((f : Plan.field), _)) ->
        (n, (f.label, Ir.var f.label (Rep Int))))
      fields
  in
  let s = state t r in
  let rty = ty r in
  let init = Ir.var "init" (Option rty) in
  let var n = Ir.Var (snd (List.assoc n xs)) in
  let params, f = closure t s xs in
  let value = result r s.accs in
  let buf = Ir.var "buf" Window in
  let o =
    {
      fold = modname ^ "." ^ red.name;
      step = Parts.step_of red.name;
      buf;
      off = Ir.var "off" (Rep Int);
      len = Ir.var "len" (Rep Int);
      min_size;
      f;
      ok = Make ("Ok", [ value ]);
      error = (fun e -> Make ("Error", [ Tuple [ e; value ] ]));
    }
  in
  let back, slots = places o lp ~size ~s in
  let options, body = dispatch o ~back ~slots ~frames:(frames o) in
  {
    name = red.name;
    params = options @ [ (Opt "init", init); (Pos, buf) ];
    requires = [];
    ret = Result (rty, Tuple [ Err; rty ]);
    attrs = [ Inline ];
    body =
      starts r s ~init ~k:(fun inits ->
          if t.inlines_closures then
            with_state s ~inits
              (Let (f, Lambda (params, Seq (record s ~var)), body))
          else
            let refs = refs s in
            in_refs s refs
              (with_state s ~inits
                 (Let (f, Tuple (List.map (fun r -> Ir.Var r) refs), body))));
    doc = Some (doc red.name);
  }

(* {1 The Rust function} *)

let rust_doc name =
  Fmt.str
    "The reduction `%s` of the records of `buf`, each checked as [`check`] \
     does, where `records` places them, from the value `init`, or from that of \
     no record; a record in a slot or a frame is checked in its window alone. \
     A refused record stops it with `Err((e, acc))`, `e` the error \
     [`validate`] answers on its window and `acc` the reduction of the records \
     before it. Panics if the stride of [`Records::Slots`] is 0, and if the \
     slices of [`Records::Frames`] differ in length."
    name

(* A record [frame] answers, through [<name>_frame], the [fields] it reads
   in that order, or [fail]. *)
let rust_record ~name ~fields s frame ~fail : Ir.t =
  let xs =
    List.mapi (fun i (n, _) -> (n, Ir.var (Fmt.str "x%d" i) (Rep Int))) fields
  in
  let var n = Ir.Var (List.assoc n xs) in
  let xs = List.map snd xs in
  let t = Ir.var "t" (Tuple (List.map (fun (x : Ir.var) -> x.ty) xs)) in
  Match
    ( call (name ^ "_frame") [ (Pos, frame) ],
      [
        ("Some", [ t ], Let_tuple (xs, Var t, Seq (record s ~var)));
        ("None", [], fail);
      ] )

(* What the places of a Rust reduction share: [record frame ~fail] folds
   the record of [frame], [fail e] returns the error [e]. *)
type rust = {
  name : string;
  rbuf : Ir.var;
  record : Ir.t -> fail:Ir.t -> Ir.t;
  rok : Ir.t;
  fail : Ir.t -> Ir.t;
}

let rust_window_error o at len =
  call "window_error" [ (Pos, Var o.rbuf); (Pos, at); (Pos, len) ]

(* The records back to back, of [n] bytes each. *)
let rust_back o n : Ir.t =
  let buf = o.rbuf in
  let i = Ir.var "i" (Rep Int) and frame = Ir.var "frame" Window in
  let whole = Ir.var "whole" (Rep Int) in
  let at = op Mul (Var i) (int n) in
  Let
    ( whole,
      op Mul (op Div (Length buf) (int n)) (int n),
      Seq
        [
          Each
            {
              vars = [ i; frame ];
              over = Chunks (buf, int n);
              collect = false;
              body =
                o.record (Var frame)
                  ~fail:
                    (o.fail (rust_window_error o at (op Sub (Length buf) at)));
            };
          If
            ( cmp Ne (Var whole) (Length buf),
              o.fail
                (rust_window_error o (Var whole)
                   (op Sub (Length buf) (Var whole))),
              unit );
          o.rok;
        ] )

(* The records back to back, each as long as [end_at] says. *)
let rust_seq o : Ir.t =
  let buf = o.rbuf in
  let off = Ir.var "off" (Rep Int) and frame = Ir.var "frame" Window in
  let e = Ir.var "next" (Rep Int) in
  let rest = op Sub (Length buf) (Var off) in
  let refused = o.fail (rust_window_error o (Var off) rest) in
  let next =
    Ir.Match
      ( call "end_at" [ (Pos, Var buf); (Pos, Var off) ],
        [
          ( "Some",
            [ e ],
            If (cmp Gt (Var e) (Var off), Set (off, Var e), Return o.rok) );
          ("None", [], Return o.rok);
        ] )
  in
  Mut
    ( off,
      int 0,
      Seq
        [
          While
            ( cmp Lt (Var off) (Length buf),
              Guard
                {
                  win = frame;
                  of_ = Var buf;
                  at = Var off;
                  len = rest;
                  fails = Bool false;
                  rest = None;
                  ok = Seq [ o.record (Var frame) ~fail:refused; next ];
                  fail = refused;
                } );
          o.rok;
        ] )

(* The whole slots of [stride] bytes. *)
let rust_slots o stride : Ir.t =
  let i = Ir.var "i" (Rep Int) and frame = Ir.var "frame" Window in
  Seq
    [
      If
        ( cmp Le (Var stride) (int 0),
          Invalid_arg (o.name ^ ": a stride of 0"),
          unit );
      Each
        {
          vars = [ i; frame ];
          over = Chunks (o.rbuf, Var stride);
          collect = false;
          body =
            o.record (Var frame)
              ~fail:
                (o.fail
                   (rust_window_error o
                      (op Mul (Var i) (Var stride))
                      (Var stride)));
        };
      o.rok;
    ]

(* The frames of [lens.(i)] bytes at [offs.(i)]. *)
let rust_frames o offs lens : Ir.t =
  let off = Ir.var "off" (Rep Int) and len = Ir.var "len" (Rep Int) in
  let frame = Ir.var "frame" Window in
  let refused = o.fail (rust_window_error o (Var off) (Var len)) in
  Seq
    [
      If
        ( cmp Ne (Length offs) (Length lens),
          Invalid_arg (o.name ^ ": offs and lens differ in length"),
          unit );
      Each
        {
          vars = [ off; len ];
          over = Pairs (offs, lens);
          collect = false;
          body =
            Guard
              {
                win = frame;
                of_ = Var o.rbuf;
                at = Var off;
                len = Var len;
                fails = Bool false;
                rest = None;
                ok = o.record (Var frame) ~fail:refused;
                fail = refused;
              };
        };
      o.rok;
    ]

let rust_fn target ~size (red : Parts.reduce) fields : Ir.fn =
  let (R r) = red.reduction in
  let s = state target r in
  let value = result r s.accs in
  let rty = ty r in
  let buf = Ir.var "buf" Window
  and records = Ir.var "records" (Named "Records")
  and init = Ir.var "init" (Option rty) in
  let o =
    {
      name = red.name;
      rbuf = buf;
      record = rust_record ~name:red.name ~fields s;
      rok = Make ("Ok", [ value ]);
      fail = (fun e -> Return (Make ("Err", [ Tuple [ e; value ] ])));
    }
  in
  let back : Ir.t =
    match size with
    | Some 0 -> Invalid_arg (red.name ^ ": records of no bytes back to back")
    | Some n -> rust_back o n
    | None -> rust_seq o
  in
  let stride = Ir.var "stride" (Rep Int) in
  let offs = Ir.var "offs" (Array (Rep Int))
  and lens = Ir.var "lens" (Array (Rep Int)) in
  let body =
    starts r s ~init ~k:(fun inits ->
        with_state s ~inits
          (Match
             ( Var records,
               [
                 ("BackToBack", [], back);
                 ("Slots", [ stride ], rust_slots o stride);
                 ("Frames", [ offs; lens ], rust_frames o offs lens);
               ] )))
  in
  {
    name = red.name;
    params = [ (Pos, buf); (Pos, records); (Pos, init) ];
    requires = [];
    ret = Result (rty, Tuple [ Err; rty ]);
    attrs = [ Inline ];
    body;
    doc = Some (rust_doc red.name);
  }

(* {1 X4}

   [X4] reads and writes four records at once in a SIMD register. [with_]
   checks the 16 bytes they take and loads them, and each [<field>] takes
   that field out of every lane. A [part] holds field bits at their place in
   each lane, every one in range: [<field>_bits] keeps the field's low bits
   of each lane, [<field>_of] checks they fit, [( ++ )] joins parts. Every
   field is unsigned with no check and the fields cover the record, so any
   part is four valid records, and [store] tests only that they fit. *)

let x4_fields plan ~size =
  let fields = Plan.fields_of plan.Plan.nodes in
  if size <> 4 || Plan.references plan.nodes <> [] then None
  else
    let ls = List.filter_map lane fields in
    if List.length ls = List.length fields then Some (List.combine fields ls)
    else None

let v4 : Ir.ty = Lanes (4, W32)
let part : Ir.ty = Named "part"
let mask w = (1 lsl w) - 1

let fn ?(attrs = [ Ir.Inline ]) ?doc ?(requires = []) name params ret body :
    Ir.item =
  Fn { name; params; requires; ret; attrs; body; doc }

(* The 16 bytes at [off] of [buf], or [fail]. *)
let sixteen ~buf ~off ~ok ~fail : Ir.t =
  let win = Ir.var "at" Window in
  Guard
    {
      win;
      of_ = Var buf;
      at = Var off;
      len = int 16;
      fails =
        Or
          ( cmp Lt (Var off) (int 0),
            cmp Gt (Var off) (op Sub (Length buf) (int 16)) );
      rest = None;
      ok = ok win;
      fail;
    }

(* [write] of one record of the lanes' values [values], at [off] of [buf]: a
   field of a byte through its carrier's checked constructor, which raises
   for a value out of range. *)
let write_one ~buf ~at fields values : Ir.t =
  call "write"
    ((Ir.Pos, Ir.Var buf) :: (Lab "off", at)
    :: List.map2
         (fun ((f : Plan.field), _) v ->
           match f.store with
           | Layout.Int _ ->
               (Ir.Lab f.label, Ir.Rt ("UInt8.of_int", [ (Pos, v) ]))
           | _ -> (Ir.Lab f.label, v))
         fields values)

let x4_buf () = Ir.var "buf" Window
let x4_off () = Ir.var "off" (Rep Int)
let x4_v () = Ir.var "v" v4

let x4_with () =
  let buf = x4_buf () and off = x4_off () in
  let ok = Ir.var "ok" (Fun ([ (Pos, v4) ], Poly "a"))
  and fail = Ir.var "fail" (Fun ([ (Pos, Unit) ], Poly "a")) in
  fn "with_"
    ~attrs:[ Inline; Local buf; Brand buf; Local ok; Local fail ]
    ~doc:
      "[with_ buf ~off ~ok ~fail] is [ok] of the four records of the 16 bytes \
       at [off] of [buf], or [fail ()] where they do not fit."
    [ (Pos, buf); (Lab "off", off); (Lab "ok", ok); (Lab "fail", fail) ]
    (Poly "a")
    (sixteen ~buf ~off
       ~ok:(fun w -> Apply (Var ok, [ (Pos, Lane (Load_lanes, [ Var w ])) ]))
       ~fail:(Apply (Var fail, [ (Pos, unit) ])))

let x4_read ((f : Plan.field), (shift, width)) =
  let w = x4_v () in
  let v =
    if shift = 0 then Ir.Var w else Lane (Lop Shr, [ Var w; int shift ])
  in
  let body =
    if shift + width = 32 then v
    else Lane (Lop And, [ v; Lane (Splat, [ int (mask width) ]) ])
  in
  fn f.label
    ~doc:
      (Fmt.str "[%s v] is %s of each record of [v], one per lane." f.label
         ((match f.store with Bits _ -> "" | _ -> "the ") ^ Doc.where f))
    [ (Pos, w) ]
    v4 body

let x4_too_wide () =
  let bits = Ir.var "bits" (Rep Int) and v = x4_v () in
  let get k = Ir.Lane (Extract k, [ Var v ]) in
  let first =
    List.fold_right
      (fun k rest ->
        Ir.If (cmp Ne (op Shr (get k) (Var bits)) (int 0), get k, rest))
      [ 0; 1; 2 ] (get 3)
  in
  fn "too_wide" ~attrs:[ Inline_never ]
    [ (Lab "bits", bits); (Pos, v) ]
    part
    (Rt ("Errors.unsigned_too_wide", [ (Lab "bits", Var bits); (Pos, first) ]))

let x4_zero () =
  fn "zero" ~attrs:[] ~doc:"[zero] is the part of no field." [] part
    (Lane (Splat, [ int 0 ]))

let x4_join () =
  let a = Ir.var "a" part and b = Ir.var "b" part in
  fn "( ++ )" ~doc:"[a ++ b] joins the parts [a] and [b]."
    [ (Pos, a); (Pos, b) ]
    part
    (Lane (Lop Or, [ Var a; Var b ]))

(* A field's low bits moved to its place (no mask for the field at the top
   of the lane, whose higher bits the shift drops): two shifts, where a mask
   would need a constant built again at each call. *)
let x4_part ((f : Plan.field), (shift, width)) =
  let v = x4_v () in
  let bits =
    if shift + width = 32 then Ir.Lane (Lop Shl, [ Var v; int shift ])
    else
      Lane
        ( Lop Shr,
          [
            Lane (Lop Shl, [ Var v; int (32 - width) ]); int (32 - width - shift);
          ] )
  in
  let v' = x4_v () in
  [
    fn (f.label ^ "_bits")
      ~doc:
        (Fmt.str
           "[%s_bits v] is the part of the low bits of each lane of [v] as the \
            field [%s]."
           f.label f.label)
      [ (Pos, v) ]
      part bits;
    fn (f.label ^ "_of")
      ~doc:
        (Fmt.str
           "[%s_of v] is [%s_bits v]. Raises the error of [write] where a lane \
            does not fit the field."
           f.label f.label)
      [ (Pos, v') ]
      part
      (If
         ( Lane (All_zero, [ Lane (Lop Shr, [ Var v'; int width ]) ]),
           call (f.label ^ "_bits") [ (Pos, Var v') ],
           call "too_wide" [ (Lab "bits", int width); (Pos, Var v') ] ));
  ]

let x4_one_by_one fields =
  let of_word w =
    List.map
      (fun (_, (shift, width)) ->
        let v = op Shr w (int shift) in
        if shift + width = 32 then v else op And v (int (mask width)))
      fields
  in
  let buf = x4_buf () and off = x4_off () and p = Ir.var "p" part in
  fn "one_by_one"
    ~attrs:[ Inline_never; Local buf ]
    [ (Pos, buf); (Pos, off); (Pos, p) ]
    Unit
    (Seq
       (List.init 4 (fun k ->
            let w = Ir.var "w" (Rep Int) in
            Ir.Let
              ( w,
                Lane (Extract k, [ Var p ]),
                write_one ~buf
                  ~at:(op Add (Var off) (int (4 * k)))
                  fields (of_word (Var w)) ))))

let x4_store () =
  let buf = x4_buf () and off = x4_off () and p = Ir.var "p" part in
  fn "store"
    ~attrs:[ Inline; Local buf; Brand buf ]
    ~doc:
      "[store buf ~off p] writes the four records of [p] at [off], one at a \
       time with [write] where the 16 bytes do not fit, which raises its \
       error."
    [ (Pos, buf); (Lab "off", off); (Pos, p) ]
    Unit
    (sixteen ~buf ~off
       ~ok:(fun w -> Lane (Store_lanes, [ Var w; Var p ]))
       ~fail:
         (call "one_by_one" [ (Pos, Var buf); (Pos, Var off); (Pos, Var p) ]))

(* [fill]'s parts one [store] at a time. *)
let fill_slow ~buf ~count ~f ~at : Ir.t =
  let k = Ir.var "k" (Rep Int) in
  Mut
    ( k,
      int 0,
      While
        ( cmp Lt (Var k) (Var count),
          Seq
            [
              call "store"
                [
                  (Pos, Var buf);
                  (Lab "off", at (Ir.Var k));
                  (Pos, Apply (Var f, [ (Pos, Var k) ]));
                ];
              Set (k, op Add (Var k) (int 1));
            ] ) )

(* [fill]'s parts two a turn, in a span checked once. *)
let fill_fast ~buf ~count ~f ~at : Ir.t =
  let k = Ir.var "k" (Rep Int) in
  let put i =
    let win = Ir.var "at" Window in
    Ir.Within
      {
        win;
        of_ = Var buf;
        at = at i;
        known = 16;
        in_ = Lane (Store_lanes, [ Var win; Apply (Var f, [ (Pos, i) ]) ]);
      }
  in
  let k1 = op Add (Var k) (int 1) in
  Mut
    ( k,
      int 0,
      Seq
        [
          While
            ( cmp Le (op Add (Var k) (int 2)) (Var count),
              Seq [ put (Var k); put k1; Set (k, op Add (Var k) (int 2)) ] );
          If (cmp Lt (Var k) (Var count), put (Var k), unit);
        ] )

let x4_fill () =
  let buf = x4_buf () and off = x4_off () in
  let count = Ir.var "count" (Rep Int) in
  let f = Ir.var "f" (Fun ([ (Pos, Rep Int) ], part)) in
  let n = Ir.var "n" (Rep Int) in
  let at k = op Add (Var off) (op Mul (int 16) k) in
  fn "fill"
    ~attrs:[ Inline; Local buf; Brand buf; Local f ]
    ~doc:
      "[fill buf ~off ~count ~f] stores the part [f k] at [off + 16 * k] for \
       each [k] below [count]: the span is checked once and two parts stored a \
       turn, or each goes through [store]."
    [ (Pos, buf); (Lab "off", off); (Lab "count", count); (Lab "f", f) ]
    Unit
    (Let
       ( n,
         Length buf,
         If
           ( Or
               ( Or (cmp Lt (Var off) (int 0), cmp Gt (Var off) (Var n)),
                 cmp Gt (Var count) (op Div (op Sub (Var n) (Var off)) (int 16))
               ),
             fill_slow ~buf ~count ~f ~at,
             fill_fast ~buf ~count ~f ~at ) ))

let x4_ids fields =
  List.map (fun ((f : Plan.field), _) -> Ir.var f.label v4) fields

let x4_lanes_one_by_one fields =
  let buf = x4_buf () and off = x4_off () and ids = x4_ids fields in
  fn "lanes_one_by_one"
    ~attrs:[ Inline_never; Local buf ]
    ((Ir.Pos, buf) :: (Pos, off) :: List.map (fun x -> (Ir.Pos, x)) ids)
    Unit
    (Seq
       (List.init 4 (fun k ->
            write_one ~buf
              ~at:(op Add (Var off) (int (4 * k)))
              fields
              (List.map (fun x -> Ir.Lane (Extract k, [ Var x ])) ids))))

let ors = function
  | [] -> invalid_arg "Lower_reduce.x4: no field"
  | x :: rest -> List.fold_left (fun a b -> Ir.Lane (Lop Or, [ a; b ])) x rest

(* The lanes [ids] of [fields] above their width: one shift of the fields of
   each width. *)
let x4_over fields ids =
  let widths =
    List.sort_uniq Int.compare (List.map (fun (_, (_, w)) -> w) fields)
  in
  ors
    (List.map
       (fun w ->
         let same =
           List.filter_map
             (fun (((_, (_, w')), x) : _ * Ir.var) ->
               if w = w' then Some (Ir.Var x) else None)
             (List.combine fields ids)
         in
         Ir.Lane (Lop Shr, [ ors same; int w ]))
       widths)

let x4_write_int_at fields =
  let buf = x4_buf () and off = x4_off () and ids = x4_ids fields in
  let word =
    ors
      (List.map2
         (fun (_, (shift, _)) (x : Ir.var) ->
           if shift = 0 then Ir.Var x else Lane (Lop Shl, [ Var x; int shift ]))
         fields ids)
  in
  let o = Ir.var "over" v4 in
  fn "write_int_at"
    ~attrs:[ Inline; Local buf; Brand buf ]
    ~doc:
      "[write_int_at buf ~off] writes four records of the fields' lanes at \
       [off]: one range test over the fields of each width, then [store]; \
       lanes out of range are written one record at a time, which raises what \
       [write] raises."
    ((Ir.Pos, buf) :: (Lab "off", off) :: List.map (fun x -> (Ir.Pos, x)) ids)
    Unit
    (Let
       ( o,
         x4_over fields ids,
         If
           ( Not (Lane (All_zero, [ Var o ])),
             call "lanes_one_by_one"
               ((Ir.Pos, Ir.Var buf) :: (Pos, Var off)
               :: List.map (fun x -> (Ir.Pos, Ir.Var x)) ids),
             call "store" [ (Pos, Var buf); (Lab "off", Var off); (Pos, word) ]
           ) ))

let x4 fields : Ir.item =
  Sub
    ( "X4",
      Ir.Type
        {
          name = "part";
          def = v4;
          abstract = true;
          doc = "Field bits at their place in each lane, every one in range.";
        }
      :: x4_with () :: List.map x4_read fields
      @ [ x4_too_wide (); x4_zero (); x4_join () ]
      @ List.concat_map x4_part fields
      @ [
          x4_one_by_one fields;
          x4_store ();
          x4_fill ();
          x4_lanes_one_by_one fields;
          x4_write_int_at fields;
        ] )

(* {1 The items} *)

let items (target : Target.t) (Decl.T d as decl) =
  let min_size = Lower_records.min_size decl in
  let parts = d.parts in
  let modname = (Parts.plan parts).record in
  let simd = target.simd && d.simd in
  let x4 =
    match parts.record with
    | Some (plan, size) when simd -> (
        match x4_fields plan ~size with Some f -> [ x4 f ] | None -> [])
    | _ -> []
  in
  let reduces =
    match parts.walk with
    | None -> []
    | Some w ->
        let size = w.views.size in
        (* The lanes need every [min_size] bytes to pass the check. *)
        let lanes_ok =
          simd
          &&
          match parts.record with
          | Some (plan, _) ->
              Plan.references plan.nodes = []
              && List.for_all
                   (fun (f : Plan.field) ->
                     f.checks = [] && Option.is_none f.enum
                     && (Option.is_none f.map || f.bit))
                   (Plan.fields_of plan.nodes)
          | None -> false
        in
        let range =
          let field n = List.assoc_opt n w.ranges in
          fun e -> R.int_range ~field e
        in
        List.map
          (fun ((red : Parts.reduce), fields) ->
            if target.fused then
              let lanes =
                match size with
                | Some n when lanes_ok && n >= 4 ->
                    let (R r) = red.reduction in
                    lanes r fields ~range
                | _ -> None
              in
              Ir.Fn (ocaml_fn target ~modname ~min_size ~size ~lanes red fields)
            else Ir.Fn (rust_fn target ~size red fields))
          w.reduces
  in
  reduces @ x4
