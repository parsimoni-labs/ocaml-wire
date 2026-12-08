(* The state of the one walk over a plan and the terms it builds from it:
   the codec's expressions, the loads of fields and the guards of their
   bytes. *)

open Wire.Private
module T = Types
module Layout = Wire.Private.Layout
open Plan

(* What a placing walk finds, as [View_module]'s accessors place it. *)
type target =
  | Field of string
  | Present of string
  | Case of string
  | Sub of string
  | Node of node
  | Assigned of string
  | End

type mode = Check | Refused | Decode | Fold of output list | Place of target

(* A position in the current window: the plan variable a span's end binds,
   plus a constant. *)
type pos = { var : string option; at : int }

(* How a failed walk answers: the value of [check'], the caller's [invalid],
   or, in the walk that finds the error, the error at that place. *)
type failure =
  | Bounds
  | Error of { at : Ir.t; field : string list; error : Ir.error }
  | Check of field * check
  | Where
  | Action of field
  | Found of Ir.t

type refuse =
  sub ->
  at:Ir.t ->
  room:Ir.t ->
  ok:(Ir.t -> Ir.t) ->
  error:(Ir.t -> Ir.t) ->
  Ir.t

type w = {
  t : Target.t;
  vr : Ir.rep;  (** How values are held. *)
  pr : Ir.rep;  (** How positions and sizes are held. *)
  env : Ir.t Smap.t;  (** The term of each variable of the plan. *)
  ranges : (int * int) Smap.t;
  planned : (int * int) Smap.t;  (** The ranges of the plan. *)
  facts : facts;
  sums : (string * sum) list;
  views : (string * int T.expr) list;  (** A bitfield over its word. *)
  words : (string * int) list;  (** A bitfield word and its mask. *)
  win : Ir.var;  (** The current window. *)
  disp : int;  (** Where its position 0 lies in [win]. *)
  limit : string;  (** The variable of its length. *)
  guard : (Ir.var * pos * int) option;
      (** The last guard: its window, the position it starts at and the bytes it
          holds. *)
  bounded : string list;  (** The spans a dispatch checked before it. *)
  tail : bool;
  copies : int;
  settled : (string * bool) list;
  live : Sset.t;
  exported : Sset.t;
  ranged : bool;
  held : (int * Ir.var) list;  (** Shared words of the window, by offset. *)
  short : bool;
      (** Each field read in a guard of its own: the walk of a record its window
          cuts, which names the first field that fails in it. *)
  eofs : bool;
      (** Each end of input met named as the codec names it ({!Error}): where it
          is, the bytes it needs and the field, every field of a prefix tested
          whether it is read or not. *)
  named : Sset.t;
      (** The fields an end of input names: those with a check of their own, and
          the tags of casetypes; any other names its record. *)
  switched : Sset.t;  (** The presences of the cases of casetypes and unions. *)
  switches : switch list;  (** The casetypes and unions of the plan. *)
  tails : string list Smap.t;  (** The path of each tail, {!Plan.t.tails}. *)
  region : string list option;
      (** Inside a region of one scalar, in a walk that finds the error, the
          field an end of input names: the region's. *)
  base : Ir.t option;
      (** Where the window starts in the walk's first window, an [int]: inside a
          region or an element of a walk that finds the error. *)
  naming : bool;
      (** Whether an element that fails is walked again to name its error: not
          in the check of the elements of an element, which fails as that
          element does. *)
  here : pos;  (** The start of the prefix being read. *)
  origin : (Ir.var * Ir.t) option;
      (** The buffer the walk's first window lies in and where that window
          starts in it, an [int]: what a fold's view of a case starts from. *)
  fail : w -> failure -> Ir.t;
  place : target option;
      (** What a placing walk finds: it makes no check of the record, reads only
          what places its target and answers there. *)
  found : w -> pos -> Ir.t;  (** What a placing walk answers at its target. *)
  subs : sub list;  (** The records the plan keeps apart, by their spans. *)
  ends : (sub -> at:Ir.t -> limit:Ir.t -> Ir.t) option;
      (** Where a record of variable size kept apart ends, or a negative [int].
      *)
  refuse : refuse option;
      (** In the walk that finds the error, the call of the walk of a record
          kept apart. *)
  placed : Ir.t option;  (** The size of the span a placing walk found. *)
  section : string;
      (** The case being walked, which names the functions cut in it. *)
  frames : frame list;  (** The records fields hold, {!Plan.t.frames}. *)
  records : bool;
      (** A fold's walk, marked where each record of {!field-frames} starts: cut
          there, it is one function per record. *)
  framed :
    (string list
    * (w -> failure -> Ir.t)
    * (Ir.var * Ir.var * (w -> failure -> Ir.t)))
    list;
      (** The records entered whose end of input is their frame's where they do
          not fit, innermost first: each with the failure outside it, whether it
          or a record around it does not fit, the error of the outermost that
          does not, and the failure outside them all. *)
  record : string list;
      (** The record of the field last read, or of the frame last entered: the
          record an end of input in a span names. *)
  joins : int ref;
      (** The join points the walk has named, which number the next: the same
          plan always gives the same names. *)
  slots : Ir.var Smap.t;
      (** The outputs a fold hands out under more than {!Plan.slot_depth}
          optional fields, by id: each a mutable local bound to its absent value
          where the walk starts, which the case of a dispatch that reads it
          assigns before it jumps to the join point, so that no join point takes
          it. *)
  raws : (string * Ir.t) list;
      (** The fields of 16 bits read big-endian where values are [int64_u], each
          with the load of its bytes little-endian: a test of the field against
          a constant tests those bytes against the constant's, one load and no
          swap, as the emitter's [raw_le] did. *)
}

let unsupported fmt = fail_unsupported fmt
let int rep n = Ir.Int (rep, Int64.of_int n)
let var name ty = Ir.var name ty

(* {1 Expressions} *)

let conv ~from ~into e =
  if from = into then e else Ir.Conv { from; into; sign = Signed; e }

let pos_term w p =
  let base =
    match p.var with
    | None -> None
    | Some v -> (
        match Smap.find_opt v w.env with
        | Some e -> Some e
        | None -> unsupported "the position %s, which no node binds" v)
  in
  let at = p.at + w.disp in
  match base with
  | None -> int w.pr at
  | Some b when at = 0 -> b
  | Some b -> Ir.Op (w.pr, Add, b, int w.pr at)

(* The rep a term is held as, where it says. *)
let term_rep (e : Ir.t) : Ir.rep option =
  match e with
  | Var { ty = Rep r; _ }
  | Int (r, _)
  | Op (r, _, _, _)
  | Checked (r, _, _, _, _) ->
      Some r
  | Conv { into; _ } | Load { into; _ } -> Some into
  | Length _ -> Some Int
  | _ -> None

let as_rep rep e =
  match term_rep e with
  | Some r when r <> rep -> conv ~from:r ~into:rep e
  | _ -> e

(* The rep a word of 8 bytes is held as: [int64], [int64_u] on OxCaml. *)
let word_rep w = if w.vr = Ir.Int then Ir.I64 else w.vr

(* The term of the variable [v]: where values are [int64_u], the constant a
   test on the way fixed it to, as the emitter wrote a case's tag, so that
   the walk holds no register for it and loads it nowhere. *)
let lookup w v =
  match List.assoc_opt v w.settled with
  | Some b -> `Settled b
  | None -> (
      match (w.vr, List.assoc_opt v w.facts.integers) with
      | Ir.U64, Some n -> `Term (Ir.Int (U64, Int64.of_int n))
      | _ -> (
          match Smap.find_opt v w.env with
          | Some e -> `Term e
          | None -> unsupported "the variable %s, which no node binds" v))

(* The quotient ([Div]) or the remainder ([Rem]) of [a] and [b] read as
   unsigned words, by signed operations as [Int64.unsigned_div] computes
   them, and 0 for a zero divisor, which only bytes changed after their
   check give. *)
let unsigned_divide rep (o : Ir.op) a b =
  let n = var "n" (Rep rep) and d = var "d" (Rep rep) in
  let q = var "q" (Rep rep) and r = var "r" (Rep rep) in
  let zero = int rep 0 and one = int rep 1 in
  let below x y = Ir.Cmp (rep, Unsigned, Lt, x, y) in
  let past x y ~ok ~over = Ir.If (below x y, ok, over) in
  let large =
    match o with
    | Div -> past (Var n) (Var d) ~ok:zero ~over:one
    | _ ->
        past (Var n) (Var d) ~ok:(Var n) ~over:(Ir.Op (rep, Sub, Var n, Var d))
  in
  let small =
    let half = Ir.Op (rep, Div, Ir.Op (rep, Shr, Var n, int Int 1), Var d) in
    Ir.Let
      ( q,
        Ir.Op (rep, Shl, half, int Int 1),
        Ir.Let
          ( r,
            Ir.Op (rep, Sub, Var n, Ir.Op (rep, Mul, Var q, Var d)),
            match o with
            | Div ->
                past (Var r) (Var d) ~ok:(Var q)
                  ~over:(Ir.Op (rep, Add, Var q, one))
            | _ ->
                past (Var r) (Var d) ~ok:(Var r)
                  ~over:(Ir.Op (rep, Sub, Var r, Var d)) ) )
  in
  Ir.Let
    ( n,
      a,
      Ir.Let
        ( d,
          b,
          Ir.If
            ( Ir.Cmp (rep, Signed, Eq, Var d, zero),
              zero,
              Ir.If (Ir.Cmp (rep, Signed, Lt, Var d, zero), large, small) ) ) )

(* [e], an integer that reads a field of 64 bits or leaves the native int,
   as the word it is computed on, unsigned, as the codec computes it
   ([Expr_compiler.wide_of]): 3D proves it within 64 bits. *)
let rec wide : w -> int T.expr -> Ir.t =
 fun w e ->
  let wr = word_rep w in
  let op o a b = Ir.Op (wr, o, wide w a, wide w b) in
  let distance (b : int T.expr) =
    match b with
    | T.Int n -> int Int n
    | b -> conv ~from:w.vr ~into:Int (expr w b)
  in
  let mask m a = Ir.Op (wr, And, wide w a, Ir.Int (wr, m)) in
  match e with
  | T.Int n -> int wr n
  | T.Ref (T.I, v) -> (
      match lookup w v with `Settled _ -> int wr 0 | `Term t -> as_rep wr t)
  | T.Add (a, b) -> op Add a b
  | T.Sub (a, b) -> op Sub a b
  | T.Mul (a, b) -> op Mul a b
  | T.Div (a, b) -> unsigned_divide wr Div (wide w a) (wide w b)
  | T.Mod (a, b) -> unsigned_divide wr Rem (wide w a) (wide w b)
  | T.Land (a, b) -> op And a b
  | T.Lor (a, b) -> op Or a b
  | T.Lxor (a, b) -> op Xor a b
  | T.Lnot a -> Ir.Op (wr, Xor, wide w a, int wr (-1))
  | T.Lsl (a, b) -> Ir.Op (wr, Shl, wide w a, distance b)
  | T.Lsr (a, b) -> Ir.Op (wr, Shr, wide w a, distance b)
  | T.Cast (`U8, a) -> mask 0xffL a
  | T.Cast (`U16, a) -> mask 0xffffL a
  | T.Cast (`U32, a) -> mask 0xffff_ffffL a
  | T.Cast (`U64, a) -> wide w a
  | T.If_then_else (c, a, b) -> Ir.If (expr w c, wide w a, wide w b)
  | _ -> unsupported "the expression %a on 64 bits" T.pp_expr e

(* [e], over the 64 bits of fields, as its word. *)
and wide64 : w -> int64 T.expr -> Ir.t =
 fun w e ->
  let wr = word_rep w in
  match e with
  | T.Int64 n -> Ir.Int (wr, n)
  | T.Ref (T.I64, v) -> wide w (T.Ref (T.I, v))
  | T.Land64 (a, b) -> Ir.Op (wr, And, wide64 w a, wide64 w b)
  | T.Lsr64 (a, T.Int n) -> Ir.Op (wr, Shr, wide64 w a, int Int n)
  | _ -> unsupported "the expression %a on 64 bits" T.pp_expr e

and expr : type a. w -> a T.expr -> Ir.t =
 fun w e ->
  let vr = w.vr in
  let arith o (a : int T.expr) (b : int T.expr) =
    let f = match o with Ir.Add -> ( + ) | Sub -> ( - ) | _ -> ( * ) in
    let checked =
      match o with
      | Ir.Add -> T.checked_add
      | Sub -> T.checked_sub
      | _ -> T.checked_mul
    in
    ignore f;
    if fits w.ranges checked a b then Ir.Op (vr, o, expr w a, expr w b)
    else Ir.Checked (vr, o, expr w a, expr w b, w.fail w Bounds)
  in
  let divide o a (b : int T.expr) =
    if fst (range w.ranges b) > 0 then Ir.Op (vr, o, expr w a, expr w b)
    else Ir.Checked (vr, o, expr w a, expr w b, int vr 0)
  in
  let swapped v n =
    match List.assoc_opt v w.raws with
    | Some raw when n >= 0 && n <= 0xffff ->
        let n = ((n land 0xff) lsl 8) lor (n lsr 8) in
        Some (raw, Ir.Int (Ir.U64, Int64.of_int n))
    | _ -> None
  in
  let cmp : type b. Ir.cmp -> b T.expr -> b T.expr -> Ir.t =
   fun c a b ->
    let raw =
      match (c, a, b) with
      | (Eq | Ne), T.Ref (T.I, v), T.Int n | (Eq | Ne), T.Int n, T.Ref (T.I, v)
        ->
          swapped v n
      | _ -> None
    in
    match raw with
    | Some (x, y) -> Ir.Cmp (Ir.U64, Signed, c, x, y)
    | None -> (
        match (as_int a, as_int b, as_int64 a, as_int64 b) with
        | Some x, Some y, _, _
          when past_native w.ranges x || past_native w.ranges y ->
            Ir.Cmp (word_rep w, Unsigned, c, wide w x, wide w y)
        | _, _, Some x, Some y ->
            Ir.Cmp (word_rep w, Unsigned, c, wide64 w x, wide64 w y)
        | _ -> (
            match (a, b) with
            | ( ( T.Bool _ | T.Eq _ | T.Ne _ | T.Lt _ | T.Le _ | T.Gt _ | T.Ge _
                | T.And _ | T.Or _ | T.Not _ ),
                _ ) ->
                Ir.Cmp (vr, Signed, c, expr w a, expr w b)
            | _ -> Ir.Cmp (vr, Signed, c, expr w a, expr w b)))
  in
  match as_int e with
  | Some x when reads_word w.ranges x ->
      conv ~from:(word_rep w) ~into:vr (wide w x)
  | _ -> (
      match e with
      | T.Int n -> int vr n
      | T.Bool b -> Ir.Bool b
      | T.Ref (T.I, v) -> (
          match lookup w v with
          | `Settled _ -> int vr 0
          | `Term t -> as_rep vr t)
      | T.Add (a, b) -> arith Add a b
      | T.Sub (a, b) -> arith Sub a b
      | T.Mul (a, b) -> arith Mul a b
      | T.Div (a, b) -> divide Div a b
      | T.Mod (a, b) -> divide Rem a b
      | T.Land (a, b) -> Ir.Op (vr, And, expr w a, expr w b)
      | T.Lor (a, b) -> Ir.Op (vr, Or, expr w a, expr w b)
      | T.Lxor (a, b) -> Ir.Op (vr, Xor, expr w a, expr w b)
      | T.Lnot a -> Ir.Op (vr, Xor, expr w a, int vr (-1))
      | T.Lsl (a, b) ->
          let v = Ir.Op (vr, Shl, expr w a, expr w b) in
          if vr = Ir.Int || fst (range w.ranges e) >= 0 then v
          else Ir.Op (vr, Sar, Ir.Op (vr, Shl, v, int Int 1), int Int 1)
      | T.Lsr (a, b) ->
          let x =
            if vr = Ir.Int || fst (range w.ranges a) >= 0 then expr w a
            else Ir.Op (vr, And, expr w a, Ir.Int (vr, Int64.max_int))
          in
          Ir.Op (vr, Shr, x, expr w b)
      | T.Eq (a, b) -> cmp Eq a b
      | T.Ne (a, b) -> cmp Ne a b
      | T.Lt (a, b) -> cmp Lt a b
      | T.Le (a, b) -> cmp Le a b
      | T.Gt (a, b) -> cmp Gt a b
      | T.Ge (a, b) -> cmp Ge a b
      | T.And (a, b) -> Ir.And (expr w a, expr w b)
      | T.Or (a, b) -> Ir.Or (expr w a, expr w b)
      | T.Not a -> Ir.Not (expr w a)
      | T.Cast (`U8, a) -> Ir.Op (vr, And, expr w a, int vr 0xff)
      | T.Cast (`U16, a) -> Ir.Op (vr, And, expr w a, int vr 0xffff)
      | T.Cast (`U32, a) -> Ir.Op (vr, And, expr w a, int vr 0xffff_ffff)
      | T.Cast (`U64, a) -> expr w a
      | T.If_then_else (c, a, b) -> Ir.If (expr w c, expr w a, expr w b)
      | _ -> unsupported "the expression %a" T.pp_expr e)

(* A value held as [w.vr], as a position. *)
let to_pos w e = conv ~from:w.vr ~into:w.pr e

(* {1 State} *)

let bind w name e = { w with env = Smap.add name e w.env }

(* {1 Labels}

   What a function cut out of a walk is named after, as the OCaml emitter
   names it: the field it starts at, in the case it is in, or the case. *)

let field_label w (f : field) =
  let own = if f.name = "" then f.label else label f.name in
  if w.section = "" then own else w.section ^ "_" ^ own

let case_label (o : output) =
  match String.index_opt o.id '_' with
  | Some i when i > 1 && o.id.[0] = 'p' ->
      String.sub o.id (i + 1) (String.length o.id - i - 1)
  | _ -> label o.name

let node_label w = function
  | Prefix (f :: _, _) -> field_label w f
  | Prefix ([], _) -> "prefix"
  | Span _ -> "span"
  | Tail _ -> "tail"
  | Test _ -> "where"
  | Region _ -> "region"
  | Elems _ -> "elems"
  | Act _ -> "action"
  | Gate (_, o, _, _) -> case_label o ^ "_cases"

let refine w conds =
  let ranges, facts = refined w.ranges w.facts conds in
  { w with ranges; facts }

(* [cond] under what the walk knows, where every variable that leaves it is
   one the walk fixed by a test. *)
let fixed ?owner w (cond : bool T.expr) =
  let c = specialise w.facts cond in
  let refs e = Sset.of_list (T.collect_refs e) in
  let read = refs cond in
  let read = match owner with Some v -> Sset.add v read | None -> read in
  let gone = Sset.diff read (refs c) in
  if Sset.for_all (fun v -> List.mem_assoc v w.facts.integers) gone then c
  else cond

let check ?owner w failure cond k =
  match fixed ?owner w cond with
  | T.Bool true -> k w
  | cond -> Ir.If (Ir.Not (expr w cond), w.fail w failure, k w)

(* {1 Loads} *)

let bytes_of_base = Bitfield.byte_size
let endian : T.endian -> Ir.endian = function Big -> Big | Little -> Little

let base_endian : T.bitfield_base -> Ir.endian = function
  | T.U8 -> Big
  | T.U16 e | T.U32 e -> endian e

let mask bits = if bits >= 63 then -1 else (1 lsl bits) - 1

(* The [bytes] bytes at [k] of the window, unsigned, from a shared word
   [(a, x)] that holds them. *)
let from_word w (a, x) ~k ~bytes =
  let wr = word_rep w in
  let s = 8 * (a + 8 - k - bytes) in
  let v = if s = 0 then Ir.Var x else Ir.Op (wr, Shr, Var x, int Int s) in
  let v =
    if s + (8 * bytes) >= 64 then v
    else Ir.Op (wr, And, v, Ir.Int (wr, Int64.of_int (mask (8 * bytes))))
  in
  conv ~from:wr ~into:w.vr v

let word_holding ~words ~k ~bytes =
  List.find_opt (fun (a, _) -> a <= k && k + bytes <= a + 8) words

(* The bytes the guard window [g] holds, where [w]'s last guard opened it. *)
let held_bytes w (g : Ir.var) =
  match w.guard with Some (g', _, n) when g'.id = g.id -> Some n | _ -> None

(* A 16-bit value at [k] of [g] read through the 32-bit load that ends or
   starts on it inside the bytes [g] holds, as the emitter reads one where
   values are [int64_u] ([Access.u16_in_word]): one load and one byte swap,
   with none of the sign and zero extensions a 16-bit swap costs. *)
let u16_word (vr : Ir.rep) ~held ~k ~endian =
  let load g at : Ir.t =
    Load { win = g; at; width = W32; endian; sign = Signed; into = vr }
  in
  let low x = Ir.Op (vr, And, x, int vr 0xffff) in
  let high x = low (Ir.Op (vr, Shr, x, int Int 16)) in
  match (vr, held, endian) with
  | Ir.U64, Some _, Ir.Big when k >= 2 -> Some (fun g -> low (load g (k - 2)))
  | Ir.U64, Some n, Ir.Big when k + 4 <= n -> Some (fun g -> high (load g k))
  | Ir.U64, Some n, Ir.Little when k + 4 <= n -> Some (fun g -> low (load g k))
  | Ir.U64, Some _, Ir.Little when k >= 2 ->
      Some (fun g -> high (load g (k - 2)))
  | _ -> None

let u16_in_word w g ~k ~endian =
  Option.map
    (fun read -> read g)
    (u16_word w.vr ~held:(held_bytes w g) ~k ~endian)

(* A byte at [k] of [g] where values are [int64_u], as the emitter reads one
   ([Access.unsigned_u]): the top byte of a word that starts on it, one shift;
   else the 16-bit little-endian load that ends on it, or the one that starts
   on it, inside the bytes [g] holds, which needs no swap and, at an [int64_u]
   position, no tagging of the address, as a load of one byte does. A load
   that starts at a word's address is not taken: the compiler would share the
   address rather than put the distance in the load. *)
let u8_unboxed w g ~words ~k =
  let le16 at : Ir.t =
    Load
      { win = g; at; width = W16; endian = Little; sign = Unsigned; into = U64 }
  in
  match (w.vr, held_bytes w g) with
  | Ir.U64, _ when List.mem_assoc k words ->
      Some (from_word w (k, List.assoc k words) ~k ~bytes:1)
  | Ir.U64, Some n ->
      let starts = k + 2 <= n and ends = k >= 1 && k + 1 <= n in
      if ends && not (starts && List.mem_assoc (k - 1) words) then
        Some (Ir.Op (U64, Shr, le16 (k - 1), int Int 8))
      else if starts then Some (Ir.Op (U64, And, le16 k, Ir.Int (U64, 255L)))
      else None
  | _ -> None

(* An unsigned value of [bytes] bytes at [k] of the guard window [g]. *)
let unsigned w g ~words ~k ~bytes ~endian:e =
  match (word_holding ~words ~k ~bytes, e) with
  | Some word, Ir.Big when bytes > 1 || w.vr <> w.pr || w.vr = Int ->
      from_word w word ~k ~bytes
  | _ -> (
      let narrow =
        match bytes with
        | 1 -> u8_unboxed w g ~words ~k
        | 2 -> u16_in_word w g ~k ~endian:e
        | _ -> None
      in
      match narrow with
      | Some v -> v
      | None ->
          let width : Ir.width =
            match bytes with
            | 1 -> W8
            | 2 -> W16
            | 4 -> W32
            | n -> unsupported "a load of %d bytes" n
          in
          Ir.Load
            { win = g; at = k; width; endian = e; sign = Unsigned; into = w.vr }
      )

(* {1 Bounds} *)

(* The bytes of the window past [p], held as its limit is. *)
let room w p =
  let limit = Smap.find w.limit w.env in
  let lr = Option.value ~default:w.pr (term_rep limit) in
  let room =
    match p.var with
    | None -> limit
    | Some v -> Ir.Op (lr, Sub, limit, as_rep lr (Smap.find v w.env))
  in
  (lr, if p.at = 0 then room else Ir.Op (lr, Sub, room, int lr p.at))

let covered w p need =
  match w.guard with
  | Some (g, gp, n)
    when gp.var = p.var && gp.at <= p.at && p.at - gp.at + need <= n ->
      Some (g, p.at - gp.at)
  | _ -> None

(* [k] with the guard of [need] bytes at [p]: the window [p] starts in a guard
   already, or a new one. *)
let bound ?(failure = Bounds) w p need k =
  match (covered w p need, p.var, Smap.find_opt w.limit w.ranges) with
  | Some (g, d), _, _ -> k w g d
  | None, None, Some (lo, _) when need = 0 && p.at <= lo ->
      (* No byte to read, at a position every window the walk is in holds. *)
      k w w.win (p.at + w.disp)
  | None, None, Some (_, hi) when hi < extent p.at need ->
      (* Bytes past every window the walk is in. *)
      w.fail w failure
  | None, _, _ ->
      let ends = extent p.at need in
      let g = var "g" Window in
      let lr, room = room w { p with at = 0 } in
      let fails = Ir.Cmp (lr, Signed, Lt, room, int lr ends) in
      let at = pos_term w { p with at = 0 } in
      let len = if ends >= beyond then need else ends in
      Ir.Guard
        {
          win = g;
          of_ = Var w.win;
          at;
          len = int w.pr len;
          fails;
          rest = None;
          ok = k { w with guard = Some (g, { p with at = 0 }, len) } g p.at;
          fail = w.fail w failure;
        }

(* [at], a position in [w]'s window, from the start of the walk's first
   window, as an [int]. *)
let absolute w at =
  let at = conv ~from:w.pr ~into:Int at in
  match w.base with None -> at | Some b -> Ir.Op (Int, Add, b, at)

(* The offset [k] of the prefix being read, from the start of the walk's
   first window. *)
let field_at w k = absolute w (pos_term w { w.here with at = w.here.at + k })

(* What a walk that names the end of input ([eofs]) answers where the
   [expected] bytes at [at] leave its window, of which it holds [got],
   naming [field]: the codec's end of input there. Any other walk fails on
   its bounds. *)
let eof w ~at ~expected ~got ~field =
  if not w.eofs then Bounds
  else Error { at = absolute w at; field; error = Eof { expected; got } }

let short_at w p ~expected ~field =
  if not w.eofs then Bounds
  else
    let lr, room = room w p in
    eof w ~at:(pos_term w p) ~expected
      ~got:(conv ~from:lr ~into:Int room)
      ~field

(* {1 Frames}

   The codec frames a record a field holds before it walks it: where the
   record's [min_size] bytes do not fit, it reports the first check that
   fails on a field that fits, then the end of input of the record, at its
   start. An optional record of fixed size is an array of its size, measured
   first. A record that does not fit cannot be walked to its end, so every
   end of input met in it is its frame's; one that fits names each as it
   would. *)

let frame_starts w (node : node) =
  let at (fr : frame) =
    match (fr.at, node) with
    | First (Prefix (f :: _, _)), Prefix (g :: _, _) -> f.id = g.id
    | First (Gate (_, p, _, _)), Gate (_, q, _, _) -> p.id = q.id
    | First (Region (s, _, _)), Region (s', _, _) -> s == s'
    | First n, m -> n == m
    | Body _, _ -> false
  in
  List.filter at w.frames

let starting_at w (f : field) =
  List.filter
    (fun (fr : frame) ->
      match fr.at with First (Prefix (g :: _, _)) -> g.id = f.id | _ -> false)
    w.frames

let body_of w (o : output) =
  List.filter
    (fun (fr : frame) -> match fr.at with Body id -> id = o.id | _ -> false)
    w.frames

let rec under prefix path =
  match (prefix, path) with
  | [], _ :: _ -> true
  | a :: p, b :: q -> a = b && under p q
  | _ -> false

(* [w] past the records entered that do not hold a field of [path]. *)
let rec leave w path =
  match w.framed with
  | (fp, outer, _) :: rest when not (under fp path) ->
      leave { w with fail = outer; framed = rest } path
  | _ -> w

(* The end of input of the frame [fr] at [p], of which the window holds
   [got], an [int]. *)
let frame_eof w (fr : frame) p ~got =
  Error
    {
      at = absolute w (pos_term w p);
      field = fr.path;
      error =
        Eof
          {
            expected = int Int fr.min_size;
            got = Ir.Op (Int, Max, int Int 0, got);
          };
    }

(* [k] in the record [fr] at [p] whose end of input, where it does not fit,
   is its frame's, or that of the outermost record around it that does not
   fit: each end of input tests one flag and answers one error, bound where
   the records start, so a walk of [n] nested records grows with [n]. *)
let framed w (fr : frame) p ~room k =
  let r = var "room" (Rep Int) and s = var "short" Bool in
  let e = var "frame" Err in
  let frame = frame_eof w fr p ~got:(Var r) in
  let outer = w.fail in
  let short = Ir.Cmp (Int, Signed, Lt, Var r, int Int fr.min_size) in
  let short, error, base =
    match w.framed with
    | [] -> (short, outer w frame, outer)
    | (_, _, (s', e', base)) :: _ ->
        (Ir.Or (Var s', short), Ir.If (Var s', Var e', base w frame), base)
  in
  let fail w' = function
    | (Bounds | Error { error = Eof _; _ }) as f ->
        Ir.If (Var s, Var e, base w' f)
    | f -> base w' f
  in
  let framed = (fr.path, outer, (s, e, base)) :: w.framed in
  Ir.Let
    (r, room, Ir.Let (s, short, Ir.Let (e, error, k { w with fail; framed })))

(* [k] in the records [frames] that start at [p], in a walk that reads each
   field in a guard of its own; the outermost first, whose end of input is
   the one the codec names where two do not fit. *)
let enter w frames p k =
  let depth (fr : frame) = List.length fr.path in
  let rec go w = function
    | [] -> k w
    | _ when not w.short -> k w
    | (fr : frame) :: rest -> (
        let w = { w with record = fr.path } in
        let lr, room = room w p in
        let room = conv ~from:lr ~into:Int room in
        match fr.at with
        | Body _ when fr.fixed ->
            let failure =
              if w.eofs then frame_eof w fr p ~got:room else Bounds
            in
            let short = Ir.Cmp (Int, Signed, Lt, room, int Int fr.min_size) in
            Ir.If (short, w.fail w failure, go w rest)
        | _ when not w.eofs -> go w rest
        | _ -> framed w fr p ~room (fun w -> go w rest))
  in
  if frames = [] then k w
  else go w (List.sort (fun a b -> compare (depth a) (depth b)) frames)

(* The record that holds [f], by its path. *)
let record_of (f : field) =
  match List.rev f.path with _ :: r -> List.rev r | [] -> []

(* The field an end of input in [f] names: [f] itself where it has a check
   of its own or is a casetype's tag, its record otherwise. *)
let named_by w (f : field) =
  if Option.is_some w.region then Option.get w.region
  else if Sset.mem f.id w.named then
    match f.path with [] -> [ f.name ] | p -> p
  else record_of f
