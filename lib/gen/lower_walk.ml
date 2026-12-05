(* The one walk over a plan that writes every function that checks a record,
   as a code tree: [check'], the walk that finds the codec's error, the
   decoder and the steps of the folds. It is the walk of the OCaml emitter,
   each node built where the emitter printed text, and each decision the
   emitter made by reading its own text asked of the tree instead. *)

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
  | Eof of { at : Ir.t; expected : Ir.t; got : Ir.t; field : string list }
  | Check of field * check
  | Where
  | Action of field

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
      (** Each end of input met named as the codec names it ({!Eof}): where it
          is, the bytes it needs and the field, every field of a prefix tested
          whether it is read or not. *)
  named : Sset.t;
      (** The fields an end of input names: those with a check of their own, and
          the tags of casetypes; any other names its record. *)
  switched : Sset.t;  (** The presences of the cases of casetypes and unions. *)
  here : int;  (** The start of the prefix being read. *)
  fail : w -> failure -> Ir.t;
  place : target option;
      (** What a placing walk finds: it makes no check of the record, reads only
          what places its target and answers there. *)
  found : w -> pos -> Ir.t;  (** What a placing walk answers at its target. *)
  subs : sub list;  (** The records the plan keeps apart, by their spans. *)
  ends : (sub -> at:Ir.t -> limit:Ir.t -> Ir.t) option;
      (** Where a record of variable size kept apart ends, or a negative [int].
      *)
  placed : Ir.t option;  (** The size of the span a placing walk found. *)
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

let lookup w v =
  match List.assoc_opt v w.settled with
  | Some b -> `Settled b
  | None -> (
      match Smap.find_opt v w.env with
      | Some e -> `Term e
      | None -> unsupported "the variable %s, which no node binds" v)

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
  let cmp : type b. Ir.cmp -> b T.expr -> b T.expr -> Ir.t =
   fun c a b ->
    match (as_int a, as_int b, as_int64 a, as_int64 b) with
    | Some x, Some y, _, _ when past_native w.ranges x || past_native w.ranges y
      ->
        Ir.Cmp (word_rep w, Unsigned, c, wide w x, wide w y)
    | _, _, Some x, Some y ->
        Ir.Cmp (word_rep w, Unsigned, c, wide64 w x, wide64 w y)
    | _ -> (
        match (a, b) with
        | ( ( T.Bool _ | T.Eq _ | T.Ne _ | T.Lt _ | T.Le _ | T.Gt _ | T.Ge _
            | T.And _ | T.Or _ | T.Not _ ),
            _ ) ->
            Ir.Cmp (vr, Signed, c, expr w a, expr w b)
        | _ -> Ir.Cmp (vr, Signed, c, expr w a, expr w b))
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
let u16_in_word w g ~k ~endian =
  let vr = w.vr in
  let load at : Ir.t =
    Load { win = g; at; width = W32; endian; sign = Signed; into = vr }
  in
  let low x = Ir.Op (vr, And, x, int vr 0xffff) in
  let high x = low (Ir.Op (vr, Shr, x, int Int 16)) in
  match (vr, held_bytes w g, endian) with
  | Ir.U64, Some _, Ir.Big when k >= 2 -> Some (low (load (k - 2)))
  | Ir.U64, Some n, Ir.Big when k + 4 <= n -> Some (high (load k))
  | Ir.U64, Some n, Ir.Little when k + 4 <= n -> Some (low (load k))
  | Ir.U64, Some _, Ir.Little when k >= 2 -> Some (high (load (k - 2)))
  | _ -> None

(* An unsigned value of [bytes] bytes at [k] of the guard window [g]. *)
let unsigned w g ~words ~k ~bytes ~endian:e =
  match (word_holding ~words ~k ~bytes, e) with
  | Some word, Ir.Big when bytes > 1 || w.vr <> w.pr || w.vr = Int ->
      from_word w word ~k ~bytes
  | _ -> (
      match if bytes = 2 then u16_in_word w g ~k ~endian:e else None with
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
  match covered w p need with
  | Some (g, d) -> k w g d
  | None ->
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

(* What a walk that names the end of input ([eofs]) answers where the
   [expected] bytes at [p] leave its window, naming [field]: the codec's end
   of input there. Any other walk fails on its bounds. *)
let short_at w p ~expected ~field =
  if not w.eofs then Bounds
  else
    let lr, room = room w p in
    Eof
      {
        at = conv ~from:w.pr ~into:Int (pos_term w p);
        expected;
        got = conv ~from:lr ~into:Int room;
        field;
      }

(* The record that holds [f], by its path. *)
let record_of (f : field) =
  match List.rev f.path with _ :: r -> List.rev r | [] -> []

(* The field an end of input in [f] names: [f] itself where it has a check
   of its own or is a casetype's tag, its record otherwise. *)
let named_by w (f : field) =
  if Sset.mem f.id w.named then match f.path with [] -> [ f.name ] | p -> p
  else record_of f

(* {1 Prefixes} *)

(* The bytes a run of prefixes and tests from here needs, checked at once. *)
let rec ahead = function
  | Prefix (_, n) :: rest -> extent n (ahead rest)
  | Test _ :: rest -> ahead rest
  | _ -> 0

let word_range_of w bitwords f g =
  if not w.ranged then None
  else
    Option.bind (Plan.word_range f g) (fun (at, lo, hi) ->
        Option.map (fun x -> (x, lo, hi)) (List.assoc_opt at bitwords))

let outside_range w x ~lo ~hi =
  let vr = w.vr in
  match vr with
  | Ir.U64 ->
      let d = if lo = 0 then x else Ir.Op (vr, Sub, x, int vr lo) in
      Ir.Cmp (vr, Unsigned, Gt, d, int vr (hi - lo))
  | _ ->
      Ir.Or
        ( Ir.Cmp (vr, Signed, Lt, x, int vr lo),
          Ir.Cmp (vr, Signed, Gt, x, int vr hi) )

(* How the walk holds the value of [f]: a field of 8 bytes as its word. *)
let field_rep w (f : field) =
  if Layout.is_word f.store then word_rep w else w.vr

(* The value of a field [f] at [k] of the guard window [g]. *)
let field_value w g ~words ~bitwords ~k (f : field) =
  match f.store with
  | Layout.Int { width = 8; signed; _ } ->
      if signed then
        Ir.Load
          {
            win = g;
            at = k;
            width = W8;
            endian = Big;
            sign = Signed;
            into = w.vr;
          }
      else unsigned w g ~words ~k ~bytes:1 ~endian:Big
  | Layout.Int { width = (16 | 32) as width; signed = false; endian = e } ->
      unsigned w g ~words ~k ~bytes:(width / 8) ~endian:(endian e)
  | Layout.Int { width = (16 | 32) as width; signed = true; endian = e } ->
      Ir.Load
        {
          win = g;
          at = k;
          width = (if width = 16 then W16 else W32);
          endian = endian e;
          sign = Signed;
          into = w.vr;
        }
  | Layout.Bits { base; shift; width } ->
      let word = List.assoc (f.offset, base) bitwords in
      let v =
        if shift = 0 then Ir.Var word
        else Ir.Op (w.vr, Shr, Var word, int Int shift)
      in
      if shift + width >= 8 * bytes_of_base base then v
      else Ir.Op (w.vr, And, v, int w.vr (mask width))
  | Layout.Num { bytes = 8; endian = e; _ } ->
      Ir.Load
        {
          win = g;
          at = k;
          width = W64;
          endian = endian e;
          sign = Unsigned;
          into = word_rep w;
        }
  | Layout.Num { kind = Float; endian = e; _ } ->
      (* A 32-bit float is held as its bits. *)
      unsigned w g ~words:[] ~k ~bytes:4 ~endian:(endian e)
  | Layout.Num { bytes; endian = e; _ } ->
      let part (o, n, sh) =
        let v = unsigned w g ~words:[] ~k:(k + o) ~bytes:n ~endian:(endian e) in
        if sh = 0 then v else Ir.Op (w.vr, Shl, v, int Int sh)
      in
      List.map part (Layout.uint_chunks ~bytes ~endian:e)
      |> List.fold_left
           (fun acc v ->
             match acc with
             | None -> Some v
             | Some a -> Some (Ir.Op (w.vr, Or, a, v)))
           None
      |> Option.get
  | Layout.Int { width; _ } -> unsupported "an integer of %d bits" width
  | Layout.Bytes _ -> unsupported "a field of bytes read by the walk"

(* The bitfield words of [live], each with the range of its value known. *)
let bitwords w live =
  let bases =
    List.filter_map
      (fun f ->
        match f.store with
        | Layout.Bits { base; _ } -> Some (f.offset, base)
        | _ -> None)
      live
    |> List.sort_uniq compare
  in
  let bitwords =
    List.map (fun (o, base) -> ((o, base), var "bw" (Rep w.vr))) bases
  in
  let know w ((_, base), (x : Ir.var)) =
    let width = 8 * bytes_of_base base in
    if width < 63 then
      {
        w with
        env = Smap.add x.name (Ir.Var x) w.env;
        ranges = Smap.add x.name (0, mask width) w.ranges;
        words = (x.name, mask width) :: w.words;
      }
    else w
  in
  (List.fold_left know w bitwords, bitwords)

let load_word w g (a, x) acc =
  let load : Ir.t =
    Load
      {
        win = g;
        at = a;
        width = W64;
        endian = Big;
        sign = Unsigned;
        into = word_rep w;
      }
  in
  Ir.Let (x, load, acc)

(* The words of the live fields of a prefix at [k] of [g]: shared 64-bit
   words, then the word of each live bitfield. *)
let load_words w g ~k ~size ~constant ~lo ~hi ~later live body =
  let at f = { f with offset = extent k f.offset } in
  let fresh =
    if w.vr = Ir.I64 then
      Wide_loads.shared_words
        ~held:(List.map fst (if constant then w.held else []))
        ~lo ~hi ~later (List.map at live)
    else
      List.map
        (fun a -> k + a)
        (Wide_loads.words ~unboxed:(w.vr = Ir.U64) ~size live)
  in
  let fresh =
    List.map (fun a -> (a, var (Fmt.str "w%d" a) (Rep (word_rep w)))) fresh
  in
  let words = (if constant then w.held else []) @ fresh in
  let w = if constant && w.vr = Ir.I64 then { w with held = words } else w in
  let w, bitwords = bitwords w live in
  let inner =
    List.fold_right
      (fun ((o, base), x) acc ->
        let v =
          unsigned w g ~words ~k:(k + o) ~bytes:(bytes_of_base base)
            ~endian:(base_endian base)
        in
        Ir.Let (x, v, acc))
      bitwords (body w words bitwords)
  in
  List.fold_right (load_word w g) fresh inner

(* {1 The walk} *)

(* The checks of [f], none in a placing walk: the check that gave the view
   made them, and the bytes may have been written since. *)
let checks w f k =
  let rec go w = function
    | _ when Option.is_some w.place -> k w
    | [] -> k (refine w (List.map (fun c -> c.cond) f.checks))
    | c :: rest ->
        check ~owner:f.id w (Check (f, c)) c.cond (fun w -> go w rest)
  in
  go w f.checks

let gate_tags nodes =
  let rec tags acc : bool T.expr -> _ = function
    | T.Eq (T.Ref (T.I, v), T.Int _) | T.Eq (T.Int _, T.Ref (T.I, v)) ->
        Sset.add v acc
    | T.And (a, b) | T.Or (a, b) -> tags (tags acc a) b
    | T.Not a -> tags acc a
    | _ -> acc
  in
  let rec go acc = function
    | Gate (c, _, _, _) :: rest -> go (tags acc c) rest
    | _ -> acc
  in
  go Sset.empty nodes

let sinks fields after =
  let tags = gate_tags after in
  List.exists (fun f -> Sset.mem f.id tags && f.checks <> []) fields

let sink fields after =
  let tags = gate_tags after in
  let tag f = Sset.mem f.id tags in
  let moved =
    List.concat_map (fun f -> if tag f then f.checks else []) fields
  in
  let keep f = if tag f then { f with checks = [] } else f in
  let rec insert = function
    | (Gate _ as g) :: rest -> g :: insert rest
    | rest -> List.map (fun c -> Test c.cond) moved @ rest
  in
  (List.map keep fields, insert after)

let known_after w p size =
  match w.guard with
  | Some (_, gp, n) when gp.var = p.var -> max 0 (n - (p.at - gp.at) - size)
  | _ -> 0

(* A prefix read field by field, each in a guard of the bytes up to its end,
   whose failure is that of the bounds. *)
let prefix_short w fields size p k =
  let rec go w = function
    | [] -> k w { p with at = extent p.at size }
    | (f : field) :: rest when not (w.eofs || Sset.mem f.id w.live) -> go w rest
    | f :: rest ->
        let width = Layout.width_bytes f.store in
        let need = f.offset + width in
        let failure =
          short_at w
            { p with at = p.at + f.offset }
            ~expected:(int Int width) ~field:(named_by w f)
        in
        bound ~failure w p need (fun w g d ->
            if not (Sset.mem f.id w.live) then go w rest
            else
              let bitwords =
                match f.store with
                | Layout.Bits { base; _ } ->
                    [ ((f.offset, base), var "bw" (Rep w.vr)) ]
                | _ -> []
              in
              let x = var f.id (Rep (field_rep w f)) in
              let v = field_value w g ~words:[] ~bitwords ~k:(d + f.offset) f in
              let body =
                Ir.Let
                  (x, v, checks (bind w f.id (Var x)) f (fun w -> go w rest))
              in
              List.fold_right
                (fun ((o, base), bw) acc ->
                  Ir.Let
                    ( bw,
                      unsigned w g ~words:[] ~k:(d + o)
                        ~bytes:(bytes_of_base base) ~endian:(base_endian base),
                      acc ))
                bitwords body)
  in
  go { w with here = p.at + w.disp } fields

(* The term of the field [f] read in [g] at [d], with [w] knowing it. *)
let field_in w g ~words ~bitwords ~d f =
  let v = field_value w g ~words ~bitwords ~k:(d + f.offset) f in
  let x = var f.id (Rep (field_rep w f)) in
  let w =
    match f.store with
    | Layout.Bits { base; shift; width } when 8 * bytes_of_base base < 63 ->
        let word = List.assoc (f.offset, base) bitwords in
        let view =
          T.Land
            (T.Lsr (T.Ref (T.I, word.name), T.Int shift), T.Int (mask width))
        in
        { w with views = (f.id, view) :: w.views }
    | _ -> w
  in
  (x, v, bind w f.id (Ir.Var x))

(* The fields of a prefix and their checks, two fields whose checks are one
   range of their shared word tested at once. *)
let rec prefix_fields w ~field_in ~bitwords ~finish = function
  | [] -> finish w
  | f :: rest -> (
      let next w rest = prefix_fields w ~field_in ~bitwords ~finish rest in
      let range =
        match rest with g' :: _ -> word_range_of w bitwords f g' | [] -> None
      in
      match (range, rest) with
      | Some (word, lo, hi), g' :: rest' ->
          let w, binds =
            List.fold_left
              (fun (w, acc) f ->
                if Sset.mem f.id w.live then
                  let x, v, w = field_in w f in
                  (w, (x, v) :: acc)
                else (w, acc))
              (w, []) [ f; g' ]
          in
          let conds = List.map (fun c -> c.cond) (f.checks @ g'.checks) in
          let body =
            Ir.If
              ( outside_range w (Ir.Var word) ~lo ~hi,
                w.fail w Bounds,
                next (refine w conds) rest' )
          in
          List.fold_left (fun acc (x, v) -> Ir.Let (x, v, acc)) body binds
      | _ ->
          if Sset.mem f.id w.live then
            let x, v, w = field_in w f in
            Ir.Let (x, v, checks w f (fun w -> next w rest))
          else checks w f (fun w -> next w rest))

(* The fields that follow a prefix of constant offset, within the word past
   its end, which its shared words may cover. *)
let following w p size d after =
  if Option.is_none p.var then
    List.map
      (fun f -> { f with offset = extent (d - p.at) f.offset })
      (Wide_loads.following w.live
         ~until:(extent (extent p.at size) 8)
         (extent p.at size) after)
  else []

let prefix w fields size p ~need ~after k =
  if w.short then prefix_short w fields size p k
  else
    bound
      { w with here = p.at + w.disp }
      p need
      (fun w g d ->
        let live = List.filter (fun f -> Sset.mem f.id w.live) fields in
        let constant = Option.is_none p.var in
        let lo = d - p.at and hi = extent d (known_after w p 0) in
        let later = following w p size d after in
        load_words w g ~k:d ~size ~constant ~lo ~hi ~later live
          (fun w words bitwords ->
            prefix_fields w
              ~field_in:(fun w f -> field_in w g ~words ~bitwords ~d f)
              ~bitwords
              ~finish:(fun w -> k w { p with at = extent p.at size })
              fields))

(* {2 Spans} *)

let span_key w size p =
  String.concat "/"
    [
      w.limit;
      key size;
      (match p.var with Some v -> v | None -> "");
      string_of_int p.at;
    ]

let pos_sum w ~expand p =
  let v =
    match p.var with
    | None -> sum_int 0
    | Some v -> (
        match List.assoc_opt v w.sums with
        | Some s when expand -> s
        | _ -> sum_atom (T.Ref (T.I, v)))
  in
  sum_add v (sum_int p.at)

let cancelled w size p =
  if w.t.slices then None
  else
    let used expand =
      match (pos_sum w ~expand p, sum_of size) with
      | Some pos, Some n -> sum_add pos n
      | _ -> None
    in
    let plain =
      Option.fold ~none:0 ~some:sum_size (sum_of size)
      + (if p.var = None then 0 else 1)
      + if p.at = 0 then 0 else 1
    in
    let room u = sum_sub (sum_atom (T.Ref (T.I, w.limit))) u in
    match
      List.filter_map (fun e -> Option.bind (used e) room) [ false; true ]
      |> List.sort (fun a b -> compare (sum_size a) (sum_size b))
    with
    | d :: _ when sum_size d - 1 < plain -> (
        match sum_fails d with
        | Some (l, r) when not (past_native w.ranges l || past_native w.ranges r)
          ->
            Some (l, r)
        | _ -> None)
    | _ -> None

let end_range w n_range p =
  let pos =
    match p.var with
    | None -> Some (p.at, p.at)
    | Some v ->
        corners T.checked_add
          (Option.value ~default:(min_int, max_int) (Smap.find_opt v w.ranges))
          (p.at, p.at)
  in
  Option.bind pos (fun r -> corners T.checked_add r n_range)

type bound =
  | Next
  | Hoisted
  | Checked of bool * (int T.expr * int T.expr) option

(* The test that a span of [n] bytes at [p] fails. *)
let span_fails w n p ~negative ~cancelled =
  let upper =
    match cancelled with
    | Some (l, r) -> Ir.Cmp (w.vr, Signed, Gt, expr w l, expr w r)
    | None -> Ir.Cmp (w.vr, Signed, Gt, Var n, as_rep w.vr (snd (room w p)))
  in
  if negative then Ir.Or (Ir.Cmp (w.vr, Signed, Lt, Var n, int w.vr 0), upper)
  else upper

let span_bound w size p ~implied ~nonneg =
  if implied then Next
  else if List.mem (span_key w size p) w.bounded then Hoisted
  else Checked (not nonneg, cancelled w size p)

let span ?(implied = false) w size p k =
  let n = var "n" (Rep w.vr) in
  let nonneg = nonnegative_in w.ranges w.facts size in
  let lo, hi = range w.ranges size in
  let n_range = (max 0 lo, max 0 hi) in
  let ends = end_range w n_range p in
  let implied = implied && nonneg && Option.is_some ends && not w.eofs in
  let e = var "e" (Rep w.pr) in
  let nname = Fmt.str "n%d" n.id and ename = Fmt.str "e%d" e.id in
  let w' = bind (bind w nname (Ir.Var n)) ename (Ir.Var e) in
  let e_range =
    match ends with
    | Some r when implied -> r
    | Some (lo, hi) -> (max 0 lo, hi)
    | None -> (0, max_int)
  in
  let sum =
    Option.bind (pos_sum w ~expand:true p) (fun pos ->
        Option.bind (sum_of size) (sum_add pos))
  in
  let w' =
    {
      w' with
      ranges = Smap.add ename e_range (Smap.add nname n_range w'.ranges);
      sums = (match sum with Some s -> (ename, s) :: w.sums | None -> w.sums);
      guard = None;
    }
  in
  let rest =
    Ir.Let
      ( e,
        Ir.Op (w.pr, Add, pos_term { w with disp = 0 } p, to_pos w (Var n)),
        k w' nname { var = Some ename; at = 0 } )
  in
  let body =
    match span_bound w size p ~implied ~nonneg with
    | Next | Hoisted -> rest
    | Checked (negative, cancelled) ->
        (* The codec names the record that holds a short span. *)
        let expected =
          Ir.Op (Int, Max, int Int 0, conv ~from:w.vr ~into:Int (Var n))
        in
        let failure = short_at w p ~expected ~field:[] in
        Ir.If (span_fails w n p ~negative ~cancelled, w.fail w failure, rest)
  in
  Ir.Let (n, expr w size, body)

(* Whether [w] is a walk that answers the error where a check fails: its
   failures say only where the window ends and which field fails. *)
let finds_error w = (not w.ranged) && Option.is_none w.place

(* {2 Tails}

   A field that takes the rest of its window: its size, bound to [v], and
   where it ends. No bound is left to a tail ({!checks_next}), so [p] lies
   in the window, and the tail takes no more than the window has left, so
   its end needs no check. [All] reads nothing, [Zeros] rejects a byte that
   is not zero, [Nul] a window with no zero byte left, and [Each] a byte
   that breaks its condition, which a loop over them tests. A placing walk
   tests none of them, but finds the end of a [Nul] again. *)

(* A loop over [n] from [first] by [step] while [body i] holds, then [ok]
   where every one held, [bad] otherwise. The body answers [Set (ok, false)]
   where it does not hold, and [next] otherwise. *)
let while_all ~rep ~first ~n ~step body ~ok:k ~bad =
  let i = var "i" (Rep rep) and ok = var "ok" Bool in
  let next = Ir.Set (i, Ir.Op (rep, Add, Var i, int rep step)) in
  Ir.Mut
    ( i,
      first,
      Ir.Mut
        ( ok,
          Ir.Bool true,
          Ir.Seq
            [
              Ir.While
                ( Ir.And (Var ok, Ir.Cmp (rep, Signed, Lt, Var i, n)),
                  body (Ir.Var i) ~next ~stop:(Ir.Set (ok, Bool false)) );
              Ir.If (Var ok, k, bad);
            ] ) )

(* [k] past a tail at [p] of [n] bytes, its size bound to [v]. *)
let past_tail w v p n k =
  let e = var "e" (Rep w.pr) in
  let ename = Fmt.str "e%d" e.id in
  let w' =
    {
      (bind (bind w v (Ir.Var n)) ename (Ir.Var e)) with
      ranges = Smap.add ename (0, max_int) (Smap.add v (0, beyond) w.ranges);
      guard = None;
      held = [];
    }
  in
  Ir.Let
    ( e,
      Ir.Op (w.pr, Add, pos_term { w with disp = 0 } p, Var n),
      k w' { var = Some ename; at = 0 } )

(* The loop that tests [cond] of each of the [n] bytes of [tw], the byte
   bound to [byte]. *)
let each_byte w tw byte cond ~n ~ok ~bad =
  let b = var byte (Rep w.vr) in
  let wb =
    { (bind w byte (Ir.Var b)) with ranges = Smap.add byte (0, 255) w.ranges }
  in
  let body i ~next ~stop =
    let bw = var "b" Window in
    let load : Ir.t =
      Load
        {
          win = bw;
          at = 0;
          width = W8;
          endian = Big;
          sign = Unsigned;
          into = w.vr;
        }
    in
    Ir.Within
      {
        win = bw;
        of_ = Var tw;
        at = i;
        known = 1;
        in_ = Ir.Let (b, load, Ir.If (expr wb cond, next, stop));
      }
  in
  while_all ~rep:w.pr ~first:(int w.pr 0) ~n ~step:1 body ~ok ~bad

let tail w kind v p k =
  (match kind with
  | (Zeros | Nul | Each _) when finds_error w ->
      unsupported "the error of a tail that is tested"
  | _ -> ());
  let pr = w.pr in
  let n = var "n" (Rep pr) and tw = var "t" Window in
  let lr, room = room w p in
  let room = conv ~from:lr ~into:pr room in
  let int_ x = conv ~from:pr ~into:Int x in
  let fail = w.fail w Bounds in
  let after = past_tail w v p n k in
  let scan test = Ir.If (test, after, fail) in
  let size, rest =
    match kind with
    | All -> (room, after)
    | (Zeros | Each _) when Option.is_some w.place -> (room, after)
    | Zeros ->
        let zeros =
          Ir.Rt ("Unchecked.zeros", [ (Pos, Var tw); (Pos, int_ (Var n)) ])
        in
        (room, scan zeros)
    | Nul ->
        let ends =
          Ir.Rt ("Unchecked.nul_end", [ (Pos, Var tw); (Pos, int_ room) ])
        in
        ( conv ~from:Int ~into:pr ends,
          scan (Ir.Cmp (pr, Signed, Ge, Var n, int pr 0)) )
    | Each (byte, cond) ->
        (room, each_byte w tw byte cond ~n:(Var n) ~ok:after ~bad:fail)
  in
  Ir.Within
    {
      win = tw;
      of_ = Var w.win;
      at = pos_term w p;
      known = 0;
      in_ = Ir.Let (n, size, rest);
    }

(* {2 Actions}

   An action is two kinds of expressions over the plan's variables, as the
   emitter writes them ([Legacy_planner.act_text]): one that holds where it
   succeeds, tested as a check is, and one for the value each output it
   sets has where it ends, bound to a variable that shadows the output's
   last binding. A statement after a [Cond] is copied into both branches,
   and a variable the action binds is read as the expression it was last
   bound to on that path, so no join and no mutable variable holds it. *)

let act_text w ~leaf stmts =
  let branch c a b = if a = b then a else Ir.If (expr w c, a, b) in
  let rec go env = function
    | [] -> leaf env true
    | Bind (v, e) :: rest -> go ((v, T.subst_expr env e) :: env) rest
    | Return (T.Bool b) :: _ -> leaf env b
    | Return c :: _ ->
        branch (T.subst_expr env c) (leaf env true) (leaf env false)
    | Abort :: _ -> leaf env false
    | Cond (c, t, e) :: rest -> (
        match T.subst_expr env c with
        | T.Bool b -> go env ((if b then t else e) @ rest)
        | c -> branch c (go env (t @ rest)) (go env (e @ rest)))
  in
  go [] stmts

let act w (a : act) k =
  let ok = act_text w ~leaf:(fun _ ok -> Ir.Bool ok) a.body in
  let value v =
    act_text w
      ~leaf:(fun env _ ->
        match List.assoc_opt v env with
        | Some e -> expr w e
        | None -> expr w (T.Ref (T.I, v)))
      a.body
  in
  let bound =
    List.fold_left
      (fun (w', binds) v ->
        let x = var v (Rep w.vr) in
        (bind w' v (Ir.Var x), (x, value v) :: binds))
      (w, [])
      (List.filter (fun v -> Sset.mem v w.live) a.sets)
  in
  let w', binds = bound in
  let ranges =
    List.fold_left
      (fun r v ->
        match Smap.find_opt v w.planned with
        | Some range -> Smap.add v range r
        | None -> r)
      w'.ranges a.sets
  in
  let body =
    List.fold_left
      (fun acc (x, e) -> Ir.Let (x, e, acc))
      (k { w' with ranges; facts = no_facts })
      binds
  in
  match ok with
  | Ir.Bool true -> body
  | ok -> Ir.If (Ir.Not ok, w.fail w (Action a.field), body)

(* The walk of an element of [e] in the window [ew] of its bytes, which
   knows nothing of the walk around it, hands out no output and answers
   [bad] at a failed check. *)
let element w ew (e : elems) ~bad =
  {
    w with
    env = Smap.singleton "limit" (int w.pr e.stride);
    ranges = Smap.add "limit" (e.stride, e.stride) w.planned;
    facts = no_facts;
    sums = [];
    views = [];
    words = [];
    win = ew;
    disp = 0;
    limit = "limit";
    guard = Some (ew, { var = None; at = 0 }, e.stride);
    bounded = [];
    tail = false;
    copies = 1;
    settled = [];
    live = Sset.of_list (references e.body);
    exported = Sset.empty;
    held = [];
    fail = (fun _ _ -> bad);
    place = None;
  }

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
  | None -> (
      match Smap.find_opt o.id w.env with
      | Some e -> e
      | None -> if o.is_bool then Ir.Bool false else int w.vr 0)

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

(* The walk inside a region past it, back in the window [w] holds, with the
   test that the region's body ends where its size says unless [close]. *)
let region_end w n ~close ~next w'' cp =
  if close then next w''
  else
    Ir.If
      ( Ir.Cmp
          (w.pr, Signed, Ne, pos_term w'' cp, to_pos w (Smap.find n w''.env)),
        w.fail w Bounds,
        next w'' )

let outside w w'' =
  {
    w'' with
    win = w.win;
    disp = w.disp;
    limit = w.limit;
    guard = None;
    tail = w.tail;
    held = w.held;
  }

(* {2 Dispatch} *)

(* The span a dispatch reads before its cases, checked once before them. *)
let hoist w gates tree p k' =
  match Dispatch_tree.hoisted gates tree with
  | Some size when not (List.mem (span_key w size p) w.bounded) ->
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

(* The outputs a dispatch whose case [fired] fired hands its join point. *)
let join_args w w' indexed ~fired =
  let exported (o : output) = Sset.mem o.id w.exported in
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

(* The join point [j] the cases of a joined dispatch jump to, with its
   exported outputs and the position past it. *)
let join_point w ~j outputs k body =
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
  let inner = bind inner ename (Ir.Var e) in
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
  | (Present id | Case id), Gate (_, p, _, _) when p.id = id -> true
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

(* Raises unless the walk that names the end of input covers the first of
   [nodes]: the codec names the field of an array, of a region, of a record a
   field holds and of a casetype where they do not fit, which its plan does
   not say. *)
let eofs_cover w = function
  | Elems _ :: _ -> unsupported "the end of input of an array"
  | Region _ :: _ -> unsupported "the end of input of a region"
  | Span (T.Ref (T.I, v)) :: _ when Option.is_some (held w v) ->
      unsupported "the end of input of a record a field holds"
  | Gate (_, o, _, _) :: _ when Sset.mem o.id w.switched ->
      unsupported "the end of input of a casetype"
  | _ -> ()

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
      act w a (fun w ->
          if List.exists (contains t) rest then walk w rest p k else w.found w p)
  | Some t, node :: _ when contains t node -> place w t node p
  | Some _, _ -> unplaced w nodes p k
  | None, _ -> step w nodes p k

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
      | Some (Assigned _) -> act w a (fun w -> walk w rest p k)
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
  | Present id when present.id = id -> holds w c (fun w -> w.found w p)
  | _ -> holds w c (fun w -> walk w body p (fun w _ -> w.fail w Bounds))

and step w nodes p k =
  if w.eofs then eofs_cover w nodes;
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
  | Span size :: rest ->
      span ~implied:(checks_next w rest) w size p (fun w _ p -> walk w rest p k)
  | Test cond :: rest ->
      check w Where cond (fun w -> walk (refine w [ cond ]) rest p k)
  | Region (size, at_most, body) :: rest -> region w size ~at_most body rest p k
  | Gate _ :: _ ->
      let gates, rest, tree = dispatch_tree w nodes in
      dispatch w gates tree p
        ~copy:(w.t.copies && w.tail && copyable rest)
        (fun w p -> walk w rest p k)
  | Tail (kind, v) :: rest -> tail w kind v p (fun w p -> walk w rest p k)
  | Act a :: rest -> act w a (fun w -> walk w rest p k)
  | Elems e :: rest ->
      elems w e p ~implied:(checks_next w rest) (fun w p -> walk w rest p k)

(* The elements [e] at [p]: their bytes, a span checked as any is, whose
   check the next one covers with [implied] when no element is read; a whole
   number of elements; and the checks of each, by one loop over them that
   stops at the first that fails. The loop holds two mutable locals and
   closes over nothing, so no compiler allocates it. *)
and elems w e p ~implied k =
  if finds_error w && (elems_checked e || not (elems_whole e)) then
    unsupported "the error of an element of an array";
  span
    ~implied:(implied && reads_nothing w e.body)
    w e.size p
    (fun w' n stop ->
      let n = Smap.find n w'.env in
      let rest = k w' stop in
      let checked =
        if not (elems_checked e) then rest
        else
          let body at ~next ~stop:bad =
            let ew = var "el" Window in
            let inner = element w ew e ~bad in
            Ir.Within
              {
                win = ew;
                of_ = Var w.win;
                at;
                known = e.stride;
                in_ = walk inner e.body { var = None; at = 0 } (fun _ _ -> next);
              }
          in
          while_all ~rep:w.pr ~first:(pos_term w p) ~n:(pos_term w' stop)
            ~step:e.stride body ~ok:rest ~bad:(w.fail w Bounds)
      in
      if elems_whole e then checked
      else
        Ir.If
          ( Ir.Cmp
              ( w.vr,
                Signed,
                Ne,
                Ir.Op (w.vr, Rem, as_rep w.vr n, int w.vr e.stride),
                int w.vr 0 ),
            w.fail w Bounds,
            checked ))

and region w size ~at_most body rest p k =
  span
    ~implied:(reads_nothing w body && checks_next w rest)
    w size p
    (fun w' n stop ->
      let lo, hi =
        Option.value ~default:(0, max_int) (Smap.find_opt n w'.ranges)
      in
      let rw = var "r" Window in
      let start, disp = region_start w p in
      let known = disp + max 0 lo in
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
        }
      in
      let next w'' = walk (outside w w'') rest stop k in
      let in_ =
        walk inner body { var = None; at = 0 } (fun w'' cp ->
            let close =
              at_most || (cp.var = None && lo = cp.at && hi = cp.at)
            in
            region_end w n ~close ~next w'' cp)
      in
      Ir.Within { win = rw; of_ = Var w.win; at = start; known; in_ })

and dispatch w gates tree p ~copy k =
  hoist w gates tree p @@ fun w ->
  let indexed = List.mapi (fun i g -> (i, g)) gates in
  let shared, case_shared, leaves = Dispatch_tree.reach tree in
  let copy = copy && w.copies * leaves <= max_copies in
  let j = Fmt.str "j%d" (var "j" Unit).id in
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
    else
      Ir.Jump
        (j, join_args w w' indexed ~fired @ [ pos_term { w' with disp = 0 } p' ])
  in
  let case i =
    let cond, _, _, body = List.nth gates i in
    let copies = if copy then w.copies * leaves else 1 in
    walk
      { (refine w [ cond ]) with tail = true; copies }
      body p
      (fun w' p' -> finish ~fired:(Some i) w' p')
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
  | Fold os ->
      if
        slots plan.nodes
        |> List.exists (fun (o : output) ->
            List.exists (fun (x : output) -> x.id = o.id) os)
      then unsupported "an output nested past slot_depth"
  | Check | Refused | Decode -> ()

(* The walk's parameters, where it starts, as the emitter binds them: each
   input, which its caller passes as an [int], held as the walk holds
   values, and each output 0, as [Codec.env] sets it. *)
let params w (plan : Plan.t) ~inputs k =
  let input w (f : field) =
    bind w f.id (conv ~from:Int ~into:w.vr (Smap.find f.id inputs))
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

(* The fields an end of input in [plan] names, {!w.named}. *)
let named (plan : Plan.t) =
  Sset.of_list
    (List.map
       (fun (f : field) -> f.id)
       (List.filter checked (fields_of plan.nodes))
    @ List.filter_map
        (fun (sw : switch) -> if sw.own then Some sw.tag.id else None)
        plan.switches)

(* The presences of the cases of [plan]'s switches. *)
let switched (plan : Plan.t) =
  Sset.of_list
    (List.concat_map
       (fun (sw : switch) -> List.map (fun (a : arm) -> a.presence.id) sw.arms)
       plan.switches)

(* The walk of [plan] in the window [win], [limit] its length, the term of
   [limit] given. *)
let run ?(short = false) ?(eofs = false) ?(subs = []) ?ends
    ?(inputs = Smap.empty) (t : Target.t) (plan : Plan.t) mode ~win ~limit
    ~known ~fail ~accept =
  covers plan mode ~inputs;
  let place = match mode with Place t -> Some t | _ -> None in
  let outputs =
    match mode with
    | Fold os -> List.map (fun (o : output) -> o.id) os
    | _ -> []
  in
  let vr = values t mode in
  let lname = "limit" in
  let w =
    {
      t;
      vr;
      pr = t.pos;
      env = Smap.singleton lname limit;
      ranges = Smap.add lname (0, max_int) plan.ranges;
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
      exported = Sset.of_list outputs;
      ranged =
        (match mode with
        | Check | Fold _ -> true
        | Refused | Decode | Place _ -> false);
      held = [];
      short = short || eofs;
      eofs;
      named = named plan;
      switched = switched plan;
      here = 0;
      fail;
      place;
      found = accept;
      subs;
      ends;
      placed = None;
    }
  in
  let finish =
    match place with
    | None | Some End -> accept
    | Some _ -> fun w _ -> w.fail w Bounds
  in
  params w plan ~inputs (fun w ->
      walk w plan.nodes { var = None; at = 0 } finish)

(* {1 Size} *)

let rec size (e : Ir.t) =
  let sum l = List.fold_left (fun n e -> n + size e) 1 l in
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _ -> 1
  | Not a
  | Conv { e = a; _ }
  | Wrap (_, a)
  | Unwrap (_, a)
  | Index (_, a)
  | Set (_, a)
  | Get (a, _)
  | Fail a
  | Return a ->
      sum [ a ]
  | Op (_, _, a, b)
  | Cmp (_, _, _, a, b)
  | And (a, b)
  | Or (a, b)
  | While (a, b)
  | Let (_, a, b)
  | Mut (_, a, b)
  | Let_tuple (_, a, b) ->
      sum [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> sum [ a; b; c ]
  | Load _ -> 1
  | Store { value; _ } -> sum [ value ]
  | Guard g -> sum [ g.of_; g.at; g.len; g.fails; g.ok; g.fail ]
  | Within x -> sum [ x.of_; x.at; x.in_ ]
  | Seq l | Jump (_, l) | Make (_, l) | Tuple l | Lane (_, l) -> sum l
  | Switch (a, cases, d) -> sum (a :: d :: List.map snd cases)
  | Match (a, arms) -> sum (a :: List.map (fun (_, _, b) -> b) arms)
  | Each { body; _ } -> sum [ body ]
  | Join { body; in_; _ } -> sum [ body; in_ ]
  | Lambda (_, b) -> sum [ b ]
  | Call (_, l) | Rt (_, l) -> sum (List.map snd l)
  | Apply (f, l) -> sum (f :: List.map snd l)
  | Err { at; _ } -> sum [ at ]
  | Catch { body; handler; _ } -> sum [ body; handler ]

(* The terms [e] holds. *)
let children (e : Ir.t) : Ir.t list =
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _
  | Load _ ->
      []
  | Not a
  | Conv { e = a; _ }
  | Wrap (_, a)
  | Unwrap (_, a)
  | Index (_, a)
  | Set (_, a)
  | Get (a, _)
  | Fail a
  | Return a
  | Lambda (_, a)
  | Each { body = a; _ } ->
      [ a ]
  | Op (_, _, a, b)
  | Cmp (_, _, _, a, b)
  | And (a, b)
  | Or (a, b)
  | While (a, b)
  | Let (_, a, b)
  | Mut (_, a, b)
  | Let_tuple (_, a, b)
  | Join { body = a; in_ = b; _ }
  | Catch { body = a; handler = b; _ } ->
      [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> [ a; b; c ]
  | Store { value; _ } -> [ value ]
  | Guard g -> [ g.of_; g.at; g.len; g.fails; g.ok; g.fail ]
  | Within x -> [ x.of_; x.at; x.in_ ]
  | Seq l | Jump (_, l) | Make (_, l) | Tuple l | Lane (_, l) -> l
  | Switch (a, cases, d) -> a :: d :: List.map snd cases
  | Match (a, arms) -> a :: List.map (fun (_, _, b) -> b) arms
  | Call (_, l) | Rt (_, l) -> List.map snd l
  | Apply (f, l) -> f :: List.map snd l
  | Err { at; error; _ } ->
      at
      ::
      (match error with
      | Eof { expected; got } -> [ expected; got ]
      | Enum (a, _) | Tag a | Range a -> [ a ]
      | Constraint (_, a) -> Option.to_list a
      | Static _ -> [])

let rec exists p e = p e || List.exists (exists p) (children e)

(* Whether [e] loads from a window. *)
let loads = exists (function Ir.Load _ -> true | _ -> false)

(* Whether [e] calls the function [name] of the module. *)
let calls name = exists (function Ir.Call (n, _) -> n = name | _ -> false)

(* The functions of the module [e] calls. *)
let callees e =
  let rec go acc (e : Ir.t) =
    let acc = match e with Call (n, _) -> n :: acc | _ -> acc in
    List.fold_left go acc (children e)
  in
  go [] e

let here w = w.here
let value w id = Smap.find id w.env
let values_rep w = w.vr
let position w p = pos_term w p
let room w p = snd (room w p)
let guard w p need k = bound w p need k
let placed w = w.placed
let term w e = expr w e
