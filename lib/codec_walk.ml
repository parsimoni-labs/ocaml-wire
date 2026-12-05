(* The walk of a record without parameters: one pass over its fields that
   checks and reads each once, in order. A size or a condition is one closure
   in each of two forms: of the cursor, for the walks that read, where a
   sub-codec hands back its value and leaves the cursor at its end; and of the
   buffer and the record's offset, for the walk that only checks, which
   allocates no cursor. *)

open Types
open Codec_repr
module Slice = Bytesrw.Bytes.Slice

let unwalked () = raise_notrace Unwalked

(* A field at a fixed offset of the record being walked, as an int, shifted
   left by [k] and offset by [a] in the same closure. *)
let leaf : type a. a scalar -> int -> int -> bytes -> int -> int =
 fun s k a ->
  match s with
  | Byte o -> fun b o' -> (UInt8.to_int (UInt8.unsafe_get b (o' + o)) lsl k) + a
  | U16le o ->
      fun b o' -> (UInt16.to_int (UInt16.unsafe_le b (o' + o)) lsl k) + a
  | U16be o ->
      fun b o' -> (UInt16.to_int (UInt16.unsafe_be b (o' + o)) lsl k) + a
  | U32le o ->
      fun b o' -> (UInt32.to_int (UInt32.unsafe_le b (o' + o)) lsl k) + a
  | U32be o ->
      fun b o' -> (UInt32.to_int (UInt32.unsafe_be b (o' + o)) lsl k) + a
  | Sbyte o ->
      fun b o' -> (SInt8.to_int (SInt8.unsafe_get b (o' + o)) lsl k) + a
  | I16le o ->
      fun b o' -> (SInt16.to_int (SInt16.unsafe_le b (o' + o)) lsl k) + a
  | I16be o ->
      fun b o' -> (SInt16.to_int (SInt16.unsafe_be b (o' + o)) lsl k) + a
  | I32le o ->
      fun b o' -> (SInt32.to_int (SInt32.unsafe_le b (o' + o)) lsl k) + a
  | I32be o ->
      fun b o' -> (SInt32.to_int (SInt32.unsafe_be b (o' + o)) lsl k) + a
  | Bits8 { off; shift; mask } ->
      fun b o' -> (((Unchecked.u8 b (o' + off) lsr shift) land mask) lsl k) + a
  | Bits16le { off; shift; mask } ->
      fun b o' ->
        (((Unchecked.u16le b (o' + off) lsr shift) land mask) lsl k) + a
  | Bits16be { off; shift; mask } ->
      fun b o' ->
        (((Unchecked.u16be b (o' + off) lsr shift) land mask) lsl k) + a

(* The same field read from the cursor's record. *)
let cursor_leaf : type a. a scalar -> int -> int -> cursor -> int =
 fun s k a ->
  match s with
  | Byte o ->
      fun c -> (UInt8.to_int (UInt8.unsafe_get c.wbuf (c.wbase + o)) lsl k) + a
  | U16le o ->
      fun c -> (UInt16.to_int (UInt16.unsafe_le c.wbuf (c.wbase + o)) lsl k) + a
  | U16be o ->
      fun c -> (UInt16.to_int (UInt16.unsafe_be c.wbuf (c.wbase + o)) lsl k) + a
  | U32le o ->
      fun c -> (UInt32.to_int (UInt32.unsafe_le c.wbuf (c.wbase + o)) lsl k) + a
  | U32be o ->
      fun c -> (UInt32.to_int (UInt32.unsafe_be c.wbuf (c.wbase + o)) lsl k) + a
  | Sbyte o ->
      fun c -> (SInt8.to_int (SInt8.unsafe_get c.wbuf (c.wbase + o)) lsl k) + a
  | I16le o ->
      fun c -> (SInt16.to_int (SInt16.unsafe_le c.wbuf (c.wbase + o)) lsl k) + a
  | I16be o ->
      fun c -> (SInt16.to_int (SInt16.unsafe_be c.wbuf (c.wbase + o)) lsl k) + a
  | I32le o ->
      fun c -> (SInt32.to_int (SInt32.unsafe_le c.wbuf (c.wbase + o)) lsl k) + a
  | I32be o ->
      fun c -> (SInt32.to_int (SInt32.unsafe_be c.wbuf (c.wbase + o)) lsl k) + a
  | Bits8 { off; shift; mask } ->
      fun c ->
        (((Unchecked.u8 c.wbuf (c.wbase + off) lsr shift) land mask) lsl k) + a
  | Bits16le { off; shift; mask } ->
      fun c ->
        (((Unchecked.u16le c.wbuf (c.wbase + off) lsr shift) land mask) lsl k)
        + a
  | Bits16be { off; shift; mask } ->
      fun c ->
        (((Unchecked.u16be c.wbuf (c.wbase + off) lsr shift) land mask) lsl k)
        + a

(* {1 Expressions}

   An expression compiles to as few closures as its shape allows, each reading
   the fields it needs itself: a call costs more than a read, so the number of
   calls is the cost. A field of the frame, scaled and offset ([ihl * 4 - 20]),
   is read in the closure of the operator that uses it; a conjunction of
   interval tests of fields is the staged word test of the check pass, one
   closure; the answers of earlier gates are bits of the cursor's [wgates],
   handed to a condition as its third argument and tested together. *)

(* How a field of a frame of at least 8 bytes reads on a target whose [int]
   holds 63 bits: the 8-byte word at [q] of the record, shifted right by [s]
   and masked by [m]. *)
type word = { q : int; s : int; m : int }

let[@inline] word_value b o q s m =
  Int64.to_int (Int64.shift_right_logical (Codec_words.load b o q) s) land m

(* An integer operand: a literal, a fixed-offset field [f] of the record as
   [(f lsl k) + a], or a closure in two forms, of the buffer and the record's
   offset ([b]) and of the cursor ([c]). A field holds at most 32 bits, [k] is at
   most 16 and [abs a] under [2^40], so the value lies far inside the native
   int and the checked arithmetic it stands for cannot overflow. *)
type operand =
  | Const of int
  | Lin of { f : packed_scalar; w : word option; k : int; a : int }
  | Fn of { b : bytes -> int -> int; c : cursor -> int }

let max_shift = 16
let small n = n > -(1 lsl 40) && n < 1 lsl 40

type env = {
  prefix : (string * packed_scalar) list;
  size : int;
      (* The bytes of the record's frame, which the walk checks before any
         expression reads a field. *)
  sizeof : bool;
  known : (bool expr * int) list;
      (* The gates of the record evaluated before, each with its bit of
         [wgates]. *)
  mutable checked : bool;  (** Whether an operation can raise. *)
}

let word env (Ps s) =
  match Codec_view.bits_of_scalar s with
  | Some { o; n; s; w; _ }
    when Sys.int_size >= 63 && env.size >= 8 && w > 0 && w <= 32 && o >= 0
         && o + n <= env.size ->
      let { Codec_words.q; l; r; m; _ } =
        Codec_words.word ~size:env.size o ~bytes:n ~s ~w ~signed:false
      in
      Some { q; s = r - l; m }
  | _ -> None

let lin env f = Lin { f; w = word env f; k = 0; a = 0 }

let lin_fn (Ps s) w k a =
  match (w, k, a) with
  | Some { q; s; m }, 0, 0 -> fun b o -> word_value b o q s m
  | Some { q; s; m }, _, _ -> fun b o -> (word_value b o q s m lsl k) + a
  | None, _, _ -> leaf s k a

let fn = function
  | Const n -> fun _ _ -> n
  | Lin { f; w; k; a } -> lin_fn f w k a
  | Fn { b; _ } -> b

(* [lin_fn] and [fn] as closures of the cursor alone, each one call for a
   literal and a field. *)
let lin_cursor (Ps s) w k a : cursor -> int =
  match (w, k, a) with
  | Some { q; s; m }, 0, 0 -> fun c -> word_value c.wbuf c.wbase q s m
  | Some { q; s; m }, _, _ ->
      fun c -> (word_value c.wbuf c.wbase q s m lsl k) + a
  | None, _, _ -> cursor_leaf s k a

let at_cursor = function
  | Const n -> fun _ -> n
  | Lin { f; w; k; a } -> lin_cursor f w k a
  | Fn { c; _ } -> c

let field env name =
  match List.assoc_opt name env.prefix with
  | Some p -> lin env p
  | None -> raise Exit

let add env o n =
  match o with
  | Const m when small m && small n -> Const (m + n)
  | Lin l when small n && small (l.a + n) -> Lin { l with a = l.a + n }
  | o ->
      env.checked <- true;
      let f = fn o and g = at_cursor o in
      Fn
        {
          b = (fun b o -> checked_add (f b o) n);
          c = (fun c -> checked_add (g c) n);
        }

let shift o n =
  match o with
  | Lin l when l.a = 0 && n >= 0 && l.k + n <= max_shift ->
      Lin { l with k = l.k + n }
  | o ->
      let f = fn o and g = at_cursor o in
      Fn { b = (fun b o -> f b o lsl n); c = (fun c -> g c lsl n) }

let rec log2 n = if n <= 1 then 0 else 1 + log2 (n lsr 1)

let mul env o n =
  match o with
  | Lin l
    when l.a = 0 && n > 0 && n land (n - 1) = 0 && l.k + log2 n <= max_shift ->
      Lin { l with k = l.k + log2 n }
  | o ->
      env.checked <- true;
      let f = fn o and g = at_cursor o in
      Fn
        {
          b = (fun b o -> checked_mul (f b o) n);
          c = (fun c -> checked_mul (g c) n);
        }

(* [f land n] as a field of its own, when [f] is unsigned and the bits [n]
   keeps of it are its lowest. *)
let masked (Ps s) n =
  let bits m = if m land (m + 1) = 0 then Some m else None in
  match s with
  | Byte off ->
      Option.map
        (fun mask -> Ps (Bits8 { off; shift = 0; mask }))
        (bits (0xff land n))
  | U16be off ->
      Option.map
        (fun mask -> Ps (Bits16be { off; shift = 0; mask }))
        (bits (0xffff land n))
  | Bits8 { off; shift; mask } ->
      Option.map
        (fun mask -> Ps (Bits8 { off; shift; mask }))
        (bits (mask land n))
  | Bits16be { off; shift; mask } ->
      Option.map
        (fun mask -> Ps (Bits16be { off; shift; mask }))
        (bits (mask land n))
  | _ -> None

let land_ o n =
  let f = fn o and g = at_cursor o in
  Fn { b = (fun b o -> f b o land n); c = (fun c -> g c land n) }

let mask env o n =
  match o with
  | Lin { f; k = 0; a = 0; _ } when n >= 0 -> (
      match masked f n with
      | Some (Ps (Bits8 { mask = 0; _ } | Bits16be { mask = 0; _ })) -> Const 0
      | Some f -> lin env f
      | None -> land_ o n)
  | o -> land_ o n

let binary op a b =
  let fa = fn a and fb = fn b and ga = at_cursor a and gb = at_cursor b in
  Fn { b = (fun b o -> op (fa b o) (fb b o)); c = (fun c -> op (ga c) (gb c)) }

(* [a + b] or [a - b] of two fields read as words: plain arithmetic, their
   bounds keeping it exact. *)
let sum env ~neg a b checked =
  match (a, b) with
  | ( Lin { w = Some { q = q1; s = s1; m = m1 }; k = k1; a = a1; _ },
      Lin { w = Some { q = q2; s = s2; m = m2 }; k = k2; a = a2; _ } ) ->
      let[@inline] x b o = (word_value b o q1 s1 m1 lsl k1) + a1
      and[@inline] y b o = (word_value b o q2 s2 m2 lsl k2) + a2 in
      if neg then
        Fn
          {
            b = (fun b o -> x b o - y b o);
            c = (fun c -> x c.wbuf c.wbase - y c.wbuf c.wbase);
          }
      else
        Fn
          {
            b = (fun b o -> x b o + y b o);
            c = (fun c -> x c.wbuf c.wbase + y c.wbuf c.wbase);
          }
  | _ ->
      env.checked <- true;
      binary checked a b

let checked_binary env op a b =
  env.checked <- true;
  binary op a b

(* A condition: a literal; whether the answers of earlier gates in [mask] are
   not all false ([set]) or all false; a conjunction of interval tests of
   fixed-offset fields, each one interval; or a closure in two forms, of the
   buffer, the record's offset and the answers of the gates before it ([b]),
   and of the cursor ([c]). *)
type test =
  | Is of bool
  | Gates of { mask : int; set : bool }
  | Intervals of (packed_scalar * (int * int) array) list
  | Cond of { b : bytes -> int -> int -> bool; c : cursor -> bool }

let max_tests = 8

(* The answer [v] of a condition, recorded in [wgates] as the bit [bit] when
   it is a gate's ([bit <> 0]). *)
let[@inline] answer (c : cursor) bit v =
  if bit <> 0 then
    c.wgates <- c.wgates land lnot bit lor (-Bool.to_int v land bit);
  v

let bit i = if i >= 0 then 1 lsl i else 0
let load = Codec_words.load
let holds = Codec_intervals.holds

(* The interval tests [tests] as tests of words of the frame, one closure;
   [None] when a test is not one of a word. One row per number of tests; the
   formatter would staircase them. *)
let staged ~size tests =
  match Codec_intervals.word_tests ~size tests with
  | Some [ (_, q1, s1, m1, lo1, n1) ] ->
      Some (fun b o _ -> holds (load b o q1) s1 m1 lo1 n1)
  | Some [ (_, q1, s1, m1, lo1, n1); (k2, q2, s2, m2, lo2, n2) ] ->
      Some (fun b o _ -> let x1 = load b o q1 in holds x1 s1 m1 lo1 n1 && let x2 = if k2 then x1 else load b o q2 in holds x2 s2 m2 lo2 n2)
  | Some [ (_, q1, s1, m1, lo1, n1); (k2, q2, s2, m2, lo2, n2); (k3, q3, s3, m3, lo3, n3) ] ->
      Some (fun b o _ -> let x1 = load b o q1 in holds x1 s1 m1 lo1 n1 && let x2 = if k2 then x1 else load b o q2 in holds x2 s2 m2 lo2 n2 && let x3 = if k3 then x2 else load b o q3 in holds x3 s3 m3 lo3 n3)
  | Some _ ->
      Option.map (fun st b o _ -> st b o) (Codec_intervals.staged ~size tests)
  | None -> None
[@@ocamlformat "disable"]

(* [staged] as one closure of
   the cursor, which records its answer as the bit [gate] when it is not
   negative; [None] when a test is not one of a word. One row per number of
   tests; the formatter would staircase them. *)
let staged_cursor ~gate ~size tests =
  let gate = bit gate in
  match Codec_intervals.word_tests ~size tests with
  | Some [ (_, q1, s1, m1, lo1, n1) ] ->
      Some (fun c -> answer c gate (holds (load c.wbuf c.wbase q1) s1 m1 lo1 n1))
  | Some [ (_, q1, s1, m1, lo1, n1); (k2, q2, s2, m2, lo2, n2) ] ->
      Some (fun c -> let x1 = load c.wbuf c.wbase q1 in answer c gate (holds x1 s1 m1 lo1 n1 && let x2 = if k2 then x1 else load c.wbuf c.wbase q2 in holds x2 s2 m2 lo2 n2))
  | Some [ (_, q1, s1, m1, lo1, n1); (k2, q2, s2, m2, lo2, n2); (k3, q3, s3, m3, lo3, n3) ] ->
      Some (fun c -> let x1 = load c.wbuf c.wbase q1 in answer c gate (holds x1 s1 m1 lo1 n1 && let x2 = if k2 then x1 else load c.wbuf c.wbase q2 in holds x2 s2 m2 lo2 n2 && let x3 = if k3 then x2 else load c.wbuf c.wbase q3 in holds x3 s3 m3 lo3 n3))
  | Some _ ->
      Option.map
        (fun st c -> answer c gate (st c.wbuf c.wbase))
        (Codec_intervals.staged ~size tests)
  | None -> None
[@@ocamlformat "disable"]

let test env = function
  | Is v -> fun _ _ _ -> v
  | Gates { mask; set = true } -> fun _ _ g -> g land mask <> 0
  | Gates { mask; set = false } -> fun _ _ g -> g land mask = 0
  | Intervals tests -> (
      match staged ~size:env.size (Array.of_list tests) with
      | Some st -> st
      | None ->
          let one (Ps s, set) =
            let l = leaf s 0 0 in
            fun b o -> Codec_intervals.in_set set (l b o)
          in
          List.fold_right
            (fun t rest ->
              let t = one t in
              fun b o g -> t b o && rest b o g)
            tests
            (fun _ _ _ -> true))
  | Cond { b; _ } -> b

(* [test] as a closure of the cursor. *)
let at_cursor_test env = function
  | Is v -> fun _ -> v
  | Gates { mask; set = true } -> fun (c : cursor) -> c.wgates land mask <> 0
  | Gates { mask; set = false } -> fun (c : cursor) -> c.wgates land mask = 0
  | Intervals tests as t -> (
      match staged_cursor ~gate:(-1) ~size:env.size (Array.of_list tests) with
      | Some st -> st
      | None ->
          let f = test env t in
          fun c -> f c.wbuf c.wbase c.wgates)
  | Cond { c; _ } -> c

(* How two conditions join: [ta && tb], [ta || tb], or whether they agree or
   differ. *)
type join = Both | Either | Same | Differ

(* The condition [ta join tb], in both forms; [&&] and [||] test [tb] only
   where [ta] does not decide. *)
let join env op ta tb =
  let fa = test env ta and fb = test env tb in
  let ga = at_cursor_test env ta and gb = at_cursor_test env tb in
  match op with
  | Both ->
      Cond
        { b = (fun b o g -> fa b o g && fb b o g); c = (fun c -> ga c && gb c) }
  | Either ->
      Cond
        { b = (fun b o g -> fa b o g || fb b o g); c = (fun c -> ga c || gb c) }
  | Same ->
      Cond
        { b = (fun b o g -> fa b o g = fb b o g); c = (fun c -> ga c = gb c) }
  | Differ ->
      Cond
        { b = (fun b o g -> fa b o g <> fb b o g); c = (fun c -> ga c <> gb c) }

let negate env = function
  | Is b -> Is (not b)
  | Gates b -> Gates { b with set = not b.set }
  | t ->
      let f = test env t and g = at_cursor_test env t in
      Cond
        { b = (fun b o gates -> not (f b o gates)); c = (fun c -> not (g c)) }

let range v lo hi =
  match v with
  | Const n -> Is (n >= lo && n <= hi)
  | Lin { f; k = 0; a = 0; _ } -> Intervals [ (f, [| (lo, hi) |]) ]
  | v ->
      let f = fn v and g = at_cursor v in
      Cond
        {
          b =
            (fun b o _ ->
              let x = f b o in
              x >= lo && x <= hi);
          c =
            (fun c ->
              let x = g c in
              x >= lo && x <= hi);
        }

(* How two operands compare. *)
type order = Lt | Ge | Eq | Ne

let[@inline] ordered op (x : int) y =
  match op with Lt -> x < y | Ge -> x >= y | Eq -> x = y | Ne -> x <> y

(* Two fields read as words compare in a closure of the comparison, which
   tests no [op] when it runs. *)
let compare_words op q1 s1 m1 k1 a1 q2 s2 m2 k2 a2 =
  let[@inline] x b o = (word_value b o q1 s1 m1 lsl k1) + a1
  and[@inline] y b o = (word_value b o q2 s2 m2 lsl k2) + a2 in
  match op with
  | Lt ->
      Cond
        {
          b = (fun b o _ -> x b o < y b o);
          c = (fun c -> x c.wbuf c.wbase < y c.wbuf c.wbase);
        }
  | Ge ->
      Cond
        {
          b = (fun b o _ -> x b o >= y b o);
          c = (fun c -> x c.wbuf c.wbase >= y c.wbuf c.wbase);
        }
  | Eq ->
      Cond
        {
          b = (fun b o _ -> x b o = y b o);
          c = (fun c -> x c.wbuf c.wbase = y c.wbuf c.wbase);
        }
  | Ne ->
      Cond
        {
          b = (fun b o _ -> x b o <> y b o);
          c = (fun c -> x c.wbuf c.wbase <> y c.wbuf c.wbase);
        }

let compare op a b =
  match (a, b) with
  | ( Lin { w = Some { q = q1; s = s1; m = m1 }; k = k1; a = a1; _ },
      Lin { w = Some { q = q2; s = s2; m = m2 }; k = k2; a = a2; _ } ) ->
      compare_words op q1 s1 m1 k1 a1 q2 s2 m2 k2 a2
  | _ ->
      let fa = fn a and fb = fn b and ga = at_cursor a and gb = at_cursor b in
      Cond
        {
          b = (fun b o _ -> ordered op (fa b o) (fb b o));
          c = (fun c -> ordered op (ga c) (gb c));
        }

(* An expression [Expr_compiler] evaluates on 64 bits raises [Exit]: the record
   then has no walk. *)
let rec root env (e : int expr) : operand =
  if prefix_wide env.prefix e then raise Exit else int_expr env e

and int_expr env (e : int expr) : operand =
  let rec_ = int_expr env in
  match e with
  | Int n -> Const n
  | Ref (I, name) -> field env name
  | Sizeof t when env.sizeof ->
      Const (Option.value ~default:0 (field_wire_size t))
  | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos | Previous _ -> raise Exit
  | Add (a, Int k) -> add env (rec_ a) k
  | Sub (a, Int k) when k <> min_int -> add env (rec_ a) (-k)
  | Mul (a, Int k) -> mul env (rec_ a) k
  | Lsl (a, Int k) -> shift (rec_ a) k
  | Land (a, Int k) -> mask env (rec_ a) k
  | Lsr (a, Int k) ->
      let a = rec_ a in
      let fa = fn a and ga = at_cursor a in
      Fn { b = (fun b o -> fa b o lsr k); c = (fun c -> ga c lsr k) }
  | Add (a, b) -> sum env ~neg:false (rec_ a) (rec_ b) checked_add
  | Sub (a, b) -> sum env ~neg:true (rec_ a) (rec_ b) checked_sub
  | Mul (a, b) -> checked_binary env checked_mul (rec_ a) (rec_ b)
  | Div (a, b) -> checked_binary env checked_div (rec_ a) (rec_ b)
  | Mod (a, b) -> checked_binary env checked_mod (rec_ a) (rec_ b)
  | Land (a, b) -> binary ( land ) (rec_ a) (rec_ b)
  | Lor (a, b) -> binary ( lor ) (rec_ a) (rec_ b)
  | Lxor (a, b) -> binary ( lxor ) (rec_ a) (rec_ b)
  | Lnot a ->
      let a = rec_ a in
      let fa = fn a and ga = at_cursor a in
      Fn { b = (fun b o -> lnot (fa b o)); c = (fun c -> lnot (ga c)) }
  | Lsl (a, b) -> binary ( lsl ) (rec_ a) (rec_ b)
  | Lsr (a, b) -> binary ( lsr ) (rec_ a) (rec_ b)
  | Cast (w, a) -> (
      let a = rec_ a in
      match w with
      | `U8 -> land_ a 0xFF
      | `U16 -> land_ a 0xFFFF
      | `U32 -> land_ a UInt32.mask32
      | `U64 -> a)
  | If_then_else (b, t, e) ->
      (* An answer of a gate is not at hand here: [b] is evaluated. *)
      let fb, gb =
        let env' = { env with known = [] } in
        let t = bool_expr env' b in
        let fb = test env' t and gb = at_cursor_test env' t in
        if env'.checked then env.checked <- true;
        (fb, gb)
      and t = rec_ t
      and e = rec_ e in
      let ft = fn t and fe = fn e and gt = at_cursor t and ge = at_cursor e in
      Fn
        {
          b = (fun b o -> if fb b o 0 then ft b o else fe b o);
          c = (fun c -> if gb c then gt c else ge c);
        }

and as_int : type a. env -> a expr -> operand option =
 fun env e ->
  let go e = Some (root env e) in
  match e with
  | Int _ as e -> go e
  | Ref (I, _) as e -> go e
  | Param_ref _ as e -> go e
  | Sizeof _ as e -> go e
  | Sizeof_this as e -> go e
  | Field_pos as e -> go e
  | Add _ as e -> go e
  | Sub _ as e -> go e
  | Mul _ as e -> go e
  | Div _ as e -> go e
  | Mod _ as e -> go e
  | Land _ as e -> go e
  | Lor _ as e -> go e
  | Lxor _ as e -> go e
  | Lnot _ as e -> go e
  | Lsl _ as e -> go e
  | Lsr _ as e -> go e
  | Cast _ as e -> go e
  | If_then_else _ as e -> go e
  | _ -> None

and as_bool : type a. env -> a expr -> test option =
 fun env e ->
  let go e = Some (bool_expr env e) in
  match e with
  | Bool _ as e -> go e
  | Eq _ as e -> go e
  | Ne _ as e -> go e
  | Lt _ as e -> go e
  | Le _ as e -> go e
  | Gt _ as e -> go e
  | Ge _ as e -> go e
  | And _ as e -> go e
  | Or _ as e -> go e
  | Not _ as e -> go e
  | _ -> None

and int_operands : type a. env -> a expr -> a expr -> _ =
 fun env a b ->
  match (as_int env a, as_int env b) with
  | Some fa, Some fb -> (fa, fb)
  | _ -> raise Exit

and bool_expr env (e : bool expr) : test =
  match List.assq_opt e env.known with
  | Some i -> Gates { mask = 1 lsl i; set = true }
  | None -> bool_cases env e

and bools : type a. env -> a expr -> a expr -> same:bool -> test option =
 fun env a b ~same ->
  match (as_bool env a, as_bool env b) with
  | Some ta, Some tb -> Some (join env (if same then Same else Differ) ta tb)
  | _ -> None

and bool_cases env (e : bool expr) : test =
  let int a = root env a in
  match e with
  | Bool b -> Is b
  | Eq (a, Int k) -> range (int a) k k
  | Ne (a, Int k) -> negate env (range (int a) k k)
  | Lt (a, Int k) ->
      if k = min_int then Is false else range (int a) min_int (k - 1)
  | Le (a, Int k) -> range (int a) min_int k
  | Gt (a, Int k) ->
      if k = max_int then Is false else range (int a) (k + 1) max_int
  | Ge (a, Int k) -> range (int a) k max_int
  | Eq (a, b) -> (
      match bools env a b ~same:true with
      | Some t -> t
      | None ->
          let a, b = int_operands env a b in
          compare Eq a b)
  | Ne (a, b) -> (
      match bools env a b ~same:false with
      | Some t -> t
      | None ->
          let a, b = int_operands env a b in
          compare Ne a b)
  | Lt (a, b) ->
      let a, b = int_operands env a b in
      compare Lt a b
  | Le (a, b) ->
      let a, b = int_operands env a b in
      compare Ge b a
  | Gt (a, b) ->
      let a, b = int_operands env a b in
      compare Lt b a
  | Ge (a, b) ->
      let a, b = int_operands env a b in
      compare Ge a b
  | And (a, b) -> (
      match (bool_expr env a, bool_expr env b) with
      | Is false, _ -> Is false
      | Is true, t | t, Is true -> t
      | Intervals ta, Intervals tb
        when List.length ta + List.length tb <= max_tests ->
          Intervals (ta @ tb)
      | Gates { mask = m1; set = false }, Gates { mask = m2; set = false } ->
          Gates { mask = m1 lor m2; set = false }
      | ta, tb -> join env Both ta tb)
  | Or (a, b) -> (
      match (bool_expr env a, bool_expr env b) with
      | Is true, _ -> Is true
      | Is false, t | t, Is false -> t
      | Gates { mask = m1; set = true }, Gates { mask = m2; set = true } ->
          Gates { mask = m1 lor m2; set = true }
      | ta, tb -> join env Either ta tb)
  | Not a -> negate env (bool_expr env a)
  | Ref _ -> .

let env ?(sizeof = false) ?(known = []) ~size prefix =
  { prefix; size; sizeof; known; checked = false }

let size ~size prefix e = fn (root (env ~sizeof:true ~size prefix) e)

let size_cursor ~size prefix e =
  at_cursor (root (env ~sizeof:true ~size prefix) e)

(* A condition that raises leaves the record to the general path, whose check
   pass names its error at the field it constrains; a size that raises names
   its own, rebased to the record by [decode]. *)
let guard env f =
  if not env.checked then f
  else fun b o g ->
    match f b o g with
    | v -> v
    | exception exn when is_parse_error exn -> unwalked ()

let guard_cursor env f =
  if not env.checked then f
  else fun c ->
    match f c with
    | v -> v
    | exception exn when is_parse_error exn -> unwalked ()

let cond ~size prefix e =
  let env = env ~size prefix in
  let t = bool_expr env e in
  let f = guard env (test env t) in
  (guard_cursor env (at_cursor_test env t), fun b o -> f b o 0)

let cond_at prefix e =
  ignore (cond ~size:0 prefix e : (cursor -> bool) * (bytes -> int -> bool));
  fun ~size -> cond ~size prefix e

(* The gates a record has evaluated so far, each the bit of [wgates] that holds
   its answer, while there are bits. *)
type gates = (bool expr * int) list

let no_gates = []

let gate ~size ~gates prefix e =
  let compile known =
    let env = env ~sizeof:true ~known ~size prefix in
    let g = bool_expr env e in
    (g, guard env (test env g), guard_cursor env (at_cursor_test env g))
  in
  let g, t, tc = compile gates in
  let i = List.length gates in
  let on_cursor ~gate =
    match g with
    | Intervals tests -> staged_cursor ~gate ~size (Array.of_list tests)
    | _ -> None
  in
  (* The check of a gate in a walk that keeps no answers evaluates it. *)
  let check =
    let t =
      if gates = [] then t
      else
        let _, t, _ = compile [] in
        t
    in
    fun b o -> t b o 0
  in
  if List.memq e (List.map fst gates) || i >= Sys.int_size - 1 then
    (tc, check, gates)
  else
    let b = bit i in
    ( (match (on_cursor ~gate:i, g) with
      | Some st, _ -> st
      | None, Gates { mask; set } ->
          fun c -> answer c b (c.wgates land mask <> 0 = set)
      | None, _ -> fun c -> answer c b (tc c)),
      check,
      (e, i) :: gates )

(* {1 Fields the cursor moves over}

   Each starts where the cursor is ([wpos]) and leaves it where the field
   ends, after the checks the layout pass makes of the same field. Each is a
   walk in its modes: [wvalue] reads the field, [wnames] names its errors, and
   [wskip] makes the same checks with no cursor, from where the field starts
   to where it ends, building nothing. *)

type _ span = Slice_span : Slice.t span | String_span : string span

(* A size in its two forms: of the cursor, for the walks that read, and of
   the buffer and the record's offset, for [wskip]. *)
type sized = { at : cursor -> int; of_bytes : bytes -> int -> int }

let sized ~size:frame prefix e =
  {
    at = size_cursor ~size:frame prefix e;
    of_bytes = size ~size:frame prefix e;
  }

(* A walk that does not accept a record stops at the first check that fails.
   Only the [wnames] walk, which finds the error of a record the others
   refused, builds that error ([errors]); the others raise [Unwalked], out of
   line, so the walk that accepts pays for neither. *)

(* The span of [sz] bytes at [first], which does not fit before [stop]. *)
let[@inline never] overrun stop ~first ~sz =
  Codec_leaf.check_span_bounds stop ~first ~sz;
  unwalked ()

(* The region of [expected] bytes at [at] its sub-codec did not fill as it
   must, having taken [got]. *)
let[@inline never] misfit ~at ~expected ~got = raise_eof ~at ~expected ~got

(* A byte span of [size] bytes, which must fit before [wend]. *)
let[@inline] bound ~errors size c =
  let cur = c.wpos and sz = size.at c in
  if sz < 0 || cur > Input_end.to_int c.wend - sz then
    if errors then overrun c.wend ~first:cur ~sz else unwalked ();
  c.wpos <- cur + sz;
  sz

(* The end of a span of [sz] bytes at [pos], which must fit before [stop]. *)
let[@inline] skip_span sz pos stop =
  if sz < 0 || pos > Input_end.to_int stop - sz then unwalked ();
  pos + sz

let[@inline] span_value (type a) ~errors (kind : a span) size c : a =
  let cur = c.wpos in
  let sz = bound ~errors size c in
  match kind with
  | Slice_span ->
      if sz = 0 then Slice.eod else Slice.make c.wbuf ~first:cur ~length:sz
  | String_span -> Bytes.sub_string c.wbuf cur sz

let span kind size : _ Types.walk =
  {
    wvalue = (fun c -> span_value ~errors:false kind size c);
    wskip =
      (fun buf base pos stop -> skip_span (size.of_bytes buf base) pos stop);
    wnames = (fun c -> span_value ~errors:true kind size c);
  }

let with_name name (e : parse_error) =
  raise_parse_error { e with field = name :: e.field }

(* [run], naming the errors under it with [name] as the check pass does. Only
   the [wnames] walks call it, so the walk that accepts sets up no handler. *)
let named name run =
  match name with
  | None -> run
  | Some name -> (
      fun c ->
        try run c
        with exn when is_parse_error exn ->
          with_name name (parse_error_of exn))

(* A sub-codec in a region of [size] bytes, checked against the region's end,
   which it must reach unless [at_most]; the cursor goes on at the region's
   end. *)
let[@inline] inside ~errors ~at_most size c run =
  let cur = c.wpos and sz = size.at c and stop = c.wend in
  let base = c.wbase and gates = c.wgates in
  if sz < 0 || cur > Input_end.to_int stop - sz then
    if errors then overrun stop ~first:cur ~sz else unwalked ();
  c.wend <- Input_end.narrow stop (cur + sz);
  let v = run c in
  let n = c.wpos - cur in
  if n > sz || ((not at_most) && n <> sz) then
    if errors then misfit ~at:(cur + min n sz) ~expected:sz ~got:n
    else unwalked ();
  c.wbase <- base;
  c.wgates <- gates;
  c.wend <- stop;
  c.wpos <- cur + sz;
  v

(* [inside] with no cursor: the end of the region of [sz] bytes at [pos], whose
   sub-codec [skip] checks. *)
let[@inline] skip_inside ~at_most sz buf pos stop skip =
  if sz < 0 || pos > Input_end.to_int stop - sz then unwalked ();
  let n = skip buf pos pos (Input_end.narrow stop (pos + sz)) - pos in
  if n > sz || ((not at_most) && n <> sz) then unwalked ();
  pos + sz

let region ~at_most ~name size (sub : 'a Types.walk) : 'a Types.walk =
  {
    wvalue = (fun c -> inside ~errors:false ~at_most size c sub.wvalue);
    wskip =
      (fun buf base pos stop ->
        skip_inside ~at_most (size.of_bytes buf base) buf pos stop sub.wskip);
    wnames =
      named name (fun c -> inside ~errors:true ~at_most size c sub.wnames);
  }

(* A sub-codec measuring itself. *)
let[@inline] keep c run =
  let base = c.wbase and gates = c.wgates in
  let v = run c in
  c.wbase <- base;
  c.wgates <- gates;
  v

let sub ~name (sub : 'a Types.walk) : 'a Types.walk =
  {
    wvalue = (fun c -> keep c sub.wvalue);
    (* A record's [wskip] starts the record at [pos]. *)
    wskip = sub.wskip;
    wnames = named name (fun c -> keep c sub.wnames);
  }

(* The same fields present when [present] holds, each one closure with its
   gate; an absent one takes no bytes. [check] is [present] for [wskip], which
   keeps no answers of gates. *)
let gated_span present check kind size : _ option Types.walk =
  {
    wvalue =
      (fun c ->
        if present c then Some (span_value ~errors:false kind size c) else None);
    wskip =
      (fun buf base pos stop ->
        if check buf base then skip_span (size.of_bytes buf base) pos stop
        else pos);
    wnames =
      (fun c ->
        if present c then Some (span_value ~errors:true kind size c) else None);
  }

let gated_region present check ~at_most ~name size (sub : 'a Types.walk) :
    'a option Types.walk =
  {
    wvalue =
      (fun c ->
        if present c then Some (inside ~errors:false ~at_most size c sub.wvalue)
        else None);
    wskip =
      (fun buf base pos stop ->
        if check buf base then
          skip_inside ~at_most (size.of_bytes buf base) buf pos stop sub.wskip
        else pos);
    wnames =
      named name (fun c ->
          if present c then
            Some (inside ~errors:true ~at_most size c sub.wnames)
          else None);
  }

let gated_sub present check ~name (sub : 'a Types.walk) : 'a option Types.walk =
  {
    wvalue = (fun c -> if present c then Some (keep c sub.wvalue) else None);
    wskip =
      (fun buf base pos stop ->
        if check buf base then sub.wskip buf base pos stop else pos);
    wnames =
      named name (fun c -> if present c then Some (keep c sub.wnames) else None);
  }

(* The bytes a field takes under its gate [check]: none when it is absent. *)
let gated_moves check size =
  Moves (fun buf base -> if check buf base then size.of_bytes buf base else 0)

(* A field the cursor moves over: a byte span, a sub-codec in a region, or one
   measuring itself, each with a walk of its own. *)
let moving : type a.
    name:string option ->
    frame:int ->
    (string * packed_scalar) list ->
    a typ ->
    a Types.walk * walk_move =
 fun ~name ~frame prefix typ ->
  let size = sized ~size:frame prefix in
  let moves e = Moves (size e).of_bytes in
  match typ with
  | Byte_slice { size = e } -> (span Slice_span (size e), moves e)
  | Byte_array { size = e } -> (span String_span (size e), moves e)
  | Single_elem { size = e; elem = Codec { codec_walk = Some w; _ }; at_most }
    ->
      (region ~at_most ~name (size e) w, moves e)
  | Codec { codec_walk = Some w; _ } ->
      let w = sub ~name w in
      (w, Walks w.wskip)
  | _ -> raise Exit

(* [moving] under the gate [present], in the closures of the field. *)
let gated_moving : type a.
    name:string option ->
    frame:int ->
    (string * packed_scalar) list ->
    (cursor -> bool) ->
    (bytes -> int -> bool) ->
    a typ ->
    a option Types.walk * walk_move =
 fun ~name ~frame prefix present check typ ->
  let size = sized ~size:frame prefix in
  let moves e = gated_moves check (size e) in
  match typ with
  | Byte_slice { size = e } ->
      (gated_span present check Slice_span (size e), moves e)
  | Byte_array { size = e } ->
      (gated_span present check String_span (size e), moves e)
  | Single_elem { size = e; elem = Codec { codec_walk = Some w; _ }; at_most }
    ->
      (gated_region present check ~at_most ~name (size e) w, moves e)
  | Codec { codec_walk = Some w; _ } ->
      let w = gated_sub present check ~name w in
      (w, Walks w.wskip)
  | _ -> raise Exit

(* A sub-codec at offset [off] of the record, in a region of [size] bytes when
   [size >= 0], which it must not pass, nor fall short of unless [at_most]:
   the cursor stays where it was. *)
let fixed_sub ?(at_most = true) ?(size = -1) ~name off (sub : 'a Types.walk) :
    'a Types.walk =
  let[@inline] fits n =
    if size >= 0 && (n > size || ((not at_most) && n <> size)) then unwalked ()
  in
  let[@inline] at c run =
    let base = c.wbase and pos = c.wpos and stop = c.wend in
    let gates = c.wgates in
    let cur = base + off in
    c.wpos <- cur;
    if size >= 0 then c.wend <- Input_end.narrow stop (cur + size);
    let v = run c in
    fits (c.wpos - cur);
    c.wbase <- base;
    c.wgates <- gates;
    c.wend <- stop;
    c.wpos <- pos;
    v
  in
  {
    wvalue = (fun c -> at c sub.wvalue);
    wskip =
      (fun buf base pos stop ->
        let cur = base + off in
        let stop =
          if size >= 0 then Input_end.narrow stop (cur + size) else stop
        in
        fits (sub.wskip buf cur cur stop - cur);
        pos);
    wnames = named name (fun c -> at c sub.wnames);
  }

(* {1 The record}

   A field at a fixed offset of the record reads in place, the frame having
   been checked; any other the cursor moves over. *)

let scalar : type a. a scalar -> cursor -> a = function
  | Byte o -> fun c -> UInt8.unsafe_get c.wbuf (c.wbase + o)
  | U16le o -> fun c -> UInt16.unsafe_le c.wbuf (c.wbase + o)
  | U16be o -> fun c -> UInt16.unsafe_be c.wbuf (c.wbase + o)
  | U32le o -> fun c -> UInt32.unsafe_le c.wbuf (c.wbase + o)
  | U32be o -> fun c -> UInt32.unsafe_be c.wbuf (c.wbase + o)
  | Sbyte o -> fun c -> SInt8.unsafe_get c.wbuf (c.wbase + o)
  | I16le o -> fun c -> SInt16.unsafe_le c.wbuf (c.wbase + o)
  | I16be o -> fun c -> SInt16.unsafe_be c.wbuf (c.wbase + o)
  | I32le o -> fun c -> SInt32.unsafe_le c.wbuf (c.wbase + o)
  | I32be o -> fun c -> SInt32.unsafe_be c.wbuf (c.wbase + o)
  | Bits8 { off; shift; mask } ->
      fun c -> (Unchecked.u8 c.wbuf (c.wbase + off) lsr shift) land mask
  | Bits16le { off; shift; mask } ->
      fun c -> (Unchecked.u16le c.wbuf (c.wbase + off) lsr shift) land mask
  | Bits16be { off; shift; mask } ->
      fun c -> (Unchecked.u16be c.wbuf (c.wbase + off) lsr shift) land mask

let read : type a. names:bool -> a walk_read -> cursor -> a =
 fun ~names -> function
  | Scalar s -> scalar s
  | String (off, n) -> fun c -> Bytes.sub_string c.wbuf (c.wbase + off) n
  | Slice (_, 0) -> fun _ -> Slice.eod
  | Slice (off, n) ->
      fun c -> Slice.make c.wbuf ~first:(c.wbase + off) ~length:n
  | Walk w -> if names then w.wnames else w.wvalue

type (_, _) readers =
  | Nil : ('r, 'r) readers
  | Cons :
      (cursor -> 'a) * ('rest, 'result) readers
      -> ('a -> 'rest, 'result) readers

let readers : type full result.
    names:bool -> (full, result) walk_readers -> (full, result) readers =
 fun ~names readers ->
  let rec go : type mid.
      (full, mid) walk_readers ->
      (mid, result) readers ->
      (full, result) readers =
   fun readers acc ->
    match readers with
    | WNil -> acc
    | WSnoc (rest, r) -> go rest (Cons (read ~names r, acc))
  in
  go readers Nil

(* The application of [f] to the fields the readers read, in field order:
   one closure per arity, which makes a direct call per field and one
   saturated call of [f]. [None] past 32 fields. One row per arity; the
   formatter would staircase the nested [Cons] patterns. *)
let stage : type mid result.
    mid -> (mid, result) readers -> (cursor -> result) option =
 fun f readers ->
  match readers with
  | Nil -> Some (fun _ -> f)
  | Cons (r1, Nil) ->
      Some (fun c -> let v1 = r1 c in f v1)
  | Cons (r1, Cons (r2, Nil)) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in f v1 v2)
  | Cons (r1, Cons (r2, Cons (r3, Nil))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in f v1 v2 v3)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Nil)))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in f v1 v2 v3 v4)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Nil))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in f v1 v2 v3 v4 v5)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Nil)))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in f v1 v2 v3 v4 v5 v6)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Nil))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in f v1 v2 v3 v4 v5 v6 v7)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Nil)))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in f v1 v2 v3 v4 v5 v6 v7 v8)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Nil))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Nil)))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Nil))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Nil)))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Nil))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Nil)))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Nil))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Nil)))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Nil))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Nil)))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Nil))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Nil)))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Nil))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Nil)))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Nil))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Nil)))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Nil))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Nil)))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Nil))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Cons (r28, Nil)))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in let v28 = r28 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27 v28)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Cons (r28, Cons (r29, Nil))))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in let v28 = r28 c in let v29 = r29 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27 v28 v29)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Cons (r28, Cons (r29, Cons (r30, Nil)))))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in let v28 = r28 c in let v29 = r29 c in let v30 = r30 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27 v28 v29 v30)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Cons (r28, Cons (r29, Cons (r30, Cons (r31, Nil))))))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in let v28 = r28 c in let v29 = r29 c in let v30 = r30 c in let v31 = r31 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27 v28 v29 v30 v31)
  | Cons (r1, Cons (r2, Cons (r3, Cons (r4, Cons (r5, Cons (r6, Cons (r7, Cons (r8, Cons (r9, Cons (r10, Cons (r11, Cons (r12, Cons (r13, Cons (r14, Cons (r15, Cons (r16, Cons (r17, Cons (r18, Cons (r19, Cons (r20, Cons (r21, Cons (r22, Cons (r23, Cons (r24, Cons (r25, Cons (r26, Cons (r27, Cons (r28, Cons (r29, Cons (r30, Cons (r31, Cons (r32, Nil)))))))))))))))))))))))))))))))) ->
      Some (fun c -> let v1 = r1 c in let v2 = r2 c in let v3 = r3 c in let v4 = r4 c in let v5 = r5 c in let v6 = r6 c in let v7 = r7 c in let v8 = r8 c in let v9 = r9 c in let v10 = r10 c in let v11 = r11 c in let v12 = r12 c in let v13 = r13 c in let v14 = r14 c in let v15 = r15 c in let v16 = r16 c in let v17 = r17 c in let v18 = r18 c in let v19 = r19 c in let v20 = r20 c in let v21 = r21 c in let v22 = r22 c in let v23 = r23 c in let v24 = r24 c in let v25 = r25 c in let v26 = r26 c in let v27 = r27 c in let v28 = r28 c in let v29 = r29 c in let v30 = r30 c in let v31 = r31 c in let v32 = r32 c in f v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 v16 v17 v18 v19 v20 v21 v22 v23 v24 v25 v26 v27 v28 v29 v30 v31 v32)
  | _ -> None
[@@ocamlformat "disable"]

(* {1 The walk of a record}

   The frame, then the checks of the fixed-offset fields, then the [where]
   clause, which reads only those, then each field read in order: in place, or
   by moving the cursor over it, which checks it as the layout pass would. So
   the walk accepts what the layout pass and the check pass it leaves accept,
   and reads each field where the read pass would, with each size and gate
   evaluated once. A sub-codec's walk builds its record before the walk of the
   record around it has finished checking: a constructor can see a record the
   walk then rejects.

   A [wnames] walk that does not accept raises the error the check pass
   raises, in the same order: the frame against the input the record is
   given, then its fields in order, which all fixed-offset ones precede, with
   its [where] clause after the last field it reads. The frame, a span, a
   region and the [where] clause raise their own; a check of a fixed-offset
   field that fails leaves the error to the record's check pass ([fail]),
   which finds the first check to fail, and a condition that raises leaves the
   record to the general path. *)

(* The error of the record at [base], which the walk did not accept, from its
   check pass; [Unwalked] if that pass accepts it. *)
let[@inline never] settle fail c base =
  fail c.wend c.wbuf base;
  unwalked ()

(* The record at [base] does not fit before [stop]: [unfit] raises its
   error. *)
let[@inline never] unframed unfit c base =
  unfit c.wend c.wbuf base;
  unwalked ()

(* The [where] clause of a frame of [size] bytes, then the fields [body] walks.
   The clause reads only fixed-offset fields, whose checks the walk has made,
   and 3D checks it with the last of them, before any field [body] moves the
   cursor over. *)
let with_where ~errors ~size where body =
  match where with
  | None -> body
  | Some f ->
      let where = f ~size in
      fun c ->
        if not (fst where c) then
          if errors then raise_constraint ~at:c.wbase ~which:Where ()
          else unwalked ();
        body c

(* The conditions of [checks], compiled for a frame of [size] bytes, as one
   test. *)
let conditions ~size checks =
  match
    List.filter_map
      (function Holds f -> Some (f ~size) | Within _ -> None)
      checks
  with
  | [] -> None
  | [ f ] -> Some f
  | fs ->
      Some
        ( (fun c -> List.for_all (fun (f, _) -> f c) fs),
          fun b o -> List.for_all (fun (_, f) -> f b o) fs )

(* The walk tests the fixed-offset fields in the form the check pass picks:
   one word test, the staged word tests, or the scan of the flat tests. The
   frame check comes first, so the unchecked reads stay in the record. *)
let record_walk ~errors ~min_size ~start ~fail ~unfit ~where checks body =
  let within =
    Array.of_list
      (List.filter_map
         (function Within (s, set) -> Some (s, set) | Holds _ -> None)
         checks)
  and holds = conditions ~size:min_size checks
  and body = with_where ~errors ~size:min_size where body in
  let[@inline] refuse c base =
    if errors then settle fail c base else unwalked ()
  in
  let[@inline] frame c =
    let base = c.wpos and stop = c.wend in
    if base < 0 || base > Input_end.to_int stop - min_size then
      if errors then unframed unfit c base else unwalked ();
    base
  in
  let[@inline] rest c base =
    c.wbase <- base;
    (match holds with Some (f, _) when not (f c) -> refuse c base | _ -> ());
    c.wpos <- base + start;
    body c
  in
  match Codec_intervals.single ~size:min_size within with
  | Some (q, l, r, m, lo, hi) ->
      fun c ->
        let base = frame c in
        if not (Codec_intervals.within c.wbuf base q l r m lo hi) then
          refuse c base;
        rest c base
  | None when within = [||] ->
      fun c ->
        let base = frame c in
        rest c base
  | None -> (
      match Codec_intervals.word_tests ~size:min_size within with
      | Some [ (_, q, s, m, lo, n) ] ->
          fun c ->
            let base = frame c in
            if
              not
                (Codec_intervals.holds
                   (Codec_words.load c.wbuf base q)
                   s m lo n)
            then refuse c base;
            rest c base
      | _ -> (
          match staged_cursor ~gate:(-1) ~size:min_size within with
          | Some test ->
              fun c ->
                let base = frame c in
                c.wbase <- base;
                if not (test c) then refuse c base;
                rest c base
          | None ->
              let flat, tables = Codec_intervals.flatten_intervals within in
              let n = Array.length flat in
              fun c ->
                let base = frame c in
                if
                  Codec_intervals.scan_intervals flat tables c.wbuf base n 0
                  >= 0
                then refuse c base;
                rest c base))

(* [record_walk ~errors:false] with no cursor: where the record at [pos]
   ends, the bytes stopping at [stop], its fields checked by [body] from its
   start. *)
let record_skip ~min_size ~start ~where checks body =
  let within =
    Array.of_list
      (List.filter_map
         (function Within (s, set) -> Some (s, set) | Holds _ -> None)
         checks)
  and holds = conditions ~size:min_size checks
  and where = Option.map (fun f -> f ~size:min_size) where in
  let[@inline] rest buf base stop =
    (match holds with
    | Some (_, f) when not (f buf base) -> unwalked ()
    | _ -> ());
    (match where with
    | Some (_, f) when not (f buf base) -> unwalked ()
    | _ -> ());
    body buf base (base + start) stop
  in
  let[@inline] frame base stop =
    if base < 0 || base > Input_end.to_int stop - min_size then unwalked ()
  in
  match Codec_intervals.single ~size:min_size within with
  | Some (q, l, r, m, lo, hi) ->
      fun buf _ base stop ->
        frame base stop;
        if not (Codec_intervals.within buf base q l r m lo hi) then unwalked ();
        rest buf base stop
  | None when within = [||] ->
      fun buf _ base stop ->
        frame base stop;
        rest buf base stop
  | None -> (
      match staged ~size:min_size within with
      | Some test ->
          fun buf _ base stop ->
            frame base stop;
            if not (test buf base 0) then unwalked ();
            rest buf base stop
      | None ->
          let flat, tables = Codec_intervals.flatten_intervals within in
          let n = Array.length flat in
          fun buf _ base stop ->
            frame base stop;
            if Codec_intervals.scan_intervals flat tables buf base n 0 >= 0 then
              unwalked ();
            rest buf base stop)

(* The checks of [steps] in order, each from where the one before ends. *)
let rec chain = function
  | [] -> fun _ _ pos _ -> pos
  | [ a ] -> a
  | [ a; b ] -> fun buf base pos stop -> b buf base (a buf base pos stop) stop
  | a :: b :: rest ->
      let rest = chain rest in
      fun buf base pos stop ->
        rest buf base (b buf base (a buf base pos stop) stop) stop

let skips places = chain (List.filter_map (fun p -> p.pskip) places)

(* The offset [o], not negative, moved by a size [s] a check has passed: a
   negative one, which the bytes give when they changed since, refuses the
   place, and a sum past [max_int] is [max_int], past any buffer. *)
let[@inline] moved o s =
  if s < 0 then unwalked ()
  else
    let o = o + s in
    if o < 0 then max_int else o

(* The offset after the fields that take [sizes] bytes, from [o]: a closed
   form, one closure. *)
let rec advance = function
  | [] -> fun _ _ o -> o
  | [ f ] -> fun b base o -> moved o (f b base)
  | [ f; g ] -> fun b base o -> moved (moved o (f b base)) (g b base)
  | f :: g :: rest ->
      let rest = advance rest in
      fun b base o -> rest b base (moved (moved o (f b base)) (g b base))

(* Where each field the walk moves over, or a gate guards, starts in the record
   at [base]: past the fields before it, then its gate. The record's checks
   have passed, so a span or a region is passed by its size, with no test of
   its bounds, and only a sub-codec that measures itself is walked; [enter]
   tests that the place's frame lies in the buffer. *)
let place ~start before gate =
  let moves =
    List.filter
      (fun p -> match p.pmove with Stays -> false | Moves _ | Walks _ -> true)
      before
    |> List.map (fun p -> p.pmove)
  in
  let sizes =
    List.filter_map
      (function Moves f -> Some f | Stays | Walks _ -> None)
      moves
  in
  if List.length sizes = List.length moves then
    match (sizes, gate) with
    | [], None -> fun _ base -> base + start
    | [], Some gate -> fun b base -> if gate b base then base + start else -1
    | [ f ], None -> fun b base -> moved (base + start) (f b base)
    | [ f ], Some gate ->
        fun b base ->
          let o = moved (base + start) (f b base) in
          if gate b base then o else -1
    | [ f; g ], Some gate ->
        fun b base ->
          let o = moved (moved (base + start) (f b base)) (g b base) in
          if gate b base then o else -1
    | sizes, None ->
        let adv = advance sizes in
        fun b base -> adv b base (base + start)
    | sizes, Some gate ->
        let adv = advance sizes in
        fun b base ->
          let o = adv b base (base + start) in
          if gate b base then o else -1
  else
    let walk =
      chain
        (List.map
           (function
             | Moves f -> fun b base pos _ -> moved pos (f b base)
             | Walks w -> w
             | Stays -> fun _ _ pos _ -> pos)
           moves)
    in
    let gate = Option.value gate ~default:(fun _ _ -> true) in
    fun b base ->
      let o = walk b base (base + start) (Input_end.of_bytes b) in
      if gate b base then o else -1

let places ~start places =
  let rec go before acc = function
    | [] -> List.rev acc
    | p :: rest ->
        let acc =
          match (p.pskip, p.pgate) with
          | None, None -> acc
          | _ -> (p.pname, place ~start (List.rev before) p.pgate) :: acc
        in
        go (p :: before) acc rest
  in
  go [] [] places

(* The walk of a sealed record without parameters, while every field has one
   and its [where] clause reads only fixed-offset fields. *)
let record ~n_params ~min_size ~prefix ~where ~fail ~unfit make = function
  | Some w when n_params = 0 -> (
      match Option.map (cond_at prefix) where with
      | exception Exit -> None
      | where -> (
          let start = Option.value ~default:min_size w.wstart in
          let checks = List.rev w.wchecks_rev in
          let fields = List.rev w.wplaces_rev in
          let walk ~errors body =
            record_walk ~errors ~min_size ~start ~fail ~unfit ~where checks body
          in
          let skip =
            record_skip ~min_size ~start ~where checks (skips fields)
          in
          match
            ( stage make (readers ~names:false w.wreaders),
              stage make (readers ~names:true w.wreaders) )
          with
          | Some value, Some names ->
              Some
                ( {
                    wvalue = walk ~errors:false value;
                    wskip = skip;
                    wnames = walk ~errors:true names;
                  },
                  places ~start fields )
          | _ -> None))
  | Some _ | None -> None

let[@inline] cursor buf off wend =
  { wbuf = buf; wbase = off; wpos = off; wend; wgates = 0 }

(* The error of a walk that failed, from the same walk naming its fields. A size
   that does not evaluate is reported at the record it sizes, the one the
   cursor is in, as the check pass reports it. *)
let named_error walk general buf off =
  let c = cursor buf off (Input_end.of_bytes buf) in
  match walk.wnames c with
  | v -> v
  | exception Types.Unwalked -> general buf off
  | exception exn when is_parse_error exn -> (
      match parse_error_of exn with
      | { kind = Value_out_of_range _ | Zero_divisor; at = 0; _ } as e ->
          raise_parse_error { e with at = c.wbase }
      | _ -> raise exn)

(* A decode through [walk], or [general] when the walk can neither accept nor
   name an error. *)
let decode walk general buf off =
  match walk.wvalue (cursor buf off (Input_end.of_bytes buf)) with
  | v -> v
  | exception Types.Unwalked -> named_error walk general buf off
  | exception exn when is_parse_error exn -> named_error walk general buf off

(* The error of a record [walk] refuses, raised as [decode] raises it. *)
let error walk general buf off =
  match
    named_error walk
      (fun buf off ->
        general buf off;
        unwalked ())
      buf off
  with
  | _ -> ()
  | exception Types.Unwalked -> ()

(* Where the record at [off] ends when [walk] accepts it, the bytes stopping
   at [wend], else [-1]. *)
let end_of walk buf off wend =
  match walk.wskip buf off off wend with
  | e -> e
  | exception Types.Unwalked -> -1
  | exception exn when Types.is_parse_error exn -> -1

let accepts walk buf off wend = end_of walk buf off wend >= 0
