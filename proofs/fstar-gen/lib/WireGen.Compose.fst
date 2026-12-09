module WireGen.Compose

(* Written once: a reading proved one 3D struct at a time. A reading with
   optional fields has a function for each, its node, and a lemma that the
   node is the parser 3d.exe writes for the field's struct. A node's proof
   unfolds the definitions of 3d.exe's module but those of the structs of
   the optional fields inside it, [folded], which their own lemmas read: no
   proof unfolds the parser of the whole record. *)

module T = FStar.Tactics
module R = FStar.Stubs.Reflection.V2.Builtins
module F = FStar.Reflection.V2.Formula
module Seq = FStar.Seq
module LP = LowParse.Spec.Base
module LPC = LowParse.Spec.Combinators
module LPI = LowParse.Spec.Int
module EP = EverParse3d.Prelude
module U8 = FStar.UInt8
module U16 = FStar.UInt16
module U32 = FStar.UInt32
open FStar.List.Tot
open WireGen.Lib

(* The bytes of a window of a window are bytes of the buffer, and so is a
   value read in a window: a node reads at positions of the buffer, where
   its parser reads the bytes its record hands it. *)
let slice_in (s:bytes) (a b c d:nat)
  : Lemma (requires a <= b /\ b <= Seq.length s /\ c <= d /\ d <= b - a)
          (ensures Seq.slice (Seq.slice s a b) c d == Seq.slice s (a + c) (a + d))
          [SMTPat (Seq.slice (Seq.slice s a b) c d)]
  = Seq.slice_slice s a b c d

let rec be_in (s:bytes) (a b o w:nat)
  : Lemma (requires a <= b /\ b <= Seq.length s /\ o + w <= b - a)
          (ensures be (Seq.slice s a b) o w == be s (a + o) w)
          (decreases w)
          [SMTPat (be (Seq.slice s a b) o w)]
  = if w = 0 then () else be_in s a b o (w - 1)

let rec le_in (s:bytes) (a b o w:nat)
  : Lemma (requires a <= b /\ b <= Seq.length s /\ o + w <= b - a)
          (ensures le (Seq.slice s a b) o w == le s (a + o) w)
          (decreases w)
          [SMTPat (le (Seq.slice s a b) o w)]
  = if w = 0 then () else le_in s a b (o + 1) (w - 1)

(* The definitions of the module [m] 3d.exe writes, but [folded]. *)
let own (m:string) (folded:list string) : T.Tac (list string) =
  let names =
    map (fun fv -> R.implode_qn (R.inspect_fv fv))
      (R.defs_in_module (T.top_env ()) (R.explode_qn m))
  in
  if Nil? names then T.fail ("WireGen.Compose: no definition of " ^ m);
  filter (fun n -> not (mem n folded)) names

(* The steps that write out the type of the value a 3D parser builds. *)
let types : list string = [
  `%EverParse3d.Interpreter.as_type;
  `%EverParse3d.Interpreter.dtyp_as_type;
  `%EverParse3d.Interpreter.itype_as_type;
  `%EverParse3d.Interpreter.type_of_binding;
  `%EverParse3d.Interpreter.mk_dtyp_app;
  `%EverParse3d.Interpreter.coerce;
]

(* The type [t] of the value of a struct of [m], written out but for
   Prelude's types and the types of the structs [folded], [names] the
   definitions [t] goes through. *)
let node_type (m:string) (folded:list string) (names:list string) (t:T.term)
  : T.Tac unit =
  let own = own m folded in
  T.exact (T.norm_term [delta_only (types @ own @ names); zeta; iota; primops] t)

(* That a struct's type is the one [node_type] wrote, [names] its
   definitions. *)
let same_type (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  T.norm [delta_only (types @ own @ names); zeta; iota; primops];
  T.or_else T.trefl T.smt

(* For a node's lemma: the parser of its struct against its function,
   [names], then Z3 with the equations of WireGen.Lib and the lemmas of the
   nodes inside it. *)
let unfold_node (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  T.norm [delta_only (WireGen.Tac.interp @ own @ names); zeta_full; iota; primops];
  T.smt ()

(* {3 A node's lemma, a combinator at a time}

   [at p s pos lim none some]: where the bytes of [s] from [pos] to [lim]
   are a window of [s], [none] holds if [p] fails on them, and [some v q]
   if it reads [v] and stops at the position [q] of [s]. A node's lemma is
   [at] of its struct's parser, [none] and [some] what its function answers.
   Each lemma below states [at] of one combinator from [at] of what it is
   made of, so that [peel] proves a node's lemma by applying them, by name,
   one combinator at a time, and Z3 sees one test of the reading per query,
   never the parser. *)
let at (#t:Type) (p:LP.bare_parser t) (s:bytes) (pos lim:int) (none:prop)
    (some:t -> int -> prop) : prop =
  0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
  (match p (Seq.slice s pos lim) with
   | None -> none
   | Some (v, c) -> some v (pos + c))

let dtuple2_step (#k1:LP.parser_kind) (#t1:Type) (p1:LP.parser k1 t1)
    (#k2:LP.parser_kind) (#t2:t1 -> Type) (p2:(x:t1 -> LP.parser k2 (t2 x)))
    (s:bytes) (pos lim:int) (none:prop) (some:dtuple2 t1 t2 -> int -> prop)
  : Lemma
    (requires at p1 s pos lim none (fun x1 q1 ->
       at (p2 x1) s q1 lim none (fun x2 q2 -> some (| x1, x2 |) q2)))
    (ensures at (LPC.parse_dtuple2 p1 p2) s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      let b = Seq.slice s pos lim in
      LPC.parse_dtuple2_eq p1 p2 b;
      match LP.parse p1 b with
      | None -> ()
      | Some (_, c1) -> Seq.slice_slice s pos lim c1 (lim - pos)
    end

let nondep_step (#k1:LP.parser_kind) (#t1:Type) (p1:LP.parser k1 t1)
    (#k2:LP.parser_kind) (#t2:Type) (p2:LP.parser k2 t2)
    (s:bytes) (pos lim:int) (none:prop) (some:(t1 & t2) -> int -> prop)
  : Lemma
    (requires at p1 s pos lim none (fun x1 q1 ->
       at p2 s q1 lim none (fun x2 q2 -> some (x1, x2) q2)))
    (ensures at (LPC.nondep_then p1 p2) s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      let b = Seq.slice s pos lim in
      LPC.nondep_then_eq p1 p2 b;
      match LP.parse p1 b with
      | None -> ()
      | Some (_, c1) -> Seq.slice_slice s pos lim c1 (lim - pos)
    end

(* A refinement, at the type 3d.exe gives it. The value is a variable of
   the refined type in the goals left, so that no term of the parser that
   depends on it needs the refinement shown again. *)
let filter_step (#k:LP.parser_kind) (#t:Type) (p:LP.parser k t) (f:t -> bool)
    (s:bytes) (pos lim:int) (none:prop) (some:EP.refine t f -> int -> prop)
  : Lemma
    (requires at p s pos lim none (fun x q ->
       (f x ==> (forall (y:EP.refine t f). y == x ==> some y q)) /\
       (~(f x) ==> none)))
    (ensures at (LPC.parse_filter p f <: LP.bare_parser (EP.refine t f))
               s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then
      LPC.parse_filter_eq p f (Seq.slice s pos lim)

(* A word: its value a variable in the goals left, equal to the bytes it
   reads. *)
let u8_step (s:bytes) (pos lim:int) (none:prop) (some:U8.t -> int -> prop)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 1 ==> none) /\
       (lim - pos >= 1 ==>
          (forall (x:U8.t). U8.v x == be s pos 1 ==> some x (pos + 1))))
    (ensures at LPI.parse_u8 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      u8_eq (Seq.slice s pos lim);
      if lim - pos >= 1 then
        assert (U8.v (U8.uint_to_t (be s pos 1)) == be s pos 1)
    end

let u16_step (s:bytes) (pos lim:int) (none:prop) (some:U16.t -> int -> prop)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 2 ==> none) /\
       (lim - pos >= 2 ==>
          (forall (x:U16.t). U16.v x == be s pos 2 ==> some x (pos + 2))))
    (ensures at LPI.parse_u16 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      u16_eq (Seq.slice s pos lim);
      if lim - pos >= 2 then
        assert (U16.v (U16.uint_to_t (be s pos 2)) == be s pos 2)
    end

let u32_step (s:bytes) (pos lim:int) (none:prop) (some:U32.t -> int -> prop)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 4 ==> none) /\
       (lim - pos >= 4 ==>
          (forall (x:U32.t). U32.v x == be s pos 4 ==> some x (pos + 4))))
    (ensures at LPI.parse_u32 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      u32_eq (Seq.slice s pos lim);
      if lim - pos >= 4 then
        assert (U32.v (U32.uint_to_t (be s pos 4)) == be s pos 4)
    end

(* The bytes of a region its codec leaves, any where [q] is not inside. *)
let rest (s:bytes) (q e:int) : bytes =
  if 0 <= q && q <= e && e <= Seq.length s then Seq.slice s q e
  else Seq.empty

(* Any other parser, a node's own among them: what Z3 knows of it, by the
   lemma of its node. Its value and the bytes it takes are variables of the
   goals left, so that no term of them is a projection Z3 must show
   defined. *)
let node_step (#t:Type) (p:LP.bare_parser t) (s:bytes) (pos lim:int)
    (none:prop) (some:t -> int -> prop)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (None? (p (Seq.slice s pos lim)) ==> none) /\
       (forall (v:t) (c:LP.consumed_length (Seq.slice s pos lim)).
          p (Seq.slice s pos lim) == Some (v, c) ==>
          some v (pos + c)))
    (ensures at p s pos lim none some)
  = ()

let rec unascribe (t:T.term) : T.Tac T.term =
  match T.inspect t with
  | T.Tv_AscribedT e _ _ _ | T.Tv_AscribedC e _ _ _ -> unascribe e
  | _ -> t

(* The name of the constant [t] applies, or "". *)
let head_name (t:T.term) : T.Tac string =
  let h, _ = T.collect_app (unascribe t) in
  match T.inspect (unascribe h) with
  | T.Tv_FVar fv | T.Tv_UInst fv _ -> R.implode_qn (R.inspect_fv fv)
  | _ -> ""

let rec explicit (l:list T.argv) : list T.term =
  match l with
  | [] -> []
  | (a, T.Q_Explicit) :: r -> a :: explicit r
  | _ :: r -> explicit r

(* The parser of the goal, where it is [at] of one. *)
let at_parser () : T.Tac (option T.term) =
  let g =
    unascribe (FStar.Reflection.V2.Derived.maybe_unsquash_term (T.cur_goal ()))
  in
  if head_name g <> `%at then None
  else
    let _, args = T.collect_app g in
    match explicit args with
    | p :: _ -> Some p
    | [] -> None

(* The lemma [n] of the reading being proved: those of the combinators of
   3D only a friend of [EverParse3d.Prelude] states, which each reading
   states (Flat's [unit_step], [ite_step], [weaken_left_step],
   [weaken_right_step] and [at_most_step]). *)
let local (n:string) : T.Tac T.term =
  T.pack (T.Tv_FVar (R.pack_fv (T.cur_module () @ [n])))

(* The lemma of the combinator [p] is. *)
let step (p:T.term) : T.Tac unit =
  let n = head_name p in
  if T.ext_getv "wire:peel" <> "" then T.print ("peel step " ^ n);
  if n = `%LPC.parse_dtuple2 then T.apply_lemma (`dtuple2_step)
  else if n = `%LPC.nondep_then then T.apply_lemma (`nondep_step)
  else if n = `%LPC.parse_filter then T.apply_lemma (`filter_step)
  else if n = `%LPI.parse_u8 then T.apply_lemma (`u8_step)
  else if n = `%LPI.parse_u16 then T.apply_lemma (`u16_step)
  else if n = `%LPI.parse_u32 then T.apply_lemma (`u32_step)
  else if n = `%EP.parse_unit then T.apply_lemma (local "unit_step")
  else if n = `%EP.parse_ite then T.apply_lemma (local "ite_step")
  else if n = `%EP.parse_weaken_left then
    T.apply_lemma (local "weaken_left_step")
  else if n = `%EP.parse_weaken_right then
    T.apply_lemma (local "weaken_right_step")
  else if n = `%EP.parse_t_at_most then T.apply_lemma (local "at_most_step")
  else T.apply_lemma (`node_step)

(* The goals [peel] leaves, each a test of the reading on one path: the
   reading and the outputs unfolded, [unf], then Z3, a query each. *)
let leaf (unf:list string) : T.Tac unit =
  T.norm [delta_only unf; zeta_full; iota; primops];
  if T.ext_getv "wire:peel" <> "" then T.dump "peel leaf";
  T.smt ()

let rec peel_goals (unf:list string) (fuel:nat) : T.Tac unit =
  if fuel = 0 then T.fail "WireGen.Compose.peel: out of steps"
  else match T.goals () with
  | [] -> ()
  | _ ->
    T.norm [iota; primops];
    let f = T.cur_formula () in
    if F.And? f then T.split ()
    else if F.Implies? f then ignore (T.implies_intro ())
    else if F.Forall? f then ignore (T.forall_intro ())
    else begin match at_parser () with
      | Some p -> step p
      | None -> leaf unf
    end;
    peel_goals unf (fuel - 1)

(* The combinators [peel] applies a lemma of, which stay folded. *)
let peeled : list string = [
  `%EverParse3d.Prelude.parse_ite;
  `%EverParse3d.Prelude.parse_weaken_left;
  `%EverParse3d.Prelude.parse_weaken_right;
]

(* For a node's lemma stated as [at] of its struct's parser: the parser
   unfolded to its combinators but the structs [folded], then a lemma per
   combinator, [names] (the node's function, outputs and value) unfolded
   only in the queries left to Z3. The guards of a lemma's application, the
   types of the struct as the parser and as the function name them, are
   goals of the walk too, equal once unfolded, never left to Z3 folded. *)
let peel (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  let interp = filter (fun n -> not (mem n peeled)) WireGen.Tac.interp in
  T.norm [delta_only (interp @ own); zeta_full; iota; primops];
  T.set_guard_policy T.Goal;
  peel_goals (WireGen.Tac.interp @ own @ names) 100000
