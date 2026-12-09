module WireGen.Compose

(* Written once: a reading proved one 3D struct at a time. A reading with
   optional fields has a function for each, its node, and a lemma that the
   node is the parser 3d.exe writes for the field's struct. A node's proof
   unfolds the definitions of 3d.exe's module but those of the structs of
   the optional fields inside it, [folded], which their own lemmas read: no
   proof unfolds the parser of the whole record. *)

friend EverParse3d.Prelude

module T = FStar.Tactics
module R = FStar.Stubs.Reflection.V2.Builtins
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

(* A node read on its own bytes, [p] its struct's parser and [r] its
   function, and its function moved to a window of the buffer: the node
   read there, the parser on the window's bytes. Stated for any [p] and [r],
   so that no query sees the parser's or the function's definition. *)
let own_at (#t #o:Type) (p:LowParse.Spec.Base.bare_parser t)
    (r:bytes -> nat -> int -> option (o & int)) (outs:t -> o)
    (s:bytes) (pos:nat) (lim:int)
  : Lemma
    (requires pos <= lim /\ lim <= Seq.length s /\
      (match p (Seq.slice s pos lim) with
       | None -> r (Seq.slice s pos lim) 0 (lim - pos) == None
       | Some (v, c) -> r (Seq.slice s pos lim) 0 (lim - pos) == Some (outs v, c - 0)) /\
      r (Seq.slice s pos lim) 0 (lim - pos) ==
        (match r s (pos + 0) (pos + (lim - pos)) with
         | None -> None
         | Some (o, q) -> Some (o, q - pos)))
    (ensures (match p (Seq.slice s pos lim) with
      | None -> r s pos lim == None
      | Some (v, c) -> r s pos lim == Some (outs v, pos + c - 0)))
  = ()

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

(* For a node read in a window of the buffer against the node read in the
   buffer there: its function, [names], unfolded on both sides, then Z3
   with [be_in], [le_in] and the same lemma of the nodes inside it. *)
let unfold_moves (names:list string) : T.Tac unit =
  T.norm [delta_only names; zeta; iota; primops];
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
let at (#t:Type) (p:LP.bare_parser t) (s:bytes) (pos lim:int) (none:Type0)
    (some:t -> int -> Type0) : Type0 =
  0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
  (match p (Seq.slice s pos lim) with
   | None -> none
   | Some (v, c) -> some v (pos + c))

let dtuple2_step (#k1:LP.parser_kind) (#t1:Type) (p1:LP.parser k1 t1)
    (#k2:LP.parser_kind) (#t2:t1 -> Type) (p2:(x:t1 -> LP.parser k2 (t2 x)))
    (s:bytes) (pos lim:int) (none:Type0) (some:dtuple2 t1 t2 -> int -> Type0)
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
    (s:bytes) (pos lim:int) (none:Type0) (some:(t1 & t2) -> int -> Type0)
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

(* A refinement, at the type 3d.exe gives it. *)
let filter_step (#k:LP.parser_kind) (#t:Type) (p:LP.parser k t) (f:t -> bool)
    (s:bytes) (pos lim:int) (none:Type0) (some:EP.refine t f -> int -> Type0)
  : Lemma
    (requires at p s pos lim none (fun x q ->
       (f x ==> some x q) /\ (~(f x) ==> none)))
    (ensures at (LPC.parse_filter p f <: LP.bare_parser (EP.refine t f))
               s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then
      LPC.parse_filter_eq p f (Seq.slice s pos lim)

let u8_step (s:bytes) (pos lim:int) (none:Type0) (some:U8.t -> int -> Type0)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 1 ==> none) /\
       (lim - pos >= 1 ==> some (U8.uint_to_t (be s pos 1)) (pos + 1)))
    (ensures at LPI.parse_u8 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then
      u8_eq (Seq.slice s pos lim)

let u16_step (s:bytes) (pos lim:int) (none:Type0) (some:U16.t -> int -> Type0)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 2 ==> none) /\
       (lim - pos >= 2 ==> some (U16.uint_to_t (be s pos 2)) (pos + 2)))
    (ensures at LPI.parse_u16 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then
      u16_eq (Seq.slice s pos lim)

let u32_step (s:bytes) (pos lim:int) (none:Type0) (some:U32.t -> int -> Type0)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < 4 ==> none) /\
       (lim - pos >= 4 ==> some (U32.uint_to_t (be s pos 4)) (pos + 4)))
    (ensures at LPI.parse_u32 s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then
      u32_eq (Seq.slice s pos lim)

let unit_step (s:bytes) (pos lim:int) (none:Type0) (some:unit -> int -> Type0)
  : Lemma (requires some () pos)
          (ensures at (EP.parse_unit <: LP.bare_parser unit) s pos lim none some)
  = ()

(* A casetype: its value in either case is the value of the case's parser,
   as WireGen.Lib3d's [get_a] and [get_b] hand it out. *)
let ite_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (e:bool)
    (#a:squash e -> Type) (#b:squash (not e) -> Type)
    (p1:squash e -> EP.parser k (a ())) (p2:squash (not e) -> EP.parser k (b ()))
    (s:bytes) (pos lim:int) (none:Type0) (some:EP.t_ite e a b -> int -> Type0)
  : Lemma
    (requires
       (e ==> at (p1 () <: LP.bare_parser (a ())) s pos lim none (fun v q ->
          forall (w:EP.t_ite e a b).{:pattern (WireGen.Lib3d.get_a w ())}
            WireGen.Lib3d.get_a w () == v ==> some w q)) /\
       (~e ==> at (p2 () <: LP.bare_parser (b ())) s pos lim none (fun v q ->
          forall (w:EP.t_ite e a b).{:pattern (WireGen.Lib3d.get_b w ())}
            WireGen.Lib3d.get_b w () == v ==> some w q)))
    (ensures at (EP.parse_ite e p1 p2 <: LP.bare_parser (EP.t_ite e a b))
               s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      let bs = Seq.slice s pos lim in
      match (EP.parse_ite e p1 p2 <: LP.bare_parser (EP.t_ite e a b)) bs with
      | None -> ()
      | Some (w, _) ->
        if e then
          assert (WireGen.Lib3d.get_a w () ==
                  fst (Some?.v ((p1 () <: LP.bare_parser (a ())) bs)))
        else
          assert (WireGen.Lib3d.get_b w () ==
                  fst (Some?.v ((p2 () <: LP.bare_parser (b ())) bs)))
    end

let weaken_left_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type)
    (p:EP.parser k t) (#nz':bool) (#wk':_) (k':EP.parser_kind nz' wk')
    (s:bytes) (pos lim:int) (none:Type0) (some:t -> int -> Type0)
  : Lemma (requires at (p <: LP.bare_parser t) s pos lim none some)
          (ensures at (EP.parse_weaken_left p k' <: LP.bare_parser t)
                     s pos lim none some)
  = assert_norm ((EP.parse_weaken_left p k' <: LP.bare_parser t) ==
                 (p <: LP.bare_parser t))

let weaken_right_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type)
    (p:EP.parser k t) (#nz':bool) (#wk':_) (k':EP.parser_kind nz' wk')
    (s:bytes) (pos lim:int) (none:Type0) (some:t -> int -> Type0)
  : Lemma (requires at (p <: LP.bare_parser t) s pos lim none some)
          (ensures at (EP.parse_weaken_right p k' <: LP.bare_parser t)
                     s pos lim none some)
  = assert_norm ((EP.parse_weaken_right p k' <: LP.bare_parser t) ==
                 (p <: LP.bare_parser t))

(* The bytes of a region its codec leaves, any where [q] is not inside. *)
let rest (s:bytes) (q e:int) : EP.all_bytes =
  if 0 <= q && q <= e && e <= Seq.length s then Seq.slice s q e
  else Seq.empty

let at_most_eq (n:U32.t) #nz #wk (#k:EP.parser_kind nz wk) #t (p:EP.parser k t)
    (b:bytes)
  : Lemma ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) b ==
           (if Seq.length b < U32.v n then None
            else match (p <: LP.bare_parser t) (Seq.slice b 0 (U32.v n)) with
              | None -> None
              | Some (v, c) ->
                Some ((v, Seq.slice (Seq.slice b 0 (U32.v n)) c (U32.v n)),
                      U32.v n)))
  = if Seq.length b >= U32.v n then
      LPC.nondep_then_eq p EP.parse_all_bytes (Seq.slice b 0 (U32.v n))

(* A region: its codec read in the window of its size, the rest of the
   window skipped. *)
let at_most_step (n:U32.t) (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk)
    (#t:Type) (p:EP.parser k t)
    (s:bytes) (pos lim:int) (none:Type0) (some:EP.t_at_most n t -> int -> Type0)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (lim - pos < U32.v n ==> none) /\
       (lim - pos >= U32.v n ==>
          at (p <: LP.bare_parser t) s pos (pos + U32.v n) none (fun v q ->
            some (v, rest s q (pos + U32.v n)) (pos + U32.v n))))
    (ensures at (EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t))
               s pos lim none some)
  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin
      let b = Seq.slice s pos lim in
      at_most_eq n p b;
      if Seq.length b >= U32.v n then
        Seq.slice_slice s pos lim 0 (U32.v n)
    end

(* Any other parser, a node's own among them: what Z3 knows of it, by the
   lemma of its node. *)
let node_step (#t:Type) (p:LP.bare_parser t) (s:bytes) (pos lim:int)
    (none:Type0) (some:t -> int -> Type0)
  : Lemma
    (requires 0 <= pos /\ pos <= lim /\ lim <= Seq.length s ==>
       (None? (p (Seq.slice s pos lim)) ==> none) /\
       (Some? (p (Seq.slice s pos lim)) ==>
          some (fst (Some?.v (p (Seq.slice s pos lim))))
               (pos + snd (Some?.v (p (Seq.slice s pos lim))))))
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
  | T.Tv_FVar fv | T.Tv_UInst fv _ -> T.implode_qn (T.inspect_fv fv)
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

(* The lemma of the combinator [p] is. *)
let step (p:T.term) : T.Tac unit =
  let n = head_name p in
  if n = `%LPC.parse_dtuple2 then T.apply_lemma (`dtuple2_step)
  else if n = `%LPC.nondep_then then T.apply_lemma (`nondep_step)
  else if n = `%LPC.parse_filter then T.apply_lemma (`filter_step)
  else if n = `%LPI.parse_u8 then T.apply_lemma (`u8_step)
  else if n = `%LPI.parse_u16 then T.apply_lemma (`u16_step)
  else if n = `%LPI.parse_u32 then T.apply_lemma (`u32_step)
  else if n = `%EP.parse_unit then T.apply_lemma (`unit_step)
  else if n = `%EP.parse_ite then T.apply_lemma (`ite_step)
  else if n = `%EP.parse_weaken_left then T.apply_lemma (`weaken_left_step)
  else if n = `%EP.parse_weaken_right then T.apply_lemma (`weaken_right_step)
  else if n = `%EP.parse_t_at_most then T.apply_lemma (`at_most_step)
  else T.apply_lemma (`node_step)

(* The goals [peel] leaves, each a test of the reading on one path: the
   reading and the outputs unfolded, [unf], then Z3, a query each. *)
let leaf (unf:list string) : T.Tac unit =
  T.norm [delta_only unf; zeta_full; iota; primops];
  T.smt ()

let rec peel_goals (unf:list string) (fuel:nat) : T.Tac unit =
  if fuel = 0 then T.fail "WireGen.Compose.peel: out of steps"
  else match T.goals () with
  | [] -> ()
  | _ ->
    T.norm [iota; primops];
    begin match T.cur_formula () with
    | T.And _ _ -> T.split ()
    | T.Implies _ _ -> ignore (T.implies_intro ())
    | T.Forall _ _ _ -> ignore (T.forall_intro ())
    | _ ->
      match at_parser () with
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
   only in the queries left to Z3. *)
let peel (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  let interp = filter (fun n -> not (mem n peeled)) WireGen.Tac.interp in
  T.norm [delta_only (interp @ own); zeta_full; iota; primops];
  peel_goals (WireGen.Tac.interp @ own @ names) 100000
