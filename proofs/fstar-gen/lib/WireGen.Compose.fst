module WireGen.Compose

(* Written once: a reading proved one 3D struct at a time. A reading with
   optional fields has a function for each, its node, and a lemma that the
   node is the parser 3d.exe writes for the field's struct. A node's proof
   unfolds the definitions of 3d.exe's module but those of the structs of
   the optional fields inside it, [folded], which their own lemmas read: no
   proof unfolds the parser of the whole record. *)

module T = FStar.Tactics
module R = FStar.Stubs.Reflection.V2.Builtins
module Seq = FStar.Seq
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
