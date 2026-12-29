module WireGen.Compose

(* Written once: a reading proved one 3D type at a time. A reading has a
   function per type of the codec's 3D projection, its node, and a lemma
   that the node is the parser 3d.exe writes for that type. A node calls the
   nodes of the types it names, and its lemma unfolds the definitions of
   3d.exe's module but those of the types of its nodes, [folded], which
   their own lemmas read: no proof unfolds the parser of the whole record. *)

module T = FStar.Tactics
module R = FStar.Stubs.Reflection.V2.Builtins
module Seq = FStar.Seq
open FStar.List.Tot
open WireGen.Lib

(* An optional field, 3D's casetype on its presence whose first case takes
   no byte: nothing and no byte where it is absent, the reading [r] of its
   field where it is present. *)
let opt_read (#o:Type) (present:bool) (r:option (o & nat))
  : option (option o & nat) =
  if present then (match r with None -> None | Some (x, c) -> Some (Some x, c))
  else Some (None, 0)

(* The bytes of a window of a window are bytes of the buffer, and so is a
   value read in a window: a node reads at positions of its own bytes,
   which its parent hands it as a window of its own. *)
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

let rec starts (p s:list FStar.Char.char) : bool =
  match p, s with
  | [], _ -> true
  | a :: p, b :: s -> a = b && starts p s
  | _ -> false

let rec base (qn:list string) : string =
  match qn with
  | [] -> ""
  | [ n ] -> n
  | _ :: r -> base r

(* Whether [qn] names a validator of 3d.exe's module: a reading reads the
   parsers and the types, never the validators, whose terms hold the
   definitions of every type they check. *)
let validator (qn:list string) : bool =
  starts (FStar.String.list_of_string "validate")
    (FStar.String.list_of_string (base qn))

(* The definitions of the module [m] 3d.exe writes but its validators and
   [folded]. *)
let own (m:string) (folded:list string) : T.Tac (list string) =
  let fvs = R.defs_in_module (T.top_env ()) (R.explode_qn m) in
  if Nil? fvs then T.fail ("WireGen.Compose: no definition of " ^ m);
  let qns = filter (fun qn -> not (validator qn)) (map R.inspect_fv fvs) in
  filter (fun n -> not (mem n folded)) (map R.implode_qn qns)

(* The steps that write out the type of the value a 3D parser builds. *)
let types : list string = [
  `%EverParse3d.Interpreter.as_type;
  `%EverParse3d.Interpreter.dtyp_as_type;
  `%EverParse3d.Interpreter.itype_as_type;
  `%EverParse3d.Interpreter.type_of_binding;
  `%EverParse3d.Interpreter.mk_dtyp_app;
  `%EverParse3d.Interpreter.coerce;
]

(* The type [t] of the value of a type of [m], written out but for
   Prelude's types and the types [folded]. *)
let node_type (m:string) (folded:list string) (t:T.term) : T.Tac unit =
  let own = own m folded in
  T.exact (T.norm_term [delta_only (types @ own); zeta; iota; primops] t)

(* That the type of a value of [m] is the one [node_type] wrote, [names]
   the definitions that name it. *)
let same_type (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  T.norm [delta_only (types @ own @ names); zeta; iota; primops];
  T.or_else T.trefl T.smt

(* For a node's lemma: the parser of its type against its function, the
   definitions of [m] but [folded] and [names] (the node's function, its
   outputs and its value) unfolded, then Z3 with the equations of
   WireGen.Lib and the lemmas of the nodes it calls. The interpreter is
   unfolded in full (zeta_full): a casetype's cases are under a test of a
   value the bytes give, which zeta leaves folded. *)
let unfold_node (m:string) (folded:list string) (names:list string) : T.Tac unit =
  let own = own m folded in
  T.norm [delta_only (WireGen.Tac.interp @ own @ names); zeta_full; iota; primops];
  T.smt ()
