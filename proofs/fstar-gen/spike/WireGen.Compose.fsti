module WireGen.Compose

(* Spike. Written once: what it is for a reading to refine a parser, and the
   optional construct (3D's casetype on a presence bit, whose first case is
   an array of no bytes) refined by the reading of its field. *)

module LP = LowParse.Spec.Base
module EP = EverParse3d.Prelude
module T = FStar.Tactics

(* [read] is what the parser's answer [r] reads as: it fails where the
   parser does, and otherwise gives the outputs of the parser's value and
   the bytes it took. *)
let refines (#t #o:Type) (r:option (t & nat)) (read:option (o & nat)) (outs:t -> GTot o) : prop =
  match r with
  | None -> read == None
  | Some (v, c) -> read == Some (outs v, c)

(* The reading of an optional field: nothing and no byte where absent. *)
let opt_read (#o:Type) (present:bool) (r:option (o & nat)) : option (option o & nat) =
  if present then (match r with None -> None | Some (x, c) -> Some (Some x, c))
  else Some (None, 0)

(* The outputs of a casetype's value: those of its second case. *)
let opt_outs (#e:bool) (#a:squash e -> Type) (#b:squash (not e) -> Type) (#o:Type)
  (outs:(squash (not e) -> b () -> GTot o)) (v:EP.t_ite e a b) : GTot (option o) =
  if e then None else Some (outs () v)

val parsed (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type) (p:EP.parser k t)
  (s:LP.bytes) : GTot (option (t & nat))

val optional_is_3d (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (e:bool)
    (#a:squash e -> Type) (#b:squash (not e) -> Type)
    (p1:squash e -> EP.parser k (a ())) (p2:squash (not e) -> EP.parser k (b ()))
    (#o:Type) (read:option (o & nat)) (outs:(squash (not e) -> b () -> GTot o)) (s:LP.bytes)
  : Lemma
    (requires (e ==> (match parsed (p1 ()) s with Some (_, c) -> c == 0 | None -> False)) /\
              (not e ==> refines (parsed (p2 ()) s) read (outs ())))
    (ensures refines (parsed (EP.parse_ite e p1 p2) s) (opt_read (not e) read) (opt_outs outs))

(* For a node: its own definitions unfolded, the parsers of the types it
   names left folded, then Z3 with the equations of WireGen.Lib and of the
   nodes below. *)
let unfold_node (names:list string) : T.Tac unit =
  T.norm [delta_only (FStar.List.Tot.append WireGen.Tac.interp names); zeta_full; iota; primops];
  T.smt ()

(* The bytes after two prefixes are those after their sum, and a value read
   in a window is read in the buffer. *)
val slice_tail (s:LP.bytes) (a:nat) (b:nat)
  : Lemma (requires a <= FStar.Seq.length s /\ b <= FStar.Seq.length s - a)
          (ensures FStar.Seq.slice (FStar.Seq.slice s a (FStar.Seq.length s)) b
                     (FStar.Seq.length (FStar.Seq.slice s a (FStar.Seq.length s))) ==
                   FStar.Seq.slice s (a + b) (FStar.Seq.length s))
          [SMTPat (FStar.Seq.slice (FStar.Seq.slice s a (FStar.Seq.length s)) b
                     (FStar.Seq.length (FStar.Seq.slice s a (FStar.Seq.length s))))]

val be_in (s:LP.bytes) (a b:nat) (o w:nat)
  : Lemma (requires a <= b /\ b <= FStar.Seq.length s /\ o + w <= b - a)
          (ensures WireGen.Lib.be (FStar.Seq.slice s a b) o w == WireGen.Lib.be s (a + o) w)
          [SMTPat (WireGen.Lib.be (FStar.Seq.slice s a b) o w)]
