module WireGen.Compose

friend EverParse3d.Prelude

module LP = LowParse.Spec.Base
module EP = EverParse3d.Prelude

let parsed #nz #wk #k #t p s =
  match LP.parse p s with
  | None -> None
  | Some (v, c) -> Some (v, (c <: nat))

let optional_is_3d #nz #wk #k e #a #b p1 p2 #o read outs s =
  if e then () else ()

let slice_tail s a b =
  FStar.Seq.slice_slice s a (FStar.Seq.length s) b (FStar.Seq.length s - a)

let rec be_in s a b o w =
  if w = 0 then () else be_in s a b o (w - 1)
