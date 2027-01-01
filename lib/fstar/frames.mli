(** The theorem of the walk of a frame the loops over slots and over an index
    call: that it answers what the walk of its window answers. Internal to
    {!Wire_fstar}. *)

module Ir = Wire_gen.Ir

type frame
(** The theorem of a walk of a frame. *)

val theorem :
  codec:string -> kind:Walks.kind -> Code.scope -> Ir.modl -> frame option
(** [theorem ~codec ~kind sc m] is the theorem of the walk of a frame of [m],
    where it is printed in [sc] and has the shape the theorem states. *)

val files :
  codec:string ->
  kind:Walks.kind ->
  Code.scope ->
  Ir.modl ->
  (string * string) list
(** [files ~codec ~kind sc m] is the interface and the proof of {!theorem}, each
    with its file name; none where [m] has no such theorem. *)
