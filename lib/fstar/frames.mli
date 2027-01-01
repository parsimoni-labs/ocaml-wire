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

val record : Code.scope -> Ir.modl -> (string * int * Ir.fn) option
(** [record sc m] is, where [m] has a loop over records back to back that [sc]
    prints: the walk of a record it calls, the bytes of a record, and the walk
    of a window of [m]. *)

val record_files :
  codec:string ->
  kind:Walks.kind ->
  Code.scope ->
  Ir.modl ->
  (string * string) list
(** [record_files ~codec ~kind sc m] is the interface and the proof of the
    theorem of the walk of a record the loop over records back to back of [m]
    calls, that it answers what the walk of its window answers, each with its
    file name; none where [m] has no such loop. *)
