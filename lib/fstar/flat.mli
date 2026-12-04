(** The record as the struct's 3D projection lays it out, read field by field
    ([<M>.Flat]), and the proof that the reading is the parser 3d.exe writes for
    the projection. It depends on the struct alone. Internal to {!Wire_fstar}.
*)

exception Refused of string
(** A field or a test the reading has no model for, named. *)

type output = { name : string; is_bool : bool }
(** An output the fold hands its visitor: a field by its path, or a presence. *)

val header : Format.formatter -> codec:string -> m:string -> string -> unit
(** [header ppf ~codec ~m what] starts the module [m] generated from [codec],
    which holds [what]. *)

val valid_type : output list -> string
(** [valid_type outputs] is the F* type of the reading's [valid]: a [P.int] per
    output, a [bool] per presence. *)

val files :
  codec:string ->
  outputs:output list ->
  Wire.Private.Types.struct_ ->
  (string * string) list
(** [files ~codec ~outputs s] is [<codec>.Flat.fsti] and [<codec>.Flat.fst]: the
    reading of [s] handing [outputs] to [valid], and [flat_is_3d]. Raises
    {!Refused} for a field the reading has no model for. *)
