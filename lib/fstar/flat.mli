(** The record as the struct's 3D projection lays it out, read field by field
    ([<M>.Flat]), and the proof that the reading is the parser 3d.exe writes for
    the projection. It depends on the struct alone. Internal to {!Wire_fstar}.
*)

exception Refused of string
(** A field or a test the reading has no model for, named. *)

(** What an output is: an integer, the pattern of a 64-bit field, a presence, an
    integer of an optional field, [None] where it is absent, or a float of 32 or
    64 bits. *)
type kind = Int | Int64 | Bool | Option | Float32 | Float64

type output = { name : string; kind : kind }
(** An output the fold hands its visitor: a field by its path, or a presence. *)

val type_of : output -> string
(** [type_of o] is the F* type of [o]. *)

val header : Format.formatter -> codec:string -> m:string -> string -> unit
(** [header ppf ~codec ~m what] starts the module [m] generated from [codec],
    which holds [what]. *)

val valid_type : output list -> string
(** [valid_type outputs] is the F* type of the reading's [valid]: a [P.int] per
    output, a [bool] per presence. *)

val wide : Wire.Private.Types.struct_ -> string list
(** [wide s] are the outputs of [s] the reading hands out as the 64-bit pattern
    of their bytes, a [P.int64]: its 64-bit integer fields. *)

val set_name : string list -> string
(** [set_name names] is the name of the reading of a record a writer set the
    outputs [names] of. *)

val files :
  codec:string ->
  outputs:output list ->
  ?sets:string list list ->
  Wire.Private.Types.struct_ ->
  (string * string) list
(** [files ~codec ~outputs ~sets s] is [<codec>.Flat.fsti] and
    [<codec>.Flat.fst]: the reading of [s] handing [outputs] to [valid], and
    [flat_is_3d]; for each of [sets], the reading [set_name names] of a record a
    writer set the outputs [names] of, each the value of a parameter of its own,
    in order. Raises {!Refused} for a field the reading has no model for. *)
