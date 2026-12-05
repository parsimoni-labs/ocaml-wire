(** The documentation of a generated module, from its plan: what each field
    holds and what the codec checks of it. *)

open Wire.Private

val pp_expr : (string -> string) -> 'a Types.expr Fmt.t
(** [pp_expr name] prints an expression of the codec in OCaml syntax, each
    variable under the name [name] gives it. *)

val where : Plan.field -> string
(** [where f] is where [f] sits in its record: its type and offset. *)

val namer : Plan.field list -> string -> string
(** [namer fields v] is the label of the plan variable [v] of [fields], [v]
    itself where none of [fields] is [v]. *)

val describe :
  name:(string -> string) -> maps:(string * string) list -> Plan.field -> string
(** [describe ~name ~maps f] is the item of [f] in a module's list of fields:
    where it sits, then what the codec checks of it, and the map [maps] reads it
    through. *)

val modl :
  codec:string ->
  record:string ->
  maps:(string * string) list ->
  (Plan.t * int) option ->
  string
(** [modl ~codec ~record ~maps fixed] is the documentation of the module of the
    records [record] of [codec]: each field of a record of constant size
    [fixed], with its checks, or what the module of any other holds. *)
