(** The documentation of a generated module, from its plan: what each field
    holds and what the codec checks of it. *)

open Wire.Private

val code : Target.t -> string -> string
(** [code t s] is [s] set as code in [t]'s doc comments: [[s]] in odoc, [`s`] in
    rustdoc. *)

val link : Target.t -> string -> string
(** [link t name] links the value [name] in [t]'s doc comments: [{!name}] in
    odoc, [[`name`]] in rustdoc. *)

val pp_expr : ?rust:bool -> (string -> string) -> 'a Types.expr Fmt.t
(** [pp_expr ~rust name] prints an expression of the codec in OCaml syntax, or
    in Rust's if [rust] (defaults to [false]), each variable under the name
    [name] gives it. *)

val where : Plan.field -> string
(** [where f] is where [f] sits in its record: its type and offset. *)

val namer : Plan.field list -> string -> string
(** [namer fields v] is the label of the plan variable [v] of [fields], [v]
    itself where none of [fields] is [v]. *)

val describe :
  Target.t ->
  name:(string -> string) ->
  maps:(string * string) list ->
  Plan.field ->
  string
(** [describe t ~name ~maps f] is the item of [f] in a module's list of fields,
    for [t]: where it sits, then what the codec checks of it, and the map [maps]
    reads it through. *)

val modl :
  Target.t ->
  codec:string ->
  record:string ->
  maps:(string * string) list ->
  walk:Plan.t option ->
  (Plan.t * int) option ->
  string
(** [modl t ~codec ~record ~maps ~walk fixed] is the documentation, for [t], of
    the module of the records [record] of [codec]: each field of a record of
    constant size [fixed], with its checks, or what the module of any other
    holds, with the bit numbering where the plan [walk] has a bitfield. *)
