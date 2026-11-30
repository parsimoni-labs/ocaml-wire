(** What generated modules check of the codec they come from. Internal use. *)

val to_struct : 'r Codec.t -> Types.struct_
(** [to_struct t] is the description [t] is built from. *)

val paths : 'r Codec.t -> ('f, 'k, 'r) Codec.Defs.t -> string list list
(** [paths t fields] is the path of each of [fields], the names of the fields
    from [t] down. Raises [Invalid_argument] as [Wire.View.get] does. *)

val digest : 'r Codec.t -> string
(** [digest t] names the shape of [t]: its fields, their types and constraints,
    every expression in full, and the version of what generated code assumes of
    it. *)

val check : 'r Codec.t -> string -> unit
(** [check t d] raises [Invalid_argument] unless [digest t = d]. *)

type 'b field_k = {
  k : 'a. 'a Types.typ -> (bytes -> int -> ('a, Error.t) result) -> 'b;
}
(** A use of a field's reader, whatever the field's type. *)

val with_field_reader : 'r Codec.t -> string -> 'b field_k -> 'b option
(** [with_field_reader t name k] is [k.k typ r], where [r] is the reader
    {!Codec.get} makes for the field [name] of [t] and [typ] its type, or [None]
    when [t] has no field [name]. *)

(** {2 Maps} *)

type ('w, 'a) map = {
  dec : at:int -> 'w -> 'a;
  get : at:int -> field:string -> 'w -> ('a, Error.t) result;
  enc : 'a -> 'w;
}
(** A map's decoder and encoder over its raw wire value. [dec] is for a value
    the record's check accepted; [get] answers the error of any other, at [at]
    and under the name it is given. *)

val map_int : 'a Types.typ -> (int, 'a) map
(** [map_int t] is the map [t] over an integer up to 16 bits wide or a bitfield,
    read as an [int]. Raises [Invalid_argument] for any other [t]. *)

val map_int32 : 'a Types.typ -> (int32, 'a) map
(** [map_int32 t] is the map [t] over a 32-bit integer. *)

val map_id : 'a Types.typ -> int option
(** [map_id t] identifies the map [t] among every map built, [None] when [t] is
    not a map. *)

val check_map : 'r Codec.t -> string -> 'a Types.typ -> unit
(** [check_map c name t] raises [Invalid_argument] unless the field [name] of
    [c] is the very value [t]. *)

val scan : 'r Codec.t -> bytes -> int -> int -> int64 array option
(** [scan c buf off len] is the outputs of the record in the [len] bytes at
    [off], which the codec accepts on their own, or [None]: each named scalar
    field, and for each optional field its presence as [1L] or [0L], in
    declaration order, an absent field [0L]. *)

val frames :
  name:string ->
  bytes ->
  int ->
  int ->
  stride:int ->
  init:'a ->
  ('a -> int -> int -> 'a) ->
  'a
(** [frames ~name buf off len ~stride ~init f] folds [f] over the offset and the
    length of each of the [len / stride] frames of [stride] bytes at [off].
    Raises [Invalid_argument], naming [name], on bad bounds. *)

val index :
  name:string ->
  offs:int array ->
  lens:int array ->
  init:'a ->
  ('a -> int -> int -> 'a) ->
  'a
(** [index ~name ~offs ~lens ~init f] folds [f] over the frames of an index.
    Raises [Invalid_argument], naming [name], if [offs] and [lens] differ in
    length. *)
