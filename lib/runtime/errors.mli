(** How a codec and the code generated from one stop at the first error, and
    find it again.

    This is plumbing for the code [Wire_ocaml] generates and for the codec
    interpreter, not an API: the exception they stop with has no name outside
    this module, and every decoder answers its {!Error.t} as a value. *)

val fail : Error.t -> 'a
(** [fail e] stops at the error [e]. *)

val is_error : exn -> bool
(** [is_error exn] is [true] iff [exn] is how {!fail}, or a raiser below,
    stopped at an error. A handler catches it with no cost on the path that does
    not raise:
    [match f x with v -> Ok v | exception exn when is_error exn -> Error
     (error_of exn)]. *)

val error_of : exn -> Error.t
(** [error_of exn] is the error [exn] stopped at, where {!is_error} holds of it.
    Raises [exn] again otherwise. *)

(** {1 Raising}

    What a fixed-size record raises, for code generated from it. Each stops as
    {!fail} does, or raises [Invalid_argument] where noted. *)

val negative_offset : int -> 'a
(** [negative_offset off] raises [Invalid_argument]: a record cannot start at
    the negative offset [off]. *)

val eof : at:int -> expected:int -> got:int -> 'a
(** [eof ~at ~expected ~got] raises {!Error.constructor-Unexpected_eof} at [at].
*)

val frame : size:int -> len:int -> int -> 'a
(** [frame ~size ~len off] raises what reading a record of [size] bytes at [off]
    in a buffer of [len] bytes raises when it does not fit: {!negative_offset}
    or {!eof}. *)

val field_constraint : at:int -> field:string -> int -> 'a
(** [field_constraint ~at ~field v] raises a violated constraint of the field
    [field], whose value is [v]. *)

val field_constraint64 : at:int -> field:string -> int64 -> 'a
(** [field_constraint64 ~at ~field v] is {!field_constraint} for a field of 64
    bits, whose bits are [v]. *)

val invalid_enum64 :
  at:int -> field:string list -> value:int64 -> valid:int list -> 'a
(** [invalid_enum64 ~at ~field ~value ~valid] is {!invalid_enum} for an enum
    over a 64-bit integer whose bits are [value], and
    {!Error.constructor-Value_out_of_range} where an [int] does not hold them,
    as the codec reads the enum. *)

val invalid_enum :
  at:int -> field:string list -> value:int -> valid:int list -> 'a
(** [invalid_enum ~at ~field ~value ~valid] raises
    {!Error.constructor-Invalid_enum}. *)

val invalid_tag : at:int -> field:string -> int -> 'a
(** [invalid_tag ~at ~field tag] raises {!Error.constructor-Invalid_tag}: a
    lookup has no case [tag]. *)

val where_clause : at:int -> 'a
(** [where_clause ~at] raises a violated where clause of the record at [at]. *)

val relocate : at:int -> field:string list -> Error.t -> 'a
(** [relocate ~at ~field e] raises [e] as found at [at] in [field]: where a
    codec reports an overflow in a field's constraint or a where clause. *)

(** {1 Records a field holds}

    What the walk that finds the error of a record calls on the error found in a
    record one of its fields holds. *)

val is_eof : Error.t -> bool
(** [is_eof e] is [true] iff [e] is an {!Error.constructor-Unexpected_eof}. *)

val within : string -> Error.t -> Error.t
(** [within name e] is [e] found in the record the field [name] holds: its path
    starts at [name]. *)

val framed :
  at:int ->
  expected:int ->
  got:int ->
  (int, Error.t) result ->
  (int, Error.t) result
(** [framed ~at ~expected ~got r] is [r], but where a record of at least
    [expected] bytes at [at] has [got] bytes, fewer, an end of input in it is
    the record's: {!Error.constructor-Unexpected_eof} at [at], [expected] bytes
    expected, [max 0 got] got. *)

(** {1 Folds} *)

val window :
  name:string ->
  validate:(bytes -> off:int -> (unit, Error.t) result) ->
  min_size:int ->
  bytes ->
  int ->
  int ->
  int ->
  Error.t
(** [window ~name ~validate ~min_size buf start off len] is the error [validate]
    answers on the [len] bytes at [off] of the bytes of [buf] from [start]
    alone, at its offset in them: the end of input, expecting [min_size] bytes,
    where [off] lies outside them, and the bytes up to their end where the
    window passes it. Raises [Invalid_argument], naming the codec [name], where
    [validate] accepts them. *)

(** {1 Encoding}

    Each raises [Invalid_argument]. *)

val encode_too_short : name:string -> size:int -> len:int -> int -> 'a
(** [encode_too_short ~name ~size ~len off] raises the error for a record [name]
    of [size] bytes that does not fit at [off] in a buffer of [len] bytes. *)

val encode_rejected : name:string -> Error.t -> 'a
(** [encode_rejected ~name e] raises the error for a record [name] whose encoded
    bytes fail its own constraints with [e]. *)

val unsigned_too_wide : bits:int -> int -> 'a
(** [unsigned_too_wide ~bits v] raises the error for [v], which an unsigned
    field of [bits] bits cannot hold. *)

val byte_length : expected:int -> actual:int -> 'a
(** [byte_length ~expected ~actual] raises the error for a byte array of
    [actual] bytes where [expected] are needed. *)

val enum_encode : name:string -> valid:int list -> int -> 'a
(** [enum_encode ~name ~valid v] raises the error for [v], which is not one of
    the cases [valid] of the enum [name]. *)

val check_unsigned : bits:int -> int -> unit
(** [check_unsigned ~bits v] raises {!unsigned_too_wide} unless an unsigned
    field of [bits] bits holds [v]. *)

val check_length : expected:int -> string -> unit
(** [check_length ~expected s] raises {!byte_length} unless [s] has [expected]
    bytes. *)

val check_enum64 : name:string -> valid:int list -> int64 -> unit
(** [check_enum64 ~name ~valid v] is {!check_enum} for an enum over a 64-bit
    integer whose bits are [v]; it stops at
    {!Error.constructor-Value_out_of_range} where an [int] does not hold them,
    as the codec's encoder reads the enum. *)

val check_enum : name:string -> valid:int list -> int -> unit
(** [check_enum ~name ~valid v] raises {!enum_encode} unless [v] is one of the
    cases [valid] of the enum [name]. *)
