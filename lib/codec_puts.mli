(** The writes of a fixed-size record from the puts of its fields
    ({!Codec_repr.put}): the staged rows of int fields, and the one word of a
    record of at most 7 bytes. Internal to {!Codec}. *)

open Codec_repr

val encode_too_short : string -> int -> bytes -> int -> 'a
(** [encode_too_short name n buf off] raises the [Invalid_argument] of encoding
    codec [name], of [n] bytes, at [off] in a [buf] too short for it, or at a
    negative [off]. *)

val encode_rejected : string -> Types.parse_error -> 'a
(** [encode_rejected name e] raises the [Invalid_argument] of an encode of codec
    [name] whose result fails its own checks with [e]. *)

val bitfield_words : 'r put list -> (int * int) list
(** [bitfield_words puts] is the offset and the width in bytes of each word the
    bitfields of [puts] are or-ed into, once each. *)

val zero_words : (int * int) array -> bytes -> int -> unit
(** [zero_words words buf off] zeroes each word of [words] in the record at
    [off]. *)

val blit_all : 'r put array -> 'r -> bytes -> int -> bool
(** [blit_all blits v buf off] copies each byte array of [v] that has its
    field's length into the record at [off], and is [false] at the first that
    does not. *)

val write_put : 'r -> bytes -> int -> 'r put -> unit
(** [write_put v buf off p] writes the field [p] of [v] into the record at
    [off], with no bounds check and the checks of the field's value. *)

type 'r wput
(** A field the staged rows write from an [int]. *)

val wput_of : 'r put -> 'r wput option
(** [wput_of p] is [p] as a field the staged rows write, when its value is an
    [int]. *)

val stage_rows :
  'r wput list ->
  slow:('r -> bytes -> int -> unit) ->
  finish:(bytes -> int -> unit) ->
  'r ->
  bytes ->
  int ->
  int ->
  unit
(** [stage_rows ws ~slow ~finish v buf off bad] writes the fields [ws] of [v]
    four to a row into the record at [off] with no bounds check, or-ing into
    [bad] the bits of each bitfield value past its field, then calls [finish] on
    the record, or [slow] on [v] when [bad] is not [0]. *)

type 'r wword
(** A field of a record put together in one [int]. *)

val word_puts : n:int -> 'r put list -> 'r wword list option
(** [word_puts ~n puts] is [puts] as the fields of one word of a record of [n]
    bytes, when an [int] holds 63 bits, [n] is at most 7 and every field is a
    big-endian integer or bitfield. *)

val word_encode :
  string ->
  int ->
  'r wword list ->
  slow:('r -> bytes -> int -> unit) ->
  check:pass ->
  finish:(bytes -> int -> unit) ->
  'r ->
  bytes ->
  int ->
  unit
(** [word_encode name n ws ~slow ~check ~finish v buf off] writes the fields
    [ws] of [v] as one word of the record [name] of [n] bytes at [off], stored
    once, then calls [finish] on it unless [check] is [No_checks]. A bitfield
    value that does not fit its field hands [v] to [slow] before any byte is
    written. *)

val span : 'a Types.typ -> (bytes -> int -> 'a -> unit) option
(** [span t] writes a value of [t] as its bytes, for a span: a byte array, the
    rest of the input or a slice, under any maps; [None] for any other type. The
    width of the value is the caller's to test. *)
