(** The cases of a {!Wire.Field.union}, staged when the codec is built. *)

open Types

type 'a union_case
(** A case: its body's reader, size, check and writer. *)

val size :
  'a union_case ->
  Codec_repr.runtime ->
  Input_end.t ->
  bytes ->
  int ->
  int ->
  int
(** [size c runtime input_end buf base first] is the size of [c]'s body at
    [first], in the record at [base]. *)

val check :
  'a union_case ->
  Codec_repr.runtime ->
  Input_end.t ->
  bytes ->
  int ->
  int ->
  unit
(** [check c runtime input_end buf base first] checks [c]'s body at [first]. *)

type 'a t
(** The cases of a union, chosen by the tag of the record they are in. *)

val case_of :
  'a t -> Codec_repr.runtime -> Input_end.t -> bytes -> int -> 'a union_case
(** [case_of u runtime input_end buf base] is the case the tag of the record at
    [base] selects. *)

val read :
  'a t -> Codec_repr.runtime -> Input_end.t -> bytes -> int -> int -> 'a
(** [read u runtime input_end buf base first] is the value of the record at
    [base], its body at [first]. *)

val write : 'a t -> 'a -> Codec_repr.runtime -> bytes -> int -> int -> int
(** [write u v runtime buf base off] writes the body of [v] at [off] and is the
    offset after it, after checking [v]'s tag is the one the record at [base]
    holds. *)

val make :
  compile:(int expr -> Codec_bind.eval) ->
  tag_fn:Codec_bind.eval ->
  wide:
    (bool * (Codec_repr.runtime -> Input_end.t -> bytes -> int -> int64)) option ->
  tag_at:Codec_bind.eval ->
  'k typ ->
  ('a, 'k) case_branch list ->
  'a t
(** [make ~compile ~tag_fn ~wide ~tag_at tag cases] selects among [cases] by the
    tag [tag_fn] reads, [compile] giving the expressions their bodies read.
    [wide] is, for a tag a native int does not always hold, whether its integer
    view is signed and the reader of its 64 bits: a tag the native int does not
    hold selects the default case, which no index claims. A tag no case takes
    fails with [Invalid_tag] at [tag_at]. *)
