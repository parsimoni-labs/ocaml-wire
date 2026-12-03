(** How a single field is read and written in place: the staged readers and
    writers of {!Codec.get} and {!View.set}. Internal to {!Codec}. *)

val build_staged_reader :
  'a Types.typ ->
  Codec_repr.field_access ->
  Types.eval_ctx ->
  Input_end.t ->
  bytes ->
  int ->
  'a
(** [build_staged_reader t access runtime input_end buf off] is the field of
    type [t] that [access] places in the record at [off]. It checks that the
    bytes it takes lie in the input and raises an end-of-input [Parse_error]
    where they do not, as it raises the errors of the value's own checks. Raises
    [Invalid_argument] at staging for a type and a place with no reader. *)

val build_staged_writer :
  'a Types.typ ->
  Codec_repr.field_access ->
  Types.eval_ctx ->
  bytes ->
  int ->
  'a ->
  unit
(** [build_staged_writer t access runtime buf off v] writes [v] in the field of
    type [t] that [access] places in the record at [off], leaving the buffer
    untouched when it raises. *)

val build_immediate_staged_reader :
  'a Types.typ -> Codec_repr.field_access -> (bytes -> int -> 'a) option
(** [build_immediate_staged_reader t access] is a reader that needs no
    evaluation context, with no bounds check of its own, or [None] where the
    layout may consult one. *)

val build_immediate_get :
  name:string ->
  'a Types.typ ->
  Codec_repr.field_access ->
  'a Codec_leaf.get option
(** [build_immediate_get ~name t access] is the reader {!Codec.get} makes for
    the field [name] of type [t] at a constant place: one closure that checks
    the field's bytes lie in the buffer, loads them and answers [Ok v], or the
    error of a closed enum's value it does not list. [None] for a field whose
    read can fail otherwise, such as a map's, or whose place is not constant. *)

val build_immediate_staged_writer :
  'a Types.typ -> Codec_repr.field_access -> (bytes -> int -> 'a -> unit) option
(** [build_immediate_staged_writer t access] is the writer twin of
    {!build_immediate_staged_reader}. *)

val immediate_extent :
  'a Types.typ -> Codec_repr.field_access -> (int * int) option
(** [immediate_extent t access] is the offset and the width of a field of type
    [t] at a constant offset in its record, or [None] for any other place. *)

(** {1 What a view reads and writes a type as} *)

val zero_of : 'a Types.typ -> 'a option
(** [zero_of typ] is what a read answers where bytes written after the check
    move its field out of the buffer: [0] for an integer, empty bytes, an absent
    option. [None] for a type with no such value, such as a map whose decoder
    refuses its wire zero. *)

val read_as : 'a Types.typ -> 'a Types.typ
(** [read_as typ] is the type a view reads a field of [typ] as, under the
    [where] and [enum] the check made. *)

val unchecked : 'a Types.typ -> bool
(** [unchecked typ] is [true] when every value of [typ] is valid bytes, with
    nothing to check: a number, a bit slice, a span of constant size. *)

val write_as : 'a Types.typ -> 'a Types.typ
(** [write_as typ] is the type a write puts down: the bytes of the value, its
    [where] and [enum] left to the check of the record. *)

val length_check : string -> 'a Types.typ -> ('a -> unit) option
(** [length_check name typ] is the check of the length a span of constant size
    requires of its value, which raises [Invalid_argument] naming the field
    [name]; [None] for any other type. *)

val region_size : 'a Types.typ -> int Types.expr option
(** [region_size typ] is the size of the region a field of [typ] hands the
    record it holds, for a {!Types.Single_elem}. *)

val no_zero : string -> 'a
(** [no_zero name] raises [Invalid_argument]: the field [name] no longer lies in
    the buffer, and its type has no zero. *)

val left_the_buffer : exn -> bool
(** [left_the_buffer exn] is [true] for what a staged read raises on bytes
    outside the buffer. *)

val or_zero : string -> 'a option -> (bytes -> int -> 'a) -> bytes -> int -> 'a
(** [or_zero name zero read buf r] is [read buf r], or [zero] where the field
    has left the buffer; {!no_zero} for a type with none. *)
