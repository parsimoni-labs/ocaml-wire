(** The walk of a record without parameters.

    One pass over a record's fields that checks and reads each once, in field
    order, with a cursor ({!Types.cursor}) that a sub-codec leaves at its end,
    or with none when it only checks. Sizes and conditions are closures of the
    buffer and the record's offset, each one direct call. A walk that does not
    accept raises the error the check pass raises, in the same order. Internal
    to {!Codec}. *)

open Codec_repr

val unwalked : unit -> 'a
(** [unwalked ()] raises {!Types.Unwalked}. *)

val size :
  size:int ->
  (string * packed_scalar) list ->
  int Types.expr ->
  bytes ->
  int ->
  int
(** [size ~size prefix e buf base] is [e] over the fixed-offset fields [prefix]
    names, in the record at [base] of [buf], whose frame of [size] bytes the
    walk has checked, as the layout pass evaluates a size. An unsigned
    big-endian field of a frame of at least 8 bytes is read as bits of a word of
    the frame, in the operator that reads it. [size ~size prefix e] raises
    [Exit] when [e] reads anything else. *)

type gates = (bool Types.expr * int) list
(** The gates of a record evaluated so far, in field order. *)

val no_gates : gates
(** [no_gates] is the gates of a record before its first. *)

val gate :
  size:int ->
  gates:gates ->
  (string * packed_scalar) list ->
  bool Types.expr ->
  (Types.cursor -> bool) * (bytes -> int -> bool) * gates
(** [gate ~size ~gates prefix e] is [(g, check, gates')]: [g c] is {!size} for
    the presence condition [e], reading the answer of each gate of [gates] it
    holds from the cursor's {!Types.field-wgates} rather than evaluating it
    again, and recording its own answer there; [check buf base] is [e] evaluated
    whole, for a walk with no cursor and a place; [gates'] is [gates] with [e].
    Every gate of a record is evaluated in field order, so a gate is evaluated
    before any other reads its answer. *)

val cond :
  size:int ->
  (string * packed_scalar) list ->
  bool Types.expr ->
  (Types.cursor -> bool) * (bytes -> int -> bool)
(** [cond ~size prefix e] is a constraint or a [where] clause over the fields
    [prefix] names, read as {!size} reads them, in its two forms: in the record
    at the cursor, and in the record at an offset of a buffer.
    [cond ~size prefix e] raises [Exit] when [e] reads anything else, a [sizeof]
    included. *)

val cond_at :
  (string * packed_scalar) list ->
  bool Types.expr ->
  size:int ->
  (Types.cursor -> bool) * (bytes -> int -> bool)
(** [cond_at prefix e ~size] is [cond ~size prefix e], for a record whose frame
    size is known later. [cond_at prefix e] raises [Exit] where {!cond} does. *)

(** The kind of value a byte span reads as. *)
type _ span =
  | Slice_span : Bytesrw.Bytes.Slice.t span
  | String_span : string span

type sized = {
  at : Types.cursor -> int;  (** The size in the record at the cursor. *)
  of_bytes : bytes -> int -> int;
      (** The size in the record at an offset of a buffer. *)
}
(** A size in its two forms: of the cursor, for the walks that read, and of the
    buffer and the record's offset, for [wskip]. *)

val sized : size:int -> (string * packed_scalar) list -> int Types.expr -> sized
(** [sized ~size prefix e] is {!size}[ ~size prefix e] in its two forms. *)

val span : 'a span -> sized -> 'a Types.walk
(** [span kind size] walks the span of [size] bytes at the cursor. Raises
    [Parse_error] when it does not fit before the cursor's [wend]. *)

val gated_span :
  (Types.cursor -> bool) ->
  (bytes -> int -> bool) ->
  'a span ->
  sized ->
  'a option Types.walk
(** [gated_span present check kind size] walks {!span}[ kind size] at the cursor
    [c] when [present c] holds, in one closure with the test, and checks it with
    no cursor when [check buf base] holds; an absent field takes no bytes, here
    and in the two below. *)

val gated_region :
  (Types.cursor -> bool) ->
  (bytes -> int -> bool) ->
  at_most:bool ->
  name:string option ->
  sized ->
  'a Types.walk ->
  'a option Types.walk
(** [gated_region present check ~at_most ~name size sub] walks
    {!region}[ ~at_most ~name size sub] at the cursor [c] when [present c]
    holds, in one closure with the test. *)

val gated_sub :
  (Types.cursor -> bool) ->
  (bytes -> int -> bool) ->
  name:string option ->
  'a Types.walk ->
  'a option Types.walk
(** [gated_sub present check ~name w] walks {!sub}[ ~name w] when [present c]
    holds, in one closure with the test. *)

val moving :
  name:string option ->
  frame:int ->
  (string * packed_scalar) list ->
  'a Types.typ ->
  'a Types.walk * walk_move
(** [moving ~name ~frame prefix typ] is the walk of a field of type [typ] the
    cursor moves over, a byte span, a sub-codec in a region or one measuring
    itself, in a record of frame [frame] whose fixed-offset fields are [prefix],
    and how the cursor goes past it once the record's checks have passed. A
    region or a sub-codec names its errors with [name], as {!region} does.
    Raises [Exit] for any other type. *)

val gated_moving :
  name:string option ->
  frame:int ->
  (string * packed_scalar) list ->
  (Types.cursor -> bool) ->
  (bytes -> int -> bool) ->
  'a Types.typ ->
  'a option Types.walk * walk_move
(** [gated_moving ~name ~frame prefix present check typ] is {!moving} under the
    gate [present], [check] with no cursor: an absent field takes no bytes. *)

val region :
  at_most:bool -> name:string option -> sized -> 'a Types.walk -> 'a Types.walk
(** [region ~at_most ~name size sub] walks the sub-codec [sub] in the region of
    [size] bytes at the cursor [c], against the region's end: it must end there,
    or before it when [at_most]. [c] goes on at the region's end. With
    [name = Some n], an error under its [wnames] walk carries [n] in its field
    path; {!val-sub} and {!val-fixed_sub} name theirs alike. *)

val sub : name:string option -> 'a Types.walk -> 'a Types.walk
(** [sub ~name w] walks the sub-codec [w] at the cursor, which it leaves at its
    end. *)

val fixed_sub :
  ?at_most:bool ->
  ?size:int ->
  name:string option ->
  int ->
  'a Types.walk ->
  'a Types.walk
(** [fixed_sub ~at_most ~size ~name off w] walks the sub-codec [w] at offset
    [off] of the record at the cursor, leaving the cursor where it was. With
    [size], [w] walks in a region of [size] bytes, which it must not pass, nor
    fall short of unless [at_most] (default [true]). *)

(** How the walk reads each field of a record, in field order. *)
type (_, _) readers =
  | Nil : ('r, 'r) readers
  | Cons :
      (Types.cursor -> 'a) * ('rest, 'result) readers
      -> ('a -> 'rest, 'result) readers

val readers :
  names:bool -> ('full, 'result) walk_readers -> ('full, 'result) readers
(** [readers ~names r] is how the walk reads the fields [r] describes: a
    sub-codec by its [wnames] walk when [names], by its [wvalue] one otherwise.
*)

val stage : 'mid -> ('mid, 'result) readers -> (Types.cursor -> 'result) option
(** [stage f readers] reads the fields of the record at the cursor's [wbase] and
    applies [f] to them, with a direct call per field and one saturated call of
    [f]. [None] past 32 fields. *)

val record :
  n_params:int ->
  min_size:int ->
  prefix:(string * packed_scalar) list ->
  where:bool Types.expr option ->
  fail:(Input_end.t -> bytes -> int -> unit) ->
  unfit:(Input_end.t -> bytes -> int -> unit) ->
  'full ->
  ('full, 'r) walk option ->
  ('r Types.walk * (string * (bytes -> int -> int)) list) option
(** [record ~n_params ~min_size ~prefix ~where ~fail ~unfit make w] is the walk
    of a sealed record of at least [min_size] bytes, built by [make] from the
    fields [w] reads: its frame, the checks of its fixed-offset fields, its
    [where] clause, then each field in order. Its [wvalue] and [wskip] raise
    {!Types.Unwalked} at the first check that fails; its [wnames] raises that
    check's error, which for a check of a fixed-offset field, or an expression
    that raises, [fail input_end buf off], the record's check pass, raises, and
    for a frame that does not fit, [unfit input_end buf off]. Its [wskip] makes
    the same checks and reads only the fields they read. With it, where the walk
    finds each field it walks or gates, as {!Codec_repr.compiled}'s [places].
    [None] when the record has parameters, no walk, more than 32 fields, or a
    [where] clause reading anything but the fields [prefix] names. *)

val decode : 'r Types.walk -> (bytes -> int -> 'r) -> bytes -> int -> 'r
(** [decode walk general buf off] is the record [walk] reads at [off], or
    [general buf off] when [walk] cannot name the error of a record it refuses.
    A record [wvalue] refuses is walked again by [wnames], for its error and the
    field path of that error. *)

val error : 'r Types.walk -> (bytes -> int -> unit) -> bytes -> int -> unit
(** [error walk general buf off] raises the error {!decode} raises for the
    record at [off]: the one [wnames] names, or [general buf off]'s where
    [wnames] cannot name it. Returns when neither raises an error. *)

val accepts : 'r Types.walk -> bytes -> int -> Input_end.t -> bool
(** [accepts walk buf off stop] is [true] iff the [wskip] of [walk] accepts the
    record at [off] in the bytes of [buf] before [stop]. *)

val end_of : 'r Types.walk -> bytes -> int -> Input_end.t -> int
(** [end_of walk buf off stop] is where the record at [off] ends when {!accepts}
    accepts it, and [-1] otherwise. *)
