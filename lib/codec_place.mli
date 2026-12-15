(** Where a view finds the record a layer holds.

    A layer is a field that holds a record. Once the record around it has passed
    its check, entering the layer tests only that the frame of the record it
    holds lies in the buffer, and, in a region, in the region. Internal to
    {!Codec}. *)

open Codec_repr

(** Where a layer's record starts in the record around it. *)
type place =
  | At of int  (** At a constant offset, with no gate. *)
  | Walked of (bytes -> int -> int)
      (** Where the walk of the record around it finds it, [-1] when it is
          absent. *)
  | Locate of (runtime -> Input_end.t -> bytes -> int -> int)
      (** Read from the record's bytes, for a record without a walk. *)

type sub = {
  place : place;
  present : (runtime -> Input_end.t -> bytes -> int -> bool) option;
      (** The gate of the field, where [place] does not test it. *)
  sub_frame : int;  (** The frame of the record it holds. *)
  region : (runtime -> Input_end.t -> bytes -> int -> int) option;
      (** The size of the region that holds the record, read from the record
          around it, for a field sized by {!Types.Single_elem}. *)
}
(** A layer of one field. *)

type sub_layer = One of sub | Chain of sub list

val region :
  frame:int ->
  prefix:(string * packed_scalar) list ->
  int Types.expr ->
  (runtime -> Input_end.t -> bytes -> int -> int) option
(** [region ~frame ~prefix e] is the size [e] of a region, read from the record
    around it, whose frame of [frame] bytes holds the fixed-offset fields
    [prefix] names: a constant, or the walk's closed form of those fields
    ({!Codec_walk.size}). [None] when [e] has neither. *)

val enter : sub -> bytes -> int -> int
(** [enter s buf r] is where the record [s] holds starts under the record at
    [r], or [-1] when it is absent or its frame does not lie in [buf]. Its gate
    and its place read no parameter. *)

val enter_with : runtime -> sub -> bytes -> int -> int
(** [enter_with rt s buf r] is {!enter} with the gate and the place of [s] read
    with the parameters of [rt]. *)

val sub_bytes : sub_layer -> bytes -> int -> int
(** [sub_bytes l buf r] is {!enter} through each sub of [l]. *)

val enter_window :
  runtime -> sub_layer -> Input_end.t -> bytes -> int -> int * Input_end.t
(** [enter_window rt l input_end buf r] is where the records of [l] under the
    record at [r] start, and the end of the bytes the last one has: those its
    window [input_end] has, and no more than each region around it holds. [-1]
    where one is absent, or its frame does not lie in those bytes. *)

val region_stop :
  runtime ->
  (runtime -> Input_end.t -> bytes -> int -> int) ->
  Input_end.t ->
  bytes ->
  int ->
  int ->
  int
(** [region_stop rt size input_end buf r o] is the end of the window of a record
    a region of [size] bytes holds at [o] under the record at [r]: that of
    [input_end], or the region's where it is smaller; [-1] where [size] does not
    evaluate. *)
