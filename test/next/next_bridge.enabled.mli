(** The Rust crate of the next form, linked through [wire_rs_call] with
    BUILD_RUST=1: each operation of the case [id] as {!Diff_rust} drives it. *)

val linked : bool
(** [linked] is [true] where the crate is linked. Every other value raises
    [Invalid_argument] where it is not. *)

val validate : id:int -> bytes -> int -> (unit, Wire.Error.t) result
(** [validate ~id buf off] is [validate] of the case [id]. *)

val decode : id:int -> bytes -> int -> (string, Wire.Error.t) result
(** [decode ~id buf off] is the record the decoder of the case [id] reads at
    [off], written again by its encoder in the bytes its size measures. *)

val encode : id:int -> string -> bytes -> int -> (unit, string) result
(** [encode ~id s out off] writes at [off] in [out], with the encoder of the
    case [id], the record its decoder reads from [s]. *)

val check :
  id:int ->
  outputs:string list ->
  names:(string * string) list ->
  bytes ->
  int ->
  (string * string) list option
(** [check ~id ~outputs ~names buf off] is each of [outputs], the accessors of
    the view [check] answers at [off], named as [names] names it in the codec,
    or [None] where [check] refuses the record. *)

val set : id:int -> string -> bytes -> int -> (unit, string) result
(** [set ~id s out off] writes at [off] in [out], through the setters of the
    case [id], each field they write of the view of [s]. *)

val scans : id:int -> outputs:string list -> Diff_ocaml.scan_ops list
(** [scans ~id ~outputs] is the [fold] of the case [id], handing out [outputs],
    on one frame, the slots of a stride, an index and back to back, and the same
    through its [for_each]. *)
