(** The Rust form of the differential fuzzer: the module {!Wire_rust} generates
    from a codec, compiled into a static library and driven through its single C
    entry point as {!Diff_backend.S}. *)

type case = {
  id : int;  (** Its number in the library. *)
  outputs : string list;  (** The outputs its views read, in order. *)
  full : string list;
      (** The outputs the fold of its module of every field hands out. *)
  selected : string list;
      (** The outputs the fold of its module of every other field hands out. *)
  checks : bool;  (** It has a module whose fold hands out no field. *)
  fixed : bool;  (** Its codec has a constant size. *)
  setters : string list;  (** The fields its setters write, in order. *)
  names : (string * string) list;
      (** Each scalar field of its root: the output its views name it by, and
          its name in the codec. *)
  reduce : bool;
      (** Its module of every field has the function [reduce] of
          {!Diff_ocaml.reduction}. *)
}
(** The generated modules of a codec. *)

(** {1 Operations}

    The operations of a case through [wire_rs_call], as {!Diff_backend.S}
    answers them. *)

val validate : case -> bytes -> int -> (unit, Wire.Error.t) result
(** [validate m buf off] is the validator of [m] at [off] in [buf]. *)

val decode : case -> bytes -> int -> (string, Wire.Error.t) result
(** [decode m buf off] is the record of [m] at [off] in [buf], encoded again by
    its encoder in the bytes its [size] measures. *)

val encode : case -> string -> bytes -> int -> (unit, string) result
(** [encode m s out off] writes at [off] in [out], with the encoder of [m], the
    record its decoder reads from [s]. *)

val check : case -> bytes -> int -> (string * string) list option
(** [check m buf off] is each scalar field of the root of [m], named as the
    codec names it, read through the accessors of the view at [off] in [buf], or
    [None] where the check refuses it. *)

val set : case -> string -> bytes -> int -> (unit, string) result
(** [set m s out off] writes, through the setters of [m], at [off] in [out],
    each field of {!field-setters} of the record the view of [s] reads. *)

val fold_ops :
  ?for_each:bool ->
  ?reduce:
    (int option ->
    int option ->
    bytes ->
    (string, Wire.Error.t * string) result) ->
  case ->
  int ->
  string * string list ->
  Diff_ocaml.scan_ops
(** [fold_ops ~for_each ~reduce m sel (name, outs)] is the fold [sel] of [m],
    named [name], handing out [outs], as {!Diff_ocaml.scan_ops}: on one frame,
    the slots of a stride, an index and back to back, through [fold], or through
    [for_each] with [for_each]. Its {!Diff_ocaml.field-scan_reduce} is [reduce]
    (defaults to none). *)

(** The index test/diff/gen_rust.ml writes: the modules of each structured case,
    schema and sampled shape, and the shapes the generator refused. *)
module type INDEX = sig
  val name : string
  (** [name] names the form. *)

  val structured : (string * case) list
  (** The modules of each structured case. *)

  val schemas : (string * case) list
  (** The modules of each schema of test/ocaml. *)

  val sampled : (string * case) list
  (** The modules of each sampled shape the generator accepts. *)

  val refused : (string * string) list
  (** The sampled shapes whose record module the generator refuses, with its
      reason. *)

  val scan_refused : (string * string) list
  (** The codecs whose modules the generator refuses, with its reason. *)
end

(** The Rust form of an index. A Rust view borrows its bytes, so none of them
    changes while it lives: it refuses {!Diff_backend.S.view}. Only the schema
    [checked] has an unchecked reader, the others refuse {!Diff_backend.S.raw}.
    Offsets are [usize]s. *)
module Backend (_ : INDEX) : Diff_backend.S
