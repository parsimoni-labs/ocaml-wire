(** One differential fuzzer for every form of a codec.

    A form is the interpreted codec ({!Reference}), or the code a generator
    writes from it: the OCaml and the OxCaml {!Wire_ocaml} writes, the Rust
    {!Wire_rust} writes. Every form is driven through {!S}, on the same codecs
    ({!codecs}), with the same inputs and the same properties ({!Make}); a form
    that refuses a codec, or has no operation for it, says why, and the report
    fails on a refusal its generator does not document. The interpreted form is
    the reference every other one is compared with, and runs every property
    alone too. *)

(** {1 Forms} *)

type outputs = (string * string) list
(** The fields a check hands out, each read through its accessor and shown: an
    integer in decimal, a bit as [0] or [1], a byte array quoted. Values cross
    as strings, so a field of a type a form's glue cannot show is read but not
    compared. *)

type refusal = string
(** Why an encoder or a setter refused a record: the error it names, shown, or
    the message of its [Invalid_argument]. *)

type 'a op = ('a, string) result
(** An operation of a form for one codec, or why the form refuses it. A refusal
    stands only where the interpreted form refuses the codec too, or where the
    generator documents it ({!S.refused}, {!S.scan_refused}, {!S.scope}): any
    other is a skip, and {!Make.report} fails on it. *)

(** The operations of one form of a codec, on bytes and offsets. Every form has
    every operation; a record crosses the boundary as the bytes the codec
    encodes it to, and an operation raises only [Invalid_argument], where the
    form documents it. *)
module type S = sig
  type t
  (** The type for the form of one codec. *)

  val name : string
  (** [name] names the form in reports and failures. *)

  val offsets : [ `Signed | `Unsigned ]
  (** How the form reads an offset: [`Signed] as an OCaml [int], a negative one
      refused as {!Wire.Codec.decode} refuses it; [`Unsigned] as a [usize],
      where [-k] is [k] before the end of the address space. *)

  val find : string -> Fuzz_gen.packed option -> t
  (** [find label p] is the form of the codec [label], [p] when it is a sampled
      shape. *)

  val refused : (string * string) list
  (** The sampled shapes whose record module the generator documents it refuses,
      with the reason its record operations give. *)

  val scan_refused : (string * string) list
  (** The codecs whose folds the generator documents it refuses, with the reason
      {!scans} gives. *)

  val scope : (string * string) list
  (** The operations the form refuses for every codec, each with the reason the
      generator documents. *)

  val validate : t -> (bytes -> int -> (unit, Wire.Error.t) result) op
  (** [validate t] is the form's validator: whether the record at an offset
      passes its checks. *)

  val decode : t -> (bytes -> int -> (string, Wire.Error.t) result) op
  (** [decode t] is the form's decoder: the record at an offset, encoded again
      by the form's own encoder in the bytes its [size] measures. *)

  val encode : t -> (string -> bytes -> int -> (unit, refusal) result) op
  (** [encode t] is the form's encoder: it writes at an offset in a buffer the
      record that the bytes it is given encode. *)

  val check : t -> (bytes -> int -> outputs option) op
  (** [check t] is the form's check and accessors: the fields of the record at
      an offset in the bytes to the end of the buffer, read through its view, or
      [None] where the check refuses it. *)

  val view : t -> (bytes -> int -> (unit -> unit) option) op
  (** [view t] is the form's view: it checks the record at an offset and answers
      a function that reads every field of that view in the bytes the buffer
      holds when it is called, which may have changed since the check. *)

  val set :
    t -> (string list * (string -> bytes -> int -> (unit, refusal) result)) op
  (** [set t] is the fields the form's setters write and the function that
      writes them, in the record at an offset in a buffer, which passes its
      check, from the record that the bytes it is given encode. *)

  val raw : t -> (bytes -> bytes -> int -> (unit, refusal) result) op
  (** [raw t] is the form's unchecked encoder: it encodes at an offset in a
      buffer the record whose fields lie in its source as the codec lays them
      out, read with no check: a record that may break the codec's constraints.
  *)

  val scans : t -> Diff_ocaml.scan_ops list op
  (** [scans t] is the form's folds, views and values as scanners. *)
end

module Reference : S
(** The interpreted form: {!Wire.Codec} and {!Wire.View}. It has no unchecked
    reader, so it refuses {!S.raw}: the property that encodes a record breaking
    the codec's constraints takes its value directly. It is the scanners'
    reference, so it refuses {!S.scans}. *)

(** The index of the OCaml modules {!Wire_ocaml} writes for the codecs, as
    test/diff/gen_ocaml.ml writes it: the module of each codec it accepts, the
    scanners of each sampled shape and structured case, and what it refused. *)
module type OCAML_INDEX = sig
  val name : string
  (** [name] names the form. *)

  val covered : (string * (Fuzz_gen.packed -> Diff_ocaml.t)) list
  (** The module of each sampled shape the generator accepts. *)

  val refused : (string * string) list
  (** The sampled shapes the generator refuses, with its reason. *)

  val scanners : (string * (unit -> Diff_ocaml.scan_ops list)) list
  (** The scanners of each structured case and schema. *)

  val sampled_scanners :
    (string * (Fuzz_gen.packed -> Diff_ocaml.scan_ops list)) list
  (** The scanners of each sampled shape the generator accepts. *)

  val scan_refused : (string * string) list
  (** The sampled shapes whose scanners the generator refuses, with its reason.
  *)
end

(** {2 Glue}

    The operations of {!S} from the functions of a generated OCaml module, as
    {!Diff_ocaml.t} holds them. *)

val no_setter : string
(** [no_setter] is why a generated form refuses {!S.set} for a record:
    {!Wire_gen.Records.settable} lists no field of it. *)

val encoder :
  (string -> bytes -> int -> unit) ->
  string ->
  bytes ->
  int ->
  (unit, refusal) result
(** [encoder encode s b o] is [encode s b o], as {!S.encode} answers it: its
    [Invalid_argument] is the refusal the interpreted form names. *)

val checker :
  string list ->
  (bytes -> int -> bool * string list) ->
  bytes ->
  int ->
  outputs option
(** [checker reads checked b o] is each output of [reads] with the value
    [checked b o] reads, as {!S.check} answers it, or [None] where its check
    fails. *)

val setter :
  (string -> bytes -> int -> unit) ->
  string ->
  bytes ->
  int ->
  (unit, refusal) result
(** [setter set s b o] is [set s b o], as the function of {!S.set} answers it:
    its [Invalid_argument] or the error it raises as {!Diff_ocaml.Refused} is
    its refusal. *)

(** The OCaml form, or the OxCaml one, of an index. A generated module reads a
    record only through its check, so it refuses {!S.raw}; it has a setter only
    for a field {!Wire_gen.Records.settable} lists, so it refuses {!S.set} for a
    record with none. *)
module Ocaml (_ : OCAML_INDEX) : S

(** {1 The codecs} *)

type codec
(** The type for a codec every form is driven on. *)

val codecs : codec list
(** [codecs] is every sampled shape of {!Diff_ocaml.scan_codecs}, every
    structured case of {!Diff_codecs.scan_cases} and the scanned schemas of
    test/ocaml. *)

val label : codec -> string
(** [label c] is [c]'s label in the generators' indexes. *)

(** {1 Regressions} *)

type regression = {
  codec : string;  (** The label of the codec. *)
  input : string;  (** The input a form fails on. *)
  property : string;  (** The property it fails, as {!Make} names it. *)
}
(** The type for an input a form was found to fail on. *)

val regressions : regression list
(** [regressions] is every input a form was found to fail on, each replayed on
    every form by {!Make.run}. *)

(** {1 The fuzzer} *)

(** What a form's report found. *)
type verdict =
  | Covered  (** Every operation driven or refused with a documented reason. *)
  | Skipped  (** An operation refused with no documented reason. *)
  | Fatal
      (** A codec in the generator's documented scope refused, or a shape
          neither scanned nor refused. *)

module Make (_ : S) : sig
  val cases : unit -> (string * (bytes -> unit)) list
  (** [cases ()] is one case per codec of {!codecs}: on each input, every
      property of the form of the codec, each compared with {!Reference}. *)

  val report : unit -> verdict
  (** [report ()] prints every refusal of the form, for how many codecs and why,
      runs each codec's boundary corpus, and is {!Fatal} where it prints a
      [FATAL] line, {!Skipped} where the form skips an operation (refuses it
      where neither the interpreted form refuses nor its generator documents the
      refusal), and {!Covered} otherwise. *)

  val run : unit -> unit
  (** [run ()] is {!report}, outside AFL, then the suite of {!cases} and a case
      per {!regressions} on its input alone. *)
end
