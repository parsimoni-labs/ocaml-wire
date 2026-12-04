(** The next form of each codec of {!Diff_backend.codecs}, the module
    {!Wire_ocaml_next} prints from {!Wire_gen.ir}, as forms of
    {!Diff_backend.S}: an operation whose members the tree holds is driven and
    compared with the codec, any other is refused with the members it lacks. The
    refusals {!Diff_backend.Make.report} counts are the coverage of the next
    form. *)

type members = {
  present : string list;  (** The functions the OCaml tree holds. *)
  validate : (bytes -> int -> (unit, Wire.Error.t) result) option;
      (** The module's [validate], where the tree holds it. *)
  scans : Diff_ocaml.scan_ops list;
      (** The walk of its fold and its [check'] as scanners, those it holds. *)
}
(** The members of the OCaml module of one codec that the glue drives. *)

(** The index test/next/gen.ml writes. *)
module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  (** The module of each sampled shape the generator accepts. *)

  val structured : (string * (unit -> members)) list
  (** The module of each structured case and schema. *)

  val refused : (string * string) list
  (** The codecs the generator refuses, with its reason. *)

  val rust : (string * string list) list
  (** The functions the Rust tree of each codec holds. *)
end

val lacks : string list -> string
(** [lacks ms] is the reason an operation that needs the members [ms] is
    refused. *)

(** The OCaml form. It reads a record only through its check, so it refuses
    {!Diff_backend.S.raw}, as the OCaml form of today does. *)
module Ocaml (_ : INDEX) : Diff_backend.S

(** The Rust form: it refuses each operation, naming the members its tree lacks,
    or the glue that does not drive them yet. *)
module Rust (_ : INDEX) : Diff_backend.S
