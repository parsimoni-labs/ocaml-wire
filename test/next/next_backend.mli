(** The next form of each codec of {!Diff_backend.codecs}, the module
    {!Wire_ocaml_next} prints from {!Wire_gen.ir}, as forms of
    {!Diff_backend.S}: an operation whose members the tree holds is driven
    through the glue of today's form ({!Diff_glue}) and compared with the codec,
    any other is refused with the members it lacks. The refusals
    {!Diff_backend.Make.report} counts are the coverage of the next form. *)

type 'a op = 'a Diff_backend.op
(** An operation of the module, or why it is refused. *)

type members = {
  present : string list;  (** The functions the OCaml tree holds. *)
  validate : (bytes -> int -> (unit, Wire.Error.t) result) op;
  decode : (bytes -> int -> (string, Wire.Error.t) result) op;
  encode : (string -> bytes -> int -> unit) op;
  check : (string list * (bytes -> int -> bool * string list)) op;
      (** The outputs the accessors read, and the check that reads them. *)
  view : (bytes -> int -> (unit -> unit) option) op;
  set : (string list * (string -> bytes -> int -> unit)) op;
      (** The fields the setters write, and the function that writes them. *)
  scans : Diff_ocaml.scan_ops list;
      (** The walk of its fold and its [check'] as scanners, those it holds. *)
}
(** The members of the OCaml module of one codec that the glue drives, each
    operation as {!Diff_ocaml.t} holds it. *)

(** The index test/next/gen.ml writes. *)
module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  (** The module of each sampled shape the generator accepts. *)

  val structured : (string * (unit -> members)) list
  (** The module of each structured case and schema. *)

  val refused : (string * string) list
  (** The codecs the generator refuses, with its reason. *)

  val rust : (string * (string * string) list) list
  (** For the Rust tree of each codec, each operation it refuses for the members
      it lacks, with {!lacks}. *)
end

val lacks : ?dropped:string list -> string list -> string
(** [lacks ~dropped ms] is the reason an operation is refused whose members [ms]
    {!Wire_gen.ir} does not lower, and [dropped] (defaults to [[]]) it lowers
    but {!Wire_gen.closed} leaves out, as they call a member it does not lower.
*)

(** The OCaml form. It reads a record only through its check, so it refuses
    {!Diff_backend.S.raw}, as the OCaml form of today does, and
    {!Diff_backend.S.set} for a record with no field
    {!Wire_gen.Records.settable} lists. *)
module Ocaml (_ : INDEX) : Diff_backend.S

(** The Rust form: it refuses each operation, naming the members its tree lacks,
    or the glue that does not drive them yet, and {!Diff_backend.S.set} for a
    record with no field {!Wire_gen.Records.settable} lists. *)
module Rust (_ : INDEX) : Diff_backend.S
