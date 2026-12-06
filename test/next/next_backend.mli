(** The next form of each codec of {!Diff_backend.codecs}, the modules
    {!Wire_ocaml_next} and {!Wire_rust_next} print from {!Wire_gen.ir}, as forms
    of {!Diff_backend.S}: an operation whose members the tree holds is driven
    through the glue of today's form ({!Diff_glue}, {!Diff_rust}) and compared
    with the codec, any other is refused with the reason {!Wire_gen.left_out}
    gives for a member it calls. The refusals {!Diff_backend.Make.report} counts
    are the coverage of the next form. *)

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
  scans : Diff_ocaml.scan_ops list op;
      (** The walk of its fold and its [check'] as scanners, those it holds. *)
}
(** The members of the OCaml module of one codec that the glue drives, each
    operation as {!Diff_ocaml.t} holds it. *)

type rust = {
  id : int;  (** Its case in the Rust crate. *)
  outputs : string list;  (** The accessors its check reads, in order. *)
  names : (string * string) list;
      (** Each of {!field-outputs} with the name of its field in the codec. *)
  setters : string list;  (** The fields its setters write, in order. *)
  fold : string list;  (** The outputs its fold hands out, in order. *)
  refusals : (string * string) list;
      (** Each operation it refuses, with why: the reason {!Wire_gen.left_out}
          gives for a member the operation calls. *)
}
(** The Rust module of one codec that the crate drives. *)

(** What the F* proof says of one operation of a module. *)
type proof =
  | Refuse of string
      (** Refused: the node F* has no model of, or the member the tree lacks. *)
  | Prove of string list
      (** Stated by these F* modules, which must verify: the theorems of the
          members its glue calls, and the step module that types them, so that
          every read stays in bounds. *)

type fstar = {
  prefix : string;  (** Its F* modules' prefix. *)
  ocaml : (string * proof) list;  (** Each operation, of its OCaml tree. *)
  oxcaml : (string * proof) list;  (** Of its OxCaml tree. *)
}
(** The F* modules Wire_fstar prints for one codec. *)

(** The index test/next/gen.ml writes. *)
module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  (** The module of each sampled shape the generator accepts. *)

  val structured : (string * (unit -> members)) list
  (** The module of each structured case and schema. *)

  val refused : (string * string) list
  (** The codecs the generator refuses, with its reason. *)

  val rust : (string * rust) list
  (** The Rust module of each codec. *)

  val fstar : (string * fstar) list
  (** The F* modules of each codec. *)
end

val linked : bool
(** [linked] is [true] iff the Rust crate is linked, with [BUILD_RUST=1]:
    without it the Rust form drives nothing. *)

val proved : bool
(** [proved] is whether F* ran on the modules of the F* forms: only under
    BUILD_EVERPARSE=1. *)

(** The OCaml form. It reads a record only through its check, so it refuses
    {!Diff_backend.S.raw}, as the OCaml form of today does, and
    {!Diff_backend.S.set} for a record with no field
    {!Wire_gen.Records.settable} lists. *)
module Ocaml (_ : INDEX) : Diff_backend.S

(** The Rust form, through the crate {!Next_bridge} links: it refuses each
    operation whose members its tree lacks, {!Diff_backend.S.set} for a record
    with no field {!Wire_gen.Records.settable} lists, and
    {!Diff_backend.S.view}, as a Rust view borrows its bytes. Offsets are
    [i64]s, a negative one the end of input, which the machine drives as
    [`Unsigned]. *)
module Rust (_ : INDEX) : Diff_backend.S

(** The F* form of the tree of one target, [ox] for OxCaml: an operation whose
    modules F* verified ({!Next_proofs}) is proved equal to 3d.exe's parser for
    every input, so it runs as the OCaml form's, the code of the same tree; one
    whose proof fails raises, naming the module and F*'s error, on every input,
    as a mismatch fails; one F* refuses is refused with the node. Without
    BUILD_EVERPARSE=1 no proof runs, and every operation is refused. *)
module Fstar
    (_ : INDEX)
    (_ : sig
      val ox : bool
    end) : Diff_backend.S
