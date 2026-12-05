(** The F* form of each codec of {!Diff_backend.codecs}: the proof {!Wire_fstar}
    prints of the tree {!Wire_gen.ir} lowers for one target, gating the OCaml
    form of the same codec. An operation whose F* modules verified runs as the
    OCaml form's; one whose proof fails raises on every input, as a mismatch
    fails; one F* refuses is refused with the node it has no model of. *)

(** What the F* proof says of one operation of a module. *)
type proof =
  | Refuse of string
      (** Refused: the node F* has no model of, or why the tree is refused. *)
  | Prove of string list
      (** Stated by these F* modules, which must verify: the theorems of the
          members its glue calls, and the step module that types them, so that
          every read stays in bounds. *)

type case = {
  prefix : string;  (** Its F* modules' prefix. *)
  ocaml : (string * proof) list;  (** Each operation, of its OCaml tree. *)
  oxcaml : (string * proof) list;  (** Of its OxCaml tree. *)
}
(** The F* modules {!Wire_fstar} prints for one codec. *)

(** The index fuzz/diff/fstar/gen.ml writes. *)
module type INDEX = sig
  val cases : (string * case) list
  (** The F* modules of each codec, by its label. *)

  val refused : (string * string) list
  (** The codecs {!Wire_gen.v} refuses, with its reason. *)
end

val proved : bool
(** [proved] is whether F* ran on the modules of the index: only under
    BUILD_EVERPARSE=1. *)

(** The F* form of the tree of one target, [ox] for OxCaml, over the OCaml form
    of the index [O]. Without BUILD_EVERPARSE=1 no proof runs, and every
    operation is refused. *)
module Make
    (_ : Diff_backend.OCAML_INDEX)
    (_ : INDEX)
    (_ : sig
      val ox : bool
    end) : Diff_backend.S
