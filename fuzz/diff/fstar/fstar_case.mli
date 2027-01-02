(** What the F* proof {!Wire_fstar} prints of each codec of
    {!Diff_backend.codecs} says of each of its operations: the index
    test/diff/gen_fstar.exe writes and {!Diff_fstar} reads. Apart from
    {!Diff_fstar} so that the generator does not link what reads the proofs'
    results, which F* computes from the generator's output. *)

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

(** The index test/diff/gen_fstar.exe writes. *)
module type INDEX = sig
  val cases : (string * case) list
  (** The F* modules of each codec, by its label. *)

  val refused : (string * string) list
  (** The codecs {!Wire_gen.make} refuses, with its reason. *)
end
