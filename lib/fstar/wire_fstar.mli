(** The F* proof that a generated module is the codec's 3D parser, in bounds and
    total.

    [proofs/fstar-gen/README.md] states the theorem and
    {{:https://github.com/parsimoni-labs/ocaml-wire/blob/main/proofs/fstar-gen/README.md#what-is-trusted}what
     the proof trusts}. *)

val files : ?codec:string -> Wire_gen.t -> (string * string) list
(** [files ~codec m] is each F* file of the proof of [m]'s first fold for the
    OCaml and OxCaml targets, against the F* module [codec] (defaults to the
    codec's name) that 3d.exe writes. Raises [Invalid_argument] naming a node it
    cannot prove. *)

val main : Wire_gen.t list -> unit
(** [main ms] is a generator's command line, [gen.exe DIR]: it writes the files
    of each of [ms] in [DIR]. *)

(**/**)

(** {1 Private} *)

module Private : sig
  val files :
    codec:string ->
    Wire.Private.Types.struct_ ->
    (Wire_gen.Target.t * Wire_gen.Ir.modl) list ->
    ((string * string) list, string) result
  (** [files ~codec s modules] is each F* file of the proof of the trees
      [modules] of each target, for a test that builds its trees by hand. The
      error names the node F* has no model for. *)

  (** What the proof covers of a member: it is printed, F* checks its type, and
      these modules state its theorems; or it is refused, why. *)
  type status = Proved of string list | Refused of string

  val coverage :
    Wire.Private.Types.struct_ ->
    (Wire_gen.Target.t * Wire_gen.Ir.modl) list ->
    (string * (string * status) list) list
  (** [coverage s modules] is, for each target, each function of its module and
      what the proof covers of it. *)

  val refusals : (string * string) list
  (** [refusals] is each node, type or shape of a code tree F* has no model for,
      with the reason. *)
end
