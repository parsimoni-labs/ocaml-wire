(** The F* proof that a generated module is the codec's 3D parser, in bounds and
    total: replaces [Wire_ocaml.fstar]. *)

val files : ?codec:string -> Wire_gen.t -> (string * string) list
(** [files ~codec m] is each F* file of the proof of [m]'s first fold for the
    OCaml and OxCaml targets, against the F* module [codec] (defaults to the
    codec's name) that 3d.exe writes. Raises [Invalid_argument] naming a node it
    cannot prove. *)

val main : Wire_gen.t list -> unit
(** [main ms] is a generator's command line, [gen.exe DIR]: it writes the files
    of each of [ms] in [DIR]. *)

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
end
