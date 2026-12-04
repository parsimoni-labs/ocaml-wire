(** The one module generated for a codec, whatever its shape.

    Its parts are written from the codec's plan, each where the plan has it: the
    fold, the check and the views of every codec the walk covers, and the
    members a fixed record of named scalars adds. Internal to {!Wire_ocaml}. *)

open Wire_gen.Plan

type target = [ `OCaml | `OxCaml ]

type t
(** The module of a codec. *)

val v :
  ?target:target ->
  ?simd:bool ->
  ?maps:(string * string * typ) list ->
  ?folds:'a Wire_gen.Parts.fold list ->
  ?reduces:Reduce_module.t list ->
  ?require:Wire_gen.Parts.require ->
  'a Wire.Codec.t ->
  t
(** [v ?target ?simd ?maps ?folds ?reduces ?require c] is the module of [c],
    with [folds] and [reduces]; see {!Wire_ocaml.v}. It refuses what
    {!Wire_gen.Parts.v} refuses, and [~simd] on a target other than OxCaml.
    Raises [Invalid_argument] with
    ["Wire_ocaml: cannot specialise <codec>: <reason>"]. *)

val ml : ?decide:(Decision.t -> unit) -> t -> string
(** [ml ?decide t] is the source of [t]. [decide] is given each decision its
    walks take, in the order it writes them. *)

val mli : t -> string
(** [mli t] is the interface of [ml t]. *)

val views : t -> Wire_gen.Records.t option
(** [views t] is the views of [t], if its walk covers its codec. *)
