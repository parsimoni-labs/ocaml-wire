(** The one module generated for a codec, whatever its shape.

    Its parts are written from the codec's plan, each where the plan has it: the
    fold, the check and the views of every codec the walk covers, and the
    members a fixed record of named scalars adds. Internal to {!Wire_ocaml}. *)

open Wire_gen.Plan

type target = [ `OCaml | `OxCaml ]

type require = [ `Record | `Walk | `Any ]
(** The part a caller needs: the fixed record's members, the walk, or either. *)

type t
(** The module of a codec. *)

type spec = {
  name : string;  (** The name of the fold. *)
  paths : path list;  (** The fields it hands out, by their paths. *)
}
(** A fold a module declares. *)

(** A path: the names of the accessors from the codec down, joined with ['.'],
    or the codec's names of the fields. *)
and path = Accessors of string | Fields of string list

val v :
  ?target:target ->
  ?simd:bool ->
  ?maps:(string * string * typ) list ->
  ?folds:spec list ->
  ?reduces:Reduce_module.t list ->
  require:require ->
  codec:string ->
  'a Wire.Codec.t ->
  t
(** [v ?target ?simd ?maps ?folds ?reduces ~require ~codec c] is the module of
    [c], with [folds] and [reduces]; see {!Wire_ocaml.v}. A fold and a reduction
    need the walk. Raises [Invalid_argument] naming the field and the reason
    when [c] has no part [require] names, for a path no fold reads, and for a
    fold name a value of the module or another fold defines. *)

val ml : ?decide:(Decision.t -> unit) -> t -> string
(** [ml ?decide t] is the source of [t]. [decide] is given each decision its
    walks take, in the order it writes them. *)

val mli : t -> string
(** [mli t] is the interface of [ml t]. *)

val views : t -> Wire_gen.Records.t option
(** [views t] is the views of [t], if its walk covers its codec. *)
