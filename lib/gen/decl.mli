(** A generated module as declared: a codec with its folds, reductions and maps,
    once for every language. Internal to {!Wire_gen}, which documents each
    value. *)

(** A field a fold hands out: by the accessor names from the codec down, joined
    with ['.'], or by the codec's names of the fields. *)
type path = Parts.path = Accessors of string | Fields of string list

type 'r fold = 'r Parts.fold = {
  name : string;
  paths : 'r Wire.Codec.t -> path list;
}
(** A fold: its name and its fields, found in the codec it is declared with. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of [fields].
*)

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is the fold of the fields [paths] name by their
    accessors joined with ['.'], for the fuzzers that build codecs at run time
    and so hold no {!Wire.Codec.fields}. *)

type reduction = Parts.reduction = R : 'a Wire.Private.Reduce.t -> reduction
type reduce = Parts.reduce = { name : string; reduction : reduction }

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the reduction [name] (defaults to ["reduce"]). *)

type typ = Plan.typ = Typ : 'a Wire.typ -> typ
type map = { path : string; typ : string; wire : typ }

val map : string -> typ:string -> 'a Wire.typ -> map
(** [map path ~typ m] is the map [m] the OCaml module calls at [path]. *)

type t =
  | T : {
      name : string;
      simd : bool;
      folds : 'r fold list;
      reduces : reduce list;
      maps : map list option;
      codec : 'r Wire.Codec.t;
      parts : Parts.t;  (** What the module holds of [codec]. *)
    }
      -> t

val make :
  ?name:string ->
  ?simd:bool ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?maps:map list ->
  'r Wire.Codec.t ->
  t
(** [make c] declares the module of [c], named [name] (defaults to the module of
    [c]'s records lower-cased, {!Records.module_of_codec}). Raises
    [Invalid_argument] with ["Wire_gen: cannot specialise <codec>: <reason>"]
    for each reason {!Parts.make} gives: what [Wire_ocaml.make] refuses, but for
    [~simd] on a target other than OxCaml, which depends on the target and which
    [Wire_ocaml] refuses. *)

val map_types : t -> (string * string) list
(** [map_types t] is the OCaml type of the values of each map of [t], by its
    path. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the name of [t]'s module. *)

val name : t -> string
(** [name t] is the name of [t]'s module. *)
