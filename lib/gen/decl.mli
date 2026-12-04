(** A generated module as declared: a codec with its folds, reductions and maps,
    once for every language. Internal to {!Wire_gen}, which documents each
    value. *)

(** A field a fold hands out: by the codec's fields, or by the accessor names
    from the codec down. *)
type path = Fields of string list | Accessors of string list

type 'r fold = { name : string; paths : 'r Wire.Codec.t -> path list }
(** A fold: its name and its fields, found in the codec it is declared with. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of [fields].
*)

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is the fold of the fields [paths] name by their
    accessors joined with ['.'], for the fuzzers that build codecs at run time
    and so hold no {!Wire.Codec.fields}. *)

type reduction = R : 'a Wire.Private.Reduce.t -> reduction
type reduce = { name : string; reduction : reduction }

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the reduction [name] (defaults to ["reduce"]). *)

type typ = Typ : 'a Wire.typ -> typ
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
    }
      -> t

val v :
  ?name:string ->
  ?simd:bool ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?maps:map list ->
  'r Wire.Codec.t ->
  t
(** [v c] declares the module of [c]. Raises [Invalid_argument] for a codec no
    backend covers. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the name of [t]'s module. *)

val name : t -> string
(** [name t] is the name of [t]'s module. *)
