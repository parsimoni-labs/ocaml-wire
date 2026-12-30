(** The parts of the module of a codec, whatever the language: the members of a
    fixed record and the walk, with the fields each fold hands out and those
    each reduction reads; and the reasons a module is refused, which depend on
    no target. *)

open Plan

val refuse : by:string -> codec:string -> string -> 'a
(** [refuse ~by ~codec reason] raises [Invalid_argument] with
    ["<by>: cannot specialise <codec>: <reason>"]. *)

(** {1 The names the module defines} *)

val own_names : string list
(** [own_names] is the names the members of a fixed record define. *)

val step_of : string -> string
(** [step_of name] is the name of the walks of the fold [name]: [fold_step] for
    [fold], as the F* rendering names it, and [<name>_step] for any other. *)

val iter_of : string -> string
(** [iter_of name] is the name of the iter beside the fold [name]: [iter] beside
    [fold], as [List.iter] beside [List.fold_left], and [<name>_iter] beside any
    other. *)

val for_each_of : string -> string
(** [for_each_of name] is the name of the Rust iter beside the fold [name]:
    [for_each] beside [fold], as [Iterator::for_each] beside [Iterator::fold],
    and [<name>_for_each] beside any other. *)

(** {1 A module as declared} *)

(** A field a fold hands out: by the accessor names from the codec down, joined
    with ['.'], or by the codec's names of the fields. *)
type path = Accessors of string | Fields of string list

type 'r fold = { name : string; paths : 'r Wire.Codec.t -> path list }
(** A fold: its name and its fields, found in the codec it is declared with. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of [fields].
*)

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is the fold of the fields [paths] name by their
    accessors joined with ['.']. *)

type reduction = R : 'a Wire.Private.Reduce.t -> reduction
type reduce = { name : string; reduction : reduction }

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the reduction [name] (defaults to ["reduce"]). *)

type require = [ `Record | `Walk | `Any ]
(** The part a module needs: the fixed record's members, the walk, or either. *)

(** {1 The fields of a fold} *)

type scalar = { field : field; out : output }
(** A scalar a fold hands out: its field and its output. *)

(** The body of a case, as a fold hands it out. *)
type body =
  | No_body
  | Scalar of scalar
  | View of { sub : sub; module_name : string; at : int option }
      (** The record [sub], of the module [module_name], at [at] bytes from the
          start of the record, or, for [None], where the walk reaches its case.
      *)
  | Bytes_at of {
      slice : bool;
      at : int option;
      size : int Wire.Private.Types.expr;
    }

type case = {
  ctor : string;
  default_case : bool;
  present : output;
  body : body;
}
(** A case of a casetype or a union: its constructor, whether it is the default
    case, the presence that selects it and its body. *)

type cases = { variant : string; tag : scalar option; arms : case list }
(** The cases of a casetype or a union, of the variant [variant]; [tag] is the
    tag the default case carries. *)

(** What a fold hands [f] for one path. *)
type arg =
  | Value of {
      label : string;
      field : field;
      value : output;
      own : output option;
          (** The presence of the field itself, when it is optional. *)
      default : bool;  (** Whether the optional field has a default. *)
      layered : bool;  (** Whether the path goes through a record. *)
      layer : output option;
          (** The presence of the innermost optional layer of the path. *)
    }
  | Cases of { label : string; value : output; cases : cases }
      (** The case of a casetype or a union [value] is the first presence of. *)

type resolved = {
  name : string;
  paths : string list;  (** Each path by its accessors' names. *)
  args : arg list;
  selected : output list;  (** The outputs the walk binds and hands out. *)
}
(** A fold resolved against the plan of its walk. *)

(** {1 The module} *)

type walk = {
  plan : Plan.t;
  folds : resolved list;
  reduces : (reduce * (string * (field * output)) list) list;
      (** Each reduction with the fields it reads, by codec name. *)
  ranges : (string * (int * int)) list;
      (** The range of each field a reduction may read. *)
  views : Records.t;
}
(** The walk of a codec: its plan, folds, reductions and views. *)

type t = {
  codec : string;
  record : (Plan.t * int) option;
  walk : walk option;
  absent : (string * string) list;
      (** Each part the codec has not, {!field-record} or {!field-walk}, with
          the reason. *)
}
(** The parts of the module of the codec [codec]: the plan of a fixed record and
    its size, and the walk, each where the codec has it. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the codec of [t], the parts it has and the reason for each
    it has not. *)

val walk_plan : ?maps:(string * typ) list -> 'a Wire.Codec.t -> Plan.t
(** [walk_plan ~maps c] is the plan the walk of [c] follows, its fields under
    [maps] (defaults to none) read through them. Raises {!Plan.Unsupported} when
    [c] has none. *)

val make :
  by:string ->
  ?require:require ->
  ?simd:bool ->
  ?maps:(string * typ) list ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?before_walk:(unit -> unit) ->
  'r Wire.Codec.t ->
  t
(** [make ~by c] is the parts of the module of [c], with [folds] and [reduces].
    [require] defaults to [`Record] with [simd] and to [`Any] otherwise; a fold
    and a reduction need the walk. [before_walk ()] is called once the parts and
    the names are checked, before the walk's folds and reductions are: the
    refusals of a generator's target come there. Raises [Invalid_argument], as
    {!refuse} [~by] does, when [c] has no part [require] names, for two fields
    of one label, for a path no fold reads, for a fold name a value of the
    module or another fold defines, for a fold or a reduction of a record with
    input parameters, and for a reduction that reads what no walk hands out. *)

val plan : t -> Plan.t
(** [plan t] is the plan of the fixed record of [t], else that of its walk. *)
