(** The glue between a generated module and {!Diff_ocaml}, written as OCaml
    text, for the generators of the differential lanes: today's form
    ([Wire_ocaml]) and the next one ([Wire_ocaml_next]). *)

val leaf_outputs : Fold_paths.leaf -> string -> string
(** [leaf_outputs l x] is the source of the outputs the field [l], bound to [x],
    gives: its value and its own presence, an absent field 0. *)

val pp_visitor : Fold_paths.leaf list Fmt.t
(** [pp_visitor] writes the [f] of a fold of the fields: it conses each record's
    outputs onto the accumulator. *)

val pp_backend :
  ?reduce:string ->
  ?step:string ->
  Format.formatter ->
  m:string ->
  Fold_paths.leaf list ->
  unit
(** [pp_backend ~reduce ~step ppf ~m ls] writes the {!Diff_ocaml.scan_ops} of
    the module [m] whose fold hands out [ls]: through its [fold], on one frame
    of an index, the slots of a stride, an index and back to back, with the
    reduction [reduce] shows; or, with [step], through the walk [step] of one
    frame only. *)

val fold_leaves :
  Wire_ocaml.target ->
  'r Wire.Codec.t ->
  string list option ->
  Fold_paths.leaf list
(** [fold_leaves target c selected] is the fields of [c] a fold for [target]
    hands out: every one, or those of the paths [selected], each kept where
    [Wire_ocaml.v] takes it. *)

type def = { name : string; src : string }
(** A top-level value of a shard: its name and its source. *)

val assign : int -> def list -> string -> int
(** [assign n defs name] is the shard, out of [n], of the def of [defs] named
    [name]: the largest are placed first, each in the lightest shard so far. *)

val module_name : string -> string
(** [module_name file] is the module of the file [file]. *)

val write_shard : header:string -> warnings:string -> string -> def list -> unit
(** [write_shard ~header ~warnings file defs] writes [defs] to [file], after
    [header], with [warnings] off. *)

val pp_entries :
  typ:string ->
  qualify:('a -> string) ->
  Format.formatter ->
  string * (string * 'a) list ->
  unit
(** [pp_entries ~typ ~qualify ppf (list, entries)] writes the value [list], of
    type [(string * typ) list], of [entries], labelled, each value [qualify]'d.
*)

(** A codec of any record. *)
type any = Any : 'a Wire.Codec.t -> any

val schemas : (string * any * string) list
(** [schemas] is the scanned schemas of test/ocaml that {!Diff_backend.codecs}
    names: each label, codec and the OCaml expression of the codec. *)
