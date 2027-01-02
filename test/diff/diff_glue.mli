(** The glue between a generated module and {!Diff_ocaml}, written as OCaml
    text, for the generators of the differential fuzzer. *)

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
    [Wire_ocaml.make] takes it. *)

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

(** {1 Records} *)

(** The operations of the records of a module bound to [M], as {!Diff_ocaml.t}
    holds them. *)
module Record : sig
  type field = {
    name : string;
    plain : string option;
        (** The show of its value, where the glue can show its type. *)
    acc : string;  (** Its accessor in the module's views. *)
  }
  (** A field of the record with an accessor of its own. *)

  type t = {
    fields : field list;  (** The fields of the views, in order. *)
    setters : (string * string) list;
        (** The fields the setters write, each with its accessor
            ({!Wire_gen.Records.settable}). *)
  }
  (** The fields a module's operations read and write. *)

  val make : 'r Wire.Codec.t -> t
  (** [make c] is the fields of [c]'s record, its accessors named as
      {!Wire_ocaml.Views} names them. Raises [Invalid_argument] where
      {!Wire_ocaml.Views.make} refuses [c]. *)

  (** The type for the operations of {!Diff_backend.S} on a record. *)
  type op = Validate | Decode | Encode | Check | View | Set

  val ops : op list
  (** [ops] is every operation. *)

  val op_name : op -> string
  (** [op_name op] is [op]'s name in {!Diff_backend.S}. *)

  val calls : t -> op -> string list
  (** [calls r op] is the members of [M] the glue of [op] calls: [check] to
      validate; [decode], [encode] and [size] to decode; [check] and the
      accessors it reads; a setter and the accessor of its field for each field
      set. *)

  val pp_op : t -> op Fmt.t
  (** [pp_op r] writes the glue of an operation over [M]: [decode], [validate]
      (the error of [check]), [encode] and [view] as {!Diff_ocaml.t} holds them,
      [check] as the pair of the outputs it reads and the check that reads them,
      [set] as that of the fields it writes and the function that writes them.
  *)

  val pp : t Fmt.t
  (** [pp] writes the {!Diff_ocaml.t} of [M], every operation of {!pp_op}. *)
end

(** {1 Rust} *)

val rust_prelude : string
(** [rust_prelude] is the head of the [lib.rs] of a Rust form: a [no_std] crate
    on the C library's allocator, whose panic writes the label, the operation
    and the input of the call it stops on stderr before it aborts, [Out], which
    writes a field as an [i64], [Flat], which writes a reduction's value in
    cells, and [errors!], which writes a module's error in the cells of
    [Diff_rust]. *)

val pp_rust_fold :
  Format.formatter -> int -> string * Fold_paths.leaf list -> unit
(** [pp_rust_fold ppf i (m, ls)] writes the arm [i] of the folds of a case
    [g<id>::call]: the [fold] and the [for_each] of the module [super::m],
    handing out [ls], over the [Records] the operations 5, 6, 7 and 10 of
    [Diff_rust] place, and 15, 16, 17 and 20 through [for_each]. It reads [op],
    [a], [buf], [off] and [len] as [usize]s, [neg], [res] and [txt]. *)

val pp_rust_dispatch : (int * string) list Fmt.t
(** [pp_rust_dispatch] writes [wire_rs_call], the C entry point that runs
    operation [args[0]] of the case [args[1]], [g<id>::call], one per id and
    label, and [label], the label a panic names. *)
