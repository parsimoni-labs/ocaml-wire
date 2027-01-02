(** A codec read as a plan: nodes in the order the codec checks them, over
    variables unique in the plan, with the ranges that bound its integers. It
    holds no code of any language: {!Lower} writes the code from it. *)

module T = Wire.Private.Types

(** The ranges of the plan's integer expressions, what a passed test establishes
    of them, and their linear forms. *)
include module type of struct
  include Ranges
end

(** What a failed check raises: a violated constraint, a value no case of a
    closed enum has, an index past a lookup's cases, the record's where clause.
*)
type kind = Constraint | Enum of int list | Tag | Where

type check = { cond : bool T.expr; kind : kind }

type output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : Wire.Private.Layout.num option;
}
(** A named scalar a walk hands out. *)

type field = {
  id : string;
  name : string;
  label : string;
  path : string list;
      (** The names from the record a walk starts at to the field, the path of
          the error that names it. *)
  offset : int;
  store : Wire.Private.Layout.store;
  checks : check list;
  enum : (string * int list) option;
  map : string option;
  bit : bool;
  default : int64 option;
  chosen : (bool T.expr * output) option;
  output : output option;
}
(** A field of a prefix, at [offset] in it, with its checks in codec order. *)

(** The bytes a field takes of what its window has left. *)
type tail = All | Zeros | Nul | Each of string * bool T.expr

type sub = {
  var : string;
  path : string list option;
  names : string list;
      (** The names of the fields from the record that holds it to it: the path
          of an error that names it. *)
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}
(** A record a field holds, in a plan that keeps records apart; [var] stands for
    its size. *)

type node =
  | Prefix of field list * int
  | Span of int T.expr
  | Gate of bool T.expr * output * output list * node list
  | Region of int T.expr * bool * node list
  | Test of bool T.expr
  | Tail of tail * string
  | Elems of elems
  | Act of act

and elems = {
  size : int T.expr;
  stride : int;
  body : node list;
  elem : sub option;
}

and act = { field : field; back : int; sets : string list; body : stmt list }

and stmt =
  | Bind of string * int T.expr
  | Return of bool T.expr
  | Abort
  | Cond of bool T.expr * stmt list * stmt list

type arm = {
  ctor : string;
  tag : int64 option;
  presence : output;
  span : bool option;
}

type switch = {
  path : string list option;
  on : int T.expr;
  tag : field;
  own : bool;
  arms : arm list;
}
(** A casetype or a union: one {!Gate} per case, mutually exclusive. *)

type frame_at =
  | Body of string  (** The body of the gate of this presence. *)
  | First of node  (** From this node, as planned. *)

type frame = { path : string list; min_size : int; fixed : bool; at : frame_at }
(** A record a field holds, planned inline: the field's [path], the [min_size]
    bytes the codec frames it with, whether they are its [fixed] size, and where
    its nodes start. The codec names that frame's end of input where the record
    does not fit. *)

type t = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
  tails : string list Smap.t;
      (** The path of the field each {!Tail} is, by the variable of its size:
          the field an error in its bytes names. *)
  frames : frame list;  (** The records fields hold. *)
}

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the nodes of [t], one a line. *)

type maps = { find : 'a. 'a T.typ -> string option }
(** The OCaml path of each map a caller names. *)

(** A wire type of any OCaml type. *)
type typ = Typ : 'a Wire.typ -> typ

val maps_of : (string * typ) list -> maps
(** [maps_of named] finds, for a mapped type, the path [named] gives the map it
    holds. *)

val make : ?maps:maps -> 'r Wire.Codec.t -> t
(** [make c] is the plan of [c]. Raises [Invalid_argument] with the reason for a
    shape no backend covers. *)

val of_struct : ?maps:maps -> T.struct_ -> t
(** [of_struct s] is the plan of the struct [s], a record a codec holds. Raises
    [Invalid_argument] as {!make} does. *)

val apart : ?maps:maps -> T.struct_ -> t * sub list * (string list * node) list
(** [apart ~maps s] is the plan of [s] through [maps] with each record a field
    holds a {!Span} of its {!sub.var}, those records, and the span of each named
    field of bytes. *)

val label : string -> string
(** [label name] is the OCaml label of the field [name] alone,
    {!Wire.Private.Names.ocaml_label}. *)

val labels : T.struct_ -> string option list
(** [labels s] is the label of each field of [s], in order, [None] for an
    anonymous one: {!Wire.Private.Names.labels} of their names, so two fields
    whose names lower-case alike have distinct labels. *)

val field_label : T.struct_ -> string -> string
(** [field_label s name] is the label of the first field of [s] named [name], in
    {!labels}, and [label name] where [s] has none. *)

val case_labels :
  'k T.typ ->
  ('a, 'k) T.case_branch list ->
  (string * int64 option * T.packed_typ) list
(** [case_labels tag cases] is each case of [cases] the codec tries, in order:
    its constructor, its tag as the value of its tag field on the wire, a
    [uint64] as its bits, [None] for the default, and its body. A case whose tag
    an earlier one claims, or after the default, is never selected and is left
    out. *)

val is_tag : int T.expr -> int64 -> bool T.expr
(** [is_tag on k] is the test that the tag [on] is the case tag [k] of
    {!case_labels}: on 64 bits where no [int] holds [k], [on] a field. *)

val is_leaf : 'a T.typ -> bool
(** [is_leaf typ] is [true] when [typ] is read at a constant offset, in a
    prefix. *)

(** {1 Queries} *)

val value_of : field -> output
(** [value_of f] is the output of the value of [f], which a walk binds where it
    reads [f] whether or not it hands it out: the tag a casetype reads, which no
    accessor names. *)

val switch_of : t -> output -> switch option
(** [switch_of t p] is the casetype or union one of whose gates has the presence
    [p]. *)

val chooses : node list -> output -> bool
(** [chooses nodes p] is [true] when [p] chooses a field of [nodes] between its
    bytes and its default. *)

val defaulted : node list -> bool
(** [defaulted nodes] is [true] for the nodes of an optional field with a
    default. *)

val where_placed : node list -> node list
(** [where_placed nodes] is [nodes] in the order 3D checks them, each where
    clause a check of the last field it reads. *)

val checked : field -> bool
(** [checked f] is [true] when [f] has a check of its own, a where clause aside.
*)

val conditions : field -> bool T.expr list
(** [conditions f] is the conditions of [f]'s checks. *)

val elems_checked : elems -> bool
(** [elems_checked e] is [true] when an element of [e] has a check. *)

val elems_whole : elems -> bool
(** [elems_whole e] is [true] when the bytes of [e] are a whole number of
    elements whatever the input. *)

val references : node list -> string list
(** [references nodes] is the variables the checks, sizes, conditions and
    actions of [nodes] read. *)

val without_acts : node list -> node list
(** [without_acts nodes] is [nodes] without their actions, as an encoder checks
    what it wrote. *)

val stmt_refs : stmt list -> string list
(** [stmt_refs stmts] is the variables [stmts] read. *)

val fields_of : node list -> field list
(** [fields_of nodes] is every prefix field of [nodes], nested ones included. *)

val select : t -> string list option -> output list
(** [select t names] is the outputs [names] names, all for [None]. Raises
    [Invalid_argument] on a name no output has. *)

val live : t -> output list -> string -> bool
(** [live t outputs v] is [true] when a walk handing out [outputs] binds [v]. *)

val slot_depth : int
(** [slot_depth] is 4: outputs nested deeper are mutable locals. *)

val slots : node list -> output list
(** [slots nodes] is the outputs of [nodes] nested past {!slot_depth}. *)

val word_range : field -> field -> ((int * T.bitfield_base) * int * int) option
(** [word_range f g] is the word and range one test of which replaces the checks
    of [f] and [g]. *)

(** {1 Optional fields} *)

type tree = { tid : int; node : tnode }
and tnode = Leaf of int option | Branch of bool T.expr * tree * tree

val gates :
  ?lower:(bool T.expr -> bool T.expr) ->
  facts ->
  node list ->
  (bool T.expr * output * output list * node list) list * node list
(** [gates ~lower f nodes] is the run of mutually exclusive optional fields at
    the head of [nodes], their conditions as [lower] (defaults to [simplify f])
    writes them, and the nodes after it. *)

val decide : facts -> (int * bool T.expr) list -> tree
(** [decide f cases] is the tree that tests each atom at most once on a path. *)

val shared : tree -> (tree -> bool) * (int -> bool)
(** [shared t] tells the branches and cases of [t] reached more than once. *)
