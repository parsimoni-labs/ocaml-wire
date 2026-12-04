(** A codec read as a plan: nodes in the order the codec checks them, over
    variables unique in the plan, with the ranges that bound its integers. It
    holds no code of any language: {!Lower} writes the code from it. *)

module T = Wire.Private.Types
module Smap : Map.S with type key = string
module Sset : Set.S with type elt = string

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
  tag : int option;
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

type t = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
}

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the nodes of [t], one a line. *)

type maps = { find : 'a. 'a T.typ -> string option }
(** The OCaml path of each map a caller names. *)

val v : ?maps:maps -> 'r Wire.Codec.t -> t
(** [v c] is the plan of [c]. Raises [Invalid_argument] with the reason for a
    shape no backend covers. *)

val apart : T.struct_ -> t * sub list * (string list * node) list
(** [apart s] is the plan of [s] with each record a field holds a {!Span} of its
    {!sub.var}, those records, and the span of each named field of bytes. *)

val label : string -> string
(** [label name] is the OCaml label of the field [name]. *)

(** {1 Queries} *)

val switch_of : t -> output -> switch option
(** [switch_of t p] is the casetype or union one of whose gates has the presence
    [p]. *)

val case_span : node list -> arm -> int T.expr option
(** [case_span nodes a] is the size of the case [a] when its body is a span. *)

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

(** {1 Ranges and facts} *)

val beyond : int
(** [beyond] is [Sys.max_string_length + 1], past any offset in a buffer. *)

val extent : int -> int -> int
(** [extent a b] is [a + b] saturated at {!beyond}. *)

val bits : int -> int
(** [bits n] is the number of bits the non-negative [n] needs. *)

val corners : ('a -> 'b -> int) -> 'a * 'a -> 'b * 'b -> (int * int) option
(** [corners op a b] bounds [op] over the ends of [a] and [b], [None] where it
    overflows. *)

val range : (int * int) Smap.t -> int T.expr -> int * int
(** [range ranges e] bounds the values [e] takes. *)

val holds_word : (int * int) Smap.t -> string -> bool
(** [holds_word ranges v] is [true] when [v] is a field of 64 bits. *)

val fits :
  (int * int) Smap.t -> (int -> int -> int) -> int T.expr -> int T.expr -> bool
(** [fits ranges op a b] is [true] when [op a b] cannot overflow the native int.
*)

val past_native : (int * int) Smap.t -> int T.expr -> bool
(** [past_native ranges e] is [true] when [e] is computed on 64 bits, as
    unsigned integers, as the codec does. *)

val reads_word : (int * int) Smap.t -> int T.expr -> bool
(** [reads_word ranges e] is [true] when [e] reads a field of 64 bits. *)

val as_int : 'a T.expr -> int T.expr option
(** [as_int e] is [e] when it is an integer expression. *)

val as_int64 : 'a T.expr -> int64 T.expr option
(** [as_int64 e] is [e] when it is over the 64 bits of a field. *)

type facts = { truths : (string * bool) list; integers : (string * int) list }

val no_facts : facts
(** [no_facts] knows nothing. *)

val key : 'a T.expr -> string
(** [key e] is the identity of the predicate [e]. *)

val assume : facts -> bool T.expr -> bool -> facts
(** [assume f e b] is [f] with [e] known to be [b], and what follows. *)

val simplify : facts -> bool T.expr -> bool T.expr
(** [simplify f e] is [e] with what [f] decides folded away. *)

val specialise : facts -> bool T.expr -> bool T.expr
(** [specialise f e] is {!simplify} with each integer [f] fixes in its place. *)

val refined :
  (int * int) Smap.t -> facts -> bool T.expr list -> (int * int) Smap.t * facts
(** [refined ranges f conds] is what holds once [conds] passed. *)

val nonnegative_in : (int * int) Smap.t -> facts -> int T.expr -> bool
(** [nonnegative_in ranges f e] is [true] when [e] is known not to be negative.
*)

(** {1 Optional fields} *)

type tree = { tid : int; node : tnode }
and tnode = Leaf of int option | Branch of bool T.expr * tree * tree

val gates :
  facts ->
  node list ->
  (bool T.expr * output * output list * node list) list * node list
(** [gates f nodes] is the run of mutually exclusive optional fields at the head
    of [nodes], and the nodes after it. *)

val decide : facts -> (int * bool T.expr) list -> tree
(** [decide f cases] is the tree that tests each atom at most once on a path. *)

val shared : tree -> (tree -> bool) * (int -> bool)
(** [shared t] tells the branches and cases of [t] reached more than once. *)

(** {1 Sums} *)

type sum

val sum_of : int T.expr -> sum option
(** [sum_of e] is [e] in linear form, [None] when its constant overflows. *)

val sum_int : int -> sum
(** [sum_int n] is the constant [n]. *)

val sum_atom : int T.expr -> sum
(** [sum_atom e] is [e] as one term. *)

val sum_add : sum -> sum -> sum option
(** [sum_add a b] is [a + b], [None] on overflow. *)

val sum_sub : sum -> sum -> sum option
(** [sum_sub a b] is [a - b], [None] on overflow. *)

val sum_size : sum -> int
(** [sum_size s] is the number of terms of [s], a constant not zero included. *)

val sum_offset : sum -> (int T.expr * int) option
(** [sum_offset s] is [(e, n)] when [s] is the one term [e] plus [n]. *)

val sum_fails : sum -> (int T.expr * int T.expr) option
(** [sum_fails d] is [(lhs, rhs)] with [d < 0] exactly when [lhs > rhs]. *)

(** {1 Records}

    The records the views of a module reach, each planned on its own. *)

type member =
  | Scalar of { name : string; field : field }
  | Present of { name : string; presence : output }
  | Sub of { name : string; sub : sub; presence : output option }
  | Bytes of {
      name : string;
      label : string;
      at : bytes_at;
      slice : bool;
      uint : T.endian option;
    }
  | Elements of { name : string; label : string; node : node; slice : bool }
  | Choice of {
      name : string;
      module_name : string;
      switch : switch;
      arms : (arm * body) list;
    }
  | Result of { name : string; field : field }

and bytes_at = Fixed of field | Sized of node

and body =
  | Value of field
  | Held of sub
  | Span_bytes of { at : bytes_at; slice : bool }
  | Nothing

type record = {
  id : int;
  codec_name : string;
  module_name : string option;
  struct_ : T.struct_;
  plan : t;
  subs : sub list;
  fixed : int;
  fixed_size : int option;
  members : member list;
}

type records = { root : record; records : record list; size : int option }

val records : ?reserved:string list -> 'r Wire.Codec.t -> records
(** [records c] is every record the views of [c]'s module reach, once. *)

val settable : record -> (string * field) list
(** [settable r] is the fields of [r] a setter writes in place. *)

val carries_stop : records -> record -> bool
(** [carries_stop t r] is [true] when a view of [r] holds its window's end. *)
