(** A codec read as a plan, for the OCaml generator.

    A codec is read as a list of nodes, in the order the codec checks them: runs
    of fields at constant offsets, skipped spans, gates, sized regions and where
    clauses. This module builds the plan, bounds the integers it computes, and
    simplifies a condition under what is already known. Internal to
    {!Wire_ocaml}. *)

module T = Wire.Private.Types
module Smap : Map.S with type key = string
module Sset : Set.S with type elt = string

exception Unsupported of string
(** Raised with the reason when a codec has a shape the generator does not
    handle. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Unsupported} with the formatted reason. *)

type target = [ `OCaml | `OxCaml ]
(** The compiler the generated code is for. *)

(** A wire type of any OCaml type. *)
type typ = Typ : 'a Wire.typ -> typ

type maps = { find : 'a. 'a T.typ -> string option }
(** The OCaml path of each map a caller names, found by the map value itself. *)

val maps_of : (string * typ) list -> maps
(** [maps_of named] finds, for a mapped type, the path [named] gives the map it
    holds. *)

val label : string -> string
(** [label name] is the OCaml label of the field [name]: lower-cased, made an
    identifier, and escaped when a keyword of OCaml or of OxCaml. *)

val pp_list : string list Fmt.t
(** [pp_list] prints strings separated by spaces. *)

val int_lit : int -> string
(** [int_lit n] is [n] as a literal the generated code can hold on a target
    whose ints have 31 bits: a wider one goes through [int64]. *)

val mask : int -> string
(** [mask width] is the text of the mask of the [width] low bits, [width] at
    most 32. *)

(** What a failed check raises, as the codec does: a violated constraint, a
    value no case of a closed enum has, an index past the cases of a lookup, or
    the record's where clause, made a check of a field by {!where_placed}. *)
type kind = Constraint | Enum of int list | Tag | Where

type check = { cond : bool T.expr; kind : kind }
(** A condition a field must meet, and what its failure raises. *)

type output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : Wire.Private.Layout.num option;
}
(** A named scalar a scan hands out: its variable, its name, whether it is a
    boolean, its width on the wire, its sign and, for a 64-bit integer, a float
    or a [uint], which it is. *)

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
  chosen : (bool Wire.Private.Types.expr * output) option;
  output : output option;
}
(** A field of a prefix: its variable, its codec name and OCaml label, its
    offset in the prefix, how it is stored, its checks in the order the codec
    runs them, the closed enum the encoder checks it against, the map it goes
    through, whether it is a [bit], whose value is [true] where its plain value
    is not zero, the plain value it takes where it is absent, the default of an
    optional field with one, the condition that chooses between its value and
    that default, with the presence the walks compute for it, where the record
    decides it, and, for a named scalar, the output it is. *)

(** The bytes a field takes of what its window has left: all of them, all of
    them when each is zero, those up to the first that is zero, that one
    included, or all of them when each passes a condition over the variable that
    holds it. *)
type tail = All | Zeros | Nul | Each of string * bool Wire.Private.Types.expr

type sub = {
  var : string;
  path : string list option;
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}
(** A record a field holds, in a plan that keeps records apart: the variable
    that stands for its size, the field's path ([None] under an anonymous field
    or for the elements of an array or a repeat), the id and the name of the
    record's codec, its size when constant, and its struct. *)

(** A step of the plan: a run of fields at constant offsets and its size, a span
    to skip, a gate over the nodes of an optional field, a sized region, a where
    clause, a field that takes the rest of its window, with the variable of its
    size, the elements of an array or a repeat, or the action of a field. *)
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
(** The elements of an array or a repeat: their bytes, the bytes of one element,
    the nodes of one element, fields at offsets from its start and where clauses
    only, and, in a plan that keeps records apart, the record each element is.
*)

and act = { field : field; back : int; sets : string list; body : stmt list }
(** The action of the field [field], the last of the prefix before it, run once
    the field is checked: the bytes from the field's start to the end of that
    prefix, the output parameters it binds, and its statements. An output
    parameter and a local of the action are variables a statement binds again:
    the code shadows them. A local is read in the action only. *)

(** A statement of an action, over the plan's variables: [Bind] binds a variable
    again, [Return] ends the action, which fails where its condition does not
    hold, [Abort] fails it, and [Cond] runs one of two lists of statements, then
    those after it. *)
and stmt =
  | Bind of string * int T.expr
  | Return of bool T.expr
  | Abort
  | Cond of bool T.expr * stmt list * stmt list

val chooses : node list -> output -> bool
(** [chooses nodes p] is [true] when [p] is the condition that chooses the value
    of a field of [nodes] between its bytes and its default. *)

val defaulted : node list -> bool
(** [defaulted nodes] is [true] when [nodes] are those of an optional field with
    a default: its value is the default where it is absent, and it has no
    presence of its own. *)

type arm = {
  ctor : string;
  tag : int option;
  presence : output;
  span : bool option;
}
(** A case of a casetype or a union: its OCaml constructor, the tag that selects
    it, [None] for the default, the presence of its gate, and, when its body is
    a span of bytes, whether that is a slice of the buffer rather than a copy.
*)

type switch = {
  path : string list option;
  on : int T.expr;
  tag : field;
  own : bool;
  arms : arm list;
}
(** A casetype or a union, planned as one {!Gate} per case, mutually exclusive,
    each holding its case's body: the field's path, the tag's value over the
    plan's variables, the tag field of a casetype, read just before the body (a
    union reads its tag from earlier fields), and the cases, in the order of
    their gates. The body of a case is planned under the path of the field
    followed by the constructor, lower-cased. *)

type plan = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
}
(** The plan of a codec: its record name, its nodes, the scalars it hands out,
    the range of each integer variable, whether a value needs an [int] of 63
    bits, its casetypes and unions, and its input and output parameters, in
    declaration order, each a field whose variable holds its value, whose name
    is the parameter's and whose store is its type's. An output starts at 0, as
    [Codec.env] sets it. *)

val switch_of : plan -> output -> switch option
(** [switch_of plan p] is the casetype or union one of whose gates has the
    presence [p]. *)

val corners : ('a -> 'b -> int) -> 'a * 'a -> 'b * 'b -> (int * int) option
(** [corners op a b] is the least and the greatest of [op] over the ends of the
    ranges [a] and [b], or [None] when one of them overflows. *)

val bits : int -> int
(** [bits n] is the number of bits the non-negative [n] needs. *)

val range : (int * int) Smap.t -> int T.expr -> int * int
(** [range ranges e] is a range that holds every value [e] can take when its
    variables stay in [ranges]. *)

val holds_word : (int * int) Smap.t -> string -> bool
(** [holds_word ranges v] is [true] when [v] is the variable of a field of 64
    bits, whose values no [int] holds: its range is the whole native int, which
    no other variable has and no check narrows. *)

val is_leaf : 'a T.typ -> bool
(** [is_leaf typ] is [true] when [typ] is read at a constant offset, in a
    prefix. *)

type st = {
  maps : maps;
  mutable count : int;
  mutable outs : output list;
  mutable ranges : (int * int) Smap.t;
  mutable subs : sub list option;
  mutable spans : (string list * node) list;
  mutable this : int;
  mutable switches : switch list;
  mutable params : (string * string) list;
  mutable inputs : field list;
  mutable results : field list;
  mutable rooted : bool;
}
(** The state of a plan under construction: the maps, a counter for fresh
    variables, the outputs so far, the ranges of the variables bound, in a plan
    that keeps records apart, the records found so far, the constant of
    [sizeof (this)] in the struct being read, the casetypes and unions found so
    far, the variable of each parameter by its name, the parameters as
    {!plan.inputs} and {!plan.results} hold them, and whether the record the
    plan starts from is read already. *)

val fresh : st -> string -> string -> string
(** [fresh st prefix name] is a variable for [name] no other call returns. *)

val output :
  st ->
  string list option ->
  id:string ->
  is_bool:bool ->
  Wire.Private.Layout.store option ->
  output
(** A named scalar a scan hands out: its variable, its name, whether it is a
    boolean, its width on the wire and its sign. *)

val place :
  st ->
  path:string list option ->
  env:(string * String.t) list ->
  word:Wire.Private.Layout.word option ->
  off:int ->
  name:string option ->
  own:bool T.expr list ->
  'a T.typ ->
  field * Wire.Private.Layout.word option * int * (string * String.t) list
(** [place st ~path ~env ~word ~off ~name ~own typ] is one field of a prefix at
    [off], with [own] its constraints: the field, its value under its map when
    it has one, the bitfield word and offset after it, and the scope after it.
*)

val record : st -> string list option -> T.struct_ -> node list
(** [record st path s] is the nodes of the struct [s] reached by [path]. Raises
    {!Unsupported} on a shape the generator does not handle. *)

val plan_of : ?maps:maps -> T.struct_ -> plan
(** [plan_of ?maps s] is the plan of the struct [s]. Raises {!Unsupported} on a
    shape the generator does not handle. *)

val plan_apart : T.struct_ -> plan * sub list * (string list * node) list
(** [plan_apart s] is the plan of the struct [s] in which each record a field
    holds is a {!Span} of the variable {!sub.var}, ranging over [[0, beyond]],
    those records, in the order the plan reaches them, and the {!Span} or the
    {!Tail} of each named field of bytes of variable size, with the field's
    path. Its outputs are those of [s]'s own fields. Raises [Invalid_argument]
    as {!plan_of} does. *)

val beyond : int
(** [beyond] is [Sys.max_string_length + 1], the extent of any offset past the
    longest [bytes]. *)

val extent : int -> int -> int
(** [extent a b] is [a + b] saturated at {!beyond}. Raises [Invalid_argument] on
    a negative argument. *)

val fields_of : node list -> field list
(** [fields_of nodes] is every prefix field of [nodes], nested ones included. *)

val slot_depth : int
(** [slot_depth] is the number of optional fields nested inside each other under
    which outputs are bound immutably. *)

val slots : node list -> output list
(** [slots nodes] is the outputs of [nodes] under more than {!slot_depth}
    optional fields nested inside each other, the presence of the innermost
    included. *)

val where_placed : node list -> node list
(** [where_placed nodes] is [nodes] in the order 3D checks them: each where
    clause becomes a {!Where} check of the last field it reads, after that
    field's own checks, and one that reads no field comes first. *)

val checked : field -> bool
(** [checked f] is [true] when [f] has a check of its own, a {!Where} check
    aside. *)

val elems_checked : elems -> bool
(** [elems_checked e] is [true] when an element of [e] has a check: one of a
    field, or a where clause. *)

val elems_whole : elems -> bool
(** [elems_whole e] is [true] when the bytes of [e] are a whole number of
    elements whatever the input: a constant that is, or elements of one byte. *)

val references : node list -> string list
(** [references nodes] is the variables the checks, sizes, conditions and
    actions of [nodes] read. *)

val without_acts : node list -> node list
(** [without_acts nodes] is [nodes] without their actions: [nodes] itself,
    physically, where they have none. *)

val stmt_refs : stmt list -> string list
(** [stmt_refs stmts] is the variables the statements [stmts] read. *)

(** {1 Actions}

    An action is written as expressions, which need no local function and bind
    no variable: one that holds where it succeeds, and one for the value each
    output it sets has where it ends. *)

type syntax = {
  test : bool T.expr -> string;
  value : int T.expr -> string;
  ite : string -> string -> string -> string;
}
(** How a target writes a condition, a value and [ite c a b], [a] where [c]
    holds and [b] otherwise. *)

val act_ok : syntax -> stmt list -> string
(** [act_ok sx stmts] is the condition that holds where [stmts] succeed:
    ["true"] or ["false"] when the statements decide it alone. The statements
    after a {!constructor-Cond} are copied into both branches, and a variable
    they bind is read as the expression it was last bound to on the path. *)

val act_value : syntax -> string -> stmt list -> string * Sset.t
(** [act_value sx v stmts] is the value of [v] where [stmts] end, from the value
    it has where they start, and the variables it reads, [v] included when that
    value can be the one it started with. *)

type facts = { truths : (string * bool) list; integers : (string * int) list }
(** What is known where a condition is tested: predicates with their truth, and
    variables with their value. *)

val no_facts : facts
(** [no_facts] knows nothing. *)

val key : 'a T.expr -> string
(** [key e] is the identity of the predicate [e]: its text, over the plan's
    variables. *)

val assume : facts -> bool T.expr -> bool -> facts
(** [assume facts e truth] is [facts] with [e] known to be [truth], and what
    follows from it. *)

val simplify : facts -> bool T.expr -> bool T.expr
(** [simplify facts e] is [e] with every part [facts] decides replaced by its
    truth. *)

val specialise : facts -> bool T.expr -> bool T.expr
(** [specialise facts e] is {!simplify} of [e] with each integer [facts] fixes
    written in its variable's place, and the comparisons of two constants and
    the conditionals on a constant that leaves decided. *)

val fits :
  (int * int) Smap.t -> (int -> int -> int) -> int T.expr -> int T.expr -> bool
(** [fits ranges op a b] is [true] when [op a b] cannot overflow the native int
    for values in [ranges], so is written as plain arithmetic. *)

val past_native : (int * int) Smap.t -> int T.expr -> bool
(** [past_native ranges e] is [true] when [e] or one of its subexpressions can
    take a value past [max_int] for values in [ranges], reads a field of 64
    bits, or shifts by [Sys.int_size] or more. The code computes such an
    expression on 64 bits, as unsigned integers, as {!Wire.Codec} and 3D do. *)

val as_int : 'a T.expr -> int T.expr option
(** [as_int e] is [e] when it is an integer expression. *)

val as_int64 : 'a T.expr -> int64 T.expr option
(** [as_int64 e] is [e] when it is an expression over the 64 bits of a field. *)

val reads_word : (int * int) Smap.t -> int T.expr -> bool
(** [reads_word ranges e] is [true] when the integer [e] reads a field of 64
    bits, so that the codec computes it on 64 bits. *)

val refined :
  (int * int) Smap.t -> facts -> bool T.expr list -> (int * int) Smap.t * facts
(** [refined ranges facts conditions] is the ranges and facts that hold once
    [conditions] have passed, for the code after them. *)

val nonnegative_in : (int * int) Smap.t -> facts -> int T.expr -> bool
(** [nonnegative_in ranges facts e] is [true] when [e] is known not to be
    negative. *)

(** {1 Bitfields tested together} *)

val word_range :
  field ->
  field ->
  ((int * Wire.Private.Types.bitfield_base) * int * int) option
(** [word_range f g] is [Some (word, lo, hi)] when [f] is the top bits of the
    word at [word] (its offset and base), [g] the bits right below, and their
    only checks are [f = c] and [g >= d]. Both checks hold exactly when the word
    lies in [lo, hi], so one range test replaces two field tests. *)

(** {1 Sums} *)

type sum
(** An integer expression in linear form: a constant plus terms, each a
    coefficient times an expression that is not a sum, a difference or a
    literal. *)

val sum_int : int -> sum
(** [sum_int n] is the constant [n]. *)

val sum_offset : sum -> (int T.expr * int) option
(** [sum_offset s] is [(e, n)] when [s] is the single term [e] plus the constant
    [n]. *)

val sum_atom : int T.expr -> sum
(** [sum_atom e] is [e] as one term. *)

val sum_add : sum -> sum -> sum option
(** [sum_add a b] is [a + b], or [None] when a coefficient or the constant
    overflows. *)

val sum_sub : sum -> sum -> sum option
(** [sum_sub a b] is [a - b], as {!sum_add}. *)

val sum_of : int T.expr -> sum option
(** [sum_of e] is [e] as a sum, or [None] when its constant overflows. *)

val sum_size : sum -> int
(** [sum_size s] is the number of terms of [s], counting a constant that is not
    zero. *)

val sum_fails : sum -> (int T.expr * int T.expr) option
(** [sum_fails d] is [(lhs, rhs)] such that [d < 0] exactly when [lhs > rhs].
    Every coefficient is positive and the constant is subtracted from one side,
    so a side that holds a window's length cannot overflow. [None] when negating
    a coefficient overflows. *)
