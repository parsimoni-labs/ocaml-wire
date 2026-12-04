(** The checks and reads of a plan, written as OCaml.

    One walk over a {!Wire_gen.Plan.plan} writes every function that checks a
    record: the boolean ones, the decoders, the folds and the one that finds the
    codec's error. Internal to {!Wire_ocaml}. *)

open Wire_gen.Plan
open Legacy_planner

(** How the code holds integers. [Tagged] is [int]. [Boxed] is [int64] for
    values and [int] for positions; the stock compiler keeps such an [int64]
    unboxed in a register. [Unboxed] is OxCaml's [int64_u]. [Fstar] is [Tagged]
    written as F*, [Fstar64] is [Boxed] and [Fstar_u] is [Unboxed], an [int64_u]
    as its 64-bit pattern: the walk takes the same decisions and writes each
    operation and load as a call into the module [P] of the F* primitives. *)
type num = Num.t = Tagged | Boxed | Unboxed | Fstar | Fstar64 | Fstar_u

val rep : num -> num
(** [rep num] is how [num] holds values: {!constructor-Tagged} for
    {!constructor-Fstar}, {!constructor-Boxed} for {!constructor-Fstar64},
    {!constructor-Unboxed} for {!constructor-Fstar_u}, [num] otherwise. *)

val is_fstar : num -> bool
(** [is_fstar num] is [true] when [num] is written as F*. *)

val int64_of : num -> string -> string
(** [int64_of num from] is the function that makes the [int64] (or [int64_u])
    [num] holds of a value of [from], ["int"] or ["int32"]. *)

val pos_num : num -> num
(** [pos_num num] is how code that holds integers as [num] holds positions,
    sizes and bounds: as [int] where it holds values as [int64]. *)

include module type of struct
    include Access
  end
  with type num := num

val kind_type : Wire.Private.Layout.num -> string
(** [kind_type] is {!Num.kind_type}. *)

val typed_num : Wire.Private.Layout.num -> bytes:int -> string -> string
(** [typed_num] is {!Num.typed_num}. *)

val plain_num :
  unboxed:bool -> Wire.Private.Layout.num -> bytes:int -> string -> string
(** [plain_num] is {!Num.plain_num}. *)

val uint_chunks : bytes:int -> endian:T.endian -> (int * int * int) list
(** [uint_chunks] is {!Num.uint_chunks}. *)

val each_byte :
  u:string ->
  loop:string ->
  byte:string ->
  bind:(string -> string) ->
  cond:string ->
  first:string ->
  string ->
  string
(** [each_byte] is {!Num.each_byte}. *)

val bit_of_plain : word:bool -> string -> string
(** [bit_of_plain] is {!Num.bit_of_plain}. *)

val plain_of_bit : word:bool -> unboxed:bool -> string -> string
(** [plain_of_bit] is {!Num.plain_of_bit}. *)

val values : num -> Decision.values
(** [values num] is how a walk of [num] holds integer values. *)

type cuts = {
  prefix : string;
  defs : Buffer.t;
  taken : (string, unit) Hashtbl.t;
  reserve : int;
  trace : bool -> bool;
}
(** Where the functions a walk is cut into go: their names start with [prefix],
    each distinct from those in [taken]; [defs] holds their definitions, each
    before the functions that call it; each keeps room for [reserve] characters,
    the call that ends the walk; and [trace] is applied to each choice to cut or
    not, which an F* walk takes from the OCaml one. *)

type fn = { mutable chars : int; mutable decisions : int }
(** The text written so far in the function being written, on all its paths: its
    length and the branches it opens. *)

type w = {
  m : mode;
  ppf : Format.formatter;
  fresh : string -> string;
  ranges : (int * int) Smap.t;
  planned : (int * int) Smap.t;
  facts : facts;
  views : (string * int T.expr) list;
  words : (string * int) list;
  raws : (string * (string * int)) list;
  defs : (string * string) list ref;
  deferred : (string * (string * bool)) list ref;
  bounded : (string * string * string * string) list;
  sums : (string * sum) list;
  ints : Sset.t;
  base : string;
  disp : int;
  limit : string;
  known : int;
  tail : bool;
  copies : int;
  cuts : cuts option;
  fn : fn;
  depth : int;
  scope : (string * string option) list;
  settled : (string * bool) list;
  pinned : bool;
  section : string;
  held : int list;
}
(** The state of a walk: its mode and output, the ranges and facts known at its
    position, the ranges of the plan, the bitfield words it holds, the spans
    whose bound is checked and the end of each as a sum, the variables that hold
    an [int] in the [int64] form, the window of the buffer it is in, as a
    variable and a constant distance from it; and, for a walk cut into
    functions, where they go, the function being written and the conditions open
    around the position in it, the variables it binds with the type a function
    cut out of it gives each, the outputs known present or absent, whether the
    code here jumps to a join outside it, and the case being written, which
    names its functions; and, as [int64], the 64-bit words loaded at constant
    offsets of the window, by offset. *)

val pf : w -> ('a, Format.formatter, unit) format -> 'a
(** [pf w fmt] writes to the output of [w]. *)

val pp_slots : mode -> output list Fmt.t
(** [pp_slots m] binds each of the outputs that is a slot of [m] to its absent
    value: a mutable local the walk assigns where its field is present. *)

val output_value : mode -> output -> string
(** [output_value m o] is the text of the value of [o] where a walk ends. *)

val output_text : w -> output -> string
(** [output_text w o] is the text of the value of [o] at the position of [w]:
    its literal where it is known absent or present. *)

val lit : num -> int -> string
(** [lit num n] is the literal [n] in the integers of [num]. *)

val binop : num -> string -> string -> string -> string
(** [binop num op a b] is the text of [a op b] in the integers of [num]. *)

val check : ?owner:string -> w -> failure -> bool T.expr -> w
(** [check ~owner w failure cond] writes a check that fails with [failure] when
    [cond] is false, and is [w] one condition deeper. [cond] is first decided as
    far as the walk's facts go, where that drops no variable the walk did not
    fix, [owner], the variable of the field checked, included: a check they
    decide true is not written. *)

val bound : w -> pos -> int -> w
(** [bound w p need] is [w] after checking that the window has [need] bytes from
    [p]. *)

val read_ahead :
  mode -> size:int -> k:int -> field -> (string * (string -> string)) option
(** [read_ahead m ~size ~k f] is the variable {!field} binds for the field [f]
    at [k] from the start of a frame whose first [size] bytes are known, and its
    value at a start [o], when a caller may bind it before the walk: a byte, or
    an unsigned big-endian field of 16 or 32 bits held unboxed. A walk whose
    {!field-ahead} holds the variable reads it instead of loading the field. *)

val field :
  ?checked:bool ->
  w ->
  o:string ->
  k:int ->
  size:int ->
  words:int list ->
  bitwords:((int * T.bitfield_base) * string) list ->
  field ->
  w
(** [field ?checked w ~o ~k ~size ~words ~bitwords f] writes a field of a prefix
    at [k] from [o]: bound when live, then checked. [checked] defaults to
    [true]; with [false] the caller writes the checks. *)

val walk : w -> node list -> pos -> (w -> pos -> unit) -> unit
(** [walk w nodes p k] writes the checks of [nodes] from the position [p], then
    calls [k] with the state and position after them. *)

val start :
  ?cuts:cuts ->
  ?scope:(string * string option) list ->
  ?first:string ->
  ?name:string ->
  ?inputs:field list ->
  ?results:field list ->
  m:mode ->
  ppf:Format.formatter ->
  ranges:(int * int) Smap.t ->
  base:string ->
  limit:string ->
  known:int ->
  node list ->
  (w -> pos -> unit) ->
  unit
(** [start ?cuts ?scope ?first ?name ~m ~ppf ~ranges ~base ~limit ~known nodes
     k] is {!walk} over [nodes] from the start of a record at [base], in a
    window that ends at [limit] and is known to hold [known] bytes. With [cuts]
    the walk is written as small functions, which take the variables of [scope]
    they read; with [first], the whole walk is one of them, named [first]. With
    [name], the function the walk is written in, it starts with a
    {!Decision.constructor-Walk} decision. The walk starts by binding each of
    [inputs] (default none), which its caller binds as an [int] and [scope]
    holds, as it holds values, and each of [results] (default none) to 0. *)

val live : ?cold:bool -> plan -> outputs:Sset.elt list -> Sset.t
(** [live ?cold plan ~outputs] is the variables a walk binds: those it reads,
    those it hands out and, for a cold walk, each checked field, whose value its
    error carries. *)

val expr : w -> 'a T.expr -> string
(** [expr w e] is the text of [e] over the variables the walk [w] bound, an
    integer as [w] holds them. *)

val expr_text : mode -> ranges:(int * int) Smap.t -> 'a T.expr -> string
(** [expr_text m ~ranges e] is the text of [e] over the plan's variables, each
    an OCaml variable of the same name, with integers held as [m] holds them and
    an expression that [ranges] lets leave the native int computed as a walk
    computes it. *)

val wide_text : mode -> ranges:(int * int) Smap.t -> int T.expr -> string
(** [wide_text m ~ranges e] is the text of [e] as an [int64] holding its value
    as an unsigned integer, as a walk computes an expression that can leave the
    native int. *)
