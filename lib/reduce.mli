(** Reductions over records: a value computed from each record's fields and
    combined across the records in one pass. {!Wire.Reduce} is its public face;
    the generators read its constructors. *)

(** The type for reductions to a value of type ['a]. Every combiner but {!Fold}
    is associative with an identity ({!init}), so a reduction with no fold may
    reduce the records in any grouping. *)
type _ t =
  | Sum : int Types.expr -> int t
  | Min : int Types.expr -> int t
  | Max : int Types.expr -> int t
  | Count : bool Types.expr -> int t
  | Any : bool Types.expr -> bool t
  | All : bool Types.expr -> bool t
  | Fold : { init : int; id : int; step : int Types.expr } -> int t
      (** [step] over the record and [{!Types.Accumulator} id], the value of the
          records before it, [init] for the first, modulo [2{^63}]. *)
  | Pair : 'a t * 'b t -> ('a * 'b) t

val sum : int Types.expr -> int t
(** [sum e] is {!Sum}. *)

val min : int Types.expr -> int t
(** [min e] is {!Min}. *)

val max : int Types.expr -> int t
(** [max e] is {!Max}. *)

val count : bool Types.expr -> int t
(** [count e] is {!Count}. *)

val any : bool Types.expr -> bool t
(** [any e] is {!Any}. *)

val all : bool Types.expr -> bool t
(** [all e] is {!All}. *)

val fold : init:int -> (int Types.expr -> int Types.expr) -> int t
(** [fold ~init f] is the {!Fold} of the step [f acc]. Raises [Invalid_argument]
    if [f acc] reads [acc] where the low 63 bits of the result depend on more
    than its low 63 bits: anywhere but in an operand of [+], [-], [*], [land],
    [lor] or [lxor], the value a [lsl] by a constant shifts, or a branch of an
    [if_then_else]. *)

val pair : 'a t -> 'b t -> ('a * 'b) t
(** [pair a b] is {!Pair}. *)

val pp : Format.formatter -> 'a t -> unit
(** [pp ppf r] prints [r], each combiner over its expression. *)

(** {1 Checks} *)

val fields : Types.struct_ -> (string * (int * int)) list
(** [fields s] is each named field of [s] a reduction reads, with the range of
    its value: an unsigned integer of at most 32 bits, a bitfield, or a map,
    enum or constraint over one. *)

val check : field:(string -> (int * int) option) -> 'a t -> unit
(** [check ~field r] raises [Invalid_argument] unless every expression of [r]
    computes inside [(-2{^61}, 2{^61})] from fields of the ranges [field] gives:
    no other leaf than a field, a literal and {!Types.Previous}, whose first
    value reads no field and holds no other; no [lnot]; a bitwise operation, a
    division, a cast or a shift only of non-negative values, a left shift by a
    constant. OCaml's [int] and Rust's [i64] then compute the same value. The
    operations of a fold's step on its running value have no range, since they
    wrap; [check] refuses a fold where [int] is narrower than 63 bits. *)

val int_range :
  field:(string -> (int * int) option) -> int Types.expr -> int * int
(** [int_range ~field e] is the range of [e] that {!check} computed. *)

val as_int : 'a Types.expr -> int Types.expr option
(** [as_int e] is [e] when it is an integer expression. *)

val as_bool : 'a Types.expr -> bool Types.expr option
(** [as_bool e] is [e] when it is a condition. *)

(** {1 What a reduction reads} *)

val reads : 'a t -> string list
(** [reads r] is the fields [r] reads, each once, in order. *)

val previous : 'a t -> (int Types.expr * int Types.expr) list
(** [previous r] is the [Previous (first, e)] nodes of [r] in evaluation order:
    left to right, each operand of every node, both branches of an
    [if_then_else]. *)

val accumulates : 'a Types.expr -> bool
(** [accumulates e] is [true] iff [e] reads a {!Types.Accumulator}. *)

val outside : 'a Types.expr -> unit
(** [outside e] raises [Invalid_argument] if [e] reads {!Types.Previous} or
    {!Types.Accumulator}: [e] is not a reduction's. *)

(** {1 Evaluation}

    A division or a remainder by zero is [0]; every other operation is OCaml's
    on [int]. *)

val init : 'a t -> 'a
(** [init r] is the value of [r] over no record: the identity of its combiner,
    [0] for a sum or a count, [max_int] for a minimum, [min_int] for a maximum,
    [false] for {!val-any}, [true] for {!val-all}, and the [init] of a fold. *)

val over :
  ?stride:int ->
  ?offs:int array ->
  ?lens:int array ->
  'a t ->
  op:string ->
  struct_:Types.struct_ ->
  accept:(bytes -> int -> int -> int) ->
  refuse:(bytes -> int -> int -> Wire_runtime.Error.t) ->
  outside:(bytes -> int -> Wire_runtime.Error.t) ->
  read:(string -> bytes -> int -> int -> int) ->
  ?off:int ->
  ?len:int ->
  ?init:'a ->
  bytes ->
  ('a, Wire_runtime.Error.t * 'a) result
(** [over ~stride ~offs ~lens r ~op ~struct_ ~accept ~refuse ~outside ~read ~off
     ~len ~init buf] reduces with [r] the records of [buf], of the struct
    [struct_], from the value [init] (defaults to {!init}): back to back in the
    [len] bytes at [off] (defaults to all of [buf]), in the whole slots of
    [stride] bytes there, or in the frames of [lens.(i)] bytes at [offs.(i)]:
    [accept buf off stop] is where the record at [off], in the window that ends
    at [stop], ends, or a negative [int] where it is refused;
    [refuse buf off len] is the error of the refused record in the [len] bytes
    at [off]; [read n buf off stop] is the field [n] of an accepted record. A
    refused record stops it with [Error (e, acc)]. Raises [Invalid_argument] as
    {!check} does, and naming [op] as [View.fold] does for [stride], [offs] and
    [lens], and where [off] or [len] is given with [offs]. Where [buf] does not
    hold the [len] bytes at [off], the answer is
    [Error (outside buf off, init)]. *)
