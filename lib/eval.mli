(** Evaluation of expressions outside a record.

    {!Codec} compiles the expressions of a record, field references included,
    when the codec is built. This module evaluates the expressions of the
    {!Wire.of_string} and {!Wire.encode} paths, which read no field. *)

type ctx
(** The type for evaluation contexts: the fields {!bind} binds. *)

val empty : ctx
(** Empty context, no bindings. *)

val bind : string -> int -> ctx -> ctx
(** [bind name v ctx] extends [ctx] so that [Ref name] evaluates to [v]. *)

val int_of : 'a Types.typ -> 'a -> int option
(** See {!Types.int_of}. *)

val to_int : 'a Types.typ -> 'a -> int
(** See {!Types.to_int}. *)

val expr : ctx -> 'a Types.expr -> 'a
(** [expr ctx e] is the value of [e] in [ctx]. It raises [Invalid_argument] on a
    field [ctx] does not bind and on a parameter; [Sizeof_this] and [Field_pos]
    are [0]. *)

val byte_test :
  elt_var:string ->
  cond:bool Types.expr ->
  (int -> bool) option Atomic.t ->
  int ->
  bool
(** [byte_test ~elt_var ~cond test b] is [true] iff the byte [b], bound to
    [elt_var], passes [cond], the per-byte refinement of a [byte_array_where].
    [cond] is compiled on first use and kept in [test], and computed at the
    width 3D gives it. *)

val first_bad : (int -> bool) -> bytes -> first:int -> len:int -> int
(** [first_bad test buf ~first ~len] is the index within
    [buf.[first .. first + len - 1]] of the first byte that fails [test], or
    [-1] when every byte passes. *)

val bad_byte :
  elt_var:string ->
  cond:bool Types.expr ->
  test:(int -> bool) option Atomic.t ->
  bytes ->
  first:int ->
  len:int ->
  int
(** [bad_byte ~elt_var ~cond ~test buf ~first ~len] is {!first_bad} of
    {!byte_test}: the index of the first byte of the span that fails [cond], or
    [-1]. *)

val check_byte_refinement :
  elt_var:string ->
  cond:bool Types.expr ->
  test:(int -> bool) option Atomic.t ->
  string ->
  unit
(** [check_byte_refinement ~elt_var ~cond ~test s] raises [Invalid_argument] on
    the first byte of [s] that fails [cond], the per-byte refinement of a
    [byte_array_where]. It is staged as {!bad_byte} is. *)
