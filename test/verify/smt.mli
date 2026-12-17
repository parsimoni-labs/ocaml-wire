(** SMT-LIB terms over bit-vectors, booleans, integers and one byte array.

    The operations fold constants, so a term built of constants is a constant,
    and raise [Invalid_argument] on operands of different widths. *)

(** {1 Terms} *)

(** The sort of a term: a boolean, a bit-vector of a width, an integer, or the
    array of bytes. *)
type sort = Bool | Bv of int | Int | Bytes

(** A term: a bit-vector constant of a width, a boolean constant, a name, an
    application, or SMT-LIB text of a sort. *)
type t =
  | Const of int * int64
  | True
  | False
  | Name of string * sort
  | App of string * t list * sort
  | Raw of string * sort

val equal : t -> t -> bool
(** [equal a b] is [true] if [a] and [b] are the same term. *)

val compare : t -> t -> int
(** [compare] orders terms. *)

val sort : t -> sort
(** [sort t] is the sort of [t]. *)

val width : t -> int
(** [width t] is the width of the bit-vector [t].

    @raise Invalid_argument if [t] is not a bit-vector. *)

val signed : int -> int64 -> int64
(** [signed w v] is the signed value of the [w]-bit pattern [v]. *)

val bv : int -> int64 -> t
(** [bv w v] is the [w]-bit constant [v], truncated to [w] bits. *)

val int63 : int -> t
(** [int63 n] is [n] as a 63-bit constant, an OCaml [int]. *)

val bool : bool -> t
(** [bool b] is {!constructor-True} or {!constructor-False}. *)

val name : string -> sort -> t
(** [name s sort] is the name [s] of sort [sort]. *)

val app : string -> t list -> sort -> t
(** [app op args sort] is [op] applied to [args], of sort [sort]. *)

(** {1 Printing} *)

val pp_sort : Format.formatter -> sort -> unit
(** [pp_sort] prints a sort as SMT-LIB. *)

val pp : t Fmt.t
(** [pp] prints a term as SMT-LIB. *)

val to_string : t -> string
(** [to_string t] is [t] as SMT-LIB. *)

(** {1 Bit-vector arithmetic} *)

val add : t -> t -> t
(** [add a b] is [bvadd]. *)

val sub : t -> t -> t
(** [sub a b] is [bvsub]. *)

val mul : t -> t -> t
(** [mul a b] is [bvmul]. *)

val logand : t -> t -> t
(** [logand a b] is [bvand]. *)

val logor : t -> t -> t
(** [logor a b] is [bvor]. *)

val logxor : t -> t -> t
(** [logxor a b] is [bvxor]. *)

val shl : t -> t -> t
(** [shl a b] is [bvshl]. *)

val lshr : t -> t -> t
(** [lshr a b] is [bvlshr]. *)

val ashr : t -> t -> t
(** [ashr a b] is [bvashr]. *)

val sdiv : t -> t -> t
(** [sdiv a b] is [bvsdiv], as a shift when [b] is a power of two. *)

val srem : t -> t -> t
(** [srem a b] is [bvsrem], through {!sdiv} when [b] is a power of two. *)

val neg : t -> t
(** [neg a] is [0 - a]. *)

(** {1 Comparisons and connectives} *)

val eq : t -> t -> t
(** [eq a b] is [a = b]. *)

val slt : t -> t -> t
(** [slt a b] is [bvslt]. *)

val sle : t -> t -> t
(** [sle a b] is [bvsle]. *)

val sgt : t -> t -> t
(** [sgt a b] is [bvsgt]. *)

val sge : t -> t -> t
(** [sge a b] is [bvsge]. *)

val ult : t -> t -> t
(** [ult a b] is [bvult]. *)

val not_ : t -> t
(** [not_ a] is the negation of [a]. *)

val and_ : t list -> t
(** [and_ l] is the conjunction of [l], {!constructor-True} if [l] is empty. *)

val or_ : t list -> t
(** [or_ l] is the disjunction of [l], {!constructor-False} if [l] is empty. *)

val implies : t -> t -> t
(** [implies a b] is [a => b]. *)

val ite : t -> t -> t -> t
(** [ite c a b] is [a] if [c] holds, [b] otherwise. *)

(** {1 Widths and bytes} *)

val extract : int -> int -> t -> t
(** [extract hi lo a] is the bits [hi] down to [lo] of [a]. *)

val zero_extend : int -> t -> t
(** [zero_extend n a] is [a] with [n] more bits, zeros. *)

val sign_extend : int -> t -> t
(** [sign_extend n a] is [a] with [n] more bits, copies of its sign. *)

val concat : t list -> t
(** [concat l] is the bits of [l], the first the most significant.

    @raise Invalid_argument if [l] is empty. *)

val resize : int -> t -> t
(** [resize w a] is [a] at [w] bits: truncated, or sign-extended. *)

val select : t -> t -> t
(** [select arr idx] is the byte of the array [arr] at [idx]. *)
