(** Integer expressions of a plan: the ranges of their values, what a passed
    test establishes of them, and their linear forms. {!Plan} includes it. *)

module T := Wire.Private.Types
module Smap : Map.S with type key = string
module Sset : Set.S with type elt = string

exception Unsupported of string
(** Raised with the reason by a function of a plan on a shape no backend covers.
    The functions that plan a codec, [Plan.make], [Plan.apart], [Plan.select]
    and [Records.make], raise [Invalid_argument] instead. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Unsupported} with the formatted reason. *)

(** {1 Ranges} *)

val beyond : int
(** [beyond] is [Sys.max_string_length + 1], past any offset in a buffer. *)

val extent : int -> int -> int
(** [extent a b] is [a + b] saturated at {!beyond}. *)

val bits : int -> int
(** [bits n] is the number of bits the non-negative [n] needs. *)

val corners : ('a -> 'b -> int) -> 'a * 'a -> 'b * 'b -> (int * int) option
(** [corners op a b] bounds [op] over the ends of [a] and [b], [None] where it
    overflows. *)

val store_range : Wire.Private.Layout.store -> int * int
(** [store_range s] is the values a field stored as [s] takes: every native int
    for a field of 64 bits, which no other variable has. *)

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
