(** Unsigned integers of 1 to 7 bytes.

    The carrier of [uint] and [uint_var]. Seven bytes need 56 bits, so every
    value of every width it serves is held exactly. A value is an
    [Optint.Int63.t], the native [int] on the 64-bit hosts OxCaml targets. *)

type t = Optint.Int63.t

val pp : Format.formatter -> t -> unit @@ portable
(** [pp ppf v] prints [v] on [ppf]. *)

val zero : t @@ portable
(** [zero] is 0. *)

val min_int : t @@ portable
(** [min_int] is 0, the smallest value of the carrier. *)

val max_int : t @@ portable
(** [max_int] is 2{^ 62} - 1, the largest value of the carrier. *)

val equal : t -> t -> bool @@ portable
(** [equal a b] is [true] when [a] and [b] are the same value. *)

val compare : t -> t -> int @@ portable
(** [compare] is the order of the values as integers. *)

val [@zero_alloc] to_int : t -> int @@ portable
(** [to_int t] is the value as a native [int]. Exact on a 64-bit host; on a
    narrower one a value past the native [int] does not fit and is truncated,
    so prefer {!to_int_opt} across such a boundary. *)

val to_int_opt : t -> int option @@ portable
(** [to_int_opt t] is the value as a native [int], or [None] where the [int]
    cannot hold it. *)

val of_int : int -> t @@ portable
(** [of_int n] is [n] as an unsigned 63-bit value. Raises [Invalid_argument] when [n]
    is negative. {!of_int_opt} is its total counterpart. A value too wide for its
    field is refused when it is encoded. *)

val of_int_opt : int -> t option @@ portable
(** [of_int_opt n] is [Some (of_int n)], or [None] where {!of_int} raises. *)

(**/**)

val [@zero_alloc] unsafe_of_int : int -> t @@ portable
(** [unsafe_of_int n] is [n] with no check, for code that read [n] from a field
    or checks it before it is encoded. *)

val check_encode : size:int -> t -> unit @@ portable
(** [check_encode ~size v] raises [Invalid_argument] when [v] is negative or
    needs more than [size] bytes. Truncating it would leave a legal [size]-byte
    number on the wire that nothing downstream can tell from the one the caller
    meant. *)

val int_eq : (t, int) Type.eq option @@ portable
(** [int_eq] is the proof that {!type-t} is [int] on a 64-bit host, where it
    is an immediate [int], and [None] where it is boxed. *)

val be : bytes -> int -> size:int -> t @@ portable
(** [be buf off ~size] is the big-endian value of the [size] bytes at [off], its
    low 63 bits where [size] is more than 7. Raises [Invalid_argument] if the
    bytes are not in [buf]. *)

val le : bytes -> int -> size:int -> t @@ portable
(** [le buf off ~size] is {!be} for a little-endian value. *)

val set_be : bytes -> int -> size:int -> t -> unit @@ portable
(** [set_be buf off ~size v] writes [v] big-endian in the [size] bytes at [off].
    Raises [Invalid_argument] as {!check_encode} does. *)

val set_le : bytes -> int -> size:int -> t -> unit @@ portable
(** [set_le buf off ~size v] is {!set_be} for a little-endian value. *)
