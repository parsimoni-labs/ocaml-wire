(** Unsigned 32-bit integer.

    Backed by [Optint.t]: an unboxed native [int] on a 64-bit host, a boxed
    [int32] where the native [int] is narrower. This is what lets a value with
    bit 31 set survive decoding on js_of_ocaml / wasm_of_ocaml, where a plain
    [int] would drop it. *)

type t
(** Abstract on purpose. The representation is shared with the signed 32-bit
    carrier {!Wire.SInt32.t}, and where the native [int] is narrower than the
    field it is [Int32], whose inherited comparison is signed and so wrong here.
    Keeping the type opaque is what stops either being reached for. *)

val compare : t -> t -> int
(** [compare a b] orders two values as unsigned 32-bit integers, so 0xFFFFFFFF
    is the largest. *)

val equal : t -> t -> bool
(** [equal a b] is [true] when [a] and [b] are the same value. *)

val zero : t
(** [zero] is 0. *)

val min_int : t
(** [min_int] is 0, the smallest value a 32-bit unsigned field holds. *)

val max_int : t
(** [max_int] is 2{^ 32} - 1, the largest value a 32-bit unsigned field holds.
*)

val pp : Format.formatter -> t -> unit
(** [pp ppf v] prints [v] on [ppf]. *)

val [@zero_alloc] to_int : t -> int
(** [to_int t] is the value as a native [int]. Exact on a 64-bit host; on a
    narrower one a value with bit 31 set does not fit and is truncated, so
    prefer {!to_int_opt} or {!to_int32} across such a boundary. *)

val to_int_opt : t -> int option
(** [to_int_opt t] is the value as a native [int], or [None] where the [int]
    cannot hold it. *)

val [@zero_alloc] of_int : int -> t
(** [of_int n] is [n] as an unsigned 32-bit value. Raises [Invalid_argument]
    when [n] is outside the range. {!of_int_opt} is its total counterpart. Use
    {!of_int32} to reinterpret a bit pattern. *)

val of_int_opt : int -> t option
(** [of_int_opt n] is [Some (of_int n)], or [None] where {!of_int} raises. *)

val to_int32 : t -> int32
(** [to_int32 t] is the value as an [int32] (its bit pattern, exact on every
    platform). *)

val of_int32 : int32 -> t
(** [of_int32 n] is the [int32] bit pattern as a 32-bit value: the same value
    {!le} and {!be} decode those four bytes to, on every platform. Prefer it to
    [Optint.of_int32], which keeps the signed view and so yields a negative
    number for a word with bit 31 set where [Optint.t] is a wide native int. *)

(**/**)

val le : bytes -> int -> t
(** [le buf off] reads a little-endian value from [buf] at offset [off]. *)

val be : bytes -> int -> t
(** [be buf off] reads a big-endian value from [buf] at offset [off]. *)

val check_encode : t -> unit
(** [check_encode v] raises [Invalid_argument] when [v] is not an unsigned
    32-bit value. Only reachable where the native [int] is wider than the field,
    which is the only place a {!type-t} can hold a number 32 bits cannot. *)

val set_le : bytes -> int -> t -> unit
(** [set_le buf off v] writes [v] as little-endian into [buf] at offset [off].
    Raises [Invalid_argument] on a value {!check_encode} rejects. *)

val set_be : bytes -> int -> t -> unit
(** [set_be buf off v] writes [v] as big-endian into [buf] at offset [off].
    Raises [Invalid_argument] on a value {!check_encode} rejects. *)

val mask32 : int
(** [mask32] is the low-32-bit mask, [0xFFFF_FFFF] where the native [int] is
    wide and the all-ones no-op mask where it is narrower. Computed at run time
    so the out-of-range constant never reaches a narrow-int bytecode target. *)

val unsafe_le : bytes -> int -> t
(** [unsafe_le buf off] is the little-endian value at [off], read with no bounds
    check: the caller has checked that its bytes are in [buf]. *)

val unsafe_be : bytes -> int -> t
(** [unsafe_be buf off] is {!unsafe_le} for a big-endian value. *)

val int_eq : (t, int) Type.eq option
(** [int_eq] is the proof that {!type-t} is [int] on a 64-bit host, where it is
    an immediate [int], and [None] where it is boxed. *)
