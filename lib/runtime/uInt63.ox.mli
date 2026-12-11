(** Carrier for [uint] and [uint_var], the 1-to-7-byte unsigned integers. Seven
    bytes need 56 bits, so every value of every width it serves is represented
    exactly and nothing is masked.

    Backed by {!Optint.Int63}, the native [int] on the 64-bit hosts OxCaml
    targets. uInt63.std.mli is the same for OCaml. *)

type t = Optint.Int63.t

val pp : Format.formatter -> t -> unit @@ portable
(** Pretty-printer. *)

val [@zero_alloc] to_int : t -> int @@ portable
(** [to_int t] is the value as a native [int]. Exact on a 64-bit host. *)

val [@zero_alloc] of_int : int -> t @@ portable
(** [of_int n] is [n] as a {!type-t}. *)

(**/**)

val check_encode : size:int -> t -> unit @@ portable
(** [check_encode ~size v] raises [Invalid_argument] when [v] is negative or
    needs more than [size] bytes. Truncating it would leave a legal [size]-byte
    number on the wire that nothing downstream can tell from the one the caller
    meant. *)

val int_eq : (t, int) Type.eq option @@ portable
(** The proof that {!type-t} is [int], on a host whose [int] holds 63 bits. *)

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
