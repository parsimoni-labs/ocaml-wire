(** Four 32-bit lanes in a NEON register, for the code {!Wire_ocaml} generates
    with [~simd:true] on OxCaml for arm64.

    Each operation is a compiler builtin: it compiles to one or two NEON
    instructions and never calls a function. A lane holds the four bytes of a
    record in buffer order, read as a little-endian [int32]: byte [k] of the
    record is bits [8k] to [8k + 7] of its lane. *)

type t = int32x4
(** Four [int32] lanes. *)

external load : bytes @ local -> int -> t @@ portable = "%caml_bytes_getu128u"
(** [load buf off] is the 16 bytes of [buf] at [off], with no bounds check. *)

external store : bytes @ local -> int -> t -> unit @@ portable = "%caml_bytes_setu128u"
(** [store buf off v] writes the 16 bytes of [v] at [off], with no bounds
    check. *)

external add : t -> t -> t @@ portable = "caml_vec128_unreachable" "caml_neon_int32x4_add"
[@@noalloc] [@@unboxed] [@@builtin]
(** [add a b] adds lane by lane, modulo [2{^32}]. *)

external sub : t -> t -> t @@ portable = "caml_vec128_unreachable" "caml_neon_int32x4_sub"
[@@noalloc] [@@unboxed] [@@builtin]
(** [sub a b] subtracts lane by lane, modulo [2{^32}]. *)

external logand : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_bitwise_and"
[@@noalloc] [@@unboxed] [@@builtin]
(** [logand a b] is the bitwise and of [a] and [b]. *)

external logor : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_bitwise_or"
[@@noalloc] [@@unboxed] [@@builtin]
(** [logor a b] is the bitwise or of [a] and [b]. *)

external equal : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_cmpeq"
[@@noalloc] [@@unboxed] [@@builtin]
(** [equal a b] has all bits set in each lane where [a] and [b] are equal, and
    none elsewhere. *)

external is_zero : t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_cmpeqz"
[@@noalloc] [@@unboxed] [@@builtin]
(** [is_zero a] has all bits set in each lane of [a] that is [0], and none
    elsewhere. *)

external shift_right_logical : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_srli"
[@@noalloc] [@@builtin]
(** [shift_right_logical n a] shifts each lane of [a] right by the constant
    [n], filling with zeros. *)

external shift_left : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_slli"
[@@noalloc] [@@builtin]
(** [shift_left n a] shifts each lane of [a] left by the constant [n]. *)

val splat : int -> t @@ portable
(** [splat n] has [n] in every lane, modulo [2{^32}]. *)

val v4 : int -> int -> int -> int -> t @@ portable
(** [v4 a b c d] has [a] to [d] in lanes 0 to 3. *)

val get : t -> int -> int @@ portable
(** [get a i] is lane [i] of [a], from 0 to 3, as an unsigned 32-bit value. *)

val before : t -> t -> t @@ portable
(** [before prev a] is the lanes [prev.(3); a.(0); a.(1); a.(2)]: each lane of
    [a] is replaced by the one before it, the first by the last of [prev]. *)

val sum : t -> int @@ portable
(** [sum a] is the sum of the four lanes, each unsigned. *)

val is_all_zero : t -> bool @@ portable
(** [is_all_zero a] is [true] when every lane of [a] is [0]. *)

external logxor : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_bitwise_xor"
[@@noalloc] [@@unboxed] [@@builtin]
(** [logxor a b] is the bitwise exclusive or of [a] and [b]. *)

external lognot : t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_bitwise_not"
[@@noalloc] [@@unboxed] [@@builtin]
(** [lognot a] is the bitwise complement of [a]. *)

external greater : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_cmpgt"
[@@noalloc] [@@unboxed] [@@builtin]
(** [greater a b] has all bits set in each lane where [a] is greater than [b],
    both read as signed 32-bit integers, and none elsewhere. *)

external min : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_min"
[@@noalloc] [@@unboxed] [@@builtin]
(** [min a b] is the lesser of [a] and [b] in each lane, read as signed. *)

external max : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int32x4_max"
[@@noalloc] [@@unboxed] [@@builtin]
(** [max a b] is the greater of [a] and [b] in each lane, read as signed. *)

val gather : bytes @ local -> int -> int -> t @@ portable
(** [gather buf off stride] is the four 32-bit little-endian words of [buf] at
    [off], [off + stride], [off + 2 * stride] and [off + 3 * stride], with no
    bounds check. *)

(** {1:bytes Sixteen 8-bit lanes}

    The same register read as sixteen bytes, byte lane [k] holding one byte of
    the [k]-th record. The bitwise operations above, {!is_all_zero} and
    {!lognot} work on any lanes. *)

val splat8 : int -> t @@ portable
(** [splat8 n] has [n] in every byte lane, modulo [2{^8}]. *)

val gather8 : bytes @ local -> int -> int -> t @@ portable
(** [gather8 buf off stride] has in byte lane [k] the byte of [buf] at
    [off + k * stride], for [k] from 0 to 15, with no bounds check. *)

external add8 : t -> t -> t @@ portable = "caml_vec128_unreachable" "caml_neon_int8x16_add"
[@@noalloc] [@@unboxed] [@@builtin]
(** [add8 a b] adds byte lane by byte lane, modulo [2{^8}]. *)

external sub8 : t -> t -> t @@ portable = "caml_vec128_unreachable" "caml_neon_int8x16_sub"
[@@noalloc] [@@unboxed] [@@builtin]
(** [sub8 a b] subtracts byte lane by byte lane, modulo [2{^8}]. *)

external equal8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_cmpeq"
[@@noalloc] [@@unboxed] [@@builtin]
(** [equal8 a b] has all bits set in each byte lane where [a] and [b] are
    equal, and none elsewhere. *)

external greater8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_cmpgt"
[@@noalloc] [@@unboxed] [@@builtin]
(** [greater8 a b] has all bits set in each byte lane where [a] is greater
    than [b], both read as signed 8-bit integers, and none elsewhere. *)

external min8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_min_unsigned"
[@@noalloc] [@@unboxed] [@@builtin]
(** [min8 a b] is the lesser of [a] and [b] in each byte lane, read as
    unsigned. *)

external max8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_max_unsigned"
[@@noalloc] [@@unboxed] [@@builtin]
(** [max8 a b] is the greater of [a] and [b] in each byte lane, read as
    unsigned. *)

external shift_right_logical8 : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_srli"
[@@noalloc] [@@builtin]
(** [shift_right_logical8 n a] shifts each byte lane of [a] right by the
    constant [n], from 1 to 7, filling with zeros. *)

external shift_left8 : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_neon_int8x16_slli"
[@@noalloc] [@@builtin]
(** [shift_left8 n a] shifts each byte lane of [a] left by the constant [n],
    from 1 to 7. *)

val get8 : t -> int -> int @@ portable
(** [get8 a i] is byte lane [i] of [a], from 0 to 15, unsigned. *)

val before8 : t -> t -> t @@ portable
(** [before8 prev a] is the byte lanes [prev.(15); a.(0); ...; a.(14)]: each
    byte lane of [a] is replaced by the one before it, the first by the last
    of [prev]. *)

val sum8 : t -> int @@ portable
(** [sum8 a] is the sum of the sixteen byte lanes, each unsigned. *)
