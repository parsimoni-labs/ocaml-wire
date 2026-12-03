type t = int32x4

external load : bytes @ local -> int -> t @@ portable = "%caml_bytes_getu128u"
external store : bytes @ local -> int -> t -> unit @@ portable = "%caml_bytes_setu128u"

external add : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_add"
[@@noalloc] [@@unboxed] [@@builtin]

external sub : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_sub"
[@@noalloc] [@@unboxed] [@@builtin]

external logand : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse_vec128_and"
[@@noalloc] [@@unboxed] [@@builtin]

external logor : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse_vec128_or"
[@@noalloc] [@@unboxed] [@@builtin]

external equal : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_cmpeq"
[@@noalloc] [@@unboxed] [@@builtin]

external logxor : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse_vec128_xor"
[@@noalloc] [@@unboxed] [@@builtin]

external greater : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_cmpgt"
[@@noalloc] [@@unboxed] [@@builtin]

external min : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int32x4_min"
[@@noalloc] [@@unboxed] [@@builtin]

external max : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int32x4_max"
[@@noalloc] [@@unboxed] [@@builtin]

external get32u : bytes @ local -> int -> int32 @@ portable = "%caml_bytes_get32u"

external shift_right_logical : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_srli"
[@@noalloc] [@@builtin]

external shift_left : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int32x4_slli"
[@@noalloc] [@@builtin]

external low_of : int32 -> t @@ portable
  = "caml_vec128_unreachable" "caml_int32x4_low_of_int32"
[@@noalloc] [@@unboxed] [@@builtin]

(* [shuffle 0 a a] has lane 0 of [a] in every lane. *)
external shuffle : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse_vec128_shuffle_32"
[@@noalloc] [@@builtin]

external extract : (int[@untagged]) -> (t[@unboxed]) -> (int32[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int32x4_extract"
[@@noalloc] [@@builtin]

external insert :
  (int[@untagged]) -> (t[@unboxed]) -> (int32[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int32x4_insert"
[@@noalloc] [@@builtin]

(* palignr: the 32 bytes [high:low] shifted right by [n] bytes, low half. *)
external align_right :
  (int[@untagged]) -> (int8x16[@unboxed]) -> (int8x16[@unboxed]) -> (int8x16[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_ssse3_vec128_align_right_bytes"
[@@noalloc] [@@builtin]

external to_int8x16 : t -> int8x16 @@ portable = "caml_vec128_unreachable" "caml_vec128_cast"
[@@noalloc] [@@unboxed] [@@builtin]

external of_int8x16 : int8x16 -> t @@ portable = "caml_vec128_unreachable" "caml_vec128_cast"
[@@noalloc] [@@unboxed] [@@builtin]

external to_int64x2 : t -> int64x2 @@ portable = "caml_vec128_unreachable" "caml_vec128_cast"
[@@noalloc] [@@unboxed] [@@builtin]

(* ptest: 1 when [a land b] is all zeros. *)
external testz : (int64x2[@unboxed]) -> (int64x2[@unboxed]) -> (int[@untagged]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_vec128_testz"
[@@noalloc] [@@builtin]

let[@inline] v n =
  let x = low_of (Int32.of_int n) in
  shuffle 0 x x

let[@inline] is_zero a = equal a (v 0)
let[@inline] lognot a = logxor a (v (-1))

let[@inline] gather buf off stride =
  insert 3
    (insert 2
       (insert 1 (low_of (get32u buf off)) (get32u buf (off + stride)))
       (get32u buf (off + (2 * stride))))
    (get32u buf (off + (3 * stride)))

let[@inline] v4 a b c d =
  insert 3
    (insert 2 (insert 1 (v a) (Int32.of_int b)) (Int32.of_int c))
    (Int32.of_int d)

let[@inline] get a i =
  let x =
    match i with
    | 0 -> extract 0 a
    | 1 -> extract 1 a
    | 2 -> extract 2 a
    | _ -> extract 3 a
  in
  Int32.to_int x land 0xFFFF_FFFF

(* [a] high and [prev] low, shifted right 12 bytes: [prev]'s last lane, then
   [a]'s first three. The test of [before] in test/ocaml-ox checks the operand
   order on amd64. *)
let[@inline] before prev a =
  of_int8x16 (align_right 12 (to_int8x16 a) (to_int8x16 prev))

let[@inline] sum a = get a 0 + get a 1 + get a 2 + get a 3

let[@inline] is_all_zero a =
  let w = to_int64x2 a in
  testz w w = 1

external add8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_add"
[@@noalloc] [@@unboxed] [@@builtin]

external sub8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_sub"
[@@noalloc] [@@unboxed] [@@builtin]

external equal8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_cmpeq"
[@@noalloc] [@@unboxed] [@@builtin]

external greater8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_cmpgt"
[@@noalloc] [@@unboxed] [@@builtin]

external min8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_min_unsigned"
[@@noalloc] [@@unboxed] [@@builtin]

external max8 : t -> t -> t @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int8x16_max_unsigned"
[@@noalloc] [@@unboxed] [@@builtin]

(* SSE shifts no byte lane: the 16-bit lanes are shifted, then the bits that
   crossed from the next byte are cleared. *)
external srli16 : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int16x8_srli"
[@@noalloc] [@@builtin]

external slli16 : (int[@untagged]) -> (t[@unboxed]) -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse2_int16x8_slli"
[@@noalloc] [@@builtin]

external extract8 : (int[@untagged]) -> (t[@unboxed]) -> (int[@untagged]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int8x16_extract"
[@@noalloc] [@@builtin]

external extract64 : (int[@untagged]) -> (int64x2[@unboxed]) -> (int64[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int64x2_extract"
[@@noalloc] [@@builtin]

(* A byte of [buf] at an unboxed offset, untagged: the address is the buffer
   plus the offset, so the compiler adds a constant distance in the load. *)
external get8_at : bytes @ local -> int64_u -> int8# @@ portable
  = "%caml_bytes_geti8u#_indexed_by_int64#"

external low_of8 : int8# -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_int8x16_low_of_int8"
[@@noalloc] [@@builtin]

external insert8 : (int[@untagged]) -> (t[@unboxed]) -> int8# -> (t[@unboxed]) @@ portable
  = "caml_vec128_unreachable" "caml_sse41_int8x16_insert"
[@@noalloc] [@@builtin]

let[@inline] v8 n = v ((n land 0xFF) * 0x0101_0101)

(* The shift is a constant of the instruction, so each amount is spelled
   out. *)
let[@inline] shift_right_logical8 n a =
  let s =
    match n with
    | 1 -> srli16 1 a
    | 2 -> srli16 2 a
    | 3 -> srli16 3 a
    | 4 -> srli16 4 a
    | 5 -> srli16 5 a
    | 6 -> srli16 6 a
    | _ -> srli16 7 a
  in
  logand s (v8 (0xFF lsr n))

let[@inline] shift_left8 n a =
  let s =
    match n with
    | 1 -> slli16 1 a
    | 2 -> slli16 2 a
    | 3 -> slli16 3 a
    | 4 -> slli16 4 a
    | 5 -> slli16 5 a
    | 6 -> slli16 6 a
    | _ -> slli16 7 a
  in
  logand s (v8 (0xFF lsl n))

let[@inline] get8 a i =
  let x =
    match i with
    | 0 -> extract8 0 a
    | 1 -> extract8 1 a
    | 2 -> extract8 2 a
    | 3 -> extract8 3 a
    | 4 -> extract8 4 a
    | 5 -> extract8 5 a
    | 6 -> extract8 6 a
    | 7 -> extract8 7 a
    | 8 -> extract8 8 a
    | 9 -> extract8 9 a
    | 10 -> extract8 10 a
    | 11 -> extract8 11 a
    | 12 -> extract8 12 a
    | 13 -> extract8 13 a
    | 14 -> extract8 14 a
    | _ -> extract8 15 a
  in
  x land 0xFF

(* [a] high and [prev] low, shifted right 15 bytes: [prev]'s last byte, then
   [a]'s first fifteen. *)
let[@inline] before8 prev a =
  of_int8x16 (align_right 15 (to_int8x16 a) (to_int8x16 prev))

(* The sum of the eight bytes of [x], each unsigned. *)
let[@inline] bytes64 x =
  let open Int64 in
  let m8 = 0x00FF_00FF_00FF_00FFL and m16 = 0x0000_FFFF_0000_FFFFL in
  let x = add (logand x m8) (logand (shift_right_logical x 8) m8) in
  let x = add (logand x m16) (logand (shift_right_logical x 16) m16) in
  to_int (add (logand x 0xFFFF_FFFFL) (shift_right_logical x 32))

let[@inline] sum8 a =
  let w = to_int64x2 a in
  bytes64 (extract64 0 w) + bytes64 (extract64 1 w)

let[@inline] gather8 buf off stride =
  let module I = Stdlib_upstream_compatible.Int64_u in
  let s = I.of_int stride in
  let at b k = I.add b (I.mul s (I.of_int k)) in
  let b0 = I.of_int off in
  let b1 = at b0 4 and b2 = at b0 8 and b3 = at b0 12 in
  let x = low_of8 (get8_at buf b0) in
  let x = insert8 1 x (get8_at buf (at b0 1)) in
  let x = insert8 2 x (get8_at buf (at b0 2)) in
  let x = insert8 3 x (get8_at buf (at b0 3)) in
  let x = insert8 4 x (get8_at buf b1) in
  let x = insert8 5 x (get8_at buf (at b1 1)) in
  let x = insert8 6 x (get8_at buf (at b1 2)) in
  let x = insert8 7 x (get8_at buf (at b1 3)) in
  let x = insert8 8 x (get8_at buf b2) in
  let x = insert8 9 x (get8_at buf (at b2 1)) in
  let x = insert8 10 x (get8_at buf (at b2 2)) in
  let x = insert8 11 x (get8_at buf (at b2 3)) in
  let x = insert8 12 x (get8_at buf b3) in
  let x = insert8 13 x (get8_at buf (at b3 1)) in
  let x = insert8 14 x (get8_at buf (at b3 2)) in
  insert8 15 x (get8_at buf (at b3 3))
