(** Where the fields of a fixed record sit, for the code generators.

    A generator lays a record out the same way the codec does; this is that
    layout, shared by the generators so they cannot drift apart. *)

(** What a number of {!Num} is: an unsigned integer of 1 to 7 bytes ([uint]), an
    unsigned or a signed integer of 8 bytes, or a float of 4 or 8 bytes. *)
type num = Uint | Uint64 | Sint64 | Float

(** How a field is stored: an integer of [width] bits, 8, 16 or 32; a bitfield
    of [width] bits at [shift] in its word; a byte array of a fixed size; or a
    number of [bytes] bytes whose carrier is not that of an integer of its
    width. *)
type store =
  | Int of { width : int; endian : Types.endian; signed : bool }
  | Bits of { base : Types.bitfield_base; shift : int; width : int }
  | Bytes of int
  | Num of { bytes : int; endian : Types.endian; kind : num }

val leaf : 'a Types.typ -> store option
(** [leaf typ] is how a field of [typ] is stored when [typ] is an integer, a
    float or a byte array of literal size, the types a generator reads directly.
*)

val width_bytes : store -> int
(** [width_bytes s] is how many bytes a field stored as [s] spans: its word's
    for a bitfield. *)

val is_word : store -> bool
(** [is_word s] is [true] when [s] is a number of 8 bytes, whose values no [int]
    holds. *)

type word = {
  base : Types.bitfield_base;
  order : Types.bit_order;
  at : int;
  used : int;
}
(** The bitfield word being filled: its base, bit order, offset and the bits
    taken so far. *)

val place_bits :
  off:int ->
  word:word option ->
  base:Types.bitfield_base ->
  order:Types.bit_order ->
  width:int ->
  word * int * int
(** [place_bits ~off ~word ~base ~order ~width] places a bitfield of [width]
    bits reached at [off]. It goes into [word] when that has the same base and
    bit order and still has room, as the codec packs it, else it opens a new
    word at [off]. The result is the word, the field's shift in it and the
    offset of the field after it. *)

val uint_chunks : bytes:int -> endian:Types.endian -> (int * int * int) list
(** [uint_chunks ~bytes ~endian] is the loads of 4, 2 and 1 bytes that make an
    unsigned integer of [bytes] bytes ({!Wire.uint}): the offset of each, its
    size and where its low bit goes. *)
