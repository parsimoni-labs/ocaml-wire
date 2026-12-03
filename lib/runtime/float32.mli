(** IEEE 754 binary32 values held as an OCaml [float], the carrier of
    [Wire.float32] and [Wire.float32be].

    Every binary32 value has a binary64 one equal to it, so a [float] holds a
    32-bit field exactly, but [Int32.float_of_bits] and [Int32.bits_of_float] go
    through the hardware conversion, which sets the quiet bit of a signalling
    NaN, and on RISC-V drops the sign and payload of every NaN: a field read
    with one and written back with the other changes on the wire. {!of_bits} and
    {!to_bits} keep those bits, so that writing a decoded float32 gives back the
    four bytes it was read from. *)

type t = float
(** A binary32 value, widened to a [float]. *)

val pp : Format.formatter -> t -> unit
(** [pp] prints a value as [Format.pp_print_float] does, and a NaN as [nan:]
    followed by its 8 hexadecimal digits, so that two NaNs that differ print
    apart. *)

val of_bits : int32 -> t
(** [of_bits b] is the binary32 value whose bits are [b], as a [float]. A NaN
    keeps its sign, its quiet bit and its payload, in the top 23 bits of the
    [float]'s. Other values are those of [Int32.float_of_bits]. *)

val to_bits : t -> int32
(** [to_bits x] is the binary32 bits of [x], rounded as [Int32.bits_of_float]
    rounds it. A NaN keeps its sign and the top 23 bits of its mantissa, the
    quiet bit among them, and is quiet when those are all zero. So
    [to_bits (of_bits b)] is [b] for every [b] where a [float] keeps the bits of
    a NaN: everywhere but js_of_ocaml, whose numbers lose them. *)
