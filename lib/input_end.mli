(** Where the bytes handed to a parse stop.

    At the top level this is the end of the buffer. A {!Wire.nested} region
    hands its value fewer bytes, and a length field inside it can point past the
    region while staying inside the buffer, so every read is checked against
    this offset and never against [Bytes.length].

    [t] is private so that the compiler keeps it apart from record bases and
    field offsets, which are [int] too. *)

type t = private int

val of_bytes : bytes -> t
(** [of_bytes buf] is the end of [buf]. *)

val narrow : t -> int -> t
(** [narrow t n] is the smaller of [t] and [n], and [0] if [n] is negative. *)

val to_int : t -> int
(** [to_int t] is the offset one past the last byte the parse was handed. *)

val pp : Format.formatter -> t -> unit
(** [pp] formats the offset. *)
