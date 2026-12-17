(** Buffer reads and writes with no bounds check. The caller must have checked
    that the bytes lie in the buffer. *)

val checked : bool
(** [checked] is [true] in the [paranoid] and [afl] build profiles. Every
    function below then checks its bounds, and raises [Invalid_argument] outside
    the buffer. *)

val [@zero_alloc] u8 : bytes -> int -> int
(** [u8 buf off] is the byte at [off]. *)

val [@zero_alloc] u16le : bytes -> int -> int
(** [u16le buf off] is the little-endian 16-bit value at [off]. *)

val [@zero_alloc] u16be : bytes -> int -> int
(** [u16be buf off] is the big-endian 16-bit value at [off]. *)

val i32le : bytes -> int -> int32
(** [i32le buf off] is the little-endian 32-bit value at [off]. *)

val i32be : bytes -> int -> int32
(** [i32be buf off] is the big-endian 32-bit value at [off]. *)

val i64le : bytes -> int -> int64
(** [i64le buf off] is the little-endian 64-bit value at [off]. *)

val i64be : bytes -> int -> int64
(** [i64be buf off] is the big-endian 64-bit value at [off]. *)

(** {1:writes Writes}

    With no bounds check either. A 16-bit write keeps the low 16 bits of the
    value. *)

val [@zero_alloc] set_u8 : bytes -> int -> int -> unit
(** [set_u8 buf off v] writes the low byte of [v] at [off]. *)

val [@zero_alloc] set_u16le : bytes -> int -> int -> unit
(** [set_u16le buf off v] writes [v] as a little-endian 16-bit value. *)

val [@zero_alloc] set_u16be : bytes -> int -> int -> unit
(** [set_u16be buf off v] writes [v] as a big-endian 16-bit value. *)

val set_i32le : bytes -> int -> int32 -> unit
(** [set_i32le buf off v] writes [v] as a little-endian 32-bit value. *)

val set_i32be : bytes -> int -> int32 -> unit
(** [set_i32be buf off v] writes [v] as a big-endian 32-bit value. *)

val set_i64le : bytes -> int -> int64 -> unit
(** [set_i64le buf off v] writes [v] as a little-endian 64-bit value. *)

val set_i64be : bytes -> int -> int64 -> unit
(** [set_i64be buf off v] writes [v] as a big-endian 64-bit value. *)

(** {1:scans Scans}

    Of bytes the caller has checked to lie in the buffer, 8 at a time where 8
    are left. *)

val zeros : bytes -> int -> int -> bool
(** [zeros buf first n] is [true] iff each of the [n] bytes at [first] is zero.
*)

val nul_end : bytes -> int -> int -> int
(** [nul_end buf first n] is how many of the [n] bytes at [first] the first zero
    byte ends, that byte included, or [-1] when none of them is zero. *)

(** {1:copies Copies} *)

val blit_string : string -> bytes -> int -> unit
(** [blit_string s buf off] copies [s] into [buf] at [off]. *)

val sub_string : bytes -> int -> int -> string
(** [sub_string buf off n] is a copy of the [n] bytes at [off]. *)
