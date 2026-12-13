(** Encode-side guards.

    Each guard refuses a value that decode, and the EverParse validator of the
    same schema, reject, and raises [Invalid_argument]: such a value is a caller
    error. {!Types} re-exports this module. *)

open Dsl

val raise_no_matching_case : unit -> 'a
(** [raise_no_matching_case ()] raises [Invalid_argument] for a casetype value
    no case projects, which has neither an encoding nor a size. *)

val enum_values : (string * int) list -> int list
(** The value set of an enum's named cases. *)

val enum_case_member : (string * int) list -> int -> bool
(** [enum_case_member cases v] is [true] iff [v] is the value of one of [cases],
    the rule {!check_enum_decode} applies. *)

val check_enum_decode : at:int -> cases:(string * int) list -> int -> unit
(** [check_enum_decode ~at ~cases v] raises {!Dsl.constructor-Invalid_enum},
    carrying the case set, if [v] is not the value of one of [cases]. A member
    allocates nothing. *)

val check_enum_encode : name:string -> valid:int list -> int -> unit
(** [check_enum_encode ~name ~valid v] raises [Invalid_argument] if [v] is not
    in [valid]. *)

val check_all_zeros_encode : string -> unit
(** Check an {!Dsl.val-all_zeros} padding value is all zero bytes before
    encoding it. A non-zero byte raises [Invalid_argument]. *)

val check_zeroterm_encode : string -> unit
(** Check a {!Dsl.val-zeroterm} value carries no NUL before encoding it. An
    embedded NUL raises [Invalid_argument]: it terminates the string on the
    wire, so the bytes would decode back short. *)

val check_zeroterm_region : region:int -> len:int -> unit
(** Check a {!Dsl.val-zeroterm_at_most} value of [len] bytes leaves room for its
    NUL terminator inside a [region]-byte span. *)

val check_unsigned_encode : bits:int -> int -> unit
(** [check_unsigned_encode ~bits v] raises [Invalid_argument] unless [v] is in
    [[0, 2^bits - 1]], the range decode produces: a masked value would be a
    different legal number on the wire. Where [int] is no wider than [bits],
    only what an [int] can exceed is checked. *)

val check_where_encode : bool expr -> bool -> unit
(** [check_where_encode cond ok] raises [Invalid_argument] naming [cond] if [ok]
    is [false]. *)

(** {1 Signed 32-bit writers} *)

val set_int32_le : bytes -> int -> SInt32.t -> unit
(** [set_int32_le buf off v] writes [v] as four signed little-endian bytes. *)

val set_int32_be : bytes -> int -> SInt32.t -> unit
(** [set_int32_be buf off v] writes [v] as four signed big-endian bytes. *)
