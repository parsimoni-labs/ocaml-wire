(** Native-integer arithmetic that reports overflow instead of wrapping.

    [wire] evaluates [+], [-] and [*] in a codec's expressions with
    {!checked_add}, {!checked_sub} and {!checked_mul}, which raise the error the
    codec reports, and folds constants and saturates offsets with
    {!add_overflows}, {!sub_overflows} and {!mul_overflows}. *)

val [@zero_alloc] add_overflows : int -> int -> int -> bool
(** [add_overflows a b s] is [true] when [s], the wrapped [a + b], overflowed.
*)

val [@zero_alloc] sub_overflows : int -> int -> int -> bool
(** [sub_overflows a b d] is [true] when [d], the wrapped [a - b], overflowed.
*)

val [@zero_alloc] mul_overflows : int -> int -> int -> bool
(** [mul_overflows a b p] is [true] when [p], the wrapped [a * b], overflowed.
*)

val [@zero_alloc] checked_add : int -> int -> int
(** [checked_add a b] is [a + b]. Raises the error {!Errors.fail} stops at with
    {!Error.constructor-Value_out_of_range} at offset 0 when it does not fit. *)

val [@zero_alloc] checked_sub : int -> int -> int
(** [checked_sub a b] is [a - b], as {!checked_add}. *)

val [@zero_alloc] checked_mul : int -> int -> int
(** [checked_mul a b] is [a * b], as {!checked_add}. *)
