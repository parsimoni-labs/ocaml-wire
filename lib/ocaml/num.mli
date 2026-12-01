(** How generated code holds integers, and how it writes a literal, an operation
    and a comparison on them, as OCaml or as F*. Internal to {!Wire_ocaml}. *)

(** How the code holds integers. [Tagged] is [int]. [Boxed] is [int64] for
    values and [int] for positions. [Unboxed] is OxCaml's [int64_u]. [Fstar] is
    [Tagged] written as F*, [Fstar64] is [Boxed] and [Fstar_u] is [Unboxed], an
    [int64_u] as its 64-bit pattern. *)
type t = Tagged | Boxed | Unboxed | Fstar | Fstar64 | Fstar_u

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the name of [t]. *)

val rep : t -> t
(** [rep num] is how [num] holds values: {!constructor-Tagged} for
    {!constructor-Fstar}, {!constructor-Boxed} for {!constructor-Fstar64},
    {!constructor-Unboxed} for {!constructor-Fstar_u}, [num] otherwise. *)

val is_fstar : t -> bool
(** [is_fstar num] is [true] when [num] is written as F*. *)

val pos_num : t -> t
(** [pos_num num] is how code that holds integers as [num] holds positions,
    sizes and bounds: as [int] where it holds values as [int64]. *)

val i64_ops : t -> string
(** [i64_ops num] is the module of the operations on values held as [num], other
    than [int]. *)

val lit64 : t -> string -> string
(** [lit64 num digits] is the 64-bit literal [digits], an OCaml literal without
    its suffix, as [num] writes it. *)

val int64_of : t -> string -> string
(** [int64_of num from] is the function that makes the [int64] (or [int64_u])
    [num] holds of a value of [from], ["int"] or ["int32"]. *)

val widen_int : t -> string -> string
(** [widen_int num x] is the [int] variable [x] as an [int64]. *)

val bits_of : t -> string
(** [bits_of num] is the function an F* walk states a bitfield with: of an
    [int], or of an [int64] pattern. *)

val values : t -> Decision.values
(** [values num] is how a walk of [num] holds integer values. *)

val lit : t -> int -> string
(** [lit num n] is the literal [n] as [num] holds it. *)

val unboxed_op : string -> string
(** [unboxed_op op] is the name of the [Int64] function of the operator [op]. *)

val fstar_op : string -> string
(** [fstar_op op] is the primitive of [P] an F* walk calls for the OCaml
    operator [op]. *)

val fstar64_op : string -> string
(** [fstar64_op op] is {!fstar_op} for the [int64] operation of [op]. *)

val binop : t -> string -> string -> string -> string
(** [binop num op a b] is [a op b] on values held as [num]. *)

val relation : t -> string -> string -> string -> string
(** [relation num op a b] is the comparison [a op b] of values held as [num]. *)

val outside_range : t -> string -> lo:int -> hi:int -> string
(** [outside_range num v ~lo ~hi] is the test that [v] lies outside [[lo, hi]].
*)

val normalise63 : t -> string -> string
(** [normalise63 num v] is the [int64] or [int64_u] [v] holding the value of a
    63-bit [int] sign-extended. *)

(** {1 Numbers}

    A 64-bit integer, a float and a [uint], which the codec decodes to a carrier
    of their own. *)

val kind_type : Wire.Private.Layout.num -> string
(** [kind_type kind] is the type of a number as the codec decodes it:
    [Wire_runtime.UInt63.t] for a [uint], [Wire_runtime.UInt64.t], [int64] or
    [float]. *)

val typed_num : Wire.Private.Layout.num -> bytes:int -> string -> string
(** [typed_num kind ~bytes x] is the value of a number of [bytes] bytes as the
    codec decodes it, from its plain value [x]: an [int] for a [uint] or the
    bits of a 32-bit float, the [int64] of the word for a field of 64 bits. *)

val plain_num :
  unboxed:bool -> Wire.Private.Layout.num -> bytes:int -> string -> string
(** [plain_num ~unboxed kind ~bytes x] is the plain value a write stores for a
    number, from the value [x] the codec decodes: an [int] for a [uint], the
    [int32] of a 32-bit float, the word of a field of 64 bits, each [unboxed]
    where the buffer stores it so. *)

val uint_chunks :
  bytes:int -> endian:Wire.Private.Types.endian -> (int * int * int) list
(** [uint_chunks ~bytes ~endian] is the loads of 4, 2 and 1 bytes that make an
    unsigned integer of [bytes] bytes: the offset of each, its size and where
    its low bit goes. *)

(** {1 Bytes that each pass a condition} *)

val each_byte :
  u:string ->
  loop:string ->
  byte:string ->
  bind:(string -> string) ->
  cond:string ->
  first:string ->
  string ->
  string
(** [each_byte ~u ~loop ~byte ~bind ~cond ~first n] is whether each of the [n]
    bytes from [first] of [buf], read by the module [u], passes [cond], the text
    of a condition over the variable [byte], which [bind] makes of the byte's
    [int]: a local function [loop] the compiler turns into a jump. *)

(** {1 Bits}

    A field under a {!Wire.bit} is [bool]: [false] where its plain value is
    zero, [true] otherwise, and [1] for [true] where it is written, as the codec
    decodes and encodes it. *)

val bit_of_plain : word:bool -> string -> string
(** [bit_of_plain ~word x] is the value of a bit from its plain value [x], the
    [int64] of a word of 64 bits when [word]. *)

val plain_of_bit : word:bool -> unboxed:bool -> string -> string
(** [plain_of_bit ~word ~unboxed x] is the plain value a write stores for the
    bit [x]: an [int], or the [int64] of a word of 64 bits when [word],
    [unboxed] where the buffer stores it so. *)
