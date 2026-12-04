(** The buffer the generated code reads, what a walk writes, and how it loads a
    field there: its words, its bitfields and its numbers, held as the walk
    holds integers. Internal to {!Wire_ocaml}; {!Emitter} includes it. *)

open Wire_gen.Plan
open Legacy_planner

(** How the code holds integers, as {!Num.t}. *)
type num = Num.t = Tagged | Boxed | Unboxed | Fstar | Fstar64 | Fstar_u

type src = {
  typ : string;
  u : string;
  len : string;
  checked : string;
  brand : string;
  buf : string;
  unboxed : bool;
}
(** The buffer the generated code reads: its type, its unchecked accessors, its
    length, the module of its bounds-checked loads and string copies, the
    runtime module that names a buffer of that type, the parameter that binds
    it, and whether its 32-bit and 64-bit loads give unboxed values, as on
    OxCaml. *)

val bytes_text : src -> slice:bool -> string -> string -> string
(** [bytes_text src ~slice pos n] is the text of the [n] bytes at [pos] of the
    buffer: a slice of it when [slice], a copy otherwise. *)

val i32 : src -> string
(** [i32 src] is the module of the 32-bit values [src] loads: [Int32], or
    [Int32_u] when they are unboxed. *)

val i64 : src -> string
(** [i64 src] is {!i32} for 64-bit values. *)

val rt : string
(** [rt] is the name of the runtime library the generated code links. *)

val errors : string
(** [errors] is the name of the runtime's module that raises parse errors. *)

val error : string
(** [error] is the name of the runtime's module of the parse error type. *)

val word64 : ?num:num -> src:src -> string -> string
(** [word64 ~num ~src x] is the word [x] of a field of 64 bits as an [int64].
    Code that holds integers as [num] (defaults to {!Tagged}) holds the word as
    its buffer loads it: an [int64], or an [int64_u] where it holds integers
    unboxed or reads [src] so. *)

val bytes_src : src
(** [bytes_src] reads [bytes]. *)

val fstar_src : src
(** [fstar_src] reads a sequence of bytes, in F*. *)

val local_bytes_src : src
(** [local_bytes_src] reads [bytes] the caller may hold [local], on OxCaml. *)

(** Where a walk failed: a bound, a field's check, a where clause, or the action
    of a field. *)
type failure = Bounds | Check of field * check | Where | Action of field

type pos = Decision.pos = { var : string option; at : int }
(** A position in the record: a variable when the data decides it, plus a
    constant. *)

(** What an F* walk states of the code it writes: a binding and, when it reads
    bytes, the value it holds in bytes of the buffer ([be buf o n], [P.bits] of
    a word), or a fact a test relies on and the value it is about. Each value is
    written out down to the positions it reads at. *)
type note =
  | Let of { var : string; value : string; holds : string option }
  | Holds of { fact : string; about : string }

type mode = {
  num : num;
  src : src;
  ox : bool;
  raw32 : bool;
  ranged : bool;
  live : Sset.t;
  exported : Sset.t;
  slots : Sset.t;
  ahead : Sset.t;
  fail : failure -> string;
  decide : Decision.t -> unit;
  note : note -> unit;
}
(** What a walk writes: how it holds integers, the buffer it reads, whether the
    target is OxCaml, whether it may test two bitfields of a word as one range
    of the word (a scan, which names no failed field), the variables it binds,
    the outputs it hands out, those of them that are slots, the variables its
    caller binds before it by {!read_ahead}, what it writes on a failure, what
    it does with each decision it takes and, in an F* walk, with each {!note}.
*)

val window_bytes : o:string -> k:int -> int -> string
(** [window_bytes ~o ~k n] is the [n] bytes at [k] from [o], read big-endian, as
    an F* walk states them. *)

val addr : num -> string -> int -> string
(** [addr num o k] is the text of the address [o + k], a position held as [num]
    holds positions. *)

val endian_suffix : T.endian -> string
(** [endian_suffix e] is the suffix of the accessors of byte order [e]. *)

val bit_endian : T.bitfield_base -> T.endian
(** [bit_endian base] is the byte order of the bitfield word [base]. *)

val load : mode -> o:string -> k:int -> bytes:int -> endian:T.endian -> string
(** [load m ~o ~k ~bytes ~endian] is the text of an unchecked load of [bytes]
    bytes at [k] from [o]. *)

val unsigned :
  mode ->
  ?size:int ->
  ?lo:int ->
  ?raw:bool ->
  o:string ->
  words:int list ->
  k:int ->
  bytes:int ->
  endian:T.endian ->
  unit ->
  string
(** [unsigned m ?size ?lo ?raw ~o ~words ~k ~bytes ~endian ()] is the text of an
    unsigned value of [bytes] bytes at [k] from [o], from a word when one holds
    it; [size] bounds the bytes a wider load may read and [lo] (default [0]) is
    the first byte a load may read. With [raw] (default [false]), the value may
    hold any bits above its [bytes], for a caller that masks it below them. *)

val value :
  mode ->
  ?size:int ->
  ?lo:int ->
  ?bitword:string ->
  o:string ->
  words:int list ->
  k:int ->
  field ->
  string
(** [value m ?size ?lo ?bitword ~o ~words ~k f] is the text of the plain value
    of the field [f] at [k] from [o], read between [lo] and [size] as
    {!unsigned} does, from the variable [bitword] of a bitfield's word when it
    has one. *)
