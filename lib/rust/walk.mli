(** The expressions and the checking walk of a plan, written as Rust.

    The walk follows {!Wire_ocaml.Plan} and the decisions it takes, as the folds
    of [Wire_ocaml] do. Internal to {!Wire_rust}. *)

module P = Wire_ocaml.Plan
module V = Wire_gen.Records

exception Unsupported of string
(** Raised with the reason when a codec has a shape Rust cannot spell. *)

(** What is known of the variables where an expression is written: the ranges of
    the plan, narrowed by the conditions that passed, and the facts they
    establish. *)
module Scope : sig
  type t

  val v : P.t -> t
  (** [v plan] knows the ranges of [plan] and no fact. *)

  val facts : t -> P.facts
  (** [facts s] is what [s] knows of the conditions. *)

  val refine : t -> bool Wire.Private.Types.expr list -> t
  (** [refine s conditions] is [s] once [conditions] passed. *)

  val range : t -> int Wire.Private.Types.expr -> int * int
  (** [range s e] bounds the values [e] takes in [s]. *)

  val wide : t -> int Wire.Private.Types.expr -> bool
  (** [wide s e] is {!Wire_gen.Plan.past_native} in [s]. *)

  val nonnegative : t -> int Wire.Private.Types.expr -> bool
  (** [nonnegative s e] is [true] when [e] is known not to be negative. *)

  val forget : P.t -> t -> string list -> t
  (** [forget plan s vars] is [s] where [vars] take any value of their range in
      [plan] again, and no fact holds. *)
end

val slots : P.t -> P.output list -> P.output list
(** [slots plan outputs] is the outputs among [outputs] a walk of [plan] holds
    in mutable locals, nested past {!Wire_gen.Plan.slot_depth}. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Unsupported} with the formatted reason. *)

val refuse : codec:string -> string -> 'a
(** [refuse ~codec reason] raises [Invalid_argument]: [Wire_rust] cannot
    specialise the codec [codec], for [reason]. *)

val ident : string -> string
(** [ident name] is {!Wire.Private.Names.rust_ident}. *)

val member_name : V.member -> string
(** [member_name m] is the name of the accessor of [m]. *)

val record_of_id : V.t -> int -> V.record
(** [record_of_id all id] is the record of the codec [id] among [all]. Raises
    [Not_found] when none is. *)

val rust_string : string -> string
(** [rust_string s] is the Rust string literal of [s]. Raises {!Unsupported}
    when [s] is not UTF-8. *)

val doc_string : string -> string
(** [doc_string s] is [s] on one line, its bytes escaped, for a comment. *)

(** {1 Expressions} *)

val int_lit : int -> string
(** [int_lit n] is the [i64] literal of [n]. *)

val expr : Scope.t -> 'a Wire.Private.Types.expr -> string
(** [expr scope e] is [e] over the plan's variables, each an [i64]: an integer
    as an [i64], a condition as a [bool], compared on [u64] where [scope]
    decides an operand can leave the native int. Raises {!Unsupported} for an
    expression Rust cannot spell. *)

val size_expr : Scope.t -> int Wire.Private.Types.expr -> string
(** [size_expr scope e] is the size [e] as an [i64]: one that can leave the
    native int is computed on [u64] and saturated by [sat] at the largest [i64],
    past any buffer. *)

val act_syntax : Scope.t -> Wire_ocaml.Legacy_planner.syntax
(** [act_syntax scope] writes an action's parts in Rust, over [i64]s, as {!expr}
    does in [scope]. *)

val shift_prelude : string
(** [shift_prelude] defines [lsl] and [lsr], OCaml's shifts, which {!expr} calls
    where Rust's shifts do not agree with them. *)

(** {1 Types and loads} *)

val endian_suffix : Wire.Private.Types.endian -> string
(** [endian_suffix e] is ["be"] or ["le"]. *)

val base_endian : Wire.Private.Types.bitfield_base -> Wire.Private.Types.endian
(** [base_endian b] is the byte order of the word [b]. *)

val base_type : Wire.Private.Types.bitfield_base -> string
(** [base_type b] is the Rust type of the word [b]. *)

val bits_type : int -> string
(** [bits_type width] is the narrowest unsigned Rust type of [width] bits. *)

val type_bits : int -> int
(** [type_bits width] is the bits of {!bits_type}[ width]. *)

val store_type : Wire.Private.Layout.store -> string
(** [store_type s] is the Rust type of a field stored as [s]. *)

val store_zero : Wire.Private.Layout.store -> string
(** [store_zero s] is the value of a field stored as [s] that is absent. *)

val field_zero : P.field -> string
(** [field_zero f] is the value of [f] where it is absent: its default, or 0. *)

val load : string -> int -> int -> Wire.Private.Types.endian -> string -> string
(** [load b k bytes endian ty] loads the [ty] of [bytes] bytes at [k] of the
    array [b]. *)

val mask : int -> string
(** [mask width] is the mask of the [width] low bits. *)

val read_at : string -> int -> Wire.Private.Layout.store -> string
(** [read_at b k s] is the value of a field stored as [s] whose bytes start at
    [k] of the array [b], in its Rust type. *)

val bits_at : string -> int -> Wire.Private.Layout.store -> string
(** [bits_at b k s] is the value of a scalar stored as [s] whose bytes start at
    [k] of the array [b], as the [i64] the walks hold: the bits of a float, and
    of a field of 64 bits. *)

(** {1 Inputs}

    An input parameter is an argument of the root's functions after [off] in the
    carrier of its type, an [i64] in the module's own functions, and a field of
    its view. *)

val inputs : P.t -> P.field list
(** [inputs plan] is the input parameters of [plan]. *)

val input_args : P.t -> string
(** [input_args plan] is [", v"] for each input, as the module's functions pass
    them. *)

val input_params : P.t -> string
(** [input_params plan] is [", v: i64"], as they take them. *)

val input_public : P.t -> string
(** [input_public plan] is [", name: ty"], as the root's public functions take
    them. *)

val input_convert : P.t -> string
(** [input_convert plan] is the lines that make each argument of {!input_public}
    an [i64]. *)

val input_names : P.t -> string
(** [input_names plan] is [", v as ty"], as the root's public functions pass
    them on once {!input_convert} made them [i64]s. *)

val input_self : P.t -> string
(** [input_self plan] is [", self.v"], as a view passes them. *)

val replace_all : sub:string -> by:string -> string -> string
(** [replace_all ~sub ~by s] is [s] with each [sub] replaced by [by]. *)

val pp_lines : string list Fmt.t
(** [pp_lines] prints each string on a line. *)

(** {1 The walk} *)

val output_type : P.output -> string
(** [output_type o] is the Rust type of the output [o]. *)

val output_value : P.output -> string
(** [output_value o] is the variable of [o] as its Rust type. *)

val body :
  depth:int ->
  P.t ->
  P.output list ->
  frame:string ->
  finish:(string -> string list) ->
  string * bool
(** [body ~depth plan outputs ~frame ~finish] is the walk of [plan] over the
    slice [frame], indented [depth] levels, binding [outputs], and whether it
    binds a slot. The walk returns [None] where the record is bad and runs the
    lines [finish rest] where it is good, [rest] the slice of [frame] after the
    record. Raises {!Unsupported} as {!expr} does. *)
