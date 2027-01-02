(** The Wire DSL: the GADTs of types, expressions, structs and declarations,
    their constructors and the parse errors. *)

(** Byte order. *)
type endian = Little | Big

val equal_endian : endian -> endian -> bool
(** [equal_endian a b] is [true] when [a] and [b] are the same byte order. *)

type eval_ctx
(** The type for the parameter bindings of expression evaluation. The buffer is
    an argument of its own, so that {!unbound_eval_ctx} is a constant and a
    parameter-free encode or decode allocates no context. *)

val unbound_eval_ctx : eval_ctx
(** The context with no parameter bindings. Internal use. *)

val eval_ctx :
  ?set_param:(string -> int -> unit) ->
  ?param64:(string -> int64) ->
  ?set_param64:(string -> int64 -> unit) ->
  (string -> int) ->
  eval_ctx
(** A context with explicit parameter lookup. [param64] and [set_param64] read
    and write the 64 bits of a parameter whose type a native int cannot hold.
    Internal use. *)

val checked_eval_ctx : eval_ctx -> eval_ctx
(** [checked_eval_ctx ctx] is [ctx] for reading bytes a check pass has already
    accepted: a sub-codec read through it builds its record without checking it
    again. Allocates nothing for a context without bindings. Internal use. *)

val is_checked : eval_ctx -> bool
(** [is_checked ctx] is [true] on a context made by {!checked_eval_ctx}.
    Internal use. *)

val rechecked_eval_ctx : eval_ctx -> eval_ctx
(** [rechecked_eval_ctx ctx] is [ctx] for a write whose caller checks the whole
    record after it: a sub-codec written through it skips its own check, which
    the caller's makes. Allocates nothing for a context without bindings.
    Internal use. *)

val is_rechecked : eval_ctx -> bool
(** [is_rechecked ctx] is [true] on a context made by {!rechecked_eval_ctx}.
    Internal use. *)

val eval_param : eval_ctx -> string -> int
(** Look up a parameter, returning 0 in an unbound context. Internal use. *)

val eval_set_param : eval_ctx -> string -> int -> unit
(** Update a bound output parameter, if the context accepts writes. Internal
    use. *)

val eval_param64 : eval_ctx -> string -> int64
(** {!eval_param} for a parameter whose type a native int cannot hold: its 64
    bits. Internal use. *)

val eval_set_param64 : eval_ctx -> string -> int64 -> unit
(** {!eval_set_param} for a parameter whose type a native int cannot hold.
    Internal use. *)

type cursor = {
  wbuf : bytes;
  mutable wbase : int;  (** Where the record being walked starts. *)
  mutable wpos : int;
      (** Where the next variable-size field starts; once a record is walked,
          where it ends. *)
  mutable wend : Input_end.t;  (** Where the bytes handed to the walk stop. *)
  mutable wgates : int;
      (** The answers of the gates the record being walked has evaluated, one
          bit each. *)
}
(** The state of a walk, the one-pass decode of a record without parameters:
    each field is checked and read once, in order, and a sub-codec hands back
    its value and its end together. Internal use. *)

type _ codec_ref = ..
(** The codec a sub-codec field holds, which the codec module extends. Internal
    use. *)

type _ der = ..
(** A DER component, which the ASN.1 module extends. Internal use. *)

type _ cbor = ..
(** A member of a CBOR map or array record, which the CBOR module extends.
    Internal use. *)

type 'r walk = {
  wvalue : cursor -> 'r;
      (** The record at the cursor's {!field-wpos}, within its {!field-wend}:
          its value, with the cursor moved to its end. *)
  wskip : bytes -> int -> int -> Input_end.t -> int;
      (** [wskip buf base pos stop] is the same walk making only its checks,
          with no cursor: of the field at [pos] of the record at [base], or of
          the record at [pos], within the bytes of [buf] before [stop]. It
          builds no value and answers where {!field-wvalue} leaves the cursor.
      *)
  wnames : cursor -> 'r;
      (** {!field-wvalue} with each field it moves over naming the errors under
          it, as the check pass names them: the walk that finds the error of a
          record {!field-wvalue} refused. *)
}
(** A record's walk in its three modes, all from one plan. Internal use. *)

exception Unwalked
(** Raised by a walk that does not accept the record without naming its error:
    the {!field-wnames} walk then names it, or, when it raises this too, the
    general decode gives the answer and the error. Internal use. *)

(** Which predicate a {!Constraint_failed} came from. *)
type predicate = Error.predicate = Where | Field | Action | Per_byte

type consumption = [ `Prefix | `All ]
(** How a bytes-backed decoder treats input after one value. [`Prefix] accepts a
    leading value and leaves any remaining bytes uninterpreted; [`All] requires
    that value to consume the rest of the supplied input. *)

(** See {!Wire_runtime.Error.kind}. *)
type error_kind = Error.kind =
  | Unexpected_eof of { expected : int; got : int }
  | Trailing_bytes of int
  | Invalid_enum of { value : int; valid : int list }
  | Invalid_tag of int64
  | Missing_terminator
  | Non_zero_padding
  | Value_out_of_range of { value : int64 }
  | Zero_divisor
  | Constraint_failed of { which : predicate; value : int64 option }
  | Encoding_rule of string

type parse_error = Error.t = {
  at : int;
  field : string list;
  kind : error_kind;
}
(** See {!Wire_runtime.Error.t}. *)

val check_consumption : consumption -> consumed:int -> available:int -> unit
(** Enforce a bytes-backed decoder's consumption mode. Stops at the parse error
    carrying {!constructor-Trailing_bytes} at [consumed] when [`All] leaves
    bytes before [available]. Internal to decoder entry points. *)

(** The type for the end of a base word the first declared bitfield occupies:
    its most significant bit, or bit 0. The 3D projection declares a bit group
    in reverse when its order is not EverParse's for the base, which keeps the
    same bytes. *)
type bit_order = Msb_first | Lsb_first

val equal_bit_order : bit_order -> bit_order -> bool
(** [equal_bit_order a b] is [true] when [a] and [b] are the same bit order. *)

(** {1 Sequence builders} *)

(** The type for the accumulators an {!constructor-Array} or
    {!constructor-Repeat} builds its container ['seq] with. *)
type ('elt, 'seq) seq_map =
  | Seq_map : {
      empty : 'b;
      add : 'b -> 'elt -> 'b;
      finish : 'b -> 'seq;
      iter : ('elt -> unit) -> 'seq -> unit;
    }
      -> ('elt, 'seq) seq_map

val seq_list : ('a, 'a list) seq_map
(** Default builder: accumulate into a list. *)

val exact_array_elements : ('a, 'seq) seq_map -> expected:int -> 'seq -> 'a list
(** [exact_array_elements m ~expected v] is the elements of [v], after checking
    that there are [expected] of them. *)

val exact_repeat_elements :
  ('a, 'seq) seq_map ->
  expected:int ->
  size_of:('a -> int) ->
  'seq ->
  ('a * int) list
(** [exact_repeat_elements m ~expected ~size_of v] is each element of [v] with
    its size, after checking that the sizes add up to [expected]. *)

val check_byte_field_size : expected:int -> actual:int -> unit
(** Check a byte-span value against its declared size. A fixed-size byte field
    is exact, so any mismatch raises [Invalid_argument]. Internal helper shared
    by every encoder path. *)

val check_nested_size : at_most:bool -> expected:int -> actual:int -> unit
(** Check an inner value against an exact or at-most nested region. Internal
    helper shared by sizing and encoders. *)

(** {1 Param handles} *)

type param_input
type param_output

(** What a map is, for code generated from it. *)
type _ map_kind =
  | Functions : 'a map_kind
      (** {!map}: functions of the caller's, which no generator reads. *)
  | Bit : bool map_kind
      (** {!bool}: [false] for a wire value of zero, [true] for any other. *)

type ('a, 'k) param_handle = {
  id : int;
  name : string;
  typ : 'a typ;
  packed_typ : packed_typ;
  mutable_ : bool;
}

and packed_typ = Pack_typ : 'a typ -> packed_typ

(** {1 Expressions}

    Typed expression language used in constraints, actions and size
    computations. Arithmetic and bitwise operators mirror OCaml conventions. *)

and _ ref_kind = I : int ref_kind | I64 : int64 ref_kind

(** Typed expressions used in constraints, actions, and sizes. *)
and _ expr =
  | Int : int -> int expr
  | Int64 : int64 -> int64 expr
  | Bool : bool -> bool expr
  | Ref : 'a ref_kind * string -> 'a expr
  | Param_ref : ('a, 'k) param_handle -> int expr
  | Sizeof : 'a typ -> int expr
  | Sizeof_this : int expr
  | Field_pos : int expr
  | Add : int expr * int expr -> int expr
  | Sub : int expr * int expr -> int expr
  | Mul : int expr * int expr -> int expr
  | Div : int expr * int expr -> int expr
  | Mod : int expr * int expr -> int expr
  | Land : int expr * int expr -> int expr
  | Lor : int expr * int expr -> int expr
  | Lxor : int expr * int expr -> int expr
  | Lnot : int expr -> int expr
  | Lsl : int expr * int expr -> int expr
  | Lsr : int expr * int expr -> int expr
  | Land64 : int64 expr * int64 expr -> int64 expr
      (** AND of two [int64], for masking a 64-bit field that {!Land} would
          truncate to the native int. *)
  | Lsr64 : int64 expr * int expr -> int64 expr
      (** Logical shift right of an [int64], for the high bits of a 64-bit field
          that {!Lsr} loses on a narrow-int target. *)
  | Eq : 'a expr * 'a expr -> bool expr
  | Ne : 'a expr * 'a expr -> bool expr
  | Lt : 'a expr * 'a expr -> bool expr
  | Le : 'a expr * 'a expr -> bool expr
  | Gt : 'a expr * 'a expr -> bool expr
  | Ge : 'a expr * 'a expr -> bool expr
  | And : bool expr * bool expr -> bool expr
  | Or : bool expr * bool expr -> bool expr
  | Not : bool expr -> bool expr
  | Cast : [ `U8 | `U16 | `U32 | `U64 ] * int expr -> int expr
  | If_then_else : bool expr * int expr * int expr -> int expr
  | Previous : int expr * int expr -> int expr
      (** [Previous (first, e)] is [e] over the record before, [first] for the
          first record: only a {!Reduce} expression reads it. *)
  | Accumulator : int -> int expr
      (** [Accumulator i] is the running value of the {!Reduce.fold} numbered
          [i]: only the step of that fold reads it. *)

(** {1 Types} *)

(** Base storage for bitfield extractions. *)
and bitfield_base = U8 | U16 of endian | U32 of endian

and _ typ =
  | Uint8 : UInt8.t typ
      (** 8-bit unsigned. Carried by {!UInt8.t}, whose range is the field's: a
          number the byte cannot hold is refused where it is built. *)
  | Uint16 : endian -> UInt16.t typ
      (** 16-bit unsigned. Carried by {!UInt16.t}, whose range is the field's: a
          number two bytes cannot hold is refused where it is built. *)
  | Uint32 : endian -> UInt32.t typ  (** 32-bit unsigned. *)
  | Uint64 : endian -> UInt64.t typ
      (** 64-bit unsigned. Carried by {!UInt64.t}, which orders as an unsigned
          number; [int64] would rank the largest value below 1. *)
  | Int8 : SInt8.t typ
      (** 8-bit signed. Carried by {!SInt8.t}, whose range is the field's: a
          number the byte cannot hold is refused where it is built. *)
  | Int16 : endian -> SInt16.t typ
      (** 16-bit signed. Carried by {!SInt16.t}, whose range is the field's: a
          number two bytes cannot hold is refused where it is built. *)
  | Int32 : endian -> SInt32.t typ
      (** 32-bit signed. Carried by {!SInt32.t}, which holds the full range on
          every target; a plain [int] drops the top bits where it is narrower
          than the field. *)
  | Int64 : endian -> int64 typ  (** 64-bit signed. *)
  | Float32 : endian -> float typ
      (** IEEE 754 binary32, widened to OCaml [float]. *)
  | Float64 : endian -> float typ  (** IEEE 754 binary64. *)
  | Uint_var : { size : int expr; endian : endian } -> UInt63.t typ
      (** Variable-width unsigned integer (1-7 bytes). *)
  | Bits : {
      width : int;
      base : bitfield_base;
      bit_order : bit_order;
    }
      -> int typ  (** Bitfield. *)
  | Unit : unit typ  (** Zero-width. *)
  | All_bytes : string typ  (** Remaining bytes as string. *)
  | All_zeros : string typ  (** Remaining bytes, must be zero. *)
  | Zeroterm : string typ  (** NUL-terminated string. *)
  | Zeroterm_at_most : { size : int expr } -> string typ
      (** NUL-terminated string within an [size]-byte region. *)
  | Where : { cond : bool expr; inner : 'a typ } -> 'a typ  (** Guarded. *)
  | Array : {
      len : int expr;
      elem : 'a typ;
      seq : ('a, 'seq) seq_map;
    }
      -> 'seq typ  (** Fixed-count array. *)
  | Byte_array : { size : int expr } -> string typ  (** Byte span as string. *)
  | Byte_array_where : {
      size : int expr;
      elt_var : string;
      cond : bool expr;
      test : (int -> bool) option Atomic.t;
          (** [cond] compiled on first use, by {!Eval.byte_test}. *)
    }
      -> string typ
      (** Byte span with a per-byte refinement: each decoded byte must satisfy
          [cond], where [elt_var] is bound to the byte's value. *)
  | Byte_slice : { size : int expr } -> Bytesrw.Bytes.Slice.t typ
      (** Byte span that aliases mutable decoder input. *)
  | Single_elem : { size : int expr; elem : 'a typ; at_most : bool } -> 'a typ
      (** Single element in a sized region. *)
  | Enum : {
      name : string;
      cases : (string * int) list;
      base : 'a typ;
          (** Any type with an integer view: the case values name integers, and
              {!to_int} reads one out of a decoded [base] value. *)
      closed : bool;
          (** [true]: only the listed values are valid. [false]: open set, the
              names document known values but any value is accepted. *)
    }
      -> 'a typ  (** Named enumeration. *)
  | Casetype : {
      name : string;
      tag : 'k typ;
      cases : ('a, 'k) case_branch list;
    }
      -> 'a typ  (** Tag-dispatched union. *)
  | Union : {
      name : string;
      tag : 'k typ;
          (** The type of the field [on] reads, which the case indices and the
              3D casetype's parameter have. *)
      on : int expr;
      cases : ('a, 'k) case_branch list;
    }
      -> 'a typ  (** Union dispatched on an earlier field; see {!union}. *)
  | Struct : struct_ -> unit typ  (** Nested struct. *)
  | Type_ref : string -> 'a typ  (** Forward reference by name. *)
  | Qualified_ref : { module_ : string; name : string } -> 'a typ
      (** Qualified reference. *)
  | Map : {
      inner : 'w typ;
      decode : 'w -> 'a;
      encode : 'a -> 'w;
      kind : 'a map_kind;  (** What a generator reads of the map. *)
      index_bound : int option;
          (** When [Some n] the raw [inner] value is a valid index only when
              [< n] (set by {!cases}). [decode] enforces it on the OCaml side;
              the 3D projection emits it as a field refinement. *)
      map_id : int;
          (** Distinct for each map: a generated module names the map it calls
              and checks that the codec still holds it. *)
    }
      -> 'a typ  (** Mapped type. *)
  | Apply : { typ : 'a typ; args : packed_expr list } -> 'a typ
      (** Parameterised type application. *)
  | Codec : {
      codec_name : string;
      codec_id : int;  (** The id of the codec, which a rename keeps. *)
      codec_decode : eval_ctx -> Input_end.t -> bytes -> int -> 'r;
      codec_validate : eval_ctx -> Input_end.t -> bytes -> int -> unit;
          (** Everything [codec_decode] checks, none of what it builds. Run at
              every use site of the sub-codec, as the generated C runs the
              nested struct's validator. *)
      codec_validate_sized :
        eval_ctx -> Input_end.t -> bytes -> int -> int -> unit;
          (** [codec_validate] of a record whose end, the last argument, the
              caller has just measured with [codec_size_of] over the same bytes:
              the frame checks that end instead of measuring again. *)
      codec_check_end : Input_end.t -> bytes -> int -> int;
          (** Where the record at the offset ends when its fast checks accept
              it, else [-1], or [-2] when it has no fast checks: an end it gives
              is the one [codec_size_of] measures, and [codec_validate_sized]
              accepts the record with it. A use site with a negative answer runs
              those two, and after [-1] does not try the fast checks of the
              records under it again. *)
      codec_walk : 'r walk option;  (** The codec's walk, if it has one. *)
      codec_encode : 'r -> eval_ctx -> bytes -> int -> int;
          (** Writes the value and is the offset after it. *)
      codec_fixed_size : int option;
      codec_min_size : int;
          (** Bytes the codec occupies whatever its variable-size fields hold,
              hence the extent [codec_size_of] has to read before it can resolve
              a span. *)
      codec_size_of : eval_ctx -> Input_end.t -> bytes -> int -> int;
      codec_size_of_value : eval_ctx -> 'r -> int;
          (** Encoded byte length of a value, computed from the value:
              [codec_size_of] reads the space left in the buffer for a greedy
              tail. *)
      codec_field_readers :
        (string * (eval_ctx -> Input_end.t -> bytes -> int -> int)) list;
      codec_returns_slice : bool;
          (** Whether a decoded value can retain a mutable byte slice. *)
      codec_struct : struct_;
          (** Structural form of the codec, used by the 3D projection. *)
      codec_ref : 'r codec_ref;  (** The codec itself. *)
    }
      -> 'r typ  (** Embedded sub-codec. *)
  | Optional : { present : bool expr; inner : 'a typ } -> 'a option typ
      (** Conditionally present field. *)
  | Optional_or : {
      present : bool expr;
      inner : 'a typ;
      default : 'a;
    }
      -> 'a typ  (** Conditionally present field with default. *)
  | Repeat : {
      size : int expr;
      elem : 'a typ;
      seq : ('a, 'seq) seq_map;
    }
      -> 'seq typ  (** Repeated elements filling a byte budget. *)
  | Der : 'a der -> 'a typ
      (** A component of an ASN.1 SEQUENCE or SET, which only the ASN.1 module
          reads. *)
  | Cbor : 'a cbor -> 'a typ
      (** A member of a CBOR map or array record, which only the CBOR module
          reads. *)

and ('a, 'k) case_branch =
  | Case_branch : {
      cb_tag : 'k option;
          (** [Some t] for the case of tag [t], [None] for the default case,
              which takes any tag no other case claims. *)
      cb_label : case_label;
          (** What the dispatch compares, which labels the case in 3D's switch.
          *)
      cb_inner : 'w typ;
      cb_inject : 'k -> 'w -> 'a;
          (** The case's tag, or for the default case the tag as decoded, and
              the decoded body. *)
      cb_project : 'a -> ('k * 'w) option;
          (** The tag to encode and the body. The default case takes the tag
              from the value, so an unclaimed tag round-trips. *)
    }
      -> ('a, 'k) case_branch

and case_label =
  | Default  (** The default case, which takes any tag no other case claims. *)
  | Label of int
      (** [int_of tag t], the value of the case's tag [t] on the wire. *)
  | Wide of int64
      (** The value on the wire of a case's tag that the native int does not
          hold, as {!val-int_view} hands it to [fail]. *)

(** Existentially packed expression. *)
and packed_expr = Pack_expr : 'a expr -> packed_expr

and struct_ = {
  name : string;
  params : param list;
  where : bool expr option;
  fields : field list;
}
(** Struct declaration. *)

(** A single struct field. *)
and field =
  | Field : {
      field_name : string option;
      field_typ : 'a typ;
      constraint_ : bool expr option;
      action : action option;
      field_doc : string option;
    }
      -> field

and param = { param_name : string; param_typ : packed_typ; mutable_ : bool }
(** Formal parameter. *)

(** Action attached to a field. *)
and action = Success of action_stmt list | Act of action_stmt list

(** Statements available in field actions. *)
and action_stmt =
  | Assign : ('a, param_output) param_handle * int expr -> action_stmt
  | Extern_call of string * string list
      (** [Extern_call (fn, args)] is 3D's [fn(args);]. *)
  | Return of bool expr
  | Abort
  | If of bool expr * action_stmt list * action_stmt list option
  | Var of string * int expr
  | Field_pos_32 of string
      (** [Field_pos_32 v] binds [v] to the position in the input of the field
          the action is on (3D's [var v = field_pos_32;]). *)

type param_env = {
  codec_id : int;
  names : string array;
      (** Parallel to {!field-slots}: the param name at each slot, so a handle
          resolves to its slot by name (per-env, hence per-codec). *)
  slots : int array;
  bound : bool array;
      (** Parallel to {!field-slots}; set by [Param.bind] so consumers can
          detect unbound input params. *)
  wide : bool array;
      (** Parallel to {!field-slots}: the params whose type a native int cannot
          hold on this platform. *)
  wides : int64 array;
      (** Parallel to {!field-slots}: the 64 bits of a {!field-wide} param,
          which its int slot cannot always hold. *)
}

(** {1 Expression Constructors} *)

val int : int -> int expr
(** Integer literal. *)

val true_ : bool expr
(** Boolean true. *)

val false_ : bool expr
(** Boolean false. *)

val ref : string -> int expr
(** Reference a field or parameter by name. *)

val sizeof : 'a typ -> int expr
(** Size of a type in bytes. *)

val sizeof_this : int expr
(** Size of the enclosing struct. *)

val field_pos : int expr
(** Byte offset of the current field. *)

val previous_outside : unit -> 'a
(** [previous_outside ()] raises [Invalid_argument]: an {!Expr.previous} read
    where no reduction runs. *)

val accumulator_outside : unit -> 'a
(** [accumulator_outside ()] raises [Invalid_argument]: the running value of a
    {!Reduce.fold} read outside its step. *)

(** Infix operators for building expressions. *)
module Expr : sig
  (** {2 Arithmetic and bitwise operators} *)

  val int64 : int64 -> int64 expr
  (** 64-bit integer literal. *)

  val ( + ) : int expr -> int expr -> int expr
  (** Addition. *)

  val ( - ) : int expr -> int expr -> int expr
  (** Subtraction. *)

  val ( * ) : int expr -> int expr -> int expr
  (** Multiplication. *)

  val ( / ) : int expr -> int expr -> int expr
  (** Division. *)

  val ( mod ) : int expr -> int expr -> int expr
  (** Modulo. *)

  val ( land ) : int expr -> int expr -> int expr
  (** Bitwise AND. *)

  val land64 : int64 expr -> int64 expr -> int64 expr
  (** Bitwise AND on full-width 64-bit operands, for masking a 64-bit field
      before a comparison. Projects to 3D as [&]. *)

  val lsr64 : int64 expr -> int expr -> int64 expr
  (** Logical shift right on a full-width 64-bit operand; the shift amount must
      be a constant. Projects to 3D as [>>]. *)

  val ( lor ) : int expr -> int expr -> int expr
  (** Bitwise OR. *)

  val ( lxor ) : int expr -> int expr -> int expr
  (** Bitwise XOR. *)

  val lnot : int expr -> int expr
  (** Bitwise NOT. *)

  val ( lsl ) : int expr -> int expr -> int expr
  (** Logical shift left. *)

  val ( lsr ) : int expr -> int expr -> int expr
  (** Logical shift right. *)

  (** {2 Comparison operators} *)

  val ( = ) : 'a expr -> 'a expr -> bool expr
  (** Equality. *)

  val ( <> ) : 'a expr -> 'a expr -> bool expr
  (** Inequality. *)

  val ( < ) : 'a expr -> 'a expr -> bool expr
  (** Strictly less than, on native-integer or 64-bit expressions. *)

  val ( <= ) : 'a expr -> 'a expr -> bool expr
  (** Less than or equal, on native-integer or 64-bit expressions. *)

  val ( > ) : 'a expr -> 'a expr -> bool expr
  (** Strictly greater than, on native-integer or 64-bit expressions. *)

  val ( >= ) : 'a expr -> 'a expr -> bool expr
  (** Greater than or equal, on native-integer or 64-bit expressions. *)

  (** {2 Boolean operators} *)

  val ( && ) : bool expr -> bool expr -> bool expr
  (** Logical AND. *)

  val ( || ) : bool expr -> bool expr -> bool expr
  (** Logical OR. *)

  val not : bool expr -> bool expr
  (** Logical NOT. *)

  val previous : first:int expr -> int expr -> int expr
  (** [previous ~first e] is [e] over the record before the current one, and
      [first] for the first record: the lag of a {!Wire.Reduce} expression.
      [first] reads no field. {!Codec.make}, [Field.make ~where] and the actions
      refuse it, since no backend projects it. *)

  val if_then_else : bool expr -> int expr -> int expr -> int expr
  (** [if_then_else c t e] is [t] when [c] holds, else [e]. Use it for a value
      that depends on another field, e.g. a size where [0] means a maximum:
      [if_then_else Expr.(field = int 0) (int 65536) field]. *)

  (** {2 Integer casts} *)

  val to_uint8 : int expr -> int expr
  (** Cast to 8-bit unsigned. *)

  val to_uint16 : int expr -> int expr
  (** Cast to 16-bit unsigned. *)

  val to_uint32 : int expr -> int expr
  (** Cast to 32-bit unsigned. *)

  val to_uint64 : int expr -> int expr
  (** Cast to 64-bit unsigned. *)
end

val checked_add : int -> int -> int
(** Native-integer addition that raises the parse error with
    {!constructor-Value_out_of_range} on overflow. *)

val checked_sub : int -> int -> int
(** Native-integer subtraction that raises the parse error with
    {!constructor-Value_out_of_range} on overflow. *)

val checked_mul : int -> int -> int
(** Native-integer multiplication that raises the parse error with
    {!constructor-Value_out_of_range} on overflow. *)

val checked_div : int -> int -> int
(** Native-integer division that raises the parse error with
    {!constructor-Zero_divisor} when its divisor is zero. *)

val checked_mod : int -> int -> int
(** Native-integer modulo that raises the parse error with
    {!constructor-Zero_divisor} when its divisor is zero. *)

(** {1 Type Constructors} *)

val uint8 : UInt8.t typ
(** 8-bit unsigned, native endian. *)

val uint16 : UInt16.t typ
(** 16-bit unsigned, little-endian. *)

val uint16be : UInt16.t typ
(** 16-bit unsigned, big-endian. *)

val uint32 : UInt32.t typ
(** 32-bit unsigned, little-endian. *)

val uint32be : UInt32.t typ
(** 32-bit unsigned, big-endian. *)

val uint64 : UInt64.t typ
(** 64-bit unsigned, little-endian. *)

val uint64be : UInt64.t typ
(** 64-bit unsigned, big-endian. *)

val int8 : SInt8.t typ
(** 8-bit signed two's-complement integer. *)

val int16 : SInt16.t typ
(** 16-bit signed, little-endian. *)

val int16be : SInt16.t typ
(** 16-bit signed, big-endian. *)

val int32 : SInt32.t typ
(** [int32] is a 32-bit signed little-endian integer, returned as a {!SInt32.t}.
*)

val int32be : SInt32.t typ
(** [int32be] is a 32-bit signed big-endian integer, returned as a {!SInt32.t}.
*)

val int64 : int64 typ
(** 64-bit signed, little-endian. *)

val int64be : int64 typ
(** 64-bit signed, big-endian. *)

val float32 : float typ
(** [float32] is an IEEE 754 binary32 little-endian, widened to OCaml [float].
*)

val float32be : float typ
(** [float32be] is an IEEE 754 binary32 big-endian, widened to OCaml [float]. *)

val float64 : float typ
(** [float64] is an IEEE 754 binary64 little-endian. *)

val float64be : float typ
(** [float64be] is an IEEE 754 binary64 big-endian. *)

val uint : ?endian:endian -> int -> UInt63.t typ
(** [uint size] is an unsigned integer occupying [size] bytes (1-7). Default
    endian is {!Big}. *)

val uint_var : ?endian:endian -> int expr -> UInt63.t typ
(** [uint_var size] is like {!uint}, with a dynamic size expression for
    parameter-driven widths. *)

val bf_uint8 : bitfield_base
(** 8-bit bitfield base. *)

val bf_uint16 : bitfield_base
(** 16-bit bitfield base, little-endian. *)

val bf_uint16be : bitfield_base
(** 16-bit bitfield base, big-endian. *)

val bf_uint32 : bitfield_base
(** 32-bit bitfield base, little-endian. *)

val bf_uint32be : bitfield_base
(** 32-bit bitfield base, big-endian. *)

val bits : ?bit_order:bit_order -> width:int -> bitfield_base -> int typ
(** [bits ~width base] extracts [width] bits from a bitfield base. The bit order
    defaults to {!Msb_first}. *)

val bitfield_base_bits : bitfield_base -> int
(** [bitfield_base_bits base] is the width of [base] in bits. *)

val equal_bitfield_base : bitfield_base -> bitfield_base -> bool
(** [equal_bitfield_base a b] is [true] when [a] and [b] are the same width and
    byte order. *)

val native_bit_order : bitfield_base -> bit_order
(** [native_bit_order base] is the bit order EverParse packs [base] in:
    {!constructor-Lsb_first} for the little-endian bases,
    {!constructor-Msb_first} for the big-endian ones. *)

val map : ('w -> 'a) -> ('a -> 'w) -> 'w typ -> 'a typ
(** Map a wire type to a different OCaml type. *)

(** {1 Integer views}

    The integer a field reads as, whatever OCaml type carries it, decided here
    once for the codec, {!Eval}, {!Param} and the 3D projection. *)

val int_of : 'a typ -> 'a -> int option
(** [int_of typ v] is the integer 3D reads from the bytes of [v]: a signed field
    of 64 bits reads as its unsigned bit pattern. [None] for a value that does
    not fit the native int (a {!val-uint64} over [max_int], a negative [int64])
    and for a type with no integer view. *)

val int_view : fail:(int64 option -> int) -> 'a typ -> 'a -> int
(** [int_view ~fail typ v] is the integer {!val-int_of} gives, or [fail] of the
    value as an [int64] where it does not fit the native int, [fail None] for a
    type with no integer view. *)

val int_view_signed : 'a typ -> bool
(** [int_view_signed typ] is [true] where the integer {!val-int_view} gives can
    be negative: a signed integer of 8, 16 or 32 bits. An unsigned integer and a
    64-bit one read as unsigned, as 3D reads them. *)

exception Wide_value of int64
(** Raised by {!val-wide_value}. *)

val wide_value : int64 option -> int
(** [wide_value w] is the [fail] of {!val-int_view} that raises
    {!exception-Wide_value} with the value the native int does not hold. Raises
    [Invalid_argument] for a type with no integer view. *)

val unplaced : int
(** [unplaced] is the offset of an error raised where its offset is not known: a
    conversion handed a value alone, a {!constructor-Map}'s [decode], an
    expression over a record's values, an action. No byte of an input has it,
    and the innermost reader that knows where the value lies gives the error its
    offset with {!place}. *)

val raise_unplaced : error_kind -> 'a
(** [raise_unplaced kind] stops at the error [kind] at {!unplaced}. *)

val place : at:int -> parse_error -> 'a
(** [place ~at e] stops at [e], at byte [at] when [e] is {!unplaced}: an error
    already placed keeps its offset. *)

val within : string -> (unit -> 'a) -> 'a
(** [within name f] is [f ()], the error it stops at found under the field
    [name]. *)

val relocate_at : at:int -> (unit -> 'a) -> 'a
(** [relocate_at ~at f] runs [f], and {!place}s at [at] the error it stops at.
*)

val int_view_is_total : 'a typ -> bool
(** [int_view_is_total typ] is [true] when every value of [typ] fits the native
    int, so taking its integer view cannot fail and needs no relocation. *)

val has_int64_slot : 'a typ -> bool
(** [has_int64_slot typ] is [true] when a field of [typ] fills a full-width
    int64 validation slot, which [Field.int64] references read: a 64-bit integer
    or float, alone or under a where, map, enum or optional wrapper. Internal
    use. *)

val to_int : 'a typ -> 'a -> int
(** [to_int typ v] is like {!val-int_of} but returns the [int] itself. A value
    beyond the native int range stops at the parse error
    {!constructor-Value_out_of_range}.

    @raise Invalid_argument if [typ] has no integer view. *)

val of_int : 'a typ -> int -> 'a
(** [of_int typ n] is the value [typ] carries for the integer [n]. Raises
    [Invalid_argument] when [n] is outside what the type's field can hold, or
    when the type has no integer view. *)

val of_int64 : 'a typ -> int64 -> 'a
(** [of_int64 typ n] is the value [typ] carries for the 64-bit pattern [n]: the
    low 32 bits for a 32-bit type, all of them for a 64-bit one. *)

val is_int_representable : 'a typ -> bool
(** [is_int_representable typ] is [true] when {!to_int} and {!of_int} have a
    conversion for [typ]. *)

val reject_non_integer : combinator:string -> 'a typ -> unit
(** [reject_non_integer ~combinator typ] raises [Invalid_argument] naming
    [combinator] unless [typ] {!is_int_representable}. Called at construction,
    so a base a combinator cannot read as an integer fails at the description
    rather than on the first byte decoded. *)

val bool : 'a typ -> bool typ
(** Map an integer-valued type to boolean (0 = false). Raises [Invalid_argument]
    on a base with no integer view. *)

val cases : 'a list -> 'b typ -> 'a typ
(** Map integer values to a list of cases by index. Raises [Invalid_argument] on
    a base with no integer view. *)

val unit : unit typ
(** Zero-width unit type. *)

val all_bytes : string typ
(** Consume all remaining bytes. *)

val all_zeros : string typ
(** Consume remaining bytes, asserting all zero. *)

val zeroterm : string typ
(** [zeroterm] is a NUL-terminated string: bytes up to (but excluding) the first
    [0x00], which is consumed. Projects to 3D's [field[:zeroterm]], the
    EverParse prelude's [cstring]. Encoding a string that contains a [0x00]
    raises [Invalid_argument]. *)

val zeroterm_at_most : size:int expr -> string typ
(** [zeroterm_at_most ~size] is a NUL-terminated string in a [size]-byte region:
    the terminator is within [size] bytes, zero bytes pad the rest, and the
    field consumes [size] bytes. Projects to 3D's
    [field[:zeroterm-byte-size-at-most size]]. *)

val where : bool expr -> 'a typ -> 'a typ
(** Guard a type with a boolean constraint. *)

val byte_array : size:int expr -> string typ
(** Byte span as a string. Encoding a value whose length differs from [size]
    raises [Invalid_argument]. *)

val byte_array_where :
  size:int expr -> per_byte:(int expr -> bool expr) -> string typ
(** [byte_array_where ~size ~per_byte] is a {!byte_array} of [size] bytes each
    satisfying [per_byte], whose argument is the byte's value. Decode stops at
    the first byte that does not; encode raises [Invalid_argument]. *)

val synth_name_of_elt_var : string -> string
(** [synth_name_of_elt_var ev] is the 3D-side synthesised refinement-typedef
    name derived from a {!byte_array_where} element variable. Internal: used by
    the EverParse projection. *)

val byte_slice : size:int expr -> Bytesrw.Bytes.Slice.t typ
(** Byte span backed by the mutable input for bytes-based decoders. String
    decoders copy the span before exposing it as mutable. Encoding a slice whose
    length differs from [size] raises [Invalid_argument]. *)

val optional : bool expr -> 'a typ -> 'a option typ
(** Conditionally present field. *)

val optional_or : bool expr -> default:'a -> 'a typ -> 'a typ
(** Conditionally present field with default when absent. *)

val repeat : size:int expr -> 'a typ -> 'a list typ
(** Repeated elements filling a byte budget. *)

val repeat_seq : ('a, 'seq) seq_map -> size:int expr -> 'a typ -> 'seq typ
(** Repeated elements with custom builder. *)

val nested : size:int expr -> 'a typ -> 'a typ
(** Single element in a sized region (exact fit). *)

val nested_at_most : size:int expr -> 'a typ -> 'a typ
(** Single element in a sized region (may be smaller). *)

val enum : string -> (string * int) list -> 'a typ -> 'a typ
(** Named enumeration over an integer-valued base. Raises [Invalid_argument] on
    a base with no integer view. *)

val enum_open : string -> (string * int) list -> 'a typ -> 'a typ
(** Open enumeration: the named codes are declared in the 3D projection for
    documentation, but any value is accepted (no membership refinement, no
    decode rejection). *)

val variants : string -> (string * 'a) list -> 'b typ -> 'a typ
(** Named variant mapping over an integer-valued base. Raises [Invalid_argument]
    on a base with no integer view. *)

type ('a, 'k) case_def
(** A casetype branch definition. ['k] is the discriminator type. *)

val case :
  ?index:'k ->
  'w typ ->
  inject:('w -> 'a) ->
  project:('a -> 'w option) ->
  ('a, 'k) case_def
(** A branch matching a specific tag value. *)

val default :
  'w typ ->
  inject:('k -> 'w -> 'a) ->
  project:('a -> ('k * 'w) option) ->
  ('a, 'k) case_def
(** [default inner ~inject ~project] is the branch of a casetype for any tag no
    other case claims. [inject] receives the tag with the body, and [project]
    gives the tag to write back, so an unclaimed tag round-trips. *)

val casetype : string -> 'k typ -> ('a, 'k) case_def list -> 'a typ
(** [casetype name tag defs] is a tag-dispatched union. Every case must supply
    an explicit [~index]. The tag selects the case whose index has the tag's
    value on the wire, as 3D's switch does, with no call to a map's decoder.
    Raises [Invalid_argument] when [tag] has no integer view, on which 3D's
    switch cannot dispatch. *)

val union :
  string -> tag:'k typ -> on:int expr -> ('a, 'k) case_def list -> 'a typ
(** [union name ~tag ~on defs] is a casetype whose tag is the integer [on]
    evaluates to, an earlier field of type [tag], rather than its own first
    bytes. It is a field decoration, made through {!Field.union}. Raises
    [Invalid_argument] when [tag] has no integer view, or a case index does not
    fit the native int [on] evaluates to. *)

(** {1 Struct Constructors} *)

val field :
  string ->
  ?constraint_:bool expr ->
  ?action:action ->
  ?doc:string ->
  'a typ ->
  field
(** Declare a named field. [?doc] is rendered as a [/* ... */] comment above the
    field in the 3D projection. *)

val anon_field : 'a typ -> field
(** Declare an anonymous (padding) field. *)

val struct_ : string -> field list -> struct_
(** Construct a struct from fields. *)

val struct_name : struct_ -> string
(** Name of the struct declaration. *)

val field_names : struct_ -> string list
(** Named field names in declaration order. *)

val struct_project : struct_ -> name:string -> keep:field list -> struct_
(** [struct_project s ~name ~keep] keeps only the fields in [keep], making all
    others anonymous. *)

val struct_typ : struct_ -> unit typ
(** Return the struct wrapped as a type. *)

val param : string -> 'a typ -> param
(** Declare an immutable parameter. *)

val mutable_param : string -> 'a typ -> param
(** Declare a mutable parameter. *)

val param_struct :
  string -> param list -> ?where:bool expr -> field list -> struct_
(** Construct a parameterised struct. *)

val apply : 'a typ -> int expr list -> 'a typ
(** Apply arguments to a parameterised type. *)

val type_ref : string -> 'a typ
(** Reference a type by name. *)

val qualified_ref : string -> string -> 'a typ
(** Reference a type by module and name. *)

(** {1 Action Constructors} *)

val on_success : action_stmt list -> action
(** Wrap statements as an on-success action. *)

val on_act : action_stmt list -> action
(** Wrap statements as an on-act action. *)

val assign : ('a, param_output) param_handle -> int expr -> action_stmt
(** Assign to a mutable parameter. *)

val return_bool : bool expr -> action_stmt
(** Return a boolean result. *)

val abort : action_stmt
(** Abort parsing. *)

val action_if :
  bool expr -> action_stmt list -> action_stmt list option -> action_stmt
(** Conditional action. *)

val var : string -> int expr -> action_stmt
(** Declare a local variable. *)

(** {1 Module-level Declarations} *)

type decl =
  | Typedef of {
      entrypoint : bool;
      export : bool;
      output : bool;
      extern_ : bool;
      doc : string option;
      struct_ : struct_;
    }
  | Define of { name : string; value : int }
  | Extern_fn of { name : string; params : param list; ret : packed_typ }
  | Extern_probe of { init : bool; name : string }
  | Enum_decl of {
      name : string;
      cases : (string * int) list;
      base : packed_typ;
    }
  | Casetype_decl of {
      name : string;
      params : param list;
      tag : packed_typ;
      cases : (packed_expr option * packed_typ) list;
    }

val typedef :
  ?entrypoint:bool ->
  ?export:bool ->
  ?output:bool ->
  ?extern_:bool ->
  ?doc:string ->
  struct_ ->
  decl
(** Create a typedef declaration. *)

val define : string -> int -> decl
(** [define name value] creates a [#define] constant. *)

val extern_fn : string -> param list -> 'a typ -> decl
(** Declare an extern function. *)

val extern_probe : ?init:bool -> string -> decl
(** Declare an extern probe. *)

val enum_decl : string -> (string * int) list -> 'a typ -> decl
(** Declare an enum type. *)

type decl_case = packed_expr option * packed_typ
(** A case branch in a casetype declaration. *)

val decl_case : int -> 'a typ -> decl_case
(** A case branch matching a tag value. *)

val decl_default : 'a typ -> decl_case
(** A default case branch. *)

val casetype_decl : string -> param list -> 'a typ -> decl_case list -> decl
(** Declare a casetype. *)

type module_ = { doc : string option; decls : decl list }
(** A 3D module. *)

(** {1:parse-errors Parse Errors}

    The {!predicate}, {!error_kind}, and {!parse_error} types are declared near
    the top of this interface. *)

val raise_parse_error : parse_error -> 'a
(** [raise_parse_error e] stops at the parse error [e], as {!Errors.fail} does.
*)

val is_parse_error : exn -> bool
(** [is_parse_error exn] is [true] iff [exn] is how a parse stopped at an error.
*)

val parse_error_of : exn -> parse_error
(** [parse_error_of exn] is the error a parse stopped at with [exn]. Raises
    [exn] again if it is no such stop. *)

val raise_error : at:int -> error_kind -> 'a
(** Stop at the parse error with an empty field path. *)

val raise_eof : at:int -> expected:int -> got:int -> 'a
(** Stop at the parse error for unexpected end-of-input. *)

val raise_invalid_tag : at:int -> int64 -> 'a
(** Stop at the parse error for a tag or lookup index with no matching case. *)

val map_decode : index_bound:int option -> ('w -> 'a) -> at:int -> 'w -> 'a
(** [map_decode ~index_bound decode ~at v] is [decode v], the error it stops at
    {!place}d at [at], the absolute offset the reader took [v] from. Maps with
    no [index_bound] reject nothing and are called directly. *)

val raise_invalid_enum : at:int -> value:int -> valid:int list -> 'a
(** Stop at the parse error for an enum value outside its named set. *)

val raise_missing_terminator : at:int -> 'a
(** Stop at the parse error for a NUL-terminated string with no terminator. *)

val raise_non_zero_padding : at:int -> 'a
(** Stop at the parse error for a non-zero byte where zero padding is required.
*)

val raise_out_of_range : at:int -> int64 -> 'a
(** Stop at the parse error for an integer beyond the native integer range. *)

val raise_constraint : at:int -> which:predicate -> ?value:int64 -> unit -> 'a
(** Stop at the parse error for a violated predicate [which], optionally
    carrying the offending field's [value]. *)

val is_greedy : 'a typ -> bool
(** Whether a type reads "the rest of the buffer" (a greedy byte span, through
    transparent wrappers). Such a field is only valid as the last field of a
    struct or codec. *)

val ends_greedy : 'a typ -> bool
(** Like {!is_greedy} but through composition: a sub-codec or casetype case
    whose own tail is greedy reads to the end of the buffer just the same. Such
    a type can only be the last thing in the buffer, so nothing may follow it
    and no container may iterate it. *)

val struct_ends_greedy : struct_ -> bool
(** [struct_ends_greedy s] is {!ends_greedy} of [s]'s last field. *)

val nz : 'a typ -> bool
(** [nz t] is [true] iff the parser of [t] always consumes at least one byte
    (EverParse's [nz] parser-kind index). A byte span, a {!val-nested} region,
    an optional and a greedy tail may consume none whatever their size. A struct
    is [nz] iff one of its fields is, a casetype iff its tag or every case body
    is. *)

val struct_nz : struct_ -> bool
(** [struct_nz s] is [true] iff some field of [s] is {!nz}, i.e. the struct's
    parser has a positive minimum size. *)

(** {1 Shared with the 3D projection and sizing} *)

val size_in_ctx :
  ?field:(string -> int option) -> eval_ctx -> int expr -> int option
(** [size_in_ctx ?field ctx e] is the size expression [e] resolved as far as the
    encode-side context allows: a bound input parameter answers, a reference to
    a sibling field answers through [field] (default: never), and a position
    does not. *)

val has_wire_size_expr : 'a typ -> bool
(** [has_wire_size_expr t] is [true] when [t] exposes a wire size the 3D
    projection can turn into a [byte-size] suffix. *)

val elt_var_prefix : string
(** The prefix of every element variable a per-byte refinement binds. *)

val enum_base_is_be : 'a typ -> bool
(** [enum_base_is_be base] is [true] for a big-endian multi-byte base, which
    cannot carry a 3D enum type. *)

val literal_size : combinator:string -> int expr -> int expr
(** [literal_size ~combinator e] is [e], after checking that a literal [e] is a
    byte count: not negative and no more than a buffer can hold. Raises
    [Invalid_argument] naming [combinator] otherwise. *)

val reject_decoration : combinator:string -> 'a typ -> unit
(** [reject_decoration ~combinator t] raises [Invalid_argument] naming
    [combinator] when [t] is a field decoration (an optional or a repeat), which
    cannot be an element. *)

val reject_bitfield_element : combinator:string -> 'a typ -> unit
(** [reject_bitfield_element ~combinator t] raises [Invalid_argument] naming
    [combinator] when [t] is a bitfield, which has no element form. *)

val reject_non_array_element : combinator:string -> 'a typ -> unit
(** [reject_non_array_element ~combinator t] raises [Invalid_argument] naming
    [combinator] unless [t] has a fixed, non-zero size, as an array element
    must. *)
