(** Representation of a record codec.

    The validation scratch ([slots]) and the functions that fill it from the
    buffer, the evaluation context, how a field is located ([field_access]), the
    state of a record under construction ([record]) and of a sealed codec ([t]),
    and the compilation of constraints and actions onto the scratch. Internal to
    {!Codec}. *)

type slots = { ints : int array; int64s : int64 array }
(** Per-decode validation scratch: one int slot and one int64 slot per field,
    action-local variable and parameter. *)

type runtime = Types.eval_ctx
(** The evaluation context an operation threads through its readers. *)

val clear_slots : ?int64s:bool -> slots -> int -> unit
(** [clear_slots ?int64s s n] zeroes the first [n] slots of [s]; their [int64]
    half only when [int64s], which defaults to [true]. *)

val domain_local_slots : int -> unit -> slots
(** [domain_local_slots n ()] is this domain's scratch of [n] slots. *)

val at_of : int -> int -> int
(** [at_of base field_off] is the absolute offset of a field, or [base] when
    [field_off] is the dynamic sentinel [-1]. *)

val field_constraint : field_idx:int -> at:int -> slots -> Error.t
(** [field_constraint ~field_idx ~at arr] is the field constraint error at [at]
    carrying the value in slot [field_idx]. *)

val raise_field_constraint : field_idx:int -> at:int -> slots -> 'a
(** [raise_field_constraint ~field_idx ~at arr] stops at
    {!field_constraint}[ ~field_idx ~at arr]. *)

val build_populate :
  'a Types.typ ->
  int ->
  (runtime -> Input_end.t -> bytes -> int -> 'a) ->
  slots ->
  runtime ->
  Input_end.t ->
  bytes ->
  int ->
  unit
(** [build_populate t idx reader arr runtime input_end buf base] stores the
    value [reader] reads at [base] into slot [idx] of [arr], or runs [reader]
    for its checks when [t] has no int slot. *)

val no_runtime : Types.eval_ctx
(** The context with no parameter bindings. *)

val offset_add : int -> int -> int
(** [offset_add a b] is [a + b], saturated at [max_int] and [min_int]. A
    saturated offset lies outside any buffer, so every bounds check rejects it.
*)

val fallback_runtime : Types.eval_ctx
(** The context of the general passes a record without parameters falls back on
    when its layout walk has not accepted it. It binds no parameter, and a
    sub-codec checked with it goes straight to its own general passes. *)

val is_fallback : Types.eval_ctx -> bool
(** [is_fallback ctx] is [true] when [ctx] is {!fallback_runtime}. *)

val extent_fallback_runtime : Types.eval_ctx
(** The context of the general extent a record without parameters falls back on
    when its extent walk has failed. It binds no parameter, and a sub-codec
    measured with it goes straight to its own general extent. *)

val is_extent_fallback : Types.eval_ctx -> bool
(** [is_extent_fallback ctx] is [true] when [ctx] is {!extent_fallback_runtime}.
*)

val unbound_param : string -> 'a
(** [unbound_param name] raises [Invalid_argument] naming the parameter [name],
    which a context does not hold. *)

val param_slot : (string, int) Hashtbl.t -> string -> int
(** [param_slot slots name] is the slot [slots] gives the parameter [name].
    Raises [Invalid_argument] naming [name] when [slots] has none: the table of
    a sealed codec holds every parameter its expressions read. *)

val slots_ctx : (string -> int) -> slots -> Types.eval_ctx
(** [slots_ctx slot arr] is the context whose parameter [name] is the slot
    [slot name] of [arr], at full width in its {!field-int64s}. *)

val validation_runtime : (string, int) Hashtbl.t -> slots -> Types.eval_ctx
(** [validation_runtime param_slots arr] is the context a check pass over the
    scratch [arr] runs field checks in: its parameters are the slots
    [param_slots] names, and {!no_runtime} when there are none. *)

val runtime : ?env:Types.param_env -> unit -> Types.eval_ctx
(** [runtime ?env ()] resolves parameters through [env], or is {!no_runtime}. A
    parameter [env] does not hold raises [Invalid_argument]. *)

(** Where a field's bytes are, relative to the record's base. *)
type field_access =
  | Fixed of int
  | Bitfield of {
      base : Types.bitfield_base;
      byte_off : int;
      shift : int;
      width : int;
    }
  | Dynamic of (runtime -> Input_end.t -> bytes -> int -> int)
  | Variable of {
      off : int;
      size_fn : runtime -> Input_end.t -> bytes -> int -> int;
    }
  | Variable_dynamic of {
      off_fn : runtime -> Input_end.t -> bytes -> int -> int;
      size_fn : runtime -> Input_end.t -> bytes -> int -> int;
    }

val access_at : field_access -> runtime -> Input_end.t -> bytes -> int -> int
(** [access_at a runtime input_end buf base] is the absolute offset of the field
    [a] locates in the record at [base]. *)

val relocate :
  (runtime -> Input_end.t -> bytes -> int -> int) ->
  runtime ->
  Input_end.t ->
  bytes ->
  int ->
  Types.parse_error ->
  'a
(** [relocate at runtime input_end buf base e] raises [e] at the offset
    [at runtime input_end buf base]. *)

val immediate_access_off : field_access -> int
(** [immediate_access_off a] is the static offset of [a]; [0] for a dynamic one.
*)

type ('a, 'r) field = {
  id : int;
  name : string;
  typ : 'a Types.typ;
  constraint_ : bool Types.expr option;
  action : Types.action option;
  doc : string option;
  get : 'r -> 'a;
}
(** A field bound to a record projection. *)

val struct_field : ('a, 'r) field -> Types.field
(** [struct_field f] projects [f] to a struct field, with the refinement of its
    type folded into the constraint. *)

val struct' : string -> Types.field list -> Types.struct_
(** [struct'] is {!Types.struct_}. *)

(** Typed field readers in field order. *)
type (_, _) readers =
  | Nil : ('f, 'f) readers
  | Snoc :
      ('full, 'a -> 'rest) readers * 'a field_read
      -> ('full, 'rest) readers

and _ field_read =
  | Data : 'a scalar -> 'a field_read
  | Mapped : 'w scalar * ('w -> 'a) -> 'a field_read
  | Span : int * int -> string field_read
  | Fn : (runtime -> Input_end.t -> bytes -> int -> 'a) -> 'a field_read

and _ scalar =
  | Byte : int -> UInt8.t scalar
  | U16le : int -> UInt16.t scalar
  | U16be : int -> UInt16.t scalar
  | U32le : int -> UInt32.t scalar
  | U32be : int -> UInt32.t scalar
  | Sbyte : int -> SInt8.t scalar
  | I16le : int -> SInt16.t scalar
  | I16be : int -> SInt16.t scalar
  | I32le : int -> SInt32.t scalar
  | I32be : int -> SInt32.t scalar
  | Bits8 : { off : int; shift : int; mask : int } -> int scalar
  | Bits16le : { off : int; shift : int; mask : int } -> int scalar
  | Bits16be : { off : int; shift : int; mask : int } -> int scalar

type bf_codec_state = {
  base : Types.bitfield_base;
  bit_order : Types.bit_order;
  base_off : int;
  bits_used : int;
  total_bits : int;
}
(** The base word currently being packed with bitfields. *)

(** Where the next field starts: a constant until a variable-size field, then
    computed from the buffer. *)
type next_off =
  | Static of int
  | Dynamic of (runtime -> Input_end.t -> bytes -> int -> int)

type field_reader =
  string option * (runtime -> Input_end.t -> bytes -> int -> int)
(** An int reader for a field declared earlier, under its name. A shadowed field
    has no name: it keeps its place, and no reference reaches it. *)

val compile_expr :
  sizeof_this:int ref ->
  field_reader list ->
  int Types.expr ->
  runtime ->
  Input_end.t ->
  bytes ->
  int ->
  int
(** [compile_expr ~sizeof_this env e runtime input_end buf base] evaluates [e]
    for the record at [base], resolving field references through [env] and
    [Sizeof_this] to the value [sizeof_this] holds when [e] runs: the record's
    fixed prefix, which 3D's [sizeof (this)] is. *)

type typed_reader =
  string
  * Types.packed_typ
  * (Expr_compiler.wide * (runtime -> Input_end.t -> bytes -> int -> int64))
    option
(** A field declared earlier, under its name: its type, and its full-width
    reader when its type is {!wide_kind}. *)

val extend_typed :
  string ->
  'a Types.typ ->
  (runtime -> Input_end.t -> bytes -> int -> 'a) ->
  typed_reader list ->
  typed_reader list
(** [extend_typed name typ reader prev] is [prev] with the field [name] of
    [typ], decoded by [reader], read at full width when {!wide_kind} says it is,
    and any earlier field [name] hidden. *)

val compile_bool_expr :
  sizeof_this:int ref ->
  ?wide:typed_reader list ->
  field_reader list ->
  bool Types.expr ->
  runtime ->
  Input_end.t ->
  bytes ->
  int ->
  bool
(** [compile_bool_expr] is {!compile_expr} for a condition. A field of [wide] is
    read at full width, and an expression {!Types.wide_expr} finds over the
    types of [wide] is evaluated on 64 bits. *)

type idx = string -> int option
(** Slot index of a field or action-local name, [None] for a name the scope does
    not hold. *)

type compile_ctx = {
  idx : idx;
  unbound : string -> int;
  sizeof_this : int ref;
  field_pos : int;
  param_slots : (string, int) Hashtbl.t;
  slot_typs : (int, Types.packed_typ) Hashtbl.t;
}
(** What compiling an expression onto the scratch resolves names against. *)

val mk_ctx :
  sizeof_this:int ref ->
  ?field_pos:int ->
  param_slots:(string, int) Hashtbl.t ->
  slot_typs:(int, Types.packed_typ) Hashtbl.t ->
  unbound:(string -> int) ->
  idx ->
  compile_ctx
(** [mk_ctx ~sizeof_this ~param_slots ~slot_typs ~unbound idx] is a compile
    context whose [Sizeof_this] is the value [sizeof_this] holds, the record's
    fixed prefix, and which refuses with [unbound] a name [idx] does not hold.
*)

val params_wide : Param.packed list -> bool array
(** [params_wide handles] is, for each parameter, whether a native int cannot
    hold all its values, so that it keeps its 64 bits in an {!field-int64s}
    slot. *)

val seed_params :
  slots ->
  Types.eval_ctx ->
  wide:bool array ->
  int ->
  int ->
  Param.packed list ->
  unit
(** [seed_params arr ctx ~wide base i handles] binds each parameter of
    [handles], the [i]th on, to its value in [ctx], at slot [base + i]. *)

val writeback_params :
  slots ->
  Types.eval_ctx ->
  wide:bool array ->
  int ->
  int ->
  Param.packed list ->
  unit
(** [writeback_params arr ctx ~wide base i handles] writes each output of
    [handles], the [i]th on, back to [ctx] from slot [base + i]. *)

val wide_kind : 'a Types.typ -> Expr_compiler.wide option
(** [wide_kind typ] is how a field of [typ] reads at full width when a native
    int cannot hold all its values on this platform, [None] when it can. *)

val note_typ : (int, Types.packed_typ) Hashtbl.t -> int -> 'a Types.typ -> unit
(** [note_typ slot_typs slot typ] records in [slot_typs] that the field at
    [slot] has type [typ]: it reads at full width when {!wide_kind} says it
    does. *)

(** A comparison operator. *)
type cmp = Eq | Ne | Lt | Le | Gt | Ge

val compile_bool_arr : compile_ctx -> bool Types.expr -> slots -> bool
(** [compile_bool_arr cc e arr] evaluates [e] over the populated scratch [arr].
*)

val eval_arr_at : at:int -> ('a -> 'b) -> 'a -> 'b
(** [eval_arr_at ~at f arr] is [f arr] with a parse error relocated to [at]. *)

type compiled_action = slots -> runtime -> Input_end.t -> bytes -> int -> unit
(** A field action compiled onto the scratch, run on the buffer and the base of
    its record. *)

val compile_action :
  compile_ctx ->
  access:field_access ->
  Types.action option ->
  compiled_action option
(** [compile_action cc ~access a] compiles [a], the action of the field at
    [access]; a failed [return] or an [abort] raises an action constraint error.
*)

(** One step of the check pass: a scalar read into its slot, a condition over
    the slots, a range test of a scalar, or a general validator. *)
type step =
  | Slot : { slot : int; scalar : 'a scalar } -> step
  | Check : {
      name : string;
      slot : int;
      voff : int;
      cond : slots -> bool;
    }
      -> step
  | Range : {
      name : string;
      slot : int;
      scalar : 'a scalar;
      voff : int;
      set : (int * int) array;
      fail : runtime -> Input_end.t -> bytes -> int -> unit;
      store : bool;
    }
      -> step
  | Full of (slots -> runtime -> Input_end.t -> bytes -> int -> unit)
  | Covered of (slots -> runtime -> Input_end.t -> bytes -> int -> unit)
  | Laid of (slots -> runtime -> Input_end.t -> bytes -> int -> unit)
      (** A gated field or a sub-codec, which a layout pass measures and checks
          whole: the general validator, run unless that pass has accepted. *)

(** How the encoder writes a field it has a descriptor for: the field's value,
    put at the descriptor's offset with no bounds check of its own. *)
type 'r put =
  | Put : { get : 'r -> 'a; scalar : 'a scalar } -> 'r put
  | Blit : { get : 'r -> string; at : int; len : int } -> 'r put
  | Bits32 : { get : 'r -> int; at : int; shift : int; mask : int } -> 'r put
      (** A bitfield of a big-endian 32-bit word, which no scalar reads, or-ed
          into the word at [at]. *)

(** How a field adds to the record's extent, for the layout pass: a fixed width,
    a byte span whose size the data decides, the rest of the buffer, a field
    gated by a condition, a sub-codec in a region of a given size ([at_most]
    when it may end before the region does), or a sub-codec measuring itself. A
    sub-codec is given by its size and its validate on a measured end. *)
type layout =
  | Lfix of int
  | Lspan of int Types.expr
  | Lrest
  | Lopt of bool Types.expr * layout
  | Lregion of { size : int Types.expr; at_most : bool; sub : sub }
  | Lsub of sub

and sub = {
  size_of : runtime -> Input_end.t -> bytes -> int -> int;
  validate_sized : runtime -> Input_end.t -> bytes -> int -> int -> unit;
  check_end : Input_end.t -> bytes -> int -> int;
}

(** A scalar of any type. *)
type packed_scalar = Ps : 'a scalar -> packed_scalar

val prefix_wide : (string * packed_scalar) list -> int Types.expr -> bool
(** [prefix_wide prefix e] is {!Types.wide_expr} over the fields [prefix] reads:
    whether [e] is evaluated on 64 bits. *)

(** How the walk reads a field: in place at a fixed offset of the record, inside
    the frame the walk has checked, or as the cursor moves over it. *)
type _ walk_read =
  | Scalar : 'a scalar -> 'a walk_read
  | String : int * int -> string walk_read
      (** A byte array of the given offset and length. *)
  | Slice : int * int -> Bytesrw.Bytes.Slice.t walk_read
      (** A byte slice of the given offset and length. *)
  | Walk : 'a Types.walk -> 'a walk_read
      (** A field the cursor moves over, read or only checked. *)

(** The walk's readers in field order, as {!readers}. *)
type (_, _) walk_readers =
  | WNil : ('f, 'f) walk_readers
  | WSnoc :
      ('full, 'a -> 'rest) walk_readers * 'a walk_read
      -> ('full, 'rest) walk_readers

(** A check the walk makes before it reads: a field at a fixed offset within a
    set of intervals, or a condition on such fields, compiled for the record's
    frame of [size] bytes. *)
type walk_check =
  | Within of packed_scalar * (int * int) array
  | Holds of (size:int -> (Types.cursor -> bool) * (bytes -> int -> bool))

(** How the cursor goes past a field once the record's checks have passed: it
    stays at a field of fixed offset, moves by the bytes a span or a region
    takes with no test of their bounds, or walks a sub-codec that measures
    itself. *)
type walk_move =
  | Stays
  | Moves of (bytes -> int -> int)
  | Walks of (bytes -> int -> int -> Input_end.t -> int)

type walk_place = {
  pname : string;
  pskip : (bytes -> int -> int -> Input_end.t -> int) option;
      (** The checks of a field the cursor walks. *)
  pmove : walk_move;  (** How the cursor goes past it. *)
  pgate : (bytes -> int -> bool) option;
      (** The gate of an optional field, of the buffer and the record's offset.
      *)
}
(** A field of a walk. *)

type ('full, 'f) walk = {
  wreaders : ('full, 'f) walk_readers;
  wchecks_rev : walk_check list;
  wstart : int option;
  wgates : (bool Types.expr * int) list;
  wplaces_rev : walk_place list;
}
(** The walk of a record under construction: its readers, its checks, last
    first, and where the first field the cursor moves over starts in the record,
    once there is one. *)

(** A record under construction: the fields added so far. *)
type ('f, 'r) record =
  | Record : {
      name : string;
      make : 'full;
      readers : ('full, 'f) readers;
      checked_readers : ('full, 'f) readers;
      writers_rev : ('r -> runtime -> bytes -> int -> int -> int) list;
      puts_rev : 'r put list option;
      layout_rev : layout list option;
      walk : ('full, 'f) walk option;
      prefix : (string * packed_scalar) list;
      size_of_value_rev : (Types.eval_ctx -> 'r -> int) list;
      value_ints_rev : (string * ('r -> int option)) list;
      min_wire_size : int;
      next_off : next_off;
      fixed_prefix : int ref;
      used_slots : (int, unit) Hashtbl.t;
      validators_rev : (int * step) list;
      checkers_rev :
        (int * (slots -> runtime -> Input_end.t -> bytes -> int -> unit)) list;
      faults_rev :
        (string list
        * (slots -> runtime -> Input_end.t -> bytes -> int -> unit))
        list;
      field_actions_rev : (string * compiled_action) list;
      n_fields : int;
      n_array_slots : int;
      r_bf : bf_codec_state option;
      field_access_rev : (string * (int * field_access)) list;
      where : bool Types.expr option;
      doc : string option;
      field_readers : field_reader list;
      typed_readers : typed_reader list;
      param_slots : (string, int) Hashtbl.t;
      slot_typs : (int, Types.packed_typ) Hashtbl.t;
    }
      -> ('f, 'r) record

(** The wire size of a record: constant, or computed from the buffer. *)
type wire_size_info =
  | Fixed of int
  | Variable of {
      min_size : int;
      compute : runtime -> Input_end.t -> bytes -> int -> int;
    }

val id_counter : int Atomic.t
(** Source of codec identities. *)

(** A fused interval test, for a pass made of nothing else. *)
type interval =
  | Interval : {
      scalar : 'a scalar;
      set : (int * int) array;
      fail : runtime -> Input_end.t -> bytes -> int -> unit;
      name : string;
      voff : int;
    }
      -> interval

type pass =
  | No_checks
  | Intervals of {
      flat : int array;
      tables : string array;
      intervals : interval array;
      words : (bytes -> int -> bool) option;
          (** The tests as reads of the record's words, when they can be. *)
    }
  | Word of {
      q : int;
      l : int;
      r : int;
      m : int;
      lo : int;
      hi : int;
      intervals : interval array;
    }
      (** A single interval test on a big-endian field or bitfield, read from
          the record's 8-byte word at [q] and run inline
          ({!Codec_intervals.within}). *)
  | Steps of {
      steps : step array;
      where : (slots -> bool) option;
      faults : runtime -> Input_end.t -> bytes -> int -> unit;
          (** The record's checks in the order 3D runs them, the where clause
              with the last field it reads: what names the error when a step
              fails and the record has a where clause. *)
      scratch : (unit -> slots) option;
      clear : slots -> unit;
    }

type 'r compiled = {
  size_of_value : Types.eval_ctx -> 'r -> int;
  field_access : (string * (int * field_access)) list;
  field_readers : field_reader list;
  fixed_prefix : int ref;
  field_actions : (string * compiled_action) list;
  decode : runtime -> Input_end.t -> bytes -> int -> 'r;
  read : runtime -> Input_end.t -> bytes -> int -> 'r;
  plain_decode : (bytes -> int -> 'r) option;
  walk : 'r Types.walk option;
  places : (string * (bytes -> int -> int)) list;
      (** Where the walk finds each field it walks or gates: the offset of the
          field in the record at the cursor's [wbase], or [-1] when it is
          absent. *)
  prefix : (string * packed_scalar) list;
      (** The fields at a fixed offset whose scalar the walk's sizes read
          ({!Codec_walk.size}). *)
  encode : 'r -> runtime -> bytes -> int -> int;
  wire_size : wire_size_info;
  validate : ?env:Types.param_env -> bytes -> int -> unit;
  plain_validate : bytes -> int -> unit;
  plain_encode : ('r -> bytes -> int -> unit) option;
  fixed_frame : int;
  plain_pass : pass;
  faults : runtime -> Input_end.t -> bytes -> int -> unit;
  validate_ctx : runtime -> Input_end.t -> bytes -> int -> unit;
  validate_sized : runtime -> Input_end.t -> bytes -> int -> int -> unit;
  check_end : Input_end.t -> bytes -> int -> int;
  validate_arr : slots -> runtime -> Input_end.t -> bytes -> int -> unit;
  clear_scratch : slots -> unit;
  populate : slots -> runtime -> Input_end.t -> bytes -> int -> unit;
  n_array_slots : int;
  has_checks : bool;
  decode_scratch : unit -> slots;
  param_base : int;
  param_slot : string -> int;
  paths : string list;
}
(** What {!Codec_seal.seal} builds from a field list; built on first use. *)

type param_use =
  | Stable  (** No expression reads an output parameter. *)
  | Settled
      (** Every field that assigns an output parameter comes before every field
          that reads one. *)
  | Unsettled  (** A field reads an output parameter a later action assigns. *)

type 'r t = {
  id : int;
  name : string;
  struct_fields : Types.field list;
  n_params : int;
  param_handles : Param.packed list;
  param_use : param_use;
  where : bool Types.expr option;
  doc : string option;
  compiled : 'r compiled option Atomic.t;
  compile : string -> 'r compiled;
  components : 'r components option;
  zero : unit -> 'r;
}
(** A sealed codec. *)

and 'r components = {
  find : 'a. ('a, 'r) field -> (bytes -> int -> ('a, Error.t) result) option;
}
(** The readers of the fields of a codec whose bytes another module reads: a
    field's reader, or [None] for a field not of the codec. *)

type _ Types.codec_ref +=
  | Codec_ref : 'r t -> 'r Types.codec_ref
        (** The codec of a sub-codec field. *)

val pp : Format.formatter -> 'r t -> unit
(** [pp ppf c] prints the name of [c]. *)

val record_start :
  ?where:bool Types.expr -> ?doc:string -> string -> 'a -> ('a, 'b) record
(** [record_start name make] is the empty record for constructor [make]. *)

val ( $ ) : 'a Field.t -> ('b -> 'a) -> ('a, 'b) field
(** [f $ proj] binds [f] to the record projection [proj]. *)

val field_read :
  min_wire_size:int ->
  field_access ->
  'a Types.typ ->
  (runtime -> Input_end.t -> bytes -> int -> 'a) ->
  plain:bool ->
  'a field_read
(** [field_read ~min_wire_size access typ reader ~plain] is how the decoder
    reads a field: as data when it is a bare scalar at a fixed offset or packed
    in an 8- or 16-bit word, through [reader] otherwise. *)

val read_field : 'a field_read -> runtime -> Input_end.t -> bytes -> int -> 'a
(** [read_field r runtime input_end buf base] is the value [r] reads from the
    record at [base]. A {!constructor-Data} read skips the bounds check: the
    caller has checked the record's span. *)

val flip : cmp -> cmp
(** [flip c] is the comparison that holds of [(y, x)] when [c] holds of
    [(x, y)]. *)

val slot_scalar : 'a scalar -> bool
(** [slot_scalar s] is [true] when an [int] holds every value of [s] exactly, so
    its validation slot can stand for it. *)

val read_slot : 'a scalar -> bytes -> int -> int
(** [read_slot s buf base] is the integer the scalar [s] holds in the record at
    [base], read with no bounds check. *)

val int_scalar : 'a scalar -> bool
(** [int_scalar s] is [true] when an [int] holds every value of [s] exactly, so
    a write converts it with no loss. *)

val write_scalar : 'a scalar -> bytes -> int -> 'a -> unit
(** [write_scalar s buf base v] writes [v] as the scalar [s] of the record at
    [base], with no bounds check. A bitfield is or-ed into its word, which the
    encoder has zeroed first. *)

val write_bits32 :
  bytes -> int -> at:int -> shift:int -> mask:int -> int -> unit
(** [write_bits32 buf base ~at ~shift ~mask v] or-s [v] into the big-endian
    32-bit word at [base + at], with no bounds check, which the encoder has
    zeroed first, and raises [Invalid_argument] when [v] does not fit [mask]. *)

val field_scalar :
  min_wire_size:int -> field_access -> 'a Types.typ -> 'a scalar option
(** [field_scalar ~min_wire_size access typ] is the scalar a field of type [typ]
    at [access] is, when it is a bare scalar at a fixed offset inside the first
    [min_size] bytes or packed in an 8- or 16-bit word. *)

val typ_put :
  min_wire_size:int ->
  field_access ->
  'a Types.typ ->
  ('r -> 'a) ->
  'r put option
(** [typ_put ~min_wire_size access typ get] is how the encoder puts a field of
    type [typ] at [access] from [get]: as the scalar {!field_scalar} reads, or
    as a bitfield of a big-endian 32-bit word inside the first [min_wire_size]
    bytes, under refinements, enums and total maps, a map's encode applied to
    [get]'s value. [None] for any other field, and for a scalar an [int] does
    not hold exactly. *)

val alloc_slots : int -> slots
(** [alloc_slots n] is a fresh scratch of [n] zeroed slots. *)

val bits_too_wide : mask:int -> int -> unit
(** [bits_too_wide ~mask v] raises [Invalid_argument] when [v] does not fit the
    bitfield of mask [mask]. *)

val checked_runtime : Types.eval_ctx
(** [checked_runtime] is the context of a read after the check pass, without
    parameters: a sub-codec read through it builds its record and leaves the
    checks to the pass that ran them. *)

val clear_ints : slots -> int -> unit
(** [clear_ints s n] zeroes the first [n] integer slots of [s], and leaves its
    [int64] half alone. *)

val walk_skip :
  'a walk_read -> (bytes -> int -> int -> Input_end.t -> int) option
(** [walk_skip r] is how the walk skips the field [r] reads: a sub-record's own
    skip, else [None]. *)

val walk_start : int option -> before:next_off -> after:next_off -> int option
(** [walk_start s ~before ~after] is where the walk's dynamic part starts once a
    field moves the next offset from [before] to [after]. *)
