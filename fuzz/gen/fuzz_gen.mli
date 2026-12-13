(** Fuzz generators that mirror Wire's surface.

    Each [t] pairs a codec with four Alcobar streams: values with the bytes that
    decode to them, arbitrary bytes, bytes at the boundary of each constraint
    the codec checks, and well-typed values that break one of those constraints,
    which encode must refuse. {!Codec.v} composes gens into a record gen as
    {!Wire.Codec.v} composes typs, and a record gen is itself a [t]. *)

type 'a t
(** A fuzz generator paired with the codec it tests. *)

val corpus_generation_mode : unit -> bool
(** [corpus_generation_mode ()] is [true] when Alcobar is generating an AFL seed
    corpus. *)

val file_input_mode : unit -> bool
(** [file_input_mode ()] is [true] when the executable is processing one
    AFL-provided file input. *)

val afl_mode : unit -> bool
(** [afl_mode ()] is [true] when the executable is generating an AFL seed corpus
    or processing one AFL input. A fuzzer picks its AFL suite on it, so the
    seeds come from the tests AFL runs. *)

val failf : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [failf fmt] is {!Alcobar.failf}, which on an AFL file input also prints the
    failure, since Alcobar's AFL runner raises without printing it. *)

val test_cases : ?check_view:bool -> string -> 'a t -> Alcobar.test_case list
(** [test_cases label g] batches [g]'s four streams into one case: positives
    check round-trip, size and validation, random and adversarial bytes check
    crash-safety, hostile values check encode safety, and every stream is also
    checked field by field, at an offset, for framing, for read purity and
    against the codec with its fast paths off. [check_view] (defaults to [true])
    adds the {!Wire.View.check} properties. *)

val afl_cases : ?max_len:int -> string -> Alcobar.test_case list
(** [afl_cases label] checks decode and [View.check] crash-safety of a registry
    codec picked per AFL input, its payload cut to [max_len] bytes. *)

val afl_env_cases : ?max_len:int -> string -> Alcobar.test_case list
(** [afl_env_cases label] is {!afl_cases} restricted to registry codecs that
    bind a {!Wire.Param.env}. *)

val nested_cases : string -> int -> Alcobar.test_case list
(** [nested_cases label depth] runs the checks of {!test_cases} over an
    arbitrary nested codec per sample, composed up to [depth] levels. *)

val check_agrees_cases : string -> int -> Alcobar.test_case list
(** [check_agrees_cases label depth] requires {!Wire.View.check} to answer
    [Error] exactly when {!Wire.Codec.decode} returns [Error], with the same
    error, over an arbitrary nested codec per sample. *)

val reject_cases : string -> 'a t -> Alcobar.test_case list
(** [reject_cases label g] requires decode to reject every random and
    adversarial input, for a codec that always fails. *)

val invariant_cases : string -> Alcobar.test_case list
(** [invariant_cases label] asserts registry labels are unique, the registry
    mirrors the Wire API families, the composition leaves include the weird and
    adversarial terms, the sampler is reproducible, unique and well spread, the
    per-field accessor properties reach most of the registry, and some codec
    selects each fast path {!Wire.Codec} has. *)

val semantic_invariant_cases : string -> Alcobar.test_case list
(** [semantic_invariant_cases label] checks high-level API invariants over exact
    adversarial examples: decode and {!Wire.View.check} must agree, and a signed
    length is refused when the codec is built. *)

val construction_guard_cases : string -> Alcobar.test_case list
(** [construction_guard_cases label] asserts invalid DSL constructions are
    rejected at construction time, which a fuzzer over valid codecs cannot
    reach. *)

val api_cases : string -> Alcobar.test_case list
(** [api_cases label] exercises views read and written in place, slice
    navigation, batch bitfield extraction, custom sequence maps, struct
    validators, metadata helpers and Everparse / Raw projection helpers.
    File-writing helpers run once per process. *)

val view_check_cases : string -> 'a t -> Alcobar.test_case list
(** [view_check_cases label g] requires {!Wire.View.check} to pass positives and
    not to crash on random and adversarial inputs. *)

(** A gen with its value type hidden, for uniform iteration over {!registry}. *)
type packed = Pack : 'a t -> packed

val equal : 'a t -> 'a -> 'a -> bool
(** [equal g a b] is [g]'s own value equality. *)

val codec : 'a t -> 'a Wire.Codec.t
(** [codec g] is the codec [g] generates for. *)

(** One addressable field of a record gen, its type packed away. *)
type 'r field =
  | Field : {
      name : string;  (** The field's name. *)
      field : ('a, 'r) Wire.Codec.field;  (** The field. *)
      proj : 'r -> 'a;  (** Its value in a record. *)
    }
      -> 'r field

val fields : 'a t -> 'a Wire.Codec.t * 'a field list
(** [fields g] is a codec of [g]'s layout and its addressable fields: [g]'s own
    codec and fields for a record, the one-field record [v] over [g]'s type
    otherwise. *)

val sample : seed:int -> count:int -> (string * packed) list
(** [sample ~seed ~count] is a deterministic Boltzmann sample of [count]
    fixed-size codecs, records of geometric arity and homogeneous arrays nested
    as a tree, each renamed to a unique struct name. The leaves oversample the
    weird and adversarial shapes, where bugs cluster. The same [seed] gives the
    same set, so a code generator and its consumer agree on the shapes. *)

val flat_records : seed:int -> count:int -> (string * packed) list
(** [flat_records ~seed ~count] is the codecs of [sample ~seed ~count] whose
    shape is a record of leaves, in sample order. They are rare in a sample, and
    they are the shape a field-by-field code generator handles whole. *)

val binds_env : packed -> bool
(** [binds_env p] is [true] when [p]'s codec references a [Param.input] or a
    [Param.output], and so needs a [Param.env]. *)

val registry : (string * packed) list
(** [registry] is the curated gens, one per combinator family, each with a
    unique struct name. Every suite drives off it. *)

val bytes_any : bytes Alcobar.gen
(** [bytes_any] generates arbitrary byte strings. *)

val truncate_bytes : max_len:int -> bytes -> bytes
(** [truncate_bytes ~max_len bs] caps [bs] at [max_len] bytes. *)

type afl_input = { selector : int; mode : int; payload : bytes }
(** Parsed AFL file input. {!field-selector} chooses the schema/target,
    {!field-mode} chooses a target-specific contract branch, and
    {!field-payload} is the protocol data. *)

val afl_payload : bytes -> bytes
(** [afl_payload bs] strips the two-byte control header from [bs]. *)

val parse_afl_input : ?max_len:int -> bytes -> afl_input
(** [parse_afl_input bs] parses the control header and truncates the payload to
    [max_len] bytes. *)

val afl_contract_cases :
  ?max_len:int ->
  string ->
  (string * 'a) list ->
  check:(string -> 'a -> afl_input -> unit) ->
  Alcobar.test_case list
(** [afl_contract_cases label items ~check] selects one of [items] per input and
    hands it to [check] with the parsed input. *)

val everparse_cases : string -> 'a t -> Alcobar.test_case list
(** [everparse_cases label g] projects [g]'s codec to a 3D schema and
    pretty-prints it once, asserting neither raises. *)

val everparse_nested_cases : string -> int -> Alcobar.test_case list
(** [everparse_nested_cases label depth] is {!everparse_cases} over a freshly
    generated nested composition per sample (cf. {!nested_cases}). *)

val afl_everparse_cases : ?max_len:int -> string -> Alcobar.test_case list
(** [afl_everparse_cases label] projects one registry codec picked per AFL
    input. *)

val afl_everparse_excluded : string list
(** [afl_everparse_excluded] names the registry codecs left out of the EverParse
    sweep because their projection is rejected at construction. *)

val entry_point_cases : string -> Alcobar.test_case list
(** [entry_point_cases label] round-trips the alternate entry points
    ([Codec.to_string], [Codec.to_bytes], a codec embedded as a field,
    [View.check]) over a {!registry} gen picked per sample, and requires the
    embedded decoder to agree with {!Wire.Codec.decode} on random and
    adversarial bytes. Skips codecs that bind a [Param.env]. *)

val sized_cases : string -> Alcobar.test_case list
(** [sized_cases group] round-trips a length/data codec whose data span is sized
    by a cross-field reference, for several length-source field types, and one
    whose data is a region ({!Wire.nested}, {!Wire.nested_at_most},
    {!Wire.zeroterm_at_most}) sized by the length field. *)

val span_fault_cases : string -> Alcobar.test_case list
(** [span_fault_cases label] requires a check refusing a field after a
    variable-size one to report the field's offset, for each kind of check. *)

(** {1 Scalar leaves} *)

val uint8 : Wire.UInt8.t t
(** [uint8] generates for {!Wire.uint8}. *)

val uint16 : Wire.UInt16.t t
(** [uint16] generates for {!Wire.uint16}. *)

val uint16be : Wire.UInt16.t t
(** [uint16be] generates for {!Wire.uint16be}. *)

val uint32 : Wire.UInt32.t t
(** [uint32] generates for {!Wire.uint32}. *)

val uint32be : Wire.UInt32.t t
(** [uint32be] generates for {!Wire.uint32be}. *)

val uint64 : Wire.UInt64.t t
(** [uint64] generates for {!Wire.uint64}. *)

val uint64be : Wire.UInt64.t t
(** [uint64be] generates for {!Wire.uint64be}. *)

val int8 : Wire.SInt8.t t
(** [int8] generates for {!Wire.int8}. *)

val int16 : Wire.SInt16.t t
(** [int16] generates for {!Wire.int16}. *)

val int16be : Wire.SInt16.t t
(** [int16be] generates for {!Wire.int16be}. *)

val int32 : Wire.SInt32.t t
(** [int32] generates for {!Wire.int32}. *)

val int32be : Wire.SInt32.t t
(** [int32be] generates for {!Wire.int32be}. *)

val int64 : int64 t
(** [int64] generates for {!Wire.int64}. *)

val int64be : int64 t
(** [int64be] generates for {!Wire.int64be}. *)

val float32 : float t
(** [float32] generates for {!Wire.float32}. *)

val float32be : float t
(** [float32be] generates for {!Wire.float32be}. *)

val float64 : float t
(** [float64] generates for {!Wire.float64}. *)

val float64be : float t
(** [float64be] generates for {!Wire.float64be}. *)

val empty : unit t
(** [empty] generates for {!Wire.empty}. *)

(** {1 Bytes} *)

val byte_array : int -> string t
(** [byte_array n] generates for [Wire.byte_array ~size:(Wire.int n)]. *)

val byte_slice : int -> Bytesrw.Bytes.Slice.t t
(** [byte_slice n] generates for [Wire.byte_slice ~size:(Wire.int n)]. *)

val bits : ?bit_order:Wire.bit_order -> width:int -> Wire.bitfield -> int t
(** [bits ?bit_order ~width base] generates for
    [Wire.bits ?bit_order ~width base]. *)

val bit : int t -> bool t
(** [bit inner] generates for [Wire.bit inner.typ]. *)

val uint_var : endian:Wire.endian -> int -> Optint.Int63.t t
(** [uint_var ~endian size] generates for [Wire.uint ~endian size]. *)

val optional : ?name:string -> ?present:bool -> 'a t -> 'a option t
(** [optional ~present inner] generates for a [Field.optional]-wrapped record
    with a static [~present] gate. [name] is the record's name, ["_opt"] by
    default; two different records embedded in one codec need two names. *)

val optional_or : ?name:string -> ?present:bool -> default:'a -> 'a t -> 'a t
(** [optional_or ~present ~default inner] generates for a
    [Field.optional_or]-wrapped record with a static [~present] gate. [name] is
    as for {!optional}, ["_opt_or"] by default. *)

val repeat : ?name:string -> bytes:int -> 'a t -> 'a list t
(** [repeat ~bytes inner] generates for a [Field.repeat] whose byte-budget is
    the value of a uint16 length-prefix field. *)

val codec_wrap :
  'a Wire.Codec.t ->
  value_gen:'a Alcobar.gen ->
  equal:('a -> 'a -> bool) ->
  'a t
(** [codec_wrap c ~value_gen ~equal] wraps a hand-built codec as a gen. Random
    and adversarial streams default to arbitrary bytes. *)

val nested_at_most : int -> 'a t -> 'a t
(** [nested_at_most n inner] generates for
    [Wire.nested_at_most ~size:(Wire.int n) inner.typ]. *)

val byte_array_where :
  int -> per_byte:(int Wire.expr -> bool Wire.expr) -> string t
(** [byte_array_where n ~per_byte] generates for
    [Wire.byte_array_where ~size:(Wire.int n) ~per_byte]. Positives are
    printable ASCII; adversarials are random bytes. *)

val all_bytes : string t
(** [all_bytes] generates for {!Wire.all_bytes}. *)

val all_zeros : string t
(** [all_zeros] generates for {!Wire.all_zeros}. *)

val zeroterm : string t
(** [zeroterm] generates for {!Wire.zeroterm}. Positives are NUL-free strings;
    the adversarial stream includes unterminated runs. *)

val zeroterm_at_most : int -> string t
(** [zeroterm_at_most n] generates for
    [Wire.zeroterm_at_most ~size:(Wire.int n)]. Positives are NUL-free strings
    capped at [n - 1] bytes so the terminator fits the region. *)

(** {1 Wrappers} *)

val nested : int -> 'a t -> 'a t
(** [nested n inner] generates for [Wire.nested ~size:(Wire.int n) inner.typ].
*)

val map : decode:('a -> 'b) -> encode:('b -> 'a) -> 'a t -> 'b t
(** [map ~decode ~encode inner] generates for
    [Wire.map ~decode ~encode inner.typ]. *)

val variants : string -> (string * 'a) list -> 'a t
(** [variants name cases] generates for [Wire.variants name cases Wire.uint8].
*)

val array : int -> 'a t -> 'a list t
(** [array n inner] generates for [Wire.array ~len:(Wire.int n) inner.typ].
    Positives are a fixed-length list of [inner.positive] samples. *)

val enum : string -> (string * int) list -> Wire.UInt8.t t
(** [enum name cases] generates for [Wire.enum name cases Wire.uint8]. *)

val enum_u16be : Wire.UInt16.t t
(** [enum_u16be] generates for [Wire.enum ... Wire.uint16be]. *)

val enum_open : Wire.UInt8.t t
(** [enum_open] generates for [Wire.enum_open ... Wire.uint8], accepting
    unlisted values as positives. *)

val enum_open_u16be : Wire.UInt16.t t
(** [enum_open_u16be] generates for [Wire.enum_open ... Wire.uint16be]. *)

val variants_u16be : [ `High | `One | `Zero ] t
(** [variants_u16be] generates for [Wire.variants ... Wire.uint16be]. *)

val bounded_u8 : min:int -> max:int -> Wire.UInt8.t t
(** [bounded_u8 ~min ~max] generates for a single-field record whose
    [Wire.uint8] field carries a [~where] [min <= v <= max]. Adversarials are
    bytes at each boundary on both sides of the range. *)

val lookup : 'a list -> int t -> 'a t
(** [lookup table inner] generates for [Wire.lookup table inner.typ]. *)

val array_seq : int -> 'a t -> 'a list t
(** [array_seq n inner] generates for
    [Wire.array_seq Wire.Private.Types.seq_list ~len:(Wire.int n) inner.typ]. *)

val repeat_seq : ?name:string -> bytes:int -> 'a t -> 'a list t
(** [repeat_seq ~bytes inner] generates for
    [Field.repeat_seq ~seq:Wire.Private.Types.seq_list ~size:(...)]. *)

val field_anon : (Wire.UInt8.t * Wire.UInt8.t) t
(** [field_anon] is a record of two {!Wire.uint8} fields. *)

val field_constraint : (Wire.UInt8.t * Wire.UInt8.t) t
(** [field_constraint] exercises [Wire.Field.v ~where] with a constraint
    referencing a previous field. *)

val field_sum : (Wire.UInt8.t * Wire.UInt8.t) t
(** [field_sum] exercises [Wire.Field.v ~where] with a constraint over the field
    and a previous one. *)

val self_int64 : Wire.UInt64.t t
(** [self_int64] exercises [Wire.Field.v ~where] over a 64-bit field read with
    [Wire.Field.int64]. *)

val param_input : Wire.UInt8.t t
(** [param_input] is a codec referencing [Wire.Param.input] in its [~where];
    tests bind the env. *)

val action : Wire.UInt8.t t
(** [action] is a codec with [Wire.Field.v ~action:...] exercising the
    {!Wire.Action} surface ([on_success], [var], [assign], [if_],
    [return_bool]). *)

val action_abort : Wire.UInt8.t t
(** [action_abort] is a codec whose field's [~action] is {!Wire.Action.abort}:
    every decode is rejected. Use {!reject_cases}. *)

val action_on_act : Wire.UInt8.t t
(** [action_on_act] mirrors {!action} using [Action.on_act]. *)

val nan_float64 : float t
(** [nan_float64] is a single-float codec with [~where:is_nan]; positives are
    NaN bit patterns, non-NaN bytes are rejected. *)

val optional_dynamic : (Wire.UInt8.t * Wire.UInt16.t option) t
(** [optional_dynamic] is a codec with
    [Field.optional ~present:(ref gate <> 0)]; the payload is present or absent
    depending on the gate byte. *)

val optional_or_dynamic : (Wire.UInt8.t * Wire.UInt16.t) t
(** [optional_or_dynamic] is the {!val-optional_or} equivalent of
    {!optional_dynamic}, using a fixed default value when absent. *)

val finite_float64 : float t
(** [finite_float64] is a single-float codec with [~where:is_finite];
    adversarials produce NaN and infinity bit patterns. *)

val expr_ops : (Wire.UInt8.t * Wire.UInt8.t) t
(** [expr_ops] is a codec whose [~where] uses every integer [Wire.Expr] operator
    3D projects (arithmetic, bitwise, comparison, logical, [to_uint*] casts). *)

val rest_bytes : (Wire.UInt8.t * string) t
(** [rest_bytes] is a codec whose final field is [Wire.rest_bytes] sized from a
    bound [Wire.Param.input]. *)

val sizeof : (Wire.UInt8.t * Wire.UInt8.t) t
(** [sizeof] is a two-uint8 codec whose second field's [~where] references
    [Wire.sizeof_this] and [Wire.sizeof]. *)

val codec_where : (Wire.UInt8.t * Wire.UInt8.t) t
(** [codec_where] generates for a two-{!val-uint8} record whose second field
    carries [~where:(a < b)]. Positives satisfy the predicate, adversarials sit
    at the equality boundary so the constraint fires. *)

(** {1 Casetype} *)

type 'a case
(** A single branch of a {!casetype_u8}. *)

val case :
  index:int -> 'w t -> inject:('w -> 'a) -> project:('a -> 'w option) -> 'a case
(** [case ~index inner ~inject ~project] is a tagged case decoded when the
    discriminator equals [~index]. *)

val default_case :
  tag:int ->
  'w t ->
  inject:(int -> 'w -> 'a) ->
  project:('a -> (int * 'w) option) ->
  'a case
(** [default_case ~tag inner ~inject ~project] is the fallback case used when no
    tagged case matches: [inject] takes the tag it caught, and the encoder
    writes the tag [project] answers, as {!Wire.default}'s. Positives carry the
    tag [tag]. *)

val casetype_u8 : string -> 'a case list -> 'a t
(** [casetype_u8 name cases] generates for
    [Wire.casetype name Wire.uint8 cases]. Positives pick a case uniformly, emit
    its tag byte, and append the inner case's positive bytes. *)

val casetype_u16be_default :
  [ `A of Wire.UInt8.t | `Other of Wire.UInt16.t * Wire.UInt16.t ] t
(** [casetype_u16be_default] generates for [Wire.casetype] over a uint16be
    discriminator and a [Wire.default] branch that preserves the matched tag. *)

(** {1 Record composition} *)

module Codec : sig
  type ('a, 'r) field

  val ( $ ) : 'a t -> ('r -> 'a) -> ('a, 'r) field
  (** [g $ getter] binds gen [g] to record projection [getter]. *)

  type ('f, 'r) fields =
    | [] : ('r, 'r) fields
    | ( :: ) : ('a, 'r) field * ('f, 'r) fields -> ('a -> 'f, 'r) fields

  val v : string -> ?equal:('r -> 'r -> bool) -> 'f -> ('f, 'r) fields -> 'r t
  (** [v name builder fields] composes leaves into a record gen whose codec is
      the flat [Wire.Codec.v name builder typs] you'd write by hand. *)
end
