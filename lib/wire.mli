(** Binary formats described once.

    [wire] works in four steps.

    + {e Describe.} A {!Codec} is the layout of one record: its fields, the
      width of each on the wire and the constraints they satisfy
      ({!Field.make}'s [~where]), bound to an OCaml record type.
    + {e Check.} {!View.val-check} checks the bytes of a record once and answers
      an {!Error.t} or a view.
    + {e Use.} A view reads ({!View.get}) and writes ({!View.set}) single fields
      in place, with no check of its own. {!Codec.decode} and {!Codec.encode}
      copy a whole record instead, and {!View.fold} checks the records of a
      buffer one after the other.
    + {e Generate.} The same codec gives a module in OCaml, OxCaml or Rust
      ([Wire_ocaml], [Wire_rust]) for hot loops, and {!Everparse} projects it to
      a verified C validator.

    Steps 2 and 3 are the {e interpreted} form, [wire] alone: a view is a value
    that holds its buffer, its codec and its offset, and costs an allocation per
    check. The generated form has the same steps: its check answers a view that
    holds its buffer too, and each field is a function named after it.

    Bad bytes are a value: a check or a decoder answers an {!Error.t} for any
    input and never raises, and a read of a view answers a value of the field's
    type for any bytes, those written after the check included. Only a function
    of the program, such as the [decode] of a {!map}, raises on them.
    [Invalid_argument] is a misuse by the program.

    The model is shown on one running example in {{!page-api}the API guide}. *)

(** {1:exprs Expressions}

    Expressions describe sizes, constraints and dependencies between fields.
    They are part of the wire description: a codec evaluates them on the bytes
    it reads, never when it is built. An array length, the size of a byte span
    and a field's constraint are expressions over the fields decoded before. *)

type 'a expr
(** The type for expressions of values ['a]. *)

(** The type for the base words of {!bits}: a byte, a 16-bit or a 32-bit word,
    little-endian or, with the [be] suffix, big-endian. The bits of a base word
    are numbered from 0, the least significant. *)
type bitfield = U8 | U16 | U16be | U32 | U32be

(** The type for the end of a base word the first declared bitfield occupies.
    Bit order is independent of byte order: the EverParse 3D projection reverses
    the declaration order within a base word where needed, so every pairing of
    base word and bit order projects to the same byte layout. *)
type bit_order = Types.bit_order =
  | Msb_first
      (** The first declared field takes the most significant bits of the base
          word, as RFC, CCSDS and IETF bit diagrams draw it. *)
  | Lsb_first
      (** The first declared field takes bit 0 of the base word, as MSVC packs C
          bit-fields. *)

(** The type for the byte order of multi-byte integers. *)
type endian = Types.endian = Little | Big

type 'a typ
(** The type for wire types of values ['a]. *)

type consumption = [ `Prefix | `All ]
(** The type for what a decoder does with the bytes after one value: [`Prefix]
    leaves them, [`All] refuses them. *)

(** The type for building a sequence ['seq] of elements ['elt]: a decoder adds
    each element to the empty accumulator and finishes it, and an encoder
    iterates over the sequence. *)
type ('elt, 'seq) seq_map = ('elt, 'seq) Types.seq_map =
  | Seq_map : {
      empty : 'b;
      add : 'b -> 'elt -> 'b;
      finish : 'b -> 'seq;
      iter : ('elt -> unit) -> 'seq -> unit;
    }
      -> ('elt, 'seq) seq_map

type ('a, 'k) case_def
(** A case of a {!casetype} or a {!Field.union}, made with {!case} or
    {!default}. *)

type param
(** The type for formal parameters of any type, made by {!Param.decl}. *)

module Param : sig
  (** Formal parameters for codecs.

      A parameter lets a codec depend on a value that is not in the buffer. An
      {e input} parameter is supplied by the caller before decoding, for use in
      constraints or size expressions. An {e output} parameter is written by an
      action during decoding; read it back afterwards to extract a computed
      result.

      Both kinds carry a wire type (uint8 ... uint64, bool, enum) so the same
      definition can be projected to EverParse 3D.

      {[
      open Wire

      type bounded = { len : UInt16.t; data : Bytesrw.Bytes.Slice.t }

      let max_len = Param.input "max_len" uint16be
      let out_len = Param.output "out_len" uint16be

      let f_length =
        Field.make "Length"
          ~where:(fun len -> Expr.(Field.ref len <= Param.expr max_len))
          uint16be

      let f_data =
        Field.make "Data"
          ~action:
            (Action.on_success [ Action.assign out_len (Field.ref f_length) ])
          (byte_slice ~size:(Field.ref f_length))

      let codec =
        let open Codec in
        make "Bounded"
          (fun len data -> { len; data })
          [ (f_length $ fun r -> r.len); (f_data $ fun r -> r.data) ]
      ]}

      Do not share an {!env} across concurrent decodes. *)

  type input = Param.input
  (** The type for the kind of input parameters. *)

  type output = Param.output
  (** The type for the kind of output parameters. *)

  type ('a, 'k) t = ('a, 'k) Param.t
  (** The type for parameters of values ['a] and kind ['k]. *)

  val input : string -> 'a typ -> ('a, input) t
  (** [input name typ] declares an input parameter. *)

  val output : string -> 'a typ -> ('a, output) t
  (** [output name typ] declares an output parameter. *)

  val decl : ('a, 'k) t -> param
  (** [decl p] is [p] with its type erased. *)

  val name : ('a, 'k) t -> string
  (** [name p] is the name of [p]. *)

  type env = Param.env
  (** The type for the parameter values of one codec, made by {!Codec.env}:
      {!bind} sets an input and {!get} reads an output. *)

  val bind : ('a, input) t -> 'a -> env -> env
  (** [bind p v env] is [env] with the input [p] bound to [v].

      Raises [Invalid_argument] naming [p] if [env]'s codec does not reference
      [p], if [v] cannot fit the platform's native integer representation used
      by parameter environments, or if [v] is outside the range of [p]'s type,
      such as [16] for a parameter of [bits ~width:4 U8]. *)

  val get : env -> ('a, 'k) t -> 'a
  (** [get env p] is the value of [p] in [env]; for an output, read it after
      decoding.

      Raises [Invalid_argument] naming [p] if [env]'s codec does not reference
      [p]. *)

  val expr : ('a, 'k) t -> int expr
  (** [expr p] is the value of [p] as an expression. *)

  val pp : Format.formatter -> ('a, 'k) t -> unit
  (** [pp ppf p] prints the name of [p] on [ppf]. *)
end

module Action : sig
  (** Small imperative language for side-effects during validation.

      Actions are attached to struct fields and run after each field is
      successfully parsed. They can assign to mutable output parameters,
      conditionally abort validation, or introduce local variables. *)

  type t
  (** The type for action blocks. *)

  type stmt
  (** The type for the statements of an action block. *)

  val on_success : stmt list -> t
  (** [on_success stmts] runs [stmts] after the annotated field validates. *)

  val on_act : stmt list -> t
  (** [on_act stmts] is the block of the 3D [:act] form. *)

  val assign : ('a, Param.output) Param.t -> int expr -> stmt
  (** [assign out e] sets the output parameter [out] to [e]. *)

  val return_bool : bool expr -> stmt
  (** [return_bool e] continues validation when [e] holds and fails it
      otherwise. *)

  val abort : stmt
  (** [abort] fails validation. *)

  val if_ : ?else_:stmt list -> bool expr -> stmt list -> stmt
  (** [if_ ~else_ c t] runs [t] when [c] holds, else [else_] (defaults to [[]]).
  *)

  val var : string -> int expr -> stmt
  (** [var name e] binds the local variable [name] to [e] in an action block. *)

  val pp : Format.formatter -> t -> unit
  (** [pp ppf a] prints the action block [a] on [ppf]. *)
end

val int : int -> int expr
(** [int n] is the constant [n]. *)

val sizeof : 'a typ -> int expr
(** [sizeof t] is the size in bytes of the fixed-size description [t]. Raises
    [Invalid_argument] if the size of [t] is not a constant. *)

val sizeof_this : int expr
(** [sizeof_this] is the size in bytes of the enclosing description's fixed
    prefix: the bytes before its first field whose extent is not statically
    known, or its whole size when every field is fixed.

    It is one constant for the description, wherever it is read, and not the
    number of bytes before the field that reads it: a field after a
    variable-size one adds nothing to it. It projects to 3D's [sizeof(this)],
    which EverParse requires to fold to a constant. A trailing payload is sized
    [Param.expr total - sizeof_this], as {!val-rest_bytes} does. *)

module Expr : sig
  (** Arithmetic, bitwise, and comparison operators on expressions.

      Open this module locally to build constraint and size expressions:
      [Expr.(Field.ref f + int 1)]. The comparisons take native-integer or
      64-bit expressions. *)

  val int64 : int64 -> int64 expr
  (** [int64 n] is the 64-bit constant [n]. *)

  val ( + ) : int expr -> int expr -> int expr
  (** [a + b] is the sum of [a] and [b]. *)

  val ( - ) : int expr -> int expr -> int expr
  (** [a - b] is [b] subtracted from [a]. *)

  val ( * ) : int expr -> int expr -> int expr
  (** [a * b] is the product of [a] and [b]. *)

  val ( / ) : int expr -> int expr -> int expr
  (** [a / b] is the quotient of [a] by [b]. *)

  val ( mod ) : int expr -> int expr -> int expr
  (** [a mod b] is the remainder of [a] by [b]. *)

  val ( land ) : int expr -> int expr -> int expr
  (** [a land b] is the bitwise AND of [a] and [b]. *)

  val land64 : int64 expr -> int64 expr -> int64 expr
  (** [land64 a b] is the bitwise AND of [a] and [b] on 64 bits, to mask a
      64-bit field that {!( land )} would truncate to the native [int]. It
      projects to 3D as [&]. *)

  val lsr64 : int64 expr -> int expr -> int64 expr
  (** [lsr64 a n] is [a] shifted right by the constant [n] bits on 64 bits, to
      isolate the high bits of a 64-bit field, such as a binary64 exponent, that
      {!( lsr )} loses where the native [int] is narrower. It projects to 3D as
      [>>]. *)

  val ( lor ) : int expr -> int expr -> int expr
  (** [a lor b] is the bitwise OR of [a] and [b]. *)

  val ( lxor ) : int expr -> int expr -> int expr
  (** [a lxor b] is the bitwise XOR of [a] and [b]. *)

  val lnot : int expr -> int expr
  (** [lnot e] is the bitwise NOT of [e]. *)

  val ( lsl ) : int expr -> int expr -> int expr
  (** [a lsl n] is [a] shifted left by [n] bits. *)

  val ( lsr ) : int expr -> int expr -> int expr
  (** [a lsr n] is [a] shifted right by [n] bits, logically. *)

  val ( = ) : 'a expr -> 'a expr -> bool expr
  (** [a = b] holds iff [a] and [b] are equal. *)

  val ( <> ) : 'a expr -> 'a expr -> bool expr
  (** [a <> b] holds iff [a] and [b] differ. *)

  val ( < ) : 'a expr -> 'a expr -> bool expr
  (** [a < b] holds iff [a] is less than [b]. *)

  val ( <= ) : 'a expr -> 'a expr -> bool expr
  (** [a <= b] holds iff [a] is at most [b]. *)

  val ( > ) : 'a expr -> 'a expr -> bool expr
  (** [a > b] holds iff [a] is greater than [b]. *)

  val ( >= ) : 'a expr -> 'a expr -> bool expr
  (** [a >= b] holds iff [a] is at least [b]. *)

  val ( && ) : bool expr -> bool expr -> bool expr
  (** [a && b] holds iff [a] and [b] both hold. *)

  val ( || ) : bool expr -> bool expr -> bool expr
  (** [a || b] holds iff [a] or [b] holds. *)

  val not : bool expr -> bool expr
  (** [not e] is the negation of [e]. *)

  val previous : first:int expr -> int expr -> int expr
  (** [previous ~first e] is [e] over the record before the current one, and
      [first] for the first record: the lag of a {!Wire.Reduce} expression.
      [first] reads no field. Only a reduction reads it: {!Codec.make},
      [Field.make ~where] and the actions refuse it, since no backend projects
      it. *)

  val if_then_else : bool expr -> int expr -> int expr -> int expr
  (** [if_then_else c t e] is [t] when [c] holds, else [e]. Use it for a value
      that depends on another field, e.g. a size where [0] means a maximum:
      [if_then_else Expr.(field = int 0) (int 65536) field]. *)

  val bool : bool -> bool expr
  (** [bool b] is the constant [b]. *)

  val to_uint8 : int expr -> int expr
  (** [to_uint8 e] is [e] masked to 8 bits ([0xFF]). *)

  val to_uint16 : int expr -> int expr
  (** [to_uint16 e] is [e] masked to 16 bits ([0xFFFF]). *)

  val to_uint32 : int expr -> int expr
  (** [to_uint32 e] is [e] masked to 32 bits ([0xFFFFFFFF]). *)
end

(** {1:reductions Reductions}

    A reduction computes a value from each record's fields, as an expression,
    and combines those values across the records in one pass. It is the
    many-records counterpart of a constraint: its expressions are the
    expressions of {!Field.make}'s [~where], plus {!Expr.previous}, the same
    expression over the record before. Where a {!View.fold} hands each record to
    an OCaml function, a reduction is data, which a generator compiles: the
    module [Wire_ocaml] writes evaluates it with no closure, and on OxCaml in
    the lanes of a SIMD register where the records allow it. *)

module Reduce : sig
  type 'a t
  (** The type for reductions over records to a value of type ['a]. Every
      combiner but {!fold} is associative with an identity, the value of no
      record. *)

  val sum : int expr -> int t
  (** [sum e] is the sum of [e] over the records, [0] for none. *)

  val min : int expr -> int t
  (** [min e] is the least value of [e] over the records, [max_int] for none. *)

  val max : int expr -> int t
  (** [max e] is the greatest value of [e], [min_int] for none. *)

  val count : bool expr -> int t
  (** [count e] is the number of records for which [e] holds. *)

  val any : bool expr -> bool t
  (** [any e] is [true] if [e] holds for some record, [false] for none. *)

  val all : bool expr -> bool t
  (** [all e] is [true] if [e] holds for every record, [true] for none. *)

  val fold : init:int -> (int expr -> int expr) -> int t
  (** [fold ~init f] is [f (... (f (f init) ...)], each [f] over the record it
      reaches, in the order of the records, and [init] for none: the fold for a
      value that depends on that order, such as a hash:
      [fold ~init:basis Expr.(fun acc -> (acc lxor byte) * prime)] is the FNV-1a
      hash of the field [byte] of each record.

      The running value [acc] wraps modulo [2{^63}], as OCaml's [int] does. The
      step [f acc] reads it only where that fixes the result modulo [2{^63}]: as
      an operand of [+], [-], [*], [land], [lor] or [lxor], as the value a [lsl]
      by a constant from 0 to 61 shifts, or in a branch of an [if_then_else].
      Raises [Invalid_argument] if [f acc] reads [acc] anywhere else, such as in
      a comparison or a division. The running value is never read outside [f].
      {!View.reduce}, and the generated OCaml when it is loaded, raise
      [Invalid_argument] where [int] is narrower than 63 bits. *)

  val pair : 'a t -> 'b t -> ('a * 'b) t
  (** [pair a b] runs [a] and [b] in the same pass. *)

  (** {2:exprs Expressions}

      A reduction's expressions read the integer fields of at most 32 bits at
      the top of its codec ({!bits}, {!bit}, [uint8] to [uint32], and a map,
      enum or constraint over one) with {!Field.ref}, literals and
      {!Expr.previous}, and compute every value inside [(-2{^61}, 2{^61})]: the
      generated OCaml and Rust then compute what [View.reduce] computes. A
      bitwise operation, a division, a cast or a shift takes non-negative
      values, a left shift a constant distance, and a division or a remainder by
      zero is [0]. {!View.reduce} and the generators raise [Invalid_argument] on
      any other expression. The operations {!fold} allows on its running value
      have no such range. *)
end

(** {1:fields Fields}

    A field is a named, typed piece of a wire layout.

    Define each field once with {!Field.make}, then reuse it everywhere: bind it
    into a {!Codec} with [Codec.( $ )], reference it from dependent expressions
    with {!Field.ref}, or project it to EverParse 3D with the codec.

    {[
    open Wire

    let f_version = Field.make "Version" (bits ~width:4 U8)
    let f_length = Field.make "Length" uint16be
    let f_data = Field.make "Data" (byte_slice ~size:(Field.ref f_length))
    ]}

    Fields carry no buffer position: that comes from the {!Codec} they are bound
    into. The same field can appear in multiple codecs. *)

module Field : sig
  type 'a t
  (** The type for named fields of values ['a]. *)

  type 'a anon
  (** The type for anonymous (padding) fields, which no expression reads. *)

  val make :
    string ->
    ?where:('a t -> bool expr) ->
    ?action:Action.t ->
    ?doc:string ->
    'a typ ->
    'a t
  (** [make name typ] is the field [name] of type [typ]. [doc] is a free-text
      note, such as an RFC section, that {!Everparse.project} renders as a
      [/* ... */] comment on the field.

      [where self] is the constraint the field satisfies, the one way to state a
      constraint. [self] is the field being defined, so the predicate reads its
      value as {!ref}, {!int64} or {!Wire.is_finite} read any field; it may also
      read the fields before it in the record and the codec's parameters:
      {[
      let ihl =
        Field.make "ihl" (bits ~width:4 U8) ~where:(fun ihl ->
            Expr.(Field.ref ihl >= int 5))

      let total_length =
        Field.make "total_length" uint16be ~where:(fun len ->
            Expr.(Field.ref len >= Field.ref ihl lsl int 2))
      ]}
      The constraint travels with the field into every codec it is bound in. It
      projects to 3D's refinement of the field, [T name { e }], which EverParse
      evaluates as soon as the field is read, and the OCaml check evaluates it
      at the same point, so both refuse the same bytes with the same first
      error. A constraint over several fields goes on the last of them, where 3D
      places it. A failed constraint is {!Error.constructor-Constraint_failed}
      at the field, carrying its value.

      {!Codec.make} raises [Invalid_argument] for a [where] that reads a field
      after this one, and for one on a byte span, an array, a sub-codec or a
      casetype, which EverParse does not refine: put the predicate on a scalar
      field it reads instead.

      Use {!optional} / {!optional_or} / {!repeat} for optional and repeating
      payloads: they only project to 3D as the top of a struct field, never as a
      nested type. *)

  val optional :
    string -> ?action:Action.t -> present:bool expr -> 'a typ -> 'a option t
  (** [optional name ~present t] is a field present iff [present] evaluates to
      [true]. Absent fields decode as [None] and consume zero bytes.

      To make a whole field group conditional, define the group as a sub-codec
      and pass [codec group] as [t]. Expressions inside the group can refer to
      its earlier fields, so the group may start with a byte-length prefix
      followed by {!repeat}; fields after the optional group remain in the
      parent codec. This shape projects to 3D as a gate-selected sub-codec.

      {[
      type ext = { len : UInt8.t; items : UInt8.t list }

      let f_ext_len = Field.make "ExtLen" uint8

      let ext_codec =
        Codec.make "Ext"
          (fun len items -> { len; items })
          Codec.
            [
              (f_ext_len $ fun e -> e.len);
              ( Field.repeat "ExtItems" ~size:(Field.ref f_ext_len) uint8
              $ fun e -> e.items );
            ]

      let f_gate = Field.make "Gate" uint8

      let f_ext =
        Field.optional "Ext"
          ~present:Expr.(Field.ref f_gate <> int 0)
          (codec ext_codec)
      ]} *)

  val optional_or :
    string ->
    ?where:('a t -> bool expr) ->
    ?action:Action.t ->
    present:bool expr ->
    default:'a ->
    'a typ ->
    'a t
  (** [optional_or name ~present ~default t] is a field that decodes to the
      inner value when [present], or [default] when absent. *)

  val repeat :
    string -> ?action:Action.t -> size:int expr -> 'a typ -> 'a list t
  (** [repeat name ~size t] is the elements of type [t] in exactly [size] bytes.
      The bound is a byte budget, as 3D's only list is, so the elements may vary
      in size (a tagged union, a length-prefixed sub-codec); an element cannot
      cross the end of the region. It projects to 3D as
      [t name[:byte-size size]]. A region whose size the codec does not know
      takes it from a {!module-Param.val-input} bound per call.

      Encoding raises [Invalid_argument] when the values span fewer or more
      bytes than [size]. Raises [Invalid_argument] on a literal [size] that is
      negative or more than a buffer can hold. *)

  val repeat_seq :
    string ->
    ?action:Action.t ->
    seq:('a, 'seq) seq_map ->
    size:int expr ->
    'a typ ->
    'seq t
  (** [repeat_seq name ~seq ~size t] is {!repeat} building its elements into a
      sequence with [seq]. *)

  val union :
    string ->
    ?action:Action.t ->
    ?doc:string ->
    on:'k t ->
    casetype:string ->
    ('a, 'k) case_def list ->
    'a t
  (** [union name ~on ~casetype cases] is a field holding one of [cases],
      selected by the value of the earlier field [on]. Unlike {!Wire.casetype},
      whose tag is the first bytes of the value itself, the tag here is a field
      of its own, so other fields may sit between it and the union, and several
      unions may switch on the same tag. The union occupies the bytes of the
      selected case only.

      [on] must be integer-valued (an integer, a bitfield, an enum or a
      {!val-variants}) and declared before the union; every {!Wire.case} gives
      its [~index] in [on]'s type. Decoding a tag no case claims fails with
      {!Error.constructor-Invalid_tag} unless a {!Wire.default} branch catches
      it. Encoding raises [Invalid_argument] when the value's case is not the
      one the tag field holds. Raises [Invalid_argument] when an [~index] does
      not fit the native int [on] is read as, so no case claims a tag of a
      64-bit field that the native int does not hold: it selects the default
      branch, which gets the tag whole, as 3D's switch compares all its bits.

      A case body may be sized by the fields declared before the union and by
      the codec's parameters: an ITCH message's unclaimed types take one byte
      fewer than its length field gives,
      [byte_array ~size:Expr.(Field.ref length - int 1)]. A body sized below
      zero fails to decode.

      Projects to a 3D [casetype] named [casetype], taking the tag as its
      parameter, then each value its case bodies read, and to a field
      [casetype(on, ...) name]. A body whose size subtracts is declared on its
      own, under the guard that keeps the size from going below zero. *)

  val anon : 'a typ -> 'a anon
  (** [anon typ] is an anonymous (padding) field of type [typ]. *)

  val ref : 'a t -> int expr
  (** [ref f] is the integer value of [f] as an expression. The wire type of [f]
      is or wraps an integer, a {!bit} included: {!Codec.make} raises
      [Invalid_argument] on a codec that reads a field of any other type with
      [ref]. *)

  val int64 : 'a t -> int64 expr
  (** [int64 f] is the value of [f] as a 64-bit expression, with no truncation
      to the native [int]. *)

  val name : 'a t -> string
  (** [name f] is the name of [f]. *)

  val typ : 'a t -> 'a typ
  (** [typ f] is the wire type of [f]. *)

  val pp : Format.formatter -> 'a t -> unit
  (** [pp ppf f] prints the name of [f] on [ppf]. *)

  val where : 'a t -> bool expr option
  (** [where f] is the constraint {!make}'s [where] gives [f], if any. *)

  val action : 'a t -> Action.t option
  (** [action f] is the action {!make}'s [?action] attached to [f], if any. *)

  val doc : 'a t -> string option
  (** [doc f] is the note {!make}'s [?doc] attached to [f], if any. *)
end

(** {1:carriers Carriers}

    A carrier is the OCaml type of the values of a fixed-width integer wire
    type, and holds every value its fields take. {!Float32} converts the
    binary32 floats {!float32} carries as an OCaml [float]. *)

module UInt64 = UInt64
(** Unsigned 64-bit integers, the carrier of {!uint64} and {!uint64be}.

    Ordered as an unsigned number, which [int64] is not: [Int64.compare] ranks
    0xFFFF_FFFF_FFFF_FFFF, the largest value here, below 1, on every target. The
    carrier holds the eight bytes exactly, so there is no range to enforce. *)

module UInt63 = UInt63
(** Unsigned integers of 1 to 7 bytes, the carrier of {!uint} and {!uint_var}.

    Seven bytes need 56 bits, so every value of every width it serves is held
    exactly. A value is an [Optint.Int63.t]: an unboxed native [int] on a 64-bit
    host, a boxed [int64] where the native [int] is narrower. *)

module UInt32 = UInt32
(** Unsigned 32-bit integers, the carrier of {!uint32} and {!uint32be}.

    Ordered as an unsigned number on every target: the representation is shared
    with {!SInt32}, and where the native [int] is narrower than the field it is
    [Int32], whose comparison ranks 0xFFFFFFFF, the largest value here, below 1.
*)

module SInt32 = SInt32
(** Signed 32-bit integers, the carrier of {!int32} and {!int32be}.

    Distinct from {!UInt32} on purpose: the two share a representation, and a
    value read with the wrong signedness is a silent misparse rather than a type
    error. *)

module SInt8 = SInt8
(** Signed 8-bit integers, the carrier of {!int8}: a [private int], so a value
    reads as the [int] it is and only {!SInt8.of_int} builds one. *)

module SInt16 = SInt16
(** Signed 16-bit integers, the carrier of {!int16} and {!int16be}, a
    [private int] as {!SInt8} is. *)

module UInt8 = UInt8
(** Unsigned 8-bit integers, the carrier of {!uint8}, a [private int] as
    {!SInt8} is. *)

module UInt16 = UInt16
(** Unsigned 16-bit integers, the carrier of {!uint16} and {!uint16be}, a
    [private int] as {!SInt8} is. *)

module Float32 = Float32
(** Binary32 floats as their four bytes. {!float32} and {!float32be} carry an
    OCaml [float]; the conversions here keep the bytes of a signalling NaN,
    whose quiet bit [Int32.bits_of_float] sets. *)

(** {1:types Wire types}

    A wire type describes how a value lies in the bytes. The primitives are
    integers, floats and byte spans; {!bits}, {!array}, {!enum}, {!casetype} and
    the other combinators build larger types from them. A constraint is not part
    of a type: it is the [where] of the {!Field.make} that holds it.

    A fixed-width integer accepts exactly the range its decoder produces, [0] to
    [2{^n} - 1] unsigned and [-2{^n-1}] to [2{^n-1} - 1] signed, and its carrier
    type holds that range, so a number the field cannot hold is refused where
    the value is built. A {!bits} slice is carried by an [int], which holds more
    than the slice: a four-bit slice given [0x1F] raises [Invalid_argument] on
    every entry point, {!Codec.encode} and {!View.set} alike, instead of writing
    [0xF]. *)

val uint8 : UInt8.t typ
(** [uint8] is an unsigned 8-bit integer, carried as a {!UInt8.t}. *)

val uint16 : UInt16.t typ
(** [uint16] is an unsigned 16-bit little-endian integer, carried as a
    {!UInt16.t}. *)

val uint16be : UInt16.t typ
(** [uint16be] is {!uint16} big-endian. *)

val uint32 : UInt32.t typ
(** [uint32] is an unsigned 32-bit little-endian integer, carried as a
    {!UInt32.t}. *)

val uint32be : UInt32.t typ
(** [uint32be] is {!uint32} big-endian. *)

val uint64 : UInt64.t typ
(** [uint64] is an unsigned 64-bit little-endian integer, carried as a
    {!UInt64.t}. *)

val uint64be : UInt64.t typ
(** [uint64be] is {!uint64} big-endian. *)

val int8 : SInt8.t typ
(** [int8] is a signed 8-bit two's-complement integer, carried as a {!SInt8.t}.
*)

val int16 : SInt16.t typ
(** [int16] is a signed 16-bit little-endian integer, carried as a {!SInt16.t}.
*)

val int16be : SInt16.t typ
(** [int16be] is {!int16} big-endian. *)

val int32 : SInt32.t typ
(** [int32] is a signed 32-bit little-endian integer, carried as a {!SInt32.t}.
*)

val int32be : SInt32.t typ
(** [int32be] is {!int32} big-endian. *)

val int64 : int64 typ
(** [int64] is a signed 64-bit little-endian integer. *)

val int64be : int64 typ
(** [int64be] is {!int64} big-endian. *)

val float32 : float typ
(** [float32] is an IEEE 754 binary32 little-endian, widened to an OCaml [float]
    by {!Float32.of_bits}, so a signalling NaN encodes back to its four bytes.
    It projects to 3D as [UINT32], and a predicate on the float as a refinement
    of its bits. *)

val float32be : float typ
(** [float32be] is an IEEE 754 binary32 big-endian. *)

val float64 : float typ
(** [float64] is an IEEE 754 binary64 little-endian. *)

val float64be : float typ
(** [float64be] is an IEEE 754 binary64 big-endian. *)

val is_finite : float Field.t -> bool expr
(** [is_finite f] is a constraint that holds iff [f]'s decoded IEEE 754 value is
    neither [NaN] nor [+/- infinity]: a mask of the field's exponent bits,
    [0x7F80_0000] for binary32 and [0x7FF0_0000_0000_0000] for binary64, which
    projects to 3D as written, so the OCaml check and the EverParse validator
    refuse the same bytes.

    Raises [Invalid_argument] naming [f] if [f] is not a {!float32} or a
    {!float64} field. *)

val is_nan : float Field.t -> bool expr
(** [is_nan f] holds iff [f] decodes to a NaN bit pattern: an exponent of all
    ones and a non-zero mantissa.

    Raises [Invalid_argument] naming [f] if [f] is not a {!float32} or a
    {!float64} field. *)

val uint : ?endian:endian -> int -> UInt63.t typ
(** [uint ~endian size] is an unsigned integer of [size] bytes, [1] to [7], in
    the byte order [endian] (defaults to {!Big}), carried as a {!UInt63.t}.

    Encoding a value that needs more than [size] bytes raises
    [Invalid_argument]. *)

val uint_var : ?endian:endian -> int expr -> UInt63.t typ
(** [uint_var ~endian size] is like {!uint} but [size] is an expression, such as
    a parameter. *)

val bits : ?bit_order:bit_order -> width:int -> bitfield -> int typ
(** [bits ~bit_order ~width base] is a bitfield of [width] bits in the base word
    [base], packed from the end [bit_order] names (defaults to {!Msb_first}).

    Encoding a value with bits above [width] raises [Invalid_argument].

    Raises [Invalid_argument] when [width] does not fit [base], and when the
    value does not fit the native [int] with its sign bit free: on js_of_ocaml
    (32-bit [int]) a field holds at most 31 bits, on wasm_of_ocaml (31-bit) at
    most 30. Read a whole 32-bit word there with {!uint32}. *)

val map : decode:('w -> 'a) -> encode:('a -> 'w) -> 'w typ -> 'a typ
(** [map ~decode ~encode t] views a wire value through conversion functions.

    [decode] must be total over the wire values [t] and its constraints admit.
    {!View.val-check} does not call it, so a [decode] that raises on such a
    value makes {!Codec.decode} raise on a buffer the check accepts. {!View.get}
    calls it on the value the bytes hold when it reads them, bytes written after
    the check included, and on the zero of [t] where they no longer hold the
    field: what [decode] raises on those values {!View.get} raises. For a table
    indexed by the wire value use {!lookup}, whose bound they check. *)

val bit : 'a typ -> bool typ
(** [bit t] views an integer wire value as a boolean. Zero is [false], non-zero
    is [true].

    [t] may be any integer-valued description, whatever OCaml type carries the
    integer: a {!val-uint8}, a bitfield, a {!val-uint32}. A description with no
    integer reading raises [Invalid_argument] where it is written down. *)

val lookup : 'a list -> 'b typ -> 'a typ
(** [lookup table t] decodes an integer as a zero-based index into a finite
    table.

    [t] may be any integer-valued description, as for {!bit}.

    The decoded integer selects the corresponding element from the list. An
    out-of-range index is an {!Error.constructor-Invalid_tag} error. Encoding
    raises [Invalid_argument] if the value is not in the table. *)

val empty : unit typ
(** [empty] is a description carrying no bytes and producing [()]. *)

val all_bytes : string typ
(** [all_bytes] is the remaining bytes of the enclosing record, as a string, for
    its last field. *)

val all_zeros : string typ
(** [all_zeros] is the remaining bytes of the enclosing record, each zero, for
    its last field. A non-zero byte is {!Error.constructor-Non_zero_padding},
    and encoding one raises [Invalid_argument]. *)

val zeroterm : string typ
(** [zeroterm] is a NUL-terminated string: the bytes up to (but excluding) the
    first [0x00], which is consumed. Encoding a string that itself contains a
    [0x00] raises [Invalid_argument].

    It projects to the 3D [field[:zeroterm]] form, the [cstring] of
    [EverParse3d.Prelude.fsti]. *)

val zeroterm_at_most : size:int expr -> string typ
(** [zeroterm_at_most ~size] is a NUL-terminated string occupying a fixed
    [size]-byte region: the terminator must appear within [size] bytes and the
    field always consumes exactly [size] bytes (bytes after the terminator are
    zero padding).

    It projects to the 3D [field[:zeroterm-byte-size-at-most size]] form. Raises
    [Invalid_argument] on a literal [size] that is negative or more than a
    buffer can hold. *)

val array : len:int expr -> 'a typ -> 'a list typ
(** [array ~len t] parses exactly [len] elements of type [t], where [len] is an
    element count, not a byte size. It projects to 3D only when [t] has a fixed
    wire size: 3D arrays are byte-budgeted, so the count is lowered to
    [len * sizeof t] bytes. For variable-size elements use {!Field.repeat},
    which is bounded by a byte budget instead. Encoding a list whose cardinality
    differs from [len] raises [Invalid_argument] before writing. Raises
    [Invalid_argument] on a literal [len] that is negative, or whose elements
    take more bytes than a buffer can hold. *)

val array_seq : ('a, 'seq) seq_map -> len:int expr -> 'a typ -> 'seq typ
(** [array_seq seq ~len t] is {!array} building its elements into a sequence
    with [seq]. *)

val byte_array : size:int expr -> string typ
(** [byte_array ~size] is a byte sequence of [size] bytes, copied as a string.

    Encoding raises [Invalid_argument] unless the string is exactly [size]
    bytes. {!zeroterm_at_most} holds a shorter value in a fixed-size region.

    When [size] contains the simple product of a field and a literal, and that
    field has a simple [field <= bound] constraint, {!Codec.make} rejects the
    codec if [bound * literal] can reach [2^32]. EverParse represents byte sizes
    as [u32] and cannot verify such a schema; tighten the field bound. More
    complex bounds are left to EverParse.

    A [size] of [f - k], with [f] an unsigned field of at most 32 bits and [k] a
    nonnegative constant, needs no constraint on [f]: decoding rejects [f < k],
    and the 3D projection states [f >= k] on [f], so EverParse proves the
    subtraction. The same holds for {!byte_slice}.

    Raises [Invalid_argument] on a literal [size] that is negative or more than
    a buffer can hold. *)

val byte_array_where :
  size:int expr -> per_byte:(int expr -> bool expr) -> string typ
(** [byte_array_where ~size ~per_byte] is a byte sequence of [size] bytes where
    each byte must satisfy [per_byte]. The argument to [per_byte] is an
    expression bound to the current byte's integer value.

    SSH name-lists (RFC 4251 section 5), whose every byte is printable US-ASCII,
    are such a field. A decoder answers {!Error.constructor-Constraint_failed}
    at the first byte [per_byte] refuses, and encoding raises [Invalid_argument]
    on it or on a string that is not [size] bytes. Raises [Invalid_argument] on
    a literal [size] that is negative or more than a buffer can hold, and on a
    [per_byte] that reads a parameter or another field, or whose arithmetic
    3d.exe cannot verify: it projects to a one-byte element struct of its own,
    whose {!val-sizeof_this} is [1]. *)

val byte_slice : size:int expr -> Bytesrw.Bytes.Slice.t typ
(** [byte_slice ~size] is a byte sequence of [size] bytes exposed as a zero-copy
    slice of the decoded bytes. Encoding raises [Invalid_argument] unless the
    slice is exactly [size] bytes, as for {!byte_array}. Raises
    [Invalid_argument] on a literal [size] that is negative or more than a
    buffer can hold. *)

val rest_bytes : (_, _) Param.t -> string typ
(** [rest_bytes total] is
    [byte_array ~size:Expr.(Param.expr total - sizeof_this)]: the trailing
    payload of a record whose length the caller binds to [total]. It projects to
    3D as [UINT8[:byte-size (total - sizeof(this))]]. *)

val nested : size:int expr -> 'a typ -> 'a typ
(** [nested ~size t] is one value of type [t] in a region of [size] bytes, such
    as a length-prefixed message. Decoding rejects an inner value that consumes
    fewer bytes; encoding raises [Invalid_argument] unless the value's encoded
    size is exactly [size]. It projects to 3D as
    [t f[:byte-size-single-element-array size]], a different construct from the
    byte-budgeted list {!array} and {!Field.repeat} project to. Over a single
    scalar it projects to a struct of that scalar which requires [size] to be
    the scalar's width, under {!Field.optional} too. Raises [Invalid_argument]
    on a literal [size] that is negative or more than a buffer can hold. *)

val nested_at_most : size:int expr -> 'a typ -> 'a typ
(** [nested_at_most ~size t] is like {!nested} but the value takes at most
    [size] bytes of the region. Encoding zero-pads the unused region; a value
    larger than [size] raises [Invalid_argument]. It projects to 3D as
    [t f[:byte-size-single-element-array-at-most size]]; over a single scalar,
    to a struct of that scalar and the rest of the region, which requires [size]
    to be at least the scalar's width. Raises [Invalid_argument] on a literal
    [size] that is negative or more than a buffer can hold. *)

val enum : string -> (string * int) list -> 'a typ -> 'a typ
(** [enum name cases base] validates that the decoded integer is one of the
    named values, on encode as well as on decode: encoding an unlisted value
    raises [Invalid_argument]. It decodes to what [base] decodes to, where
    {!variants} decodes to OCaml values, and projects to a 3D enum named [name].

    [base] may be any integer-valued description, whatever OCaml type carries
    the integer the case values name. A description with no integer reading
    raises [Invalid_argument] where it is written down, as does a negative value
    over a base read as unsigned, an unsigned or a 64-bit integer. Over a signed
    base, 3D declares each value as its bit pattern in the base's width. *)

val enum_open : string -> (string * int) list -> 'a typ -> 'a typ
(** [enum_open name cases base] is like {!enum} but accepts every value: the
    cases name the known ones, for a field that may carry codes defined later.
    It projects to [base] with no refinement, and the cases to a 3D enum
    declaration. *)

val variants : string -> (string * 'a) list -> 'b typ -> 'a typ
(** [variants name cases base] is [base] read as the OCaml values of [cases],
    numbered by their position: the integer [i] is the [i]-th case, and any
    other is refused as by an {!enum} [name].

    [base] may be any integer-valued description, as for {!enum}. *)

val case :
  index:'k ->
  'w typ ->
  inject:('w -> 'a) ->
  project:('a -> 'w option) ->
  ('a, 'k) case_def
(** [case ~index t ~inject ~project] is the branch of a {!casetype} or a
    {!Field.union} for the tag [index], of type [t]. *)

val default :
  'w typ ->
  inject:('k -> 'w -> 'a) ->
  project:('a -> ('k * 'w) option) ->
  ('a, 'k) case_def
(** [default inner ~inject ~project] is the default branch of a casetype.

    The decoder uses it when no [~index]-tagged case matches, passing the
    matched tag to [inject] (so the decoded value can recover which unclaimed
    tag it caught) together with the decoded body. The encoder writes the tag
    [project] returns, so an arbitrary unclaimed tag round-trips, e.g. for DHCP
    options: [inject = (fun code body -> Other (code, body))] and
    [project = (function Other (c, d) -> Some (c, d) | _ -> None)]. *)

val casetype : string -> 'k typ -> ('a, 'k) case_def list -> 'a typ
(** [casetype name tag defs] is a tag-dispatched union on an integer tag. The
    tag selects the case whose index has the tag's value on the wire, a
    {!val-uint64} index the native int does not hold included. Projecting to 3D
    raises [Invalid_argument] naming the case index when a 32-bit index does not
    fit the native int of a 31- or 32-bit platform.

    It projects to a 3D [casetype], whose validator switches on the tag and
    validates the selected case body. 3D's switch dispatches on an integer, so
    [casetype] raises [Invalid_argument] for a tag with no integer view, such as
    bytes or a string.

    A case body may be sized by the fields declared before the casetype and by
    the codec's parameters, which its 3D casetype takes after the tag. Such a
    casetype is a field of the record: {!Codec.make} raises [Invalid_argument]
    for one under an optional, in an array or a repeat, or inside another case
    body. *)

val fixed_size : 'a typ -> int option
(** [fixed_size t] is [Some n] if every value of [t] takes [n] bytes, and [None]
    if its size varies. *)

(** {1:codecs Codecs}

    A codec is the layout of one record: {!Codec.make} binds {!module-Field}
    definitions, each with its width on the wire and its constraint, to the
    fields of an OCaml record. Everything that reads and writes the bytes
    derives from it: the checks and views of {!View}, the copies {!Codec.decode}
    and {!Codec.encode}, the modules [Wire_ocaml] and [Wire_rust] generate and
    the validator {!Everparse} projects. Each of them refuses bad bytes with an
    {!Error.t}. *)

module Error = Wire_runtime.Error
(** Why a decoder refuses its input: a structural failure, such as an unexpected
    end of input or a constraint that does not hold, or a semantic one, such as
    an invalid enum or tag. *)

module Codec : sig
  (** {1:codecs Codecs} *)

  type 'r t
  (** The type for codecs of records ['r]. *)

  type ('a, 'r) field
  (** The type for fields of type ['a] bound to records ['r]: a {!Field.t} and
      how to read its value from a record. A field is bound once, with {!( $ )},
      and the bound field is what every use of it takes: {!make}, which lays it
      out, {!View.get} and {!View.set}, which read and write it in a view, and
      {!View.fold}. One field can be bound into several codecs. *)

  (** The type for fields given in order to a function ending in ['k]: the
      constructor of {!make}, where ['k] is the record ['r], or the visitor of
      {!View.fold}, where ['k] is its accumulator. *)
  type ('f, 'k, 'r) fields =
    | [] : ('k, 'k, 'r) fields
    | ( :: ) : ('a, 'r) field * ('f, 'k, 'r) fields -> ('a -> 'f, 'k, 'r) fields

  val ( $ ) : 'a Field.t -> ('r -> 'a) -> ('a, 'r) field
  (** [f $ proj] is the field [f] bound to the records ['r], from which [proj]
      reads its value. *)

  val make : string -> ?doc:string -> 'f -> ('f, 'r, 'r) fields -> 'r t
  (** [make name ~doc constructor fields] is the codec [name] of the records
      [constructor] builds from the values of [fields], given in their order.
      [doc] is a free-text note, such as an RFC citation, that
      {!Everparse.project} renders as a [/*++ ... --*/] comment on the codec's
      3D typedef.

      The constraints of the codec are those of its fields ({!Field.make}'s
      [where]); a codec states none of its own.

      Raises [Invalid_argument], naming the shape and the reason, on a shape no
      verified backend can express; on a repeated field or parameter name; on a
      constraint or action that reads a field after its own, or a constraint on
      a field EverParse does not refine; on a size expression that refers to a
      field it cannot see, or a bitfield after a variable-size field; and on a
      path ([( / )]) in [fields].

      The codec is compiled on its first use, so the first {!decode}, {!encode}
      or {!View.val-check} of it raises [Invalid_argument] on fixed fields that
      add up to more than a buffer can hold. *)

  (** {2:layers Layers}

      A layer is a field that holds a record of another codec: the IPv4 header
      of an Ethernet frame, present when its [ether_type] says so. {!View.sub}
      reaches the record a layer holds, and a path, [ipv4 / protocol], names a
      field under a layer to {!View.get} and {!View.fold}. *)

  (* Two operators, as fpath splits them: one left-associative [/] cannot
     answer a layer or a field depending on its right operand. They are in
     [Codec], since [Field] comes before it and cannot name a bound field. *)

  type ('s, 'r) layer
  (** The type for fields of records ['r] that hold a record ['s], present or
      optional. *)

  val layer : ('s, 'r) field -> ('s, 'r) layer
  (** [layer f] is [f] as a layer, the field of a record: a {!Wire.codec} field,
      or a {!Wire.nested} or {!Wire.nested_at_most} of one. Raises
      [Invalid_argument] for any other field. *)

  val opt_layer : ('s option, 'r) field -> ('s, 'r) layer
  (** [opt_layer f] is {!val-layer} for a {!Field.optional} [f]: the layer is
      absent where [f] is. *)

  val ( / ) : ('s, 'r) layer -> ('a, 's) field -> ('a option, 'r) field
  (** [l / f] is the field [f] of the record [l] holds, as a field of ['r]: it
      is [None] where [l] is absent. {!View.get} and {!View.fold} read it;
      {!make} and {!View.set} refuse it. *)

  val ( // ) : ('s, 'r) layer -> ('t, 's) layer -> ('t, 'r) layer
  (** [l // l'] is the layer [l'] of the record [l] holds, absent where [l] or
      [l'] is, so [l // l' / f] is [None] where either is: one option, however
      deep the path. *)

  (** {1:props Properties} *)

  val name : 'r t -> string
  (** [name c] is the name of [c], the name of its 3D struct. *)

  val rename : string -> 'r t -> 'r t
  (** [rename n c] is [c] named [n]. The name is the 3D struct's only, so [c]'s
      bytes, its checks, its fields and its views are unchanged. *)

  val doc : 'r t -> string option
  (** [doc c] is the note {!make}'s [doc] attaches to [c], if any. *)

  val env : 'r t -> Param.env
  (** [env c] is a fresh parameter environment for [c]. *)

  val min_size : 'r t -> int
  (** [min_size c] is the fewest bytes a record of [c] takes: its size when [c]
      has a constant size. *)

  val fixed_size : 'r t -> int option
  (** [fixed_size c] is [Some n] if every record of [c] takes [n] bytes, and
      [None] if [c] has a variable size. *)

  (** {1:values Values}

      A value is a whole record, copied between bytes and OCaml. A decoder
      answers the error of bad bytes as a value. The encoders raise
      [Invalid_argument] on a record the decoder would refuse: they never write
      bytes their own decoder refuses. *)

  val decode :
    ?consume:consumption ->
    ?env:Param.env ->
    ?len:int ->
    'r t ->
    bytes ->
    off:int ->
    ('r, Error.t) result
  (** [decode c buf ~off] is the record of [c] at [off] in [buf], in the [len]
      bytes there (defaults to the bytes from [off] to the end of [buf]), every
      field copied, or the error {!View.val-check} answers for the same bytes:
      no byte after the window is read, and a window [buf] does not hold is an
      {!Error.constructor-Unexpected_eof} at [off]. [consume] defaults to
      [`Prefix], accepting one record followed by more bytes; [`All] requires
      the record to end at [off + len] and answers
      {!Error.constructor-Trailing_bytes} otherwise. [env] supplies the input
      parameters of [c], and receives its output parameters on success.

      Raises [Invalid_argument] if [env] was made for another codec, or if [c]
      has input parameters and [env] is omitted or leaves one unbound: an
      unbound parameter would size a field as empty. *)

  val encode : ?env:Param.env -> 'r t -> 'r -> bytes -> off:int -> unit
  (** [encode c r buf ~off] writes the record [r] at [off] in [buf]. A codec
      with input parameters takes the width of each parametric field from [env]
      (built with [Param.bind p n (env c)]), and the values of [r] must have
      those widths. Field actions do not run.

      Raises [Invalid_argument] if [buf] is too short, if [env] was made for
      another codec, is omitted or leaves an input parameter unbound, or if
      {!decode} would refuse [r]: a closed enum carrying an unlisted value, an
      {!val-all_zeros} field carrying a non-zero byte, a constraint that does
      not hold. The bytes from [off] then hold a partial record: use {!to_bytes}
      when none must escape. *)

  val to_bytes : ?env:Param.env -> 'r t -> 'r -> bytes
  (** [to_bytes c r] is [r] encoded in fresh bytes, then checked as
      {!View.val-check} does, so field actions run and one that refuses the
      record raises [Invalid_argument]. Raises as {!encode} does; no partial
      record escapes. *)

  val to_string : ?env:Param.env -> 'r t -> 'r -> string
  (** [to_string c r] is [Bytes.to_string (to_bytes c r)], with no copy. *)

  val size : ?env:Param.env -> 'r t -> 'r -> int
  (** [size c r] is the number of bytes [encode c r] writes: [n] when
      [fixed_size c] is [Some n]. Raises [Invalid_argument] on a record
      {!encode} refuses. *)

  val size_at :
    ?env:Param.env -> 'r t -> bytes -> off:int -> (int, Error.t) result
  (** [size_at c buf ~off] is the size of the record of [c] at [off] in [buf],
      read from the sizes its bytes hold, or the error of bytes that hold none,
      such as a length field [buf] cuts. It does not check that the record fits
      in [buf]. Raises [Invalid_argument] as {!decode} does. *)

  val pp : 'r t -> 'r Fmt.t
  (** [pp c] formats a record of [c] field by field: an integer-valued field as
      [name = value], the others not at all. A record {!encode} refuses, or one
      of a codec with input parameters, which [pp] has no environment to bind,
      prints the reason in place of its fields. *)
end

val codec : 'r Codec.t -> 'r typ
(** [codec c] is the records of [c] as a wire type, for a field that holds one.
*)

(** {1:views Views}

    A {e check} runs every check of a codec on the bytes of one record, once,
    and answers the error of the first that fails or a {e view}. A view is a
    record that passed: it holds its buffer, its codec, its offset and the
    parameters it was checked with, and its fields are read and written in place
    with no check of their own. A {e fold} checks each record of a buffer and
    hands the fields it names to a function, with an accumulator; an {e iter}
    does the same with none.

    A view is a value of its own, allocated by its check. The module
    [Wire_ocaml] generates from a codec has the same steps: its check answers a
    view that holds its buffer, or the codec's error, and each field is a
    function of the view named after it: [Space_packet.apid v] is
    [View.get v apid], and [sub_<field> v] is the view {!View.sub} answers of
    the record a field holds. {{!page-api.forms}The API guide} lists each
    function of one form beside the other. *)

module View : sig
  (** {1:checks Checks} *)

  type 'r t
  (** The type for records ['r] that passed their check. *)

  val check :
    ?env:Param.env ->
    ?len:int ->
    'r Codec.t ->
    bytes ->
    off:int ->
    ('r t, Error.t) result
  (** [check c buf ~off] is the view of the record of [c] at [off] in [buf], in
      the [len] bytes there (defaults to the bytes from [off] to the end of
      [buf]), or the error of its bytes: the first check that fails among the
      frame, each field's bounds, constraints and enums, the actions, in field
      order. [env] supplies the input parameters of [c], as for {!Codec.decode},
      and the view keeps it, so a field that a parameter places is read with the
      parameter's value. Field actions run, but their assignments are not
      written back to [env].

      [check] never raises on [buf], [off] or [len]: a negative [off] or a
      window [buf] does not hold is an {!Error.constructor-Unexpected_eof} at
      [off]. Raises [Invalid_argument] on [env], as {!Codec.decode} does, and,
      on the first use of [c], which compiles it, on the mistakes in [c]'s
      description that {!Codec.make} leaves to the compile.

      A view answers for the bytes [check] accepted: {!get}, {!sub} and {!fold}
      read what {!Codec.decode} of the window reads. A caller that writes those
      bytes by any other means than {!set} checks them again before it reads
      them: until then a read stays in the buffer and answers what {!get} says
      of such bytes. *)

  (** {1:fields Fields and layers} *)

  val get : 'r t -> ('a, 'r) Codec.field -> 'a
  (** [get v f] is the value of the field [f] in the record [v], read in place
      from its buffer with no check: the check of [v] made them all. An optional
      field absent from [v] is [None], and so is a path ([Codec.( / )]) whose
      layer is absent.

      [f] is found in the codec of [v] by the {!Field.t} it binds, so a field
      bound in another codec reads its own place in this one. Raises
      [Invalid_argument] if the codec of [v] has no field [f]: that is a misuse
      of the program, not input.

      [get] never raises on bytes that passed the check, and reads them in the
      window of [v], the [len] bytes {!check} was given or those {!sub} gave it:
      a field that takes the rest of its bytes ({!all_bytes}, {!all_zeros},
      {!zeroterm}) ends where the window does, whatever bytes follow it in the
      buffer. [get] never reads outside the buffer of [v]. Bytes written to the
      buffer after the check by any other means than {!set} are input, and [get]
      never raises on them: a field they move out of the buffer, or whose value
      they no longer encode, reads as the zero of its type:
      - [0] for a number;
      - the first case for {!variants};
      - [false] for a bit;
      - an empty slice or string for bytes;
      - [None] for an optional field;
      - an empty list for an array;
      - the first case, with the zero of its body, for a casetype or a union;
      - the record of the zeros of its fields for a sub-record;
      - the zero of its type for a component of an {!Asn1} or a {!Cbor} codec.

      A field under a {!map} reads as [decode] of what its wire type reads, and
      raises what [decode] raises on it. *)

  val set : 'r t -> ('a, 'r) Codec.field -> 'a -> (unit, Error.t) result
  (** [set v f x] writes [x] in place as the field [f] of the record [v], so
      that [v] still passes its check, or leaves the buffer unchanged and
      answers the error the check finds in the record with [x] written: a
      constraint [x] breaks, its own or that of a later field that reads [f], an
      unlisted value of a closed enum, a size or a presence [x] changes into one
      the bytes do not hold. A field that no constraint, enum, size, presence or
      action reads is written with no check; any other costs one check of [v].

      A value that does not fit the bytes [f] takes in [v] is refused with
      {!Error.constructor-Unexpected_eof} at [f], [expected] the bytes [x] takes
      and [got] the bytes [f] takes: [Some] for an optional field absent from
      [v], [None] for one present, a string or slice of another size than the
      field's bytes in [v].

      Raises [Invalid_argument], leaving the buffer unchanged, if the codec of
      [v] has no field [f], if [f] is a path, if [f] is a component of an
      {!Asn1} or {!Cbor} codec, whose lengths move every later offset, and if
      [x] is a value [f]'s type cannot hold whatever the bytes, as for
      {!Codec.encode}: a bitfield value wider than its field, a string of
      another length than a {!byte_array} of constant size. *)

  val sub : 'r t -> ('s, 'r) Codec.layer -> 's t option
  (** [sub v l] is the view of the record the layer [l] holds in [v], or [None]
      where [l] is absent from [v]. The check of [v] made every check of that
      record, so [sub] makes none again. The window of the view is that of [v],
      or, for a record a sized region holds ({!nested}), that region. A record
      that bytes written after the check move out of the buffer, or out of its
      window, is [None] too. Raises [Invalid_argument] if the codec of [v] has
      no layer [l]. *)

  (** {1:folds Folds} *)

  (* The visitor takes the fields positionally, in the order of the list,
     as the constructor of [Codec.make] takes them: the list is a value, and
     cannot carry labels. The generated fold labels them. *)

  val fold :
    ?env:Param.env ->
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    'r Codec.t ->
    ('f, 'acc, 'r) Codec.fields ->
    bytes ->
    init:'acc ->
    f:('acc -> 'f) ->
    ('acc, Error.t * 'acc) result
  (** [fold c fields buf ~init ~f] checks each record of [c] in [buf], as
      {!val-check} does, and folds [f] over those that pass, from [init]:
      [f acc x1 ... xn], where [xi] is the value of the [i]-th field of [fields]
      in the record, read during its check. A path ([Codec.( / )]) in [fields]
      reads [None] where its layer is absent. The records lie:
      - back to back from offset [0] (default), each where the one before ends,
        up to the end of [buf];
      - in slots of [stride] bytes, the [i]-th at [i * stride], over the
        [Bytes.length buf / stride] whole slots of [buf];
      - in frames, the [i]-th in the [lens.(i)] bytes at [offs.(i)], as a
        capture file lists them.

      A record in a slot or a frame is checked in its window alone.

      A refused record stops the fold with [Error (e, acc)], where [e] is the
      error {!val-check} answers and [acc] the fold of the records before it:
      back to back, a refused record's length cannot be trusted to find the next
      one. In slots or frames, [invalid acc] is the accumulator after a refused
      record and the fold goes on.

      [fold c fields] finds [fields] in [c] once, when applied to them. Raises
      [Invalid_argument] if an element of [fields] is not a field of [c], if
      [stride] is not positive, if [offs] and [lens] are not given together or
      differ in length, if [stride] is given with [offs], if [invalid] is given
      with records back to back, and on [env] as {!val-check} does. *)

  val iter :
    ?env:Param.env ->
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    'r Codec.t ->
    ('f, unit, 'r) Codec.fields ->
    bytes ->
    f:'f ->
    (unit, Error.t) result
  (** [iter c fields buf ~f] is {!fold} with no accumulator: it checks each
      record of [c] in [buf] as {!fold} does and calls [f x1 ... xn] on those
      that pass, where [xi] is the value of the [i]-th field of [fields] in the
      record. The records lie as {!fold} places them. A refused record stops the
      iteration with [Error e], [e] the error {!val-check} answers; in slots or
      frames, [invalid ()] is called for a refused record and the iteration goes
      on.

      A loop whose state lives in the caller's references calls [iter]: [f]
      returns [()], so no accumulator is built for each record, where {!fold}
      builds one each time [f] answers a new value that is not an immediate.
      [iter c fields] finds [fields] in [c] once, when applied to them. Raises
      [Invalid_argument] as {!fold} does. *)

  val reduce :
    ?env:Param.env ->
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?off:int ->
    ?len:int ->
    ?init:'a ->
    'r Codec.t ->
    'a Reduce.t ->
    bytes ->
    ('a, Error.t * 'a) result
  (** [reduce c r buf] checks each record of [c] in [buf], as {!val-check} does,
      and reduces those that pass with [r]. The records lie in the [len] bytes
      at [off] (defaults to all of [buf]), back to back (default) or in the
      [len / stride] whole slots of [stride] bytes, or they lie in the frames of
      [lens.(i)] bytes at [offs.(i)], as for {!fold}; a record in a slot or a
      frame is checked in its window alone. {!Expr.previous} reads the record
      before, or its first value for the first record.

      [init] is the value the first record is combined with (defaults to the
      value of [r] over no record). Given the value of an earlier reduction, it
      goes on from there, as a hash over the packets of many frames does, but
      for {!Expr.previous}, which starts again from its first value.

      A refused record stops the reduction with [Error (e, acc)], where [e] is
      the error {!val-check} answers and [acc] the reduction of the records
      before it, as {!fold} without [invalid] does. Where [buf] does not hold
      the [len] bytes at [off], [e] is an {!Error.constructor-Unexpected_eof} at
      [off] and [acc] is [init].

      [reduce c r] checks [r] against [c] once, when applied to them. Raises
      [Invalid_argument] for an expression {!Reduce} does not take, a field that
      is not one of [c]'s, if [stride] is not positive, if [offs] and [lens] are
      not given together or differ in length, if [stride], [off] or [len] is
      given with [offs], and on [env] as {!val-check} does. *)
end

(** {1:backends Verified backends}

    {!Everparse} projects a codec to an EverParse 3D schema, from which
    EverParse writes a verified C validator: [Wire_3d] runs EverParse and
    [Wire_stubs] binds the validator to OCaml. On a refusal the C validator
    answers the {!Error.t} {!View.val-check} answers, so every tier gives one
    error for the same bytes. *)

module Everparse : sig
  type t
  (** The type for 3D schemas. *)

  type mode = [ `Ffi | `Standalone ]
  (** The type for how a codec projects to 3D. [`Standalone] emits a [.3d] that
      EverParse compiles to a standalone verified C parser, which also reads as
      the protocol's specification. [`Ffi] adds the [WireCtx] extern and a
      setter callback per field, so the C validator is called from OCaml and
      hands every field to its visitor. *)

  val project : ?mode:mode -> 'r Codec.t -> t
  (** [project ~mode c] is the 3D schema of [c] ([mode] defaults to
      [`Standalone]). A DER value [c] holds under [nested ~size] is a byte
      region of that size, whose DER {!Asn1.project} hands to everparse-asn1.
      Raises [Invalid_argument] if [c] is an {!Asn1.codec}. *)

  val name : t -> string
  (** [name s] is the name of the schema [s], the name of its codec. *)

  val filename : t -> string
  (** [filename s] is the [.3d] file [s] is written to. Raises
      [Invalid_argument] unless [name s] is a portable identifier: ASCII
      letters, digits and underscores, starting with a letter or an underscore,
      and no device name such as [NUL] or [COM1]. *)

  type layout = [ `Separate | `Merged of string ]
  (** The type for how {!write} lays schemas out in files. *)

  val write : layout:layout -> outdir:string -> t list -> unit
  (** [write ~layout ~outdir ss] writes the schemas [ss] to [outdir]. With
      [`Separate], each schema is a [.3d] of its own, as [`Ffi] schemas are
      written. With [`Merged name], the schemas are merged into one [<name>.3d],
      a type shared by several codecs written once, so a protocol family reads
      as one specification. A codec packed on its own and also reached through
      another codec's field is one such shared type: its one declaration keeps
      the entrypoint marker and the doc comment either copy carried.

      Raises [Invalid_argument], before writing any file, if an output name is
      not a portable identifier ({!filename}) or if two schemas declare
      different types under one name. *)
end

(** {1:asn1 ASN.1 DER}

    ASN.1 types describe DER encodings (X.690) in the same description as binary
    codecs: a SEQUENCE binds {!Field.t} components as {!Codec.make} does,
    {!Asn1.codec} makes any ASN.1 type a {!Codec.t}, a DER value nests in a
    binary codec through {!val-codec} and a binary codec nests in DER through
    {!Asn1.containing}. A codec projects to EverParse 3D where 3D expresses it
    and to everparse-asn1 where it does not.

    [Asn1] is experimental: its API might break in later releases. *)

module Asn1 : sig
  type 'a t
  (** The type for ASN.1 types with OCaml values ['a]. *)

  type cls = [ `Universal | `Application | `Private ]
  (** The type for tag classes other than context-specific. *)

  (** {1:oid Object identifiers} *)

  (** Object identifiers, with arcs below [2{^32}]. *)
  module Oid : sig
    type t
    (** The type for object identifiers. *)

    val base : int -> int -> t
    (** [base a b] is the object identifier [a.b]. Raises [Invalid_argument]
        unless [a] is [0], [1] or [2], and [b] is below [40] when [a] is not
        [2]. *)

    val ( <| ) : t -> int -> t
    (** [o <| n] is [o] with the arc [n] appended. Raises [Invalid_argument] if
        [n] is negative or not below [2{^32}]. *)

    val ( <|| ) : t -> int list -> t
    (** [o <|| ns] is [o] with the arcs [ns] appended, as {!( <| )}. *)

    val equal : t -> t -> bool
    (** [equal o o'] is [true] iff [o] and [o'] have the same arcs. *)

    val compare : t -> t -> int
    (** [compare o o'] orders [o] and [o'] arc by arc. *)

    val of_string : string -> t option
    (** [of_string s] is the object identifier of the dotted string [s]. *)

    val to_string : t -> string
    (** [to_string o] is the dotted string of [o]. *)

    val pp : Format.formatter -> t -> unit
    (** [pp ppf o] prints [to_string o] on [ppf]. *)
  end

  (** Relative object identifiers, with arcs below [2{^32}]. *)
  module Relative_oid : sig
    type t
    (** The type for relative object identifiers. *)

    val make : int list -> t
    (** [make ns] is the relative object identifier of the arcs [ns]. Raises
        [Invalid_argument] if [ns] is empty, or an arc is negative or not below
        [2{^32}]. *)

    val equal : t -> t -> bool
    (** [equal r r'] is [true] iff [r] and [r'] have the same arcs. *)

    val compare : t -> t -> int
    (** [compare r r'] orders [r] and [r'] arc by arc. *)

    val of_string : string -> t option
    (** [of_string s] is the relative object identifier of the dotted string
        [s]. *)

    val to_string : t -> string
    (** [to_string r] is the dotted string of [r]. *)

    val pp : Format.formatter -> t -> unit
    (** [pp ppf r] prints [to_string r] on [ppf]. *)
  end

  (** {1:prim Primitives} *)

  val bool : bool t
  (** [bool] is BOOLEAN: [0x00] or [0xFF]. *)

  val integer : string t
  (** [integer] is INTEGER as its minimal two's complement content octets. *)

  val bounded_integer : min:int64 -> max:int64 -> int64 t
  (** [bounded_integer ~min ~max] is [INTEGER (min..max)]. Raises
      [Invalid_argument] if [min > max]. *)

  val enumerated : (string * int) list -> int t
  (** [enumerated ns] is [ENUMERATED] with the named numbers [ns]. Raises
      [Invalid_argument] on an empty list, a repeated name or a repeated number.
  *)

  val null : unit t
  (** [null] is NULL. *)

  val oid : Oid.t t
  (** [oid] is OBJECT IDENTIFIER. *)

  val relative_oid : Relative_oid.t t
  (** [relative_oid] is RELATIVE-OID. *)

  val bit_string : (int * string) t
  (** [bit_string] is BIT STRING as its count of unused bits, [0] to [7], and
      its octets, whose unused bits are zero. *)

  val octet_string : string t
  (** [octet_string] is OCTET STRING. *)

  val utf8_string : string t
  (** [utf8_string] is UTF8String: valid UTF-8. *)

  val printable_string : string t
  (** [printable_string] is PrintableString: its X.680 alphabet. *)

  val ia5_string : string t
  (** [ia5_string] is IA5String: 7-bit characters. *)

  val numeric_string : string t
  (** [numeric_string] is NumericString: digits and space. *)

  val visible_string : string t
  (** [visible_string] is VisibleString: printable 7-bit characters. *)

  val teletex_string : string t
  (** [teletex_string] is TeletexString, content unchecked. *)

  val videotex_string : string t
  (** [videotex_string] is VideotexString, content unchecked. *)

  val graphic_string : string t
  (** [graphic_string] is GraphicString, content unchecked. *)

  val general_string : string t
  (** [general_string] is GeneralString, content unchecked. *)

  val object_descriptor : string t
  (** [object_descriptor] is ObjectDescriptor, content unchecked. *)

  val bmp_string : string t
  (** [bmp_string] is BMPString as its UTF-16BE content octets. *)

  val universal_string : string t
  (** [universal_string] is UniversalString as its UTF-32BE content octets. *)

  val utc_time : string t
  (** [utc_time] is UTCTime as its characters, [YYMMDDhhmmssZ]. *)

  val generalized_time : string t
  (** [generalized_time] is GeneralizedTime as its characters,
      [YYYYMMDDhhmmss[.f]Z]. *)

  val date : string t
  (** [date] is DATE as its characters, [YYYYMMDD], the year from 1582. *)

  val time_of_day : string t
  (** [time_of_day] is TIME-OF-DAY as its characters, [hhmmss]. *)

  val date_time : string t
  (** [date_time] is DATE-TIME as its characters, [YYYYMMDDhhmmss], the year
      from 1582. *)

  val oid_iri : string t
  (** [oid_iri] is OID-IRI as its UTF-8 characters, [/] then labels separated by
      [/]. *)

  val relative_oid_iri : string t
  (** [relative_oid_iri] is RELATIVE-OID-IRI as its UTF-8 characters, labels
      separated by [/]. *)

  val any : string t
  (** [any] is ANY: one whole DER element, tag and length included. *)

  (** {1:refine Constraints and tags} *)

  val size : min:int -> max:int -> string t -> string t
  (** [size ~min ~max t] is [t (SIZE (min..max))], counted in characters. Raises
      [Invalid_argument] unless [t] is an OCTET STRING or a character string,
      and [0 <= min <= max < 65536]. *)

  val implicit : ?cls:cls -> int -> 'a t -> 'a t
  (** [implicit ~cls n t] is [[cls n] IMPLICIT t], [cls] defaulting to
      context-specific. Raises [Invalid_argument] if [t] is a CHOICE or ANY,
      which have no tag of their own to replace. *)

  val explicit : ?cls:cls -> int -> 'a t -> 'a t
  (** [explicit ~cls n t] is [[cls n] EXPLICIT t], [cls] defaulting to
      context-specific. *)

  (** {1:constructed Constructed types} *)

  val required : string -> 'a t -> 'a Field.t
  (** [required name t] is a component [name] of type [t]. *)

  val optional : string -> 'a t -> 'a option Field.t
  (** [optional name t] is a component [name] of type [t] marked OPTIONAL. *)

  val default : string -> 'a -> 'a t -> 'a Field.t
  (** [default name v t] is a component [name] of type [t] marked [DEFAULT v]:
      absent when it is [v]. Raises [Invalid_argument] unless [t] is a primitive
      other than OBJECT IDENTIFIER and RELATIVE-OID, possibly under one EXPLICIT
      tag, and on a time or IRI [v] that is not a DER value of [t]. *)

  val sequence : string -> 'f -> ('f, 'r, 'r) Codec.fields -> 'r t
  (** [sequence name make fields] is the SEQUENCE [name] of [fields]. Raises
      [Invalid_argument] on a field not made by this module, a repeated name,
      and a run of OPTIONAL or DEFAULT components whose tags overlap each other
      or the next component's. *)

  val set : string -> 'f -> ('f, 'r, 'r) Codec.fields -> 'r t
  (** [set name make fields] is the SET [name] of [fields]. Raises
      [Invalid_argument] as {!sequence} does, on two components with one tag,
      and on more than 64 components. *)

  val sequence_of : ?non_empty:bool -> 'a t -> 'a list t
  (** [sequence_of ~non_empty t] is [SEQUENCE OF t], or
      [SEQUENCE SIZE (1..MAX) OF t] if [non_empty] (defaults to [false]). *)

  val set_of : ?non_empty:bool -> 'a t -> 'a list t
  (** [set_of ~non_empty t] is [SET OF t], its elements in DER order, or
      [SET SIZE (1..MAX) OF t] if [non_empty] (defaults to [false]). *)

  type 'a alternative
  (** The type for alternatives of a CHOICE of values ['a]. *)

  val alternative :
    string ->
    'w t ->
    inject:('w -> 'a) ->
    project:('a -> 'w option) ->
    'a alternative
  (** [alternative name t ~inject ~project] is the alternative [name] of type
      [t]. *)

  val choice : 'a alternative list -> 'a t
  (** [choice alts] is [CHOICE] over [alts]. Raises [Invalid_argument] on an
      empty list, two alternatives with one tag, and an ANY alternative. *)

  (** {1:defined_by Components defined by a key} *)

  type ('a, 'k) case
  (** The type for the cases of a component of values ['a] defined by a key of
      values ['k]. *)

  val case :
    'k ->
    'w t ->
    inject:('w -> 'a) ->
    project:('a -> 'w option) ->
    ('a, 'k) case
  (** [case k t ~inject ~project] is the component of type [t] under the key
      [k]. *)

  val absent : 'k -> inject:'a -> project:('a -> bool) -> ('a, 'k) case
  (** [absent k ~inject ~project] is no component under the key [k]: it decodes
      as [inject], and encodes a value [project] accepts. *)

  val fallback :
    ?optional:bool ->
    'w t ->
    inject:('k -> 'w option -> 'a) ->
    project:('a -> ('k * 'w option) option) ->
    ('a, 'k) case
  (** [fallback ~optional t ~inject ~project] is the component of type [t] under
      every other key, OPTIONAL if [optional] (defaults to [false]). *)

  val defined_by : string -> on:'k Field.t -> ('a, 'k) case list -> 'a Field.t
  (** [defined_by name ~on cases] is the component [name] whose type the key
      [on] selects among [cases]; with no {!fallback}, another key is refused.
      Raises [Invalid_argument] unless [on] is an earlier mandatory component of
      the same SEQUENCE, of a primitive type with no constraint, and on a
      repeated key or a second {!fallback}. *)

  (** {1:bytes Bytes} *)

  val keep_bytes : 'a t -> ('a * string) t
  (** [keep_bytes t] is [t] with the DER bytes of each decoded value; {!codec}'s
      encoder writes the value and ignores the bytes. *)

  val containing : 'a typ -> 'a t
  (** [containing t] is an OCTET STRING whose content is exactly one value of
      [t]. *)

  (** {1:values Values and codecs} *)

  val map : decode:('w -> 'a) -> encode:('a -> 'w) -> 'w t -> 'a t
  (** [map ~decode ~encode t] is [t] read as ['a]. *)

  val codec : 'a t -> 'a Codec.t
  (** [codec t] is the codec of the DER encoding of [t]. A view of it reads each
      component with {!View.get}, which answers the zero of the component's type
      on bytes written after the check that no longer decode: [false], [0],
      empty contents, [None] for an OPTIONAL, the value of a DEFAULT, the first
      alternative of a CHOICE. It sets none in place: {!View.set} raises
      [Invalid_argument], since a DER length moves every later offset. *)

  val fold :
    ('a list, 'r) Codec.field ->
    'r View.t ->
    init:'acc ->
    f:('acc -> 'a -> 'acc) ->
    'acc
  (** [fold l v ~init ~f] folds [f] over the elements of the SEQUENCE OF or SET
      OF component [l] of the view [v], in encoding order. An element of bytes
      written after the check that no longer holds ends the fold. Raises
      [Invalid_argument] unless [l] is a mandatory component of the SEQUENCE or
      SET the codec of [v] names whose type, under its tags, is a SEQUENCE OF or
      SET OF. *)

  (** {1:projection Projection to everparse-asn1} *)

  type schema
  (** The type for ASN.1 modules, the input of everparse-asn1. *)

  val project : string -> 'r Codec.t -> schema
  (** [project m c] is the ASN.1 module [m] of [c]: [c]'s own types if [c] is an
      ASN.1 codec, else the ASN.1 types [c]'s fields hold. Raises
      [Invalid_argument] if [c] holds none. *)

  val contained : 'r Codec.t -> Everparse.t list
  (** [contained c] is the 3D schema of each binary codec under a {!containing}
      of [c]; {!Cbor.project} reads a CBOR codec under one. *)

  val name : schema -> string
  (** [name s] is the module name of [s]. *)

  val filename : schema -> string
  (** [filename s] is the [.asn] file name of [s]. *)

  val roots : schema -> string list
  (** [roots s] is the types of [s] given to everparse-asn1's [--root]. *)

  val pp : Format.formatter -> schema -> unit
  (** [pp ppf s] prints the [.asn] text of [s] on [ppf]. *)

  val write : outdir:string -> schema list -> unit
  (** [write ~outdir ss] writes the [.asn] file of each schema in [outdir].
      Raises [Invalid_argument] if two different schemas have one name. *)
end

(** {1:cbor Deterministic CBOR}

    CBOR types describe deterministic CBOR encodings (RFC 8949 section 4.2.1) as
    CDDL rules (RFC 8610) do, in the same description as binary and DER codecs:
    a map or array record binds {!Field.t} members as {!Codec.make} does,
    {!Cbor.codec} makes any CBOR type a {!Codec.t}, a CBOR value nests in a
    binary or DER codec through {!val-codec} under {!nested}, and a binary codec
    nests in CBOR through {!Cbor.containing}. A CBOR codec projects to evercddl.

    [Cbor] is experimental: its API might break in later releases. *)

module Cbor : sig
  type 'a t
  (** The type for CBOR types with OCaml values ['a]. *)

  (** The type for CBOR integers, from [-2{^64}] to [2{^64}-1]: the major type
      and the argument of the head. *)
  type integer =
    | Uint of UInt64.t  (** [Uint n] is the unsigned integer [n]. *)
    | Nint of UInt64.t  (** [Nint n] is the negative integer [-1 - n]. *)

  type literal = [ `Int of int | `Text of string ]
  (** The type for CDDL literals, the values of map keys and of {!val-literal}
      types. A text literal is ASCII and shorter than [2{^16}] bytes. *)

  (** {1:prim Primitives} *)

  val uint : UInt64.t t
  (** [uint] is [uint], major type 0. *)

  val nint : UInt64.t t
  (** [nint] is [nint], major type 1: the value [n] stands for [-1 - n]. *)

  val int : integer t
  (** [int] is [int], [uint / nint]. *)

  val range : min:int64 -> max:int64 -> int64 t
  (** [range ~min ~max] is the integer range [min..max]. Raises
      [Invalid_argument] if [min > max]. *)

  val bytes : string t
  (** [bytes] is [bstr], major type 2. *)

  val text : string t
  (** [text] is [tstr], major type 3: valid UTF-8. *)

  val bool : bool t
  (** [bool] is [bool], the simple values [20] and [21]. *)

  val null : unit t
  (** [null] is [nil], the simple value [22]. *)

  val literal : literal -> unit t
  (** [literal v] is the CDDL literal type [v]. Raises [Invalid_argument] on a
      text literal that is not ASCII or not shorter than [2{^16}] bytes. *)

  val any : string t
  (** [any] is [any]: the bytes of one whole data item, head included. *)

  (** {1:constraints Constraints} *)

  val size : min:int -> max:int -> string t -> string t
  (** [size ~min ~max t] is [t .size (min..max)], counted in bytes. Raises
      [Invalid_argument] unless [t] is {!val-bytes} or {!text}, and
      [0 <= min <= max]. *)

  (** {1:tags Tags} *)

  val tag : int -> 'a t -> 'a t
  (** [tag n t] is [#6.n(t)]. Raises [Invalid_argument] if [n] is negative. *)

  (** {1:arrays Arrays} *)

  val array : ?non_empty:bool -> 'a t -> 'a list t
  (** [array ?non_empty t] is [[* t]], [[+ t]] if [non_empty] (defaults to
      [false]). *)

  val elem : string -> 'a t -> 'a Field.t
  (** [elem name t] is the array entry [name: t]. *)

  val optional_elem : string -> 'a t -> 'a option Field.t
  (** [optional_elem name t] is the array entry [? name: t]. *)

  val tuple : string -> 'f -> ('f, 'r, 'r) Codec.fields -> 'r t
  (** [tuple name make fields] is the rule [name = [ fields ]] of the {!elem}
      and {!optional_elem} entries [fields], in order. Raises [Invalid_argument]
      on no entry, a field not made by {!elem} or {!optional_elem}, a repeated
      name, and an optional entry that can also start the entries after it,
      which evercddl cannot split one way. *)

  (** {1:maps Maps} *)

  val assoc : 'k t -> 'v t -> ('k * 'v) list t
  (** [assoc k v] is [{ * k => v }], its entries in deterministic key order. *)

  val mem : string -> literal -> 'a t -> 'a Field.t
  (** [mem name k t] is the member [name] under the key [k], of type [t]. Raises
      [Invalid_argument] on a text key as {!val-literal} does. *)

  val optional_mem : string -> literal -> 'a t -> 'a option Field.t
  (** [optional_mem name k t] is the member [name] under the key [k], of type
      [t], marked [?]. Raises [Invalid_argument] on a text key as {!val-literal}
      does. *)

  type 'a member
  (** The type for members of an {!exclusive} group of values ['a]. *)

  val member :
    literal ->
    'w t ->
    inject:('w -> 'a) ->
    project:('a -> 'w option) ->
    'a member
  (** [member k t ~inject ~project] is the member under the key [k], of type
      [t]. Raises [Invalid_argument] on a text key as {!val-literal} does. *)

  val exclusive : string -> 'a member list -> 'a option Field.t
  (** [exclusive name ms] is the members [ms] of which at most one is present.
      Raises [Invalid_argument] on fewer than two members and a repeated key. *)

  val keep_unknown : string -> 'k t -> 'v t -> ('k * 'v) list Field.t
  (** [keep_unknown name k v] is [* k => v]: the entries no other member of the
      record matches, in deterministic key order. *)

  val record : string -> 'f -> ('f, 'r, 'r) Codec.fields -> 'r t
  (** [record name make fields] is the rule [name = { fields }] of the members
      [fields]. A key no member matches is refused unless a {!keep_unknown}
      member takes it. Raises [Invalid_argument] on a field not made by {!mem},
      {!optional_mem}, {!exclusive} or {!keep_unknown}, a repeated name, two
      members with one key, and more than one {!keep_unknown}. *)

  (** {1:choices Choices} *)

  type 'a alternative
  (** The type for the alternatives of a choice of values ['a]. *)

  val alternative :
    string ->
    'w t ->
    inject:('w -> 'a) ->
    project:('a -> 'w option) ->
    'a alternative
  (** [alternative name t ~inject ~project] is the alternative [name] of type
      [t]. *)

  val choice : 'a alternative list -> 'a t
  (** [choice cs] is [c1 / c2 / ...] over [cs]; a value matches at most one.
      Raises [Invalid_argument] on an empty list, a repeated alternative name,
      and two alternatives whose types meet as evercddl decides it: two maps
      ({!record} or {!assoc}) always meet, and {!any} meets every type. *)

  val nullable : 'a t -> 'a option t
  (** [nullable t] is [t / nil]. Raises [Invalid_argument] if [t] matches [nil].
  *)

  (** {1:bytes Bytes} *)

  val encoded : 'a t -> 'a t
  (** [encoded t] is [bstr .cbor t]: a byte string whose content is exactly one
      deterministic encoding of a value of [t]. *)

  val containing : 'a typ -> 'a t
  (** [containing t] is a [bstr] whose content is exactly one value of the
      binary type [t]. Raises [Invalid_argument] if [t] is a DER or a CBOR
      codec, which no backend would check there: CBOR content is {!encoded}'s.
  *)

  val keep_bytes : 'a t -> ('a * string) t
  (** [keep_bytes t] is [t] with the bytes of each decoded value; {!codec}'s
      encoder writes the value and ignores the bytes. *)

  (** {1:values Values and codecs} *)

  val map : decode:('w -> 'a) -> encode:('a -> 'w) -> 'w t -> 'a t
  (** [map ~decode ~encode t] is [t] read as ['a]. *)

  val codec : 'a t -> 'a Codec.t
  (** [codec t] is the codec of the deterministic CBOR encoding of [t]. A view
      of it reads each member with {!View.get}, and sets none in place:
      {!View.set} raises [Invalid_argument], since a CBOR head moves every later
      offset. *)

  (** {1:projection Projection to evercddl} *)

  type schema
  (** The type for CDDL modules, the input of evercddl. *)

  val project : string -> 'r Codec.t -> schema
  (** [project m c] is the CDDL module [m] of [c]: [c]'s own rules if [c] is a
      CBOR codec, else the CBOR rules [c]'s fields hold, and those under the
      containings of a DER codec. Raises [Invalid_argument] if [c] holds none.
  *)

  val contained : 'r Codec.t -> Everparse.t list
  (** [contained c] is the 3D schema of each binary codec under a {!containing}
      of [c]. *)

  val name : schema -> string
  (** [name s] is the module name of [s], evercddl's [--mname]. *)

  val filename : schema -> string
  (** [filename s] is the [.cddl] file name of [s]. *)

  val pp : Format.formatter -> schema -> unit
  (** [pp] prints a schema as its [.cddl] text. *)

  val write : outdir:string -> schema list -> unit
  (** [write ~outdir ss] writes the [.cddl] file of each schema in [outdir]. *)
end

(** {1:ascii Bit diagrams}

    RFC-style bit layout diagrams, 32 bits wide, following the conventions of
    {{:https://www.rfc-editor.org/rfc/rfc791}RFC 791}. A field name wider than
    its box is drawn over up to three lines, as
    {{:https://www.rfc-editor.org/rfc/rfc9293#section-3.1}RFC 9293} draws the
    TCP header: broken at its words (CamelCase, [_], spaces), or one letter per
    line in a 1-bit box. A name that does not fit in three lines is drawn as a
    key ([a], [b], ...) and listed under the diagram as [a: Name]. Names are
    never cut, and boxes keep the width of their bits. *)

module Ascii : sig
  val to_string : 'r Codec.t -> string
  (** [to_string c] is the bit diagram of [c]. *)

  val pp : Format.formatter -> 'r Codec.t -> unit
  (** [pp ppf c] formats the bit diagram of [c] on [ppf]. *)
end

(**/**)

(** {1:private Private}

    The internals [wire.ocaml], [wire.rust], [wire.3d], [wire.stubs] and
    [wire.diff] are built on, which change with them. *)

module Private : sig
  module UInt32 = UInt32
  module Unchecked = Unchecked
  module Input_end = Input_end
  module Types = Types

  val typ : 'a typ -> 'a Types.typ
  (** [typ t] is [t] as data. *)

  val of_typ : 'a Types.typ -> 'a typ
  (** [of_typ t] is the wire type of the data [t]. *)

  val expr : 'a expr -> 'a Types.expr
  (** [expr e] is [e] as data. *)

  val of_expr : 'a Types.expr -> 'a expr
  (** [of_expr e] is the expression of the data [e]. *)

  (** Parameters bound by name, for the corpus and the fuzzers. *)
  module Param : sig
    val bind_by_name : string -> int -> Param.env -> Param.env
    (** [bind_by_name name v env] binds the input parameter called [name] to
        [v], without its typed handle. It is [env] if no field reads [name]. *)
  end

  (** The reductions of {!Wire.Reduce} as data, for the generators. *)
  module Reduce : sig
    type 'a t =
      | Sum : int Types.expr -> int t
      | Min : int Types.expr -> int t
      | Max : int Types.expr -> int t
      | Count : bool Types.expr -> int t
      | Any : bool Types.expr -> bool t
      | All : bool Types.expr -> bool t
      | Fold : { init : int; id : int; step : int Types.expr } -> int t
      | Pair : 'a t * 'b t -> ('a * 'b) t

    val of_reduce : 'a Reduce.t -> 'a t
    (** [of_reduce r] is [r] as data. *)

    val pp : Format.formatter -> 'a t -> unit
    (** [pp ppf r] prints [r], each combiner over its expression. *)

    val as_int : 'a Types.expr -> int Types.expr option
    (** [as_int e] is [e] when it is an integer expression. *)

    val as_bool : 'a Types.expr -> bool Types.expr option
    (** [as_bool e] is [e] when it is a condition. *)

    val fields : Types.struct_ -> (string * (int * int)) list
    (** [fields s] is each field of [s] a reduction reads, with its range. *)

    val check : field:(string -> (int * int) option) -> 'a t -> unit
    (** [check ~field r] raises [Invalid_argument] for an expression of [r] that
        {!Wire.Reduce} does not take. *)

    val int_range :
      field:(string -> (int * int) option) -> int Types.expr -> int * int
    (** [int_range ~field e] is the range of the values of [e]. *)

    val accumulates : 'a Types.expr -> bool
    (** [accumulates e] is [true] iff [e] reads the running value of a
        {!constructor-Fold}. *)

    val reads : 'a t -> string list
    (** [reads r] is the fields [r] reads, each once, in order. *)

    val previous : 'a t -> (int Types.expr * int Types.expr) list
    (** [previous r] is the [Previous (first, e)] nodes of [r] in the order they
        are evaluated. *)

    val init : 'a t -> 'a
    (** [init r] is the value of [r] over no record. *)
  end

  (** Top-level expression evaluation, in a context with no field bindings. *)
  module Eval : sig
    type ctx
    (** The type for evaluation contexts. *)

    val empty : ctx
    (** [empty] is the context with no bindings. *)

    val expr : ctx -> 'a Types.expr -> 'a
    (** [expr ctx e] is the value of [e] in [ctx]. *)

    val int_of : 'a Types.typ -> 'a -> int option
    (** [int_of t v] is the value [v] of type [t] as an [int], [None] when it
        does not fit. *)

    val to_int : 'a Types.typ -> 'a -> int
    (** [to_int t v] is like {!val-int_of} but returns the [int] itself. A value
        that does not fit stops at the parse error
        {!Error.constructor-Value_out_of_range}.

        @raise Invalid_argument if [t] has no integer value. *)
  end

  module Expr_compiler = Expr_compiler

  (** Packed bitfield base words. *)
  module Bitfield : sig
    val byte_size : Types.bitfield_base -> int
    (** [byte_size b] is the number of bytes of the base word [b]. *)

    val total_bits : Types.bitfield_base -> int
    (** [total_bits b] is the number of bits of the base word [b]. *)

    val equal : Types.bitfield_base -> Types.bitfield_base -> bool
    (** [equal b b'] is [true] iff [b] and [b'] have the same width and byte
        order. *)

    val read_word : Types.bitfield_base -> bytes -> int -> int
    (** [read_word b buf off] is the base word [b] at [off] in [buf]. *)

    val u32_field_le : bytes -> int -> int -> int -> int
    (** [u32_field_le buf off shift mask] is a field of the little-endian 32-bit
        word at [off]. *)

    val u32_field_be : bytes -> int -> int -> int -> int
    (** [u32_field_be buf off shift mask] is like {!u32_field_le} on a
        big-endian word. *)

    val write_word : Types.bitfield_base -> bytes -> int -> int -> unit
    (** [write_word b buf off w] writes [w] as the base word [b] at [off] in
        [buf]. *)

    val native_bit_order : Types.bitfield_base -> Types.bit_order
    (** [native_bit_order b] is the bit order EverParse 3D packs the base word
        [b] in. *)

    val shift :
      bit_order:Types.bit_order ->
      total:int ->
      bits_used:int ->
      width:int ->
      int
    (** [shift ~bit_order ~total ~bits_used ~width] is the shift of a field of
        [width] bits in a base word of [total] bits, after [bits_used] bits of
        earlier fields. *)

    val extract :
      bit_order:Types.bit_order ->
      total:int ->
      bits_used:int ->
      width:int ->
      int ->
      int
    (** [extract ~bit_order ~total ~bits_used ~width w] is the field at {!shift}
        in the base word [w]. *)
  end

  module Uint_var = Uint_var
  module Shape = Shape
  module Names = Names
  module Layout = Record_layout
  module Cbor_det = Cbor_det

  (** A named or an anonymous field, whatever its type. *)
  type field = Named : 'a Field.t -> field | Anon : 'a Field.anon -> field

  val decl_of_field : field -> Types.field
  (** [decl_of_field f] is the declaration of [f]. *)

  (** The 3D plumbing of [wire.3d] and [wire.stubs]. *)
  module Everparse : sig
    type t = Everparse.t
    type mode = Everparse.mode
    type struct_ = Types.struct_

    type decl
    (** The type for 3D top-level declarations. *)

    type decl_case
    (** The type for the cases of a 3D casetype declaration. *)

    type module_
    (** The type for 3D modules. *)

    val module_ : t -> module_
    (** [module_ s] is the 3D module of [s]. *)

    val wire_size : t -> int option
    (** [wire_size s] is the size of the records of [s], [None] if it varies. *)

    val source : t -> struct_ option
    (** [source s] is the struct [s] was projected from, [None] for a schema
        wrapping a raw module. *)

    val validate_output_name : string -> unit
    (** [validate_output_name name] raises [Invalid_argument] unless [name] is a
        portable ASCII identifier, as {!Wire.Everparse.filename} requires. *)

    val uses_wire_ctx : t -> bool
    (** [uses_wire_ctx s] is [true] iff [s] declares the [WireCtx] extern
        typedef, as every schema {!Wire.Everparse.project} gives does. Its C
        header then includes [<Name>_ExternalTypedefs.h]. *)

    type visitor_field = {
      name : string;
      idx : int;
      c_type : string;
      setter : string;
      val_c_type : string;
    }
    (** The type for the members of a schema's visitor, from which its typed
        struct and its [<Name>Set*] dispatchers are written. *)

    val visitor_member : string -> string
    (** [visitor_member name] is the visitor struct member a field named [name]
        takes: [name] escaped against C's keywords and the macros of the headers
        the visitor includes ([int_], [NULL_], and [int__] for [int_]), so
        distinct names stay distinct members. *)

    val visitor_fields : t -> visitor_field list
    (** [visitor_fields s] enumerates the visitor's members in index order: the
        named fields of the source struct in declaration order and the scalars
        of the codecs it embeds, named by path. A name or path that spells one
        of a member before it takes the first of [<path>_2], [<path>_3], ...
        that no other member takes: [ip_src] then [ip.src] are [ip_src] and
        [ip_src_2]. It is [[]] for a schema with no source struct. *)

    val visitor_setters : t -> (string * string) list
    (** [visitor_setters s] is each [WireSet*] setter [s] calls, once, as a
        [(setter, val_c_type)] pair. *)

    val entrypoint_struct : t -> struct_ option
    (** [entrypoint_struct s] is the entrypoint typedef struct of [s], if any.
    *)

    val extern_fn_names : t -> string list
    (** [extern_fn_names s] is the name of each extern function [s] declares. *)

    (** The type for the action form of a 3D field. *)
    type field_action_form = No_action | On_act | On_success

    val equal_field_action_form : field_action_form -> field_action_form -> bool
    (** [equal_field_action_form a b] is [true] iff [a] and [b] are the same
        form. *)

    val field_action_forms :
      struct_ -> (string option * bool * field_action_form) list
    (** [field_action_forms st] is each field of [st] as
        [(name, is_bitfield, form)]: a bitfield carries {!constructor-On_act}, a
        scalar {!constructor-On_success} and an anonymous field
        {!constructor-No_action}. *)

    (** 3D written by hand. *)
    module Raw : sig
      (** The 3D declarations and structs a codec does not build, and the
          struct-level forms of {!Wire.Everparse.project}. *)

      type nonrec struct_ = struct_
      type nonrec field = field
      type nonrec decl = decl
      type nonrec decl_case = decl_case
      type nonrec module_ = module_
      type nonrec t = t

      val typedef :
        ?entrypoint:bool ->
        ?export:bool ->
        ?output:bool ->
        ?extern_:bool ->
        ?doc:string ->
        struct_ ->
        decl
      (** [typedef s] is the typedef declaration of [s]. *)

      val define : string -> int -> decl
      (** [define name n] is the integer definition [#define name n]. *)

      val extern_fn : string -> param list -> 'a typ -> decl
      (** [extern_fn name params t] is the declaration of the extern function
          [name] a 3D action calls. *)

      val extern_probe : ?init:bool -> string -> decl
      (** [extern_probe name] is the declaration of the extern probe [name]. *)

      val enum_decl : string -> (string * int) list -> 'a typ -> decl
      (** [enum_decl name cases t] is the enum declaration [name] of [cases]
          over [t]. *)

      val decl_case : int -> 'a typ -> decl_case
      (** [decl_case tag t] is the case of a casetype declaration for [tag]. *)

      val decl_default : 'a typ -> decl_case
      (** [decl_default t] is the default case of a casetype declaration. *)

      val casetype_decl :
        string -> param list -> 'a typ -> decl_case list -> decl
      (** [casetype_decl name params tag cases] is the casetype declaration
          [name]. *)

      val module_ : ?doc:string -> decl list -> module_
      (** [module_ decls] is the 3D module of [decls]. *)

      val to_3d : ?enum_as_type:bool -> module_ -> string
      (** [to_3d ~enum_as_type m] is the 3D text of [m]. With [enum_as_type]
          (defaults to [false]) an enum field is written as its 3D enum type
          instead of its base type refined to the enum's values. *)

      val to_3d_file : ?enum_as_type:bool -> string -> module_ -> unit
      (** [to_3d_file ~enum_as_type file m] writes [to_3d ~enum_as_type m] to
          [file]. *)

      val struct_of_codec : 'r Codec.t -> struct_
      (** [struct_of_codec c] is the 3D struct of [c]. *)

      val project_struct : ?mode:mode -> struct_ -> t
      (** [project_struct ?mode s] is {!project} on an already-lowered struct.
      *)

      val field :
        string -> ?constraint_:bool expr -> ?action:Action.t -> 'a typ -> field
      (** [field name t] is the field [name] of type [t]. *)

      val anon_field : 'a typ -> field
      (** [anon_field t] is an anonymous field of type [t]. *)

      val field_ref : field -> int expr
      (** [field_ref f] is the value of the named field [f] as an expression. *)

      val struct_ : string -> field list -> struct_
      (** [struct_ name fields] is the struct [name] of [fields], with no
          parameter. *)

      val struct_name : struct_ -> string
      (** [struct_name s] is the name of [s]. *)

      val field_names : struct_ -> string list
      (** [field_names s] is the name of each named field of [s], in order. *)

      (** What the [Ffi] visitor member of a field holds: an integer, a 64-bit
          integer, the bits of a float, or the offset of the field from the
          start of the record (for FFI stub generation). *)
      type ocaml_kind = Int | Int64 | Float32 | Float64 | Offset

      val field_kinds : struct_ -> (string * ocaml_kind) list
      (** [field_kinds s] is each field of [s] with a visitor member and what
          its member holds. A field absent in every record ([~present:false])
          has none. *)

      val members : struct_ -> (string * string) list
      (** [members s] is the visitor member of each field of [s] that has one,
          by the field's name, as {!visitor_fields} names it: [ip_src_2] for
          [ip_src] after [ip.src]. It is not escaped ({!visitor_member}). *)

      type int_slot = { width : int; endian : endian }
      (** The type for the byte width and order of a whole-byte integer field.
      *)

      type field_seed = { field : string; slot : int_slot; values : int64 list }
      (** The type for a field and the wire values its declaration names. *)

      val int_slots : struct_ -> (string * int_slot) list
      (** [int_slots s] is the byte slot of every named whole-byte integer field
          of [s], in declaration order. Bitfields (their base word is shared),
          floats, byte spans and composites have no slot of their own and are
          left out. *)

      val field_seeds : struct_ -> field_seed list
      (** [field_seeds s] is, for each field of {!int_slots} that a refinement
          of [s] compares against a value, its slot and those values: the
          constant of an equality or an inequality, the values either side of an
          ordering boundary and the members of a closed enum. A refinement
          counts for the field it compares, wherever the projection puts it. A
          casetype's slot is its tag's and its values the case indices. A
          {!val-byte_array_where}'s slot is one byte and its values those its
          per-byte condition compares the byte with. The values are candidates:
          the codec decides which it accepts. *)

      val struct_project : struct_ -> name:string -> keep:field list -> struct_
      (** [struct_project s ~name ~keep] is [s] named [name], with every field
          not in [keep] anonymous. *)

      val struct_params : struct_ -> param list
      (** [struct_params s] is the formal parameters of [s]. *)

      val input_param_names : struct_ -> string list
      (** [input_param_names s] is the name of each input parameter of [s], in
          the order the generated validator and its wrapper take them. *)

      val input_param_c_types : struct_ -> string list
      (** [input_param_c_types s] is the C type of each input parameter of [s],
          as the generated validator wrapper takes it:
          [["uint8_t"; "uint16_t"]]. *)

      val param_c_types :
        struct_ -> [ `Input of string | `Output of string ] list
      (** [param_c_types s] is, for each parameter of [s] in declaration order,
          its C type: an input's is the type the generated validator wrapper
          takes ({!input_param_c_types}), an output's the type of the cell the
          wrapper takes a pointer to. *)

      val struct_typ : struct_ -> unit typ
      (** [struct_typ s] is [s] as a wire type. *)

      val param : string -> 'a typ -> param
      (** [param name t] is the input parameter [name] of type [t]. *)

      val mutable_param : string -> 'a typ -> param
      (** [mutable_param name t] is the output parameter [name] of type [t]. *)

      val param_struct :
        string -> param list -> ?where:bool expr -> field list -> struct_
      (** [param_struct name params ~where fields] is the struct [name] of
          [fields] over [params]. *)

      val apply : 'a typ -> int expr list -> 'a typ
      (** [apply t args] is the parameterised type [t] applied to [args]. *)

      val type_ref : string -> 'a typ
      (** [type_ref name] is the type named [name]. *)

      val qualified_ref : string -> string -> 'a typ
      (** [qualified_ref m name] is the type [m.name]. *)

      val pp_typ : Format.formatter -> 'a typ -> unit
      (** [pp_typ ppf t] prints the 3D syntax of [t] on [ppf]. *)

      val pp_module : Format.formatter -> module_ -> unit
      (** [pp_module ppf m] prints the 3D text of [m] on [ppf]. *)

      val struct_size : struct_ -> int option
      (** [struct_size s] is [Some n] if every record of [s] takes [n] bytes. *)

      val of_module : name:string -> module_:module_ -> wire_size:int -> t
      (** [of_module ~name ~module_ ~wire_size] is the schema [name] of the 3D
          module [module_]. *)
    end
  end

  type validator
  (** The type for validators of a [Types.struct_], which build no record. *)

  val validator_of_struct : Types.struct_ -> validator
  (** [validator_of_struct s] compiles [s] into a validator. *)

  val validate_struct : validator -> bytes -> int -> (unit, Error.t) result
  (** [validate_struct v buf off] runs the validator [v] on the struct at [off],
      answering its error as a value. *)

  val struct_size_of : validator -> bytes -> int -> int
  (** [struct_size_of v buf off] is the size of the struct at [off] in [buf]. *)

  val struct_min_size : validator -> int
  (** [struct_min_size v] is the fewest bytes a struct of [v] takes. *)

  val wire_size_info_of_validator :
    validator -> [ `Fixed of int | `Variable of bytes -> int -> int ]
  (** [wire_size_info_of_validator v] is [`Fixed n] if every struct of [v] takes
      [n] bytes, else [`Variable size], [size buf off] the size of the struct at
      [off]. *)

  (** Bit diagrams of a struct. *)
  module Ascii : sig
    val of_struct : Types.struct_ -> string
    (** [of_struct s] is the bit diagram of [s]. *)

    val pp_struct : Format.formatter -> Types.struct_ -> unit
    (** [pp_struct ppf s] prints the bit diagram of [s] on [ppf]. *)
  end

  (** Support for code generated from a codec by [Wire_ocaml]. *)
  module Gen : sig
    val to_struct : 'r Codec.t -> Types.struct_
    (** [to_struct t] is the description [t] is built from. *)

    val paths : 'r Codec.t -> ('f, 'k, 'r) Codec.fields -> string list list
    (** [paths t fields] is the path of each of [fields], the names of the
        fields from [t] down. Raises [Invalid_argument] if a field is not one of
        [t]'s, as {!View.get} does. *)

    val digest : 'r Codec.t -> string
    (** [digest t] names the shape of [t]: its fields, their types and
        constraints, every expression in full, and the version of what generated
        code assumes of it. *)

    val check : 'r Codec.t -> string -> unit
    (** [check t d] raises [Invalid_argument] unless [digest t = d]. *)

    type 'b field_k = {
      k : 'a. 'a Types.typ -> (bytes -> int -> ('a, Error.t) result) -> 'b;
    }
    (** A use of a field's reader, whatever the field's type. *)

    val with_field_reader : 'r Codec.t -> string -> 'b field_k -> 'b option
    (** [with_field_reader t name k] is [k.k ty r], where [r] is the reader the
        decoder reads the field [name] of [t] with and [ty] its type, or [None]
        when [t] has no field [name]. *)

    (** {2:maps Maps} *)

    type ('w, 'a) map = {
      dec : at:int -> 'w -> 'a;
      get : at:int -> field:string -> 'w -> ('a, Error.t) result;
      enc : 'a -> 'w;
    }
    (** A map's decoder and encoder over its raw wire value. [dec] is for a
        value the record's check accepted; [get] answers the error of any other,
        at [at] and under the name it is given. *)

    val map_int : 'a typ -> (int, 'a) map
    (** [map_int t] is the map [t] over an integer up to 16 bits wide or a
        bitfield, read as an [int]. Raises [Invalid_argument] for any other [t].
    *)

    val map_int32 : 'a typ -> (int32, 'a) map
    (** [map_int32 t] is the map [t] over a 32-bit integer. *)

    val map_id : 'a typ -> int option
    (** [map_id t] identifies the map [t] among every map built, [None] when [t]
        is not a map. *)

    val check_map : 'r Codec.t -> string -> 'a typ -> unit
    (** [check_map c name t] raises [Invalid_argument] unless the field [name]
        of [c] is the very value [t]. *)

    val scan : 'r Codec.t -> bytes -> int -> int -> int64 array option
    (** [scan c buf off len] is the outputs of the record in the [len] bytes at
        [off], which the codec accepts on their own, or [None]: each named
        scalar field, and for each optional field its presence as [1L] or [0L],
        in declaration order, an absent field [0L]. *)

    val frames :
      name:string ->
      bytes ->
      int ->
      int ->
      stride:int ->
      init:'a ->
      ('a -> int -> int -> 'a) ->
      'a
    (** [frames ~name buf off len ~stride ~init f] folds [f] over the offset and
        the length of each of the [len / stride] frames of [stride] bytes at
        [off]. Raises [Invalid_argument], naming [name], on bad bounds. *)

    val index :
      name:string ->
      offs:int array ->
      lens:int array ->
      init:'a ->
      ('a -> int -> int -> 'a) ->
      'a
    (** [index ~name ~offs ~lens ~init f] folds [f] over the frames of an index.
        Raises [Invalid_argument], naming [name], if [offs] and [lens] differ in
        length. *)
  end

  (** The fast paths of a codec's check, for the fuzzer. *)
  module Testing : sig
    val general : 'r Codec.t -> 'r Codec.t
    (** [general t] is [t] with every fast path off. *)

    val fresh : 'r Codec.t -> 'r Codec.t
    (** [fresh t] is [t] not yet compiled. *)

    val paths : 'r Codec.t -> string list
    (** [paths t] names the fast paths compiling [t] selected. *)

    val staged_intervals : 'r Codec.t -> bytes -> int -> (bool * bool) option
    (** [staged_intervals t buf off] is the answer of the staged word tests of
        the check pass of [t] on the record at [off] in [buf], paired with the
        answer of the interval scan they stand for. [None] when the check pass
        of [t] has no staged word tests or [buf] does not hold the record's
        frame at [off]. *)

    val all_paths : string list
    (** [all_paths] is every name {!paths} answers. *)
  end

  val param_name : param -> string
  (** [param_name p] is the name of [p]. *)

  val param_is_mutable : param -> bool
  (** [param_is_mutable p] is [true] iff [p] is an output parameter. *)

  val param_c_type : param -> string
  (** [param_c_type p] is the C type of [p], such as ["uint16_t"]. *)

  val ml_type_of : 'a typ -> string
  (** [ml_type_of t] is the OCaml type of [t] in the FFI stubs. *)

  val c_type_of : 'a typ -> string
  (** [c_type_of t] is the C type of [t] in the FFI stubs. *)
end
