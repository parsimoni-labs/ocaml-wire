(** OCaml code generated from a codec.

    [Wire_ocaml] writes the {e generated} form of a codec: an OCaml module with
    the concepts of the interpreted form, {!Wire.View}, under the same names.
    {{!page-api.forms}The API guide} lists each function of one form beside the
    other, and {{!modules}the generated module} gives the signatures every
    module meets:
    - [check buf ~off] is a view of type [t], or the codec's error, as
      [View.check packet buf ~off] is;
    - each field is a function of a view named after it, its accessor:
      [Space_packet.apid v] is [View.get v apid];
    - [set_<field> v x] writes a field that no check reads, in place;
    - [sub_<field> v] is the view {!Wire.View.sub} answers of the record a field
      holds;
    - [decode] and [encode] copy a whole record;
    - each fold {!Wire_gen.val-fold} declares, [fold] by default, has its iter
      beside it, [iter] by default.

    Each offset is a constant, so a field at a constant place is one load. The
    code holds no integer literal wider than 31 bits, so js_of_ocaml and
    wasm_of_ocaml compile it as written. A module that reads a 32-bit field, the
    bits of a 32-bit float or a {!Wire.uint} of 4 bytes or more into an [int]
    raises [Invalid_argument] when it loads on a target whose [int] has 32 bits
    or fewer. An expression that can leave the native [int], or that reads a
    64-bit field, is computed on 64 bits, unsigned, as the codec and 3D compute
    it.

    {b Runtime.} The module links [wire.runtime], not [wire], and needs no codec
    at run time. Its integer carriers are those of [Wire_runtime], which [wire]
    re-exports: a {!Wire.uint64} is a [Wire_runtime.UInt64.t], a {!Wire.uint} or
    a {!Wire.uint_var} a [Wire_runtime.UInt63.t]. Its error is
    [Wire_runtime.Error.t], which is {!Wire.Error.t}, with the value the codec
    answers. Two modules link more:
    - a module generated with [~maps] links [wire], since its maps are [Wire]
      values;
    - a module whose codec holds a byte slice links [bytesrw], for the
      [Bytesrw.Bytes.Slice.t] it hands out.

    A generator executable declares its modules with {!v} and hands them to
    {!main}, which writes the files a dune rule's command line names:
    {v
    (* gen.ml *)
    let () =
      let folds = [ Wire_gen.fold Codec.[ Space.apid ] ] in
      Wire_ocaml.(main [ v ~folds Space.packet_codec ])
    v}
    {v
    (rule
     (targets space_packet.ml space_packet.mli)
     (action (run ./gen.exe %{targets})))
    v}
    The text is not laid out as ocamlformat would: a project that commits the
    module pipes it through [ocamlformat --impl --name=FILE -] (and [--intf] for
    the interface) in that rule, and keeps it current with a runtest [diff] and
    [dune promote]. *)

type target = [ `OCaml | `OxCaml ]
(** The type for the compilers a module is generated for. [`OxCaml] adds
    [[@zero_alloc]] checks on the record write [encode] calls and on the walk
    [check] runs, holds the values its walks read as unboxed [int64_u], and
    takes some buffers [local] ({!modules}). *)

(** {1:generating Generating} *)

type t
(** The type for the module generated from a codec. *)

val v :
  ?name:string ->
  ?target:target ->
  ?simd:bool ->
  ?folds:'r Wire_gen.fold list ->
  ?reduces:Wire_gen.reduce list ->
  ?maps:Wire_gen.map list ->
  'r Wire.Codec.t ->
  t
(** [v ~name ~target ~simd ~folds ~reduces ~maps c] is the module of [c], which
    never refers to [c]:
    - [name] is its name (defaults to the codec's name split at its words and
      lower-cased: [CapturedIPv4] is [captured_ipv4]);
    - [target] is the compiler it is for (defaults to the one the generator runs
      on);
    - [folds] and [reduces] give it a function each (default to none);
    - [maps] (defaults to none) names the {!Wire.map}s it calls: a field under
      one of them holds the map's OCaml type, its accessor, the decoders and the
      folds call the map's decoder by its path, and [encode] its encoder.
      [check] and the reductions call neither;
    - [simd] (defaults to [false]) gives it SIMD code, below.

    A field under a map [maps] does not name, a {!Wire.lookup} or
    {!Wire.variants} among them, holds its value on the wire, whose index bound
    or cases the check tests, and one under a {!Wire.bit} holds the [bool] it
    decodes to, written as [1] for [true]. The module then calls none of the
    map's functions.

    Each input parameter of [c] ({!Wire.Param.val-input}) is a labelled
    argument, after [~off], of [check], [decode], [encode] and [size], in the
    carrier of its type; the view holds it. Each output parameter
    ({!Wire.Param.val-output}) is an accessor of the view, which runs the
    actions of the record again: it answers what {!Wire.Param.get} reads once
    {!Wire.Codec.decode} has set it. [encode] runs no action.

    With [~simd:true], for the OxCaml target on arm64 or amd64:
    - a 4-byte record whose fields each sit in one byte, unsigned and with no
      check, enum or map, also gets [X4], four records in the lanes of a SIMD
      register;
    - a reduction over records of which every [min_size] bytes pass the check,
      whose fields each sit in a byte of the first four, reads several records
      at a time, back to back or in slots, with additions, subtractions, bitwise
      operations, constant shifts, comparisons and [previous]. It reads sixteen
      at a time, each in an 8-bit lane, where its fields share one byte, it has
      no sum, and every value it compares, shifts right, takes the minimum or
      maximum of or carries to the next record lies in [[0, 255]]. It reads four
      at a time otherwise, each in a 32-bit lane, where those values lie in
      [\[0, 2{^32})] and those it sums or takes the minimum or maximum of lie
      below [2{^31}].

    The module then needs the runtime's [Vec], which exists on OxCaml for arm64
    (NEON) and amd64 (SSE) only.

    Raises [Invalid_argument], naming the field and the reason, for a codec no
    module covers:
    - parameters of a record another holds, or a parameter that is not an
      integer of at most 32 bits or whose name is [buf], [off], [len] or [r];
    - an action on a field at no constant offset, or on a bitfield whose word
      holds the next field;
    - a field of a type the module does not read: a repetition of elements of
      variable size, a union with no default case, a tag no [int] holds;
    - a map [maps] names of a 64-bit integer, a float or a {!Wire.uint}, or a
      lookup of one, and a field under a map [maps] names in a case of a
      casetype or a union, or in the elements of an array;
    - two fields that would define the same OCaml name, naming both;
    - [~simd:true] on a codec the module does not cover, or with the [`OCaml]
      target;
    - a fold of a codec with input parameters;
    - a field of a fold that is not one of [c]'s, or that is a field of bytes, a
      {!Wire.uint_var} whose size the record gives, an array, a repeat or a
      field that holds a record;
    - a casetype or a union of a fold after a field of variable size, with a
      case holding a record that reads to the end of its window, or with a
      default case whose tag is not a field of [c];
    - two fields of a fold that give one label, two folds of one name, two folds
      whose names or iters' names clash, a fold whose name is not a value name
      or whose name or iter's name is one the module defines, and a reduction as
      a fold;
    - a reduction whose expressions {!Wire.View.reduce} refuses, or of a codec
      with input parameters. *)

val name : t -> string
(** [name t] is the name of [t]'s module: its file is [name t ^ ".ml"]. *)

val to_ml : t -> string
(** [to_ml t] is the source of [t]'s module. *)

val to_mli : t -> string
(** [to_mli t] is the interface of [to_ml t]: the module's public API, each
    value documented from the codec. On OxCaml it states the modes and the
    [[@zero_alloc]] checks of the implementation. *)

val gen : t -> Wire_gen.t
(** [gen t] is [t] declared for every language: the same name, codec, folds,
    reductions, maps and [~simd], which {!Wire_gen.ir} lowers. *)

val main : t list -> unit
(** [main ts] is a generator's command line, [gen.exe FILE...]. It writes each
    [FILE], [<name>.ml] or [<name>.mli], the module of [ts] named [<name>] or
    its interface; anything after the extension is ignored, so [stack.ml.raw] is
    the module [stack] too. It exits with status 2 and a message, before it
    writes any file, on a file that names no module of [ts]. *)

(** {1:modules The generated module}

    The signatures every module {!v} writes meets, so a test ascribes it to
    them: [module _ : Wire_ocaml.FIXED = Space_packet]. The codec's fields give
    the rest:
    {ul
     {- [<field> v], the accessor of each named field, is its value as the codec
        decodes it: one load for a field at a constant place inside the bytes
        the check guarantees. An accessor named as a value the module defines
        ([size], [check], [decode], ...) takes a trailing ['_'], as a keyword
        does. As {!Wire.View.get} does:
        - an optional field answers an option, [None] where it is absent;
        - a field that holds a record answers that record, of its submodule's
          [record] type, and [sub_<field> v] its view, with no copy, both [None]
          where the layer is absent;
        - a field that takes the rest of its bytes ({!Wire.all_bytes},
          {!Wire.all_zeros}) or ends at a zero byte ({!Wire.zeroterm},
          {!Wire.zeroterm_at_most}) answers a [string]: the bytes to the end of
          the view's window, or of the region of its record that holds it, or
          those before the first zero byte, and [""] where they are not what the
          field holds;
        - an array or a repeat ({!Wire.array}, {!Wire.Field.repeat}) answers the
          list of its elements, an element that is a record the view of its
          submodule, and [check] runs the checks of every element.
     }
     {- [set_<field> v x], for each field at a constant place that no
        constraint, enum, size, presence or where clause reads, writes [x] in
        place, so the record still passes its check, and raises
        [Invalid_argument] on a value the field cannot hold. [encode] writes any
        other field.
     }
     {- One submodule per codec a field holds, named after that codec
        ([StackIPv4] is [Stack_ipv4]) and written once however many fields hold
        it. It meets {!RECORD} and has the accessors and the setters of its own
        fields.
     }
    }

    A view of a record with a field that ends where its window does, or that
    holds a record with one, holds the end of its window, the [len] bytes
    [check] was given, and the view of a record it holds the end of the region
    around that record. A view of any other record holds its buffer and its
    offset alone.

    The signatures are those of the [`OCaml] target. A module for [`OxCaml]
    answers the same values, with these modes:
    - [check] answers a global [result]; flambda2, inlining [check] where its
      answer is matched, builds neither the view nor its [Ok], and finds the
      error of a refused record out of line;
    - every accessor and setter takes [t @ local], and an accessor of an integer
      or a presence is [[@zero_alloc]];
    - [decode] and [encode] of a module that holds a record of constant size
      take [bytes @ local], and its [encode] takes its record [@ local] where
      every field is an immediate;
    - [fold], and [decode] and [encode] of a module that walks its record, take
      their buffer global.

    A function of a [local] value is not a function of a global one, so such a
    module meets a copy of these signatures with those modes, and a test
    ascribes it to that copy. *)

(** The records of a codec and their views, which every module and submodule
    has. *)
module type RECORD = sig
  type t
  (** The type for the views of the records that passed their check: a buffer
      and the offset of a record in it. *)

  type record
  (** The type for the records, decoded: an optional field is an option, a field
      that holds a record that record's submodule's [record]. *)

  val size : record -> int
  (** [size r] is the number of bytes [r] takes encoded. *)

  val pp : Format.formatter -> record -> unit
  (** [pp ppf r] prints an unspecified representation of [r] on [ppf]. *)
end

(** A module, whatever the size of its codec. *)
module type S = sig
  include RECORD

  val encode : record -> bytes -> off:int -> unit
  (** [encode r buf ~off] writes [r] at [off] in [buf]. Raises
      [Invalid_argument] where {!Wire.Codec.encode} does. *)
end

(** A module of a codec of constant size. *)
module type FIXED = sig
  include S

  val fixed_size : int
  (** [fixed_size] is the bytes every record takes, as {!Wire.Codec.fixed_size}
      answers it. *)

  val check : bytes -> off:int -> (t, Wire.Error.t) result
  (** [check buf ~off] is the view of the record at [off] in [buf], or the error
      {!Wire.View.check} answers for the same bytes. It never raises: a negative
      [off] or a record [buf] does not hold is an
      {!Wire.Error.type-kind.constructor-Unexpected_eof} at [off]. *)

  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  (** [decode buf ~off] is the record at [off] in [buf], or the error
      {!Wire.Codec.decode} answers for the same bytes: a negative [off] is an
      {!Wire.Error.type-kind.constructor-Unexpected_eof} at [off]. *)
end

(** A module of a codec of variable size, which checks a record in its window.
*)
module type VARIABLE = sig
  include S

  val min_size : int
  (** [min_size] is the fewest bytes a record takes, as {!Wire.Codec.min_size}
      answers it. *)

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
  (** [check ~len buf ~off] is the view of the record at [off] in the [len]
      bytes there (defaults to the bytes from [off] to the end of [buf]), or the
      error {!Wire.View.check} answers for those bytes. It never raises: a
      negative [off] or a window [buf] does not hold is an
      {!Wire.Error.type-kind.constructor-Unexpected_eof} at [off]. *)

  val decode : ?len:int -> bytes -> off:int -> (record, Wire.Error.t) result
  (** [decode ~len buf ~off] is the record at [off] in the [len] bytes there
      (defaults to the bytes from [off] to the end of [buf]), or the error
      {!Wire.Codec.decode} answers for those bytes: it reads no byte after them,
      and a negative [off] or a window [buf] does not hold is an
      {!Wire.Error.type-kind.constructor-Unexpected_eof} at [off]. *)
end

(** The fold [fold] of a module generated with
    [~folds:[ Wire_gen.fold fields ]], and the iter [iter] beside it. *)
module type FOLD = sig
  type 'r visitor
  (** The type for the function of the fields of the {!val-fold}, each labelled
      by its path, ending in ['r]: [l1:x1 -> ... -> ln:xn -> 'r]. A test
      substitutes it to ascribe a module:
      [module _ : FOLD with type 'r visitor := apid:int -> 'r = Space_packet].
  *)

  val fold :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    bytes ->
    init:'acc ->
    f:('acc -> 'acc visitor) ->
    ('acc, Wire.Error.t * 'acc) result
  (** [fold buf ~init ~f] is {!Wire.View.fold} of the module's codec and fields:
      the records lie back to back from offset [0], in slots of [stride] bytes,
      or in the frames of [lens.(i)] bytes at [offs.(i)]; a refused record stops
      the fold with [Error (e, acc)], or in slots or frames is [invalid acc].
      Raises [Invalid_argument] as that fold does. *)

  val iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    f:unit visitor ->
    (unit, Wire.Error.t) result
  (** [iter buf ~f] is {!Wire.View.iter} of the module's codec and fields: the
      records of {!val-fold}, through the same loops, [f] called on the fields
      of each that passes; a refused record stops it with [Error e], or in slots
      or frames calls [invalid ()]. Raises [Invalid_argument] as {!val-fold}
      does. *)
end

(**/**)

(** {1:private Private}

    The printer, the plan, the outputs and the views a module is written from,
    for the tests, the F* proof of a fold and the Hardcaml backend. *)

(** The printer of a code tree, for the tests that print trees built by hand. *)
module Print : sig
  val ml : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
  (** [ml target m] is the implementation of [m] for [target]. *)

  val mli : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
  (** [mli target m] is the interface of [ml target m]. *)
end

val outputs : 'r Wire.Codec.t -> (string * bool) list
(** [outputs c] is the outputs a fold of [c] hands out, in declaration order:
    each named scalar field, its name the path of field labels joined with
    ['_'], and for each optional field [<path>_present], flagged [true]. A field
    in an anonymous one is checked but not an output. A field's label is the
    OCaml name the module gives it, its record field and its accessor unless the
    module defines that name ({!modules}), for either target: the field's name
    lower-cased, any character other than a letter, a digit or ['_'] turned into
    ['_'], prefixed with ["f_"] when that is empty or starts with a digit, and
    suffixed with ['_'] when it is a keyword of OCaml or of OxCaml, so the code
    for the default target compiles on an OxCaml compiler too. Where two fields
    of one record get one label, as [X] and [x] do, the first keeps it and each
    later one takes the first of [<label>_2], [<label>_3], ... that no field of
    the record gets: [X] and [x] are [x] and [x_2], in its record type, its
    accessors, its setters and the labels of its folds. Raises
    [Invalid_argument] for a codec no fold covers. *)

(** The views of a module, its accessors as the tests and the proofs name them.
*)
module Views : sig
  type t = { module_name : string option; members : member list }
  (** The views of a record: its module, [None] for the codec's own, and its
      accessors in declaration order. *)

  (** An accessor and the output of {!outputs} it reads. *)
  and member =
    | Int of {
        name : string;
        output : string;
        carrier : string option;
        presence : string option;
      }
        (** An integer field of up to 32 bits, and the module of its accessor's
            type when that is not [int]: ["Wire_runtime.UInt16"] for a 16-bit
            integer, ["Bool"] for a {!Wire.bit}. With the output of its
            [presence], the field is optional and its accessor answers an
            option. *)
    | Num of {
        name : string;
        output : string;
        bits : string;
        presence : string option;
      }
        (** A 64-bit integer, a float or a [uint] field, whose accessor answers
            a [Wire_runtime.UInt64.t], an [int64], a [float] or a
            [Wire_runtime.UInt63.t], in an option where it has a [presence]:
            [bits] is the OCaml function from that value to the [int64] a fold
            holds the field as, its bits for a float. *)
    | Record of { name : string; presence : string option; view : t }
        (** A field that holds a record, with the output of its presence when it
            is optional: its accessor [name] answers the record copied, and
            [sub_<name>] its view. *)
    | Bytes of { name : string; slice : bool; presence : string option }
        (** A named field of bytes, which no fold hands out: a
            [Bytesrw.Bytes.Slice.t] when [slice], a [string] otherwise, in an
            option where it has a [presence]. *)
    | Uint of { name : string; presence : string option }
        (** A [uint_var] whose size the record gives, which no fold hands out: a
            [Wire_runtime.UInt63.t], in an option where it has a [presence]. *)
    | Elements of { name : string; presence : string option }
        (** An array or a repeat, which no fold hands out: the list of its
            elements, in an option where it has a [presence]. *)
    | Cases of { name : string; module_name : string; arms : case list }
        (** A casetype or a union: the module of the variant its accessor
            answers in an option, and its cases. *)

  and case = {
    ctor : string;
    tag : int option;
    present : string;
    body : member option;
  }
  (** A case: its constructor, its tag, [None] for the default, which carries
      the tag before its body, the output of its presence, and its body, a
      member named [""], [None] where it has none. *)

  val v : 'r Wire.Codec.t -> t
  (** [v c] is the views the module of [c] has. Raises [Invalid_argument] for a
      codec no fold covers. *)
end

(** {1:plan The plan}

    The checked plan both generators print, for backends of other languages:
    nodes in the order a codec checks them, over variables unique in the plan.
*)

module Plan = Wire_gen.Plan
