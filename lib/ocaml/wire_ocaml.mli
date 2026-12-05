(** OCaml code generated from a codec.

    [Wire_ocaml] writes the {e generated} form of a codec: an OCaml module with
    the concepts of the interpreted form, the views of {!Wire.View}, under the
    same names. [check], which answers a view of type [t] or the codec's error,
    and [decode], [validate] and [encode] are values of the module; each field
    is a function of a view named after it, its accessor, with [set_<field>]
    beside it where a store keeps the record valid; and the module has the folds
    named when it is generated, [fold] by default, each with its iter beside it,
    [iter] by default. Switching from one form to the other is a rename:
    [View.check packet buf ~off] is [Space_packet.check buf ~off], and
    [View.get v apid] is [Space_packet.apid v]. {{!modules}The generated module}
    gives the signatures every module meets.

    The module states each offset as a constant, so the compiler sees
    straight-line loads and stores, and a field at a constant place is one load.
    Its code holds no integer literal wider than 31 bits, so js_of_ocaml and
    wasm_of_ocaml compile it as written; a module that reads a 32-bit field, the
    bits of a 32-bit float or a {!Wire.uint} of 4 bytes or more into an [int]
    raises [Invalid_argument] when it loads on a target whose ints have 32 bits
    or fewer. An expression in a constraint or a [where] clause that can leave
    the native int, or that reads a field of 64 bits, is computed on 64 bits, as
    unsigned integers, as the codec and 3D compute it.

    {b Runtime.} The module links [wire.runtime] only, not [wire], and needs no
    codec at run time. Its integer types are [Wire_runtime.UInt8.t] and the
    like, which are {!Wire.UInt8.t} and the like where [wire] is linked: a
    {!Wire.uint64} is a [Wire_runtime.UInt64.t], a {!Wire.int64} an [int64], a
    float a [float], and a {!Wire.uint} or a {!Wire.uint_var} a
    [Wire_runtime.UInt63.t], which is [Optint.Int63.t]. It answers
    [Wire_runtime.Error.t], which is {!Wire.Error.t}, with the value the codec
    answers. The exceptions are a module generated with [~maps], whose maps are
    [Wire] values, so it links [wire]; and a module whose codec holds a byte
    slice, which it hands out as a [Bytesrw.Bytes.Slice.t] and so links
    [bytesrw].

    A generator executable declares its modules with {!v} and hands them to
    {!main}, which writes the files a dune rule's command line names:
    {v
    (* gen.ml *)
    let () =
      Wire_ocaml.(main [ v ~folds:[ fold Codec.[ Space.apid ] ] Space.packet_codec ])
    v}
    {v
    (rule
     (targets space_packet.ml space_packet.mli)
     (action (run ./gen.exe %{targets})))
    v}
    The text is not laid out as ocamlformat would: a project that commits the
    module pipes it through [ocamlformat --impl --name=FILE -] (and [--intf] for
    the interface) in that rule, and keeps it current with a runtest [diff] and
    [dune promote]. [examples/generated] in the sources does this. *)

type target = [ `OCaml | `OxCaml ]
(** The compiler the generated code is for. [`OxCaml] adds [[@zero_alloc]]
    checks on [write] and on the check [validate] runs, holds the values its
    walks read as unboxed [int64_u], and takes some buffers [local]
    ({!modules}). *)

type map = Wire_gen.map
(** The type for a {!Wire.map} the generated code calls by its OCaml path. *)

val map : string -> typ:string -> 'a Wire.typ -> map
(** [map path ~typ m] is the map [m], at the OCaml path [path], whose values
    have the OCaml type [typ], as in
    [map "Page.u16be_int" ~typ:"int" Page.u16be_int]. *)

(** {1:generating Generating} *)

type 'r fold = 'r Wire_gen.fold
(** The type for the folds of the module of a codec of records ['r]. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of the module,
    and its iter, named [iter] beside [fold] and [<name>_iter] beside any other,
    which hand their [f] [fields], as {!Wire.View.fold} and {!Wire.View.iter}
    do: the same list, a path ({!Wire.Codec.( / )}) naming a field under a
    layer. [f] takes each field labelled by its path, the accessor names of its
    fields from the codec down joined with ['_'] ([ipv4 // tcp / dst_port] is
    [~ipv4_tcp_dst_port]), so two fields of one type cannot be swapped. Each is
    an integer or a float field, of the type its accessor answers, an option
    where the field is optional; a field under a layer is one option more, as
    {!Wire.Codec.( / )} types it, [None] where an optional layer of its path is
    absent. A casetype or a union of the record itself is the case its tag
    selects, as its accessor answers it but with no option, the check having
    selected one: a constructor of its variant carrying the view of its body,
    which holds the buffer, or its bytes, a copy or a slice of the buffer. *)

type reduce = Wire_gen.reduce
(** The type for the reductions of a module. *)

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the function [name] (defaults to ["reduce"]) of the
    module, {!Wire.View.reduce} of its codec and [r]:
    [name : ?stride:int -> bytes -> ('a, Error.t * 'a) result]. Its expressions
    are compiled into the module: the walk of each record hands the fields they
    read to straight-line code, with no closure of the caller's. *)

type t
(** The type for the module generated from a codec. *)

val v :
  ?name:string ->
  ?target:target ->
  ?simd:bool ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?maps:map list ->
  'r Wire.Codec.t ->
  t
(** [v ~name ~target ~simd ~folds ~reduces ~maps c] is the module of [c], named
    [name] (defaults to the codec's name, split at its words and lower-cased:
    [CapturedIPv4] is [captured_ipv4]), for [target] (defaults to the compiler
    the generator runs on), with a function for each of [folds] and of [reduces]
    (both default to none). The module never refers to [c].

    A field under a {!Wire.map} is specialised when [maps] names the map: the
    record holds the map's OCaml type, and the module calls the map's functions
    by its path. A field under a map [maps] does not name, a {!Wire.lookup} or
    {!Wire.variants} among them, holds its value on the wire, whose index bound
    or cases the check tests, as its accessor answers it; one under a
    {!Wire.bit} holds the [bool] it decodes to, written as [1] for [true]. The
    module then calls none of the map's functions.

    With [~simd:true] (defaults to [false]), for the OxCaml target on arm64 or
    amd64, a 4-byte record whose fields each sit in one byte, unsigned and with
    no check, enum or map, also gets [X4], four records in the lanes of a SIMD
    register; and a reduction over records that every [min_size] bytes of which
    pass the check, whose fields each sit in a byte of the first four, reads
    records back to back or in slots several at a time, with additions,
    subtractions, bitwise operations, constant shifts, comparisons and
    [previous]: sixteen at a time, each in an 8-bit lane, where its fields share
    one byte, it has no sum and every value it compares, shifts right, takes the
    minimum or maximum of or carries to the next record lies in [[0, 255]]; four
    at a time otherwise, each in a 32-bit lane, where those values lie in
    [\[0, 2{^32})] and those it sums or takes the minimum or maximum of below
    [2{^31}]. The module then needs the runtime's [Vec], which exists on OxCaml
    for arm64 (NEON) and amd64 (SSE) only.

    Each input parameter of [c] ({!Wire.Param.input}) is a labelled argument,
    after [~off], of [check], [validate], [decode], [encode] and [size], in the
    carrier of its type; the view holds it. Each output parameter
    ({!Wire.Param.output}) is an accessor of the view, which runs the actions of
    the record again: it answers what {!Wire.Param.get} reads once
    {!Wire.Codec.decode} has set it. [encode] runs no action.

    Raises [Invalid_argument], naming the field and the reason, for a codec no
    module covers: parameters of a record another holds, a parameter that is not
    an integer of at most 32 bits or whose name is [buf], [off], [len] or [r],
    an action on a field at no constant offset or on a bitfield whose word holds
    the next field, a fold of a codec with input parameters, a field of a type
    it does not read (a repetition of elements of variable size, a union with no
    default case, a tag no [int] holds), a map [maps] names of a 64-bit integer,
    a float or a {!Wire.uint}, or a lookup of one; for a field of a fold that is
    not one of [c]'s, a field of bytes, a {!Wire.uint_var} whose size the record
    gives, an array, a repeat or a field that holds a record, a casetype or a
    union after a field of variable size, with a case holding a record that
    reads to the end of its window, or with a default case whose tag is not a
    field of [c] (a casetype's own), and for two fields of a fold that give one
    label; for two folds of one name, two folds whose names or iters' names
    clash, and a fold whose name is not a value name or whose name or iter's
    name is one the module defines, a reduction as a fold; for a reduction whose
    expressions {!Wire.View.reduce} refuses or of a codec with input parameters;
    for [~maps] or [~simd:true] on a codec the module does not cover; for
    [~simd:true] with the [`OCaml] target; and naming both fields when two of
    them would define the same OCaml name. *)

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
    them: [module _ : Wire_ocaml.FIXED = Space_packet]. What no signature can
    name comes from the codec's fields:
    - [<field> v], the accessor of each named field, returning its value as the
      codec decodes it: one load for a field at a constant place inside the
      bytes the check guarantees. A field that holds a record answers the view
      of the record's submodule, [None] where the layer is absent. A field that
      takes the rest of its bytes ({!Wire.all_bytes}, {!Wire.all_zeros}) or ends
      at a zero byte ({!Wire.zeroterm}, {!Wire.zeroterm_at_most}) answers a
      [string], as {!Wire.View.get} does: the bytes to the end of the view's
      window, or of the region of its record that holds it, or those before the
      first zero byte, and [""] where they are not what the field holds. A view
      of a record with such a field, or that holds a record with one, holds the
      end of its window, the [len] bytes [check] was given, and the view of a
      record it holds the end of the region around that record; a view of any
      other record holds its buffer and its offset alone. An array or a repeat
      ({!Wire.array}, {!Wire.Field.repeat}) answers the list of its elements, as
      {!Wire.View.get} does, an element that is a record the view of its
      submodule; [check] runs the checks of every element.
    - [set_<field> v x] for each field at a constant place that no constraint,
      enum, size, presence or where clause reads, which writes [x] in place, so
      the record still passes its check, and raises [Invalid_argument] on a
      value the field cannot hold. Any other field is written by [encode].
    - One submodule per codec a field holds, named after that codec ([StackIPv4]
      is [Stack_ipv4]) and written once however many fields hold it. It meets
      {!RECORD} and has the accessors and the writers of its own fields.
    - [write buf ~off ~f1 ... ~fn] for a codec of constant size, which writes
      the record of these field values.

    An accessor named as a value the module defines ([size], [check], [decode],
    ...) takes a trailing ['_'], as a keyword does.

    The signatures are those of the [`OCaml] target. A module for [`OxCaml]
    answers the same values: [check] answers a global [result], whose error a
    program prints, returns or keeps as on OCaml, and flambda2, inlining [check]
    where its answer is matched, builds neither the view nor its [Ok]; the error
    of a refused record is found out of line. Every accessor and setter takes
    [t @ local], and an accessor of an integer or a presence is [[@zero_alloc]].
    [validate], [decode], [encode] and [write] of a module that holds a record
    of constant size take [bytes @ local], so the buffer may be on the caller's
    stack; [fold], and [validate], [decode] and [encode] of a module that walks
    its record take their buffer global. A function of a [local] value is no
    function of a global one, so such a module meets these signatures with those
    modes, and a test ascribes it to that copy of them. *)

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

  val min_size : int
  (** [min_size] is the fewest bytes a record takes. *)

  val validate : bytes -> off:int -> (unit, Wire.Error.t) result
  (** [validate buf ~off] is [Ok ()] if the record at [off] in [buf] passes the
      codec's checks, and the codec's error otherwise. Raises [Invalid_argument]
      if [off] is negative. *)

  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  (** [decode buf ~off] is the record at [off] in [buf], or the codec's error.
      Raises [Invalid_argument] if [off] is negative. *)

  val encode : record -> bytes -> off:int -> unit
  (** [encode r buf ~off] writes [r] at [off] in [buf]. Raises
      [Invalid_argument] where the codec's encoder does. *)
end

(** A module of a codec of constant size. *)
module type FIXED = sig
  include S

  val check : bytes -> off:int -> (t, Wire.Error.t) result
  (** [check buf ~off] is the view of the record at [off] in [buf], as
      {!Wire.View.check} makes it, or the codec's error. It never raises: a
      negative [off] or a record [buf] does not hold is an
      {!Wire.Error.constructor-Unexpected_eof} at [off]. *)
end

(** A module of a codec of variable size, which checks a record in its window.
*)
module type VARIABLE = sig
  include S

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
  (** [check ~len buf ~off] is the view of the record at [off] in the [len]
      bytes there (defaults to the bytes from [off] to the end of [buf]), or the
      codec's error on those bytes. It never raises: a negative [off] or a
      window [buf] does not hold is an {!Wire.Error.constructor-Unexpected_eof}
      at [off]. *)
end

(** The fold [fold] of a module generated with [~folds:[ fold fields ]], and the
    iter [iter] beside it. *)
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

(** {1 Private}

    The printer, the plan, the outputs and the views a module is written from,
    and the F* proof of its fold, for the tests and the Hardcaml backend. Not
    part of the API: it changes with them. *)

(** The printer of a code tree, for the tests that print trees built by hand. *)
module Print : sig
  val ml : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
  (** [ml target m] is the implementation of [m] for [target]. *)

  val mli : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
  (** [mli target m] is the interface of [ml target m]. *)
end

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is {!val-fold} of the fields [paths] name, each by
    the accessor names from the codec down joined with ['.']
    (["ipv4.tcp.dst_port"]), for the tests and the fuzzers that pick fields of
    codecs they build. Raises [Invalid_argument] where {!v} does, and for a path
    that names no field. *)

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
    for the default target compiles on an OxCaml compiler too. Raises
    [Invalid_argument] for a codec no fold covers. *)

(** The views of a module, its accessors as the tests and the proofs name them.
*)
module Views : sig
  type t = { module_name : string option; members : member list }
  (** The views of a record: its module, [None] for the codec's own, and its
      accessors in declaration order. *)

  (** An accessor and the output of {!outputs} it reads. *)
  and member =
    | Int of { name : string; output : string; carrier : string option }
        (** An integer field of up to 32 bits, and the module of its accessor's
            type when that is not [int]: ["Wire_runtime.UInt16"] for a 16-bit
            integer, ["Bool"] for a {!Wire.bit}. *)
    | Num of { name : string; output : string; bits : string }
        (** A 64-bit integer, a float or a [uint] field, whose accessor answers
            a [Wire_runtime.UInt64.t], an [int64], a [float] or a
            [Wire_runtime.UInt63.t]: [bits] is the OCaml function from that
            value to the [int64] a fold holds the field as, its bits for a
            float. *)
    | Bool of { name : string; output : string }
        (** The presence of an optional field that holds no record. *)
    | Record of { name : string; presence : string option; view : t }
        (** A field that holds a record, with the output of its presence when it
            is optional. *)
    | Bytes of { name : string; slice : bool }
        (** A named field of bytes, which no fold hands out: a
            [Bytesrw.Bytes.Slice.t] when [slice], a [string] otherwise. *)
    | Uint of { name : string }
        (** A [uint_var] whose size the record gives, which no fold hands out: a
            [Wire_runtime.UInt63.t]. *)
    | Elements of { name : string }
        (** An array or a repeat, which no fold hands out: the list of its
            elements. *)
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

val fstar :
  ?fields:string list ->
  codec:string ->
  'r Wire.Codec.t ->
  (string * string) list
(** [fstar ?fields ~codec c] is the F* proof that the fold [fold_step] over the
    outputs [fields] of [c] answers what the parser EverParse writes for the 3D
    projection of [c] answers on the same bytes: each F* file of the proof, by
    name. [<codec>.Step.fst] is [fold_step] and [fold_step_within], from the
    walk that writes the OCaml, values held as [int64], its operations and loads
    written as calls into the primitives [WireGen.OCaml], calling the module
    [<codec>.Visitor], which [<codec>.Visitor.fsti] declares and leaves
    abstract; [<codec>.Flat.fst] reads the record field by field and proves that
    reading equal to the parser; [<codec>.StepProof.fst] proves
    [fold_step_is_3d]: on a window inside the buffer,
    [fold_step buf off len init] is [S.valid init] applied to the outputs of the
    value the parser reads from the window's bytes, each as its [int64], or
    [S.invalid init] where it reads none. [<codec>.OxStep] and
    [<codec>.OxStepProof] are the same of that module for [~target:`OxCaml],
    each [int64_u] written as its 64-bit pattern. [<codec>.Frames] and
    [<codec>.Index] (and [<codec>.OxFrames], [<codec>.OxIndex]) are the walks of
    a frame of the loops of [fold_step_frames] and [fold_step_index], each a
    function whose parameters are typed with what the loop ensures of them, and
    their [Proof] modules prove [frame_is_3d]: such a walk answers what the
    parser answers on the frame's bytes.

    The proof is checked with the F* and Z3 that ship with EverParse, against
    the F* module [codec] that 3d.exe writes from the [.3d] of
    [Wire.Everparse.write ~mode:`Standalone ~name:codec], and the library
    [proofs/fstar-gen/lib] of this repository. It covers records whose fields
    are unsigned big-endian integers of up to 32 bits, bitfields of such words,
    byte arrays of any size, nested codecs, optional codecs of a variable size
    and codecs in a sized region, with constraints; it raises [Invalid_argument]
    for any other codec, and for one whose fold holds an output in a mutable
    local. *)

(** {1 The plan}

    The checked plan both generators print, for backends of other languages:
    nodes in the order a codec checks them, over variables unique in the plan.
*)

module Plan = Wire_gen.Plan

(** The decisions of the emitter {!Wire_gen.Ir} replaced, which the F* model of
    the plans in [proofs/fstar] checks: they go when that model reads the code
    tree. *)
module Legacy_planner : sig
  type syntax = {
    test : bool Wire.Private.Types.expr -> string;
    value : int Wire.Private.Types.expr -> string;
    ite : string -> string -> string -> string;
        (** [ite c a b] is [a] where [c] holds and [b] otherwise. *)
  }
  (** How a target writes an action's parts. *)

  val act_ok : syntax -> Plan.stmt list -> string
  (** [act_ok sx stmts] is the condition that holds where the action [stmts]
      succeeds, ["true"] or ["false"] when the statements alone decide it. The
      statements after a {!constructor-Cond} are copied into both branches, and
      a variable they bind is read as the expression it was last bound to on the
      path. *)

  val act_value : syntax -> string -> Plan.stmt list -> string
  (** [act_value sx v stmts] is the value of the variable [v] where the action
      [stmts] ends, from the value [v] has where it starts. *)

  (** {1:decisions Decisions}

      What {!Wire_ocaml.v} decides, beyond the plan, that changes which checks
      the generated code runs or which bytes it reads. The module's walks are
      written from these decisions, so they are what that code does. *)

  type pos = { var : string option; at : int }
  (** A position in a window: a variable when the data decides it, plus a
      constant. *)

  type values = [ `Int | `Int64 | `Int64_u ]
  (** How a walk holds integer values: on OCaml as [int] in the walk of a
      generated module's check and as [int64] in its folds, or as [int64_u] on
      OxCaml. Positions and sizes are [int]. *)

  (** How a span's bound is written. *)
  type bound =
    | Next  (** Left to the check of the bytes right after the span. *)
    | Hoisted
        (** Checked once before the dispatch whose cases start with it. *)
    | Checked of {
        negative : bool;  (** With a test that its size is negative. *)
        cancelled :
          (int Wire.Private.Types.expr * int Wire.Private.Types.expr) option;
            (** As [lhs > rhs], the terms its position and size share cancelled.
            *)
      }  (** Checked where it is. *)

  (** Which case of a dispatch runs. *)
  type choice =
    | Run of int option  (** The case of that index, or none. *)
    | If of bool Wire.Private.Types.expr * choice * choice
        (** A test, and where it leads when it holds and when it does not. *)

  (** Where the code after a dispatch is written. *)
  type join =
    | Joined  (** Once, in a local function every case jumps to. *)
    | Copied  (** Into each case, which keeps what the case established. *)

  (** How a frame loop walks frames shorter than the bytes it leaves unchecked.
  *)
  type short_frames =
    | Apart  (** Through [fold], in a function of their own. *)
    | Inline  (** Through [fold], in the frame loop's function. *)

  type decision =
    | Walk of { name : string; values : values; known : int }
        (** A walk of a record starts in the function [name], with [known] bytes
            of its window known to be there. *)
    | Prefix_bound of { at : pos; window : string; bytes : int; tested : bool }
        (** The run of fields from [at] needs [bytes] bytes of the window
            [window]; [tested] when a test of its length is written, otherwise
            the bytes are already known to be there. *)
    | Span_bound of {
        size : int Wire.Private.Types.expr;
        at : pos;
        window : string;
        size_var : string;  (** The variable its size is bound to. *)
        bound : bound;
      }  (** A span or a region of [size] bytes at [at]. *)
    | Shared_words of {
        at : int;
        constant : bool;  (** The position is a constant of the window. *)
        lo : int;
        hi : int;
        window : string;
        fields : (int * int) list;
            (** The offset and the width in bytes of each field a word may hold.
            *)
        held : int list;  (** The words loaded before that it reads. *)
        loads : int list;  (** The words it loads. *)
      }
        (** In the [int64] form, the 64-bit words a run of fields at [at] loads
            once and reads several fields from. Offsets are from the run's
            address; every word lies in [[lo, hi]]. *)
    | Word_range of {
        at : pos;
        window : string;
        first : string;
        second : string;
        lo : int;
        hi : int;
      }
        (** The checks of the bitfields [first] and [second] of the run at [at]
            are one test that their word is in [[lo, hi]]. *)
    | Dispatch of {
        at : pos;
        window : string;
        cases : int;
        conditions : bool Wire.Private.Types.expr list;
            (** The condition of each case, in order. *)
        choice : choice;
        join : join;
        hoisted : int Wire.Private.Types.expr option;
      }
        (** A run of [cases] optional fields at [at], each tested condition
            evaluated at most once on a path; with [hoisted], the size of the
            span every case starts with, whose bound is checked once before. *)
    | Cut of { name : string; window : string; known : int }
        (** The rest of a walk is written as the function [name], in the window
            [window] with [known] bytes known to be there. *)
    | Frame_loop of {
        name : string;
        need : int;
        frames : int;
        short : short_frames option;
        ahead : (string * int * int) list;
      }
        (** The loop [name] over frames walks [frames] frames an iteration, each
            with the [need] bytes of its leading fields known once its stride
            is; [short] walks the frames shorter than that. An iteration of
            several frames loads the fields [ahead] of each of them before the
            first frame's checks: the fields its optional fields are chosen on,
            so that a mispredicted branch of one frame does not hold back the
            next frame's choice by a load. Each is the field's variable, its
            offset from the frame's start and the bytes loaded there. *)

  val pp_decision : Format.formatter -> decision -> unit
  (** [pp_decision ppf d] prints [d] on one line, its tests as
      {!Wire.Private.Types.pp_expr} does. *)

  val decisions :
    ?target:target -> ?folds:'r fold list -> 'r Wire.Codec.t -> decision list
  (** [decisions ~target ~folds c] is the decisions
      [Wire_ocaml.to_ml (Wire_ocaml.v ~target ~folds c)] takes, in the order it
      writes them, each case of an optional field included, with [target]
      [`OCaml] and no fold by default. A [window] is the variable holding the
      window's length: the frame's, or a region's size. Raises
      [Invalid_argument] as {!Wire_ocaml.v} and {!Wire_ocaml.to_ml} do. *)
end
