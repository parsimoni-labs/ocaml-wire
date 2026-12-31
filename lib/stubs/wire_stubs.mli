(** OCaml FFI stub generation for EverParse-produced C validators.

    [Wire_stubs] generates C stubs and matching OCaml [external] declarations so
    OCaml code can call EverParse-generated validators. Each stub stack-
    allocates the schema's default visitor struct ([<Name>Fields] from
    {!Wire_3d}), runs the EverParse validator against it, then marshals the
    populated struct members into an OCaml record.

    The stubs of a codec [Name] are the module [Stubs.Name]: its record type
    [t], the type [CODEC] of the codec value and a functor [Make] over it, whose
    [decode ~len buf ~off] answers [(t, Wire.Error.t) result] for the record at
    [off] in the [len] bytes there (defaults to the bytes from [off] to the end
    of [buf]), and the validator reads none after them. The validator only
    accepts or refuses, and a refused record is input: its error is the one
    {!Wire.View.val-check} answers for the codec, the bytes and the window,
    computed in OCaml out of the validator's path. Where [Wire.View.check]
    accepts a record the validator refused, the two disagree, a defect of one of
    them, and [decode] answers that the record fails as a whole: a
    [Constraint_failed { which = Where; value = None }] at the offset, with no
    field. A negative offset, like a window past the buffer, answers the error
    [Wire.View.check] answers for it.

    A field of [t] is labelled as the generated module of {!Wire_ocaml} labels
    it: its name lower-cased, any character outside an OCaml identifier made
    [_], and suffixed with [_] where it is a keyword of OCaml or of OxCaml
    ([done] is [done_], [done_] is [done__]). Where two fields of the codec
    lower-case alike, the later one takes the first of [<label>_2], [<label>_3],
    ... that no field of the codec takes: [X] and [x] are [x] and [x_2].

    A field of [t] is what its visitor member holds. An integer is an [int], or
    an [int64] for 64 bits, and a float is a [float]. A field the validator does
    not read as a value is an [int], its offset from the start of the record: a
    byte span ([byte_array], [byte_slice], [zeroterm], [all_bytes],
    [all_zeros]), a [uint], an array, a repeat, a casetype or an embedded codec.
    The bytes of such a field [r.f] of the record at [off] in [buf] start at
    [off + r.f]. A field absent in every record ([~present:false]) is never
    decoded and has no field in [t].

    [Make] raises [Invalid_argument] when applied to a codec other than the one
    {!generate} wrote the stubs from (the codec's digest differs).

    {b Typical usage} (in a code-generation executable, which writes the stubs
    when it runs):
    {@ocaml skip[
    open Wire

    type header = { version : int; length : UInt16.t }

    let codec =
      Codec.make "Header"
        (fun version length -> { version; length })
        Codec.
          [
            (Field.make "Version" (bits ~width:4 U8) $ fun h -> h.version);
            (Field.make "Length" uint16be $ fun h -> h.length);
          ]

    let () =
      Wire_stubs.generate ~schema_dir:"schemas" ~outdir:"."
        [ Wire_3d.pack codec ]
    ]}
    {v   (executable (name gen) (libraries wire wire.3d wire.stubs)) v}

    The program that links the stubs applies their functor to the same codec,
    [module H = Stubs.Header.Make (struct type r = header let codec = codec
     end)], and calls [H.decode buf ~off].

    {!generate} writes [wire_ffi.c] and [stubs.ml]; the [WIRECTX] type and the
    [<Name>_Fields] visitor they use come from {!Wire_3d}. *)

val generate : schema_dir:string -> outdir:string -> Wire_3d.packed list -> unit
(** [generate ~schema_dir ~outdir codecs] writes the FFI artifacts of [codecs]:
    the default [WIRECTX] typedefs and [<Name>_Fields] visitors into
    [schema_dir], next to the [.3d] files and the C {!Wire_3d.run} wrote there,
    and [wire_ffi.c] and [stubs.ml] into [outdir]. *)

val build_codec_archive :
  ?cflags:string list ->
  schema_dir:string ->
  archive:string ->
  unit ->
  (unit, string) result
(** [build_codec_archive ~schema_dir ~archive ()] compiles each generated
    validator and [_Fields] visitor in [schema_dir] as its own translation unit
    and archives them into [archive] (pass [lib<name>.a] to consume it from a
    dune [(foreign_archives <name>)]). The [wire_ffi.c] {!generate} writes
    includes only the headers and calls the validators across this link, so
    per-codec shared types stay translation-unit-local and any set of codecs
    links. [cflags] (default none, so [cc]'s own optimisation level) are passed
    to every compilation. [test.c], [<Name>_Check.c] and [<Name>Wrapper.c] are
    skipped. Requires [cc] and [ar], run without a shell. The objects are
    written in the current directory and removed when it returns.

    The error names the [cc] or [ar] that fails, with its output, or says that
    [schema_dir] cannot be read or a tool cannot be run. *)

(**/**)

module Private : sig
  val of_structs :
    schema_dir:string ->
    outdir:string ->
    Wire.Private.Everparse.Raw.struct_ list ->
    unit
  (** [of_structs ~schema_dir ~outdir structs] is like {!generate} on raw
      structs. With no codec to take a digest of, the stubs' [Make] checks no
      codec. *)

  val to_c_stubs : Wire.Private.Everparse.Raw.struct_ list -> string
  (** [to_c_stubs structs] is the C stubs that call the EverParse validators of
      [structs].

      Raises [Invalid_argument] naming both codecs when two names fold to one
      stub name, as [foo] and [FOO] do. *)

  val to_ml_stubs : Wire.Private.Everparse.Raw.struct_ list -> string
  (** [to_ml_stubs structs] is the OCaml stubs of [structs], each the module
      {!module_name} names, holding its record type [t] and its functor [Make],
      which checks no digest.

      Raises [Invalid_argument] naming both codecs when two names give one stub,
      as [foo] and [FOO] do, or naming a codec whose name gives no module. *)

  val to_ml_stub : Wire.Private.Everparse.Raw.struct_ -> string
  (** [to_ml_stub s] is the standalone OCaml module of the stubs of [s]: its
      record type [t] and its functor [Make]. *)

  val module_name : Wire.Private.Everparse.Raw.struct_ -> string
  (** [module_name s] is the module of [s]'s stubs in {!to_ml_stubs}: its name,
      capitalised. Raises [Invalid_argument] if the name does not start with a
      letter or is not an identifier. *)

  val to_ml_stub_name : Wire.Private.Everparse.Raw.struct_ -> string
  (** [to_ml_stub_name s] is the snake_case OCaml module name of the CamelCase
      name of [s]. *)
end
