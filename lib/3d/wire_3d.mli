(** Tooling over {!Wire.Everparse.t}.

    [Wire_3d] writes the [.3d] files of the schemas {!Wire.Everparse} projects,
    runs EverParse on them and writes the C around the validators EverParse
    generates.

    In [`Ffi] mode the output directory holds, for each codec [<Name>], a C
    library that links no other:
    - the validator EverParse writes, [<Name>.h] and [<Name>.c], with the
      [EverParse.h] and [EverParseEndianness.h] it includes;
    - the default visitor, [<Name>_Fields.h] (the [<Name>Fields] struct and the
      field indices) and [<Name>_Fields.c] (the setters), with
      [<Name>_ExternalTypedefs.h], which types [WIRECTX], and
      [<Name>_ExternalAPI.h], which declares the setters (itself or through a
      header it includes) and is written only where a field has one;
    - EverParse's wrapper, [<Name>Wrapper.h] and [<Name>Wrapper.c], which
      accepts a buffer only when the record spans all of it and reports an error
      through a [<Name>EverParseError] the caller defines;
    - the schema [<Name>.3d] and a [<Name>.provenance] stamp of its hash and of
      the EverParse version that wrote the C;
    - a [test.c] that runs each fixed-size validator on zeroed, truncated and
      random input.

    EverParse also leaves its F* and JSON intermediates there; none of the files
    above needs them.

    {b Typical usage} ([gen.ml]):
    {[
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
    ]}
    {@ocaml skip[
    let () = Wire_3d.main ~mode:`Ffi ~package:"hdr" [ Wire_3d.pack codec ]
    ]}

    [mode] is mandatory: [`Ffi] emits the per-codec FFI artifacts above,
    [`Standalone] a single FFI-free [<Package>.3d] spec and validator for the
    whole package. The codecs are the same either way.

    With a minimal [dune] that includes the generated rules:
    {v
      (executable (name gen) (libraries wire wire.3d))
      (rule (mode promote) (alias 3d)
       (targets dune.inc) (action (run %{exe:gen.exe} dune)))
      (include dune.inc)
    v}

    {!Wire_stubs.generate} takes the same {!packed} codecs to bind the C
    validators to OCaml. *)

type packed
(** The type for codecs with their record type erased, made by {!pack}, so
    codecs of different record types share one list. {!main} projects them in
    the mode it is given. *)

val pack : 'a Wire.Codec.t -> packed
(** [pack codec] erases [codec]'s type for a {!packed} list. *)

val run :
  ?quiet:bool -> outdir:string -> Wire.Everparse.t list -> (unit, string) result
(** [run ~quiet ~outdir schemas] writes the [.3d] file of each of [schemas] in
    [outdir] and runs EverParse on it, which writes its C validator. The output
    of each run is shown only for a failed run if [quiet] (defaults to [true]),
    else for every run once all have succeeded.

    The error says that [everparse-3d.exe] is missing ({!tool}), or names each
    schema EverParse refuses, with its output. *)

val main :
  ?name:string ->
  mode:Wire.Everparse.mode ->
  package:string ->
  packed list ->
  unit
(** [main ?name ~mode ~package codecs] dispatches based on [Sys.argv]:
    - [3d] writes the [.3d] file(s)
    - [c] produces the C parser(s)
    - [dune] generates [dune.inc] with build rules, test, and install stanzas
    - [3d-gen] / [dune-gen] write the corresponding [.gen] drift-check targets
    - [provenance-check] verifies the committed provenance stamps, no EverParse
    - otherwise runs the full pipeline.

    [mode] is mandatory, so every [gen.ml] states what it emits. With
    [~mode:`Ffi] it projects each codec with {!Wire.Everparse.project} in [`Ffi]
    mode and drives the multi-file FFI pipeline, one set per codec. With
    [~mode:`Standalone] it projects in [`Standalone] mode and drives the
    single-file pipeline, one [<Name>.3d] and [<Name>.c] standalone parser for
    the whole family. The codecs are the same either way; only the mode changes.

    In [`Standalone] mode the file base is [name] when given, else [package],
    normalised to a CamelCase identifier (["my-pkg"] becomes [MyPkg]); [package]
    always names the opam package. [name] has no effect in [`Ffi] mode, whose
    file names come from the individual codecs. *)

val parse_3d : ?batch:bool -> outdir:string -> string -> (unit, string) result
(** [parse_3d ~batch ~outdir file] is [Ok ()] if [everparse-3d.exe] accepts the
    [.3d] file [file] of [outdir], and [Error stderr] with its error message
    otherwise. With [batch] (defaults to [false]) it runs the full [--batch]
    verification, F* and C extraction, and discards the C; without, it stops
    after the 3D type checker, which misses the kind errors only F* finds, such
    as a list over a possibly-empty element. Unlike {!run} it copies no
    endianness header, so it works on a bare output directory. *)

val tool : unit -> string option
(** [tool ()] is the path of EverParse's 3D compiler, [everparse-3d.exe], that
    the library runs: the first one in the directories of [PATH], else the one
    in [.local/everparse/bin] under [HOME], then under [USERPROFILE]. [None]
    when it is in none of them. *)

(**/**)

module Private : sig
  type unpacked = Pack : 'a Wire.Codec.t -> unpacked

  val unpack : packed -> unpacked
  (** [unpack p] is the codec [p] packs, for {!Wire_stubs.generate}. *)

  val everparse_name : string -> string
  (** [everparse_name name] is the C identifier EverParse derives from a struct
      name, by {!pascal_case}: underscores are stripped, each [_]-separated
      segment is capitalized, and every letter that follows an uppercase letter
      or a digit is lowercased until the next lower-case one. E.g.
      [Grpc_message] becomes [GrpcMessage], [EP_Header] becomes [EpHeader],
      [CLCW] becomes [Clcw], [TMFrame] becomes [Tmframe] and [Foo2Bar] becomes
      [Foo2bar]. *)

  val pascal_case : string -> string
  (** [pascal_case s] is EverParse's own identifier mangling, transcribed from
      [pascal_case] in EverParse's [src/3d/Target.fst]. It drops underscores and
      CamelCases, lowercasing every character that follows an uppercase letter
      or a digit until the next lower-case one. EverParse names a validator
      wrapper [pascal_case (module ^ "_check_" ^ codec)], so use this (not
      {!everparse_name}) to predict a wrapper symbol exactly: e.g.
      [pascal_case "tpm_check_TPM2B"] is ["TpmCheckTpm2b"] and
      [pascal_case "virtio_check_Virtq_desc"] is ["VirtioCheckVirtqDesc"]. *)

  val validator_name : string -> string
  (** [validator_name name] is the C validator EverParse generates for the
      struct [name] of the module [<Name>.3d]: {!pascal_case} of the module,
      [_validate_] and the struct's 3D tag, which the 3D printer derives from
      [name]. E.g. [validator_name "Random18"] is
      ["Random18ValidateWireRandom18"]. Every stub that calls a validator names
      it so. *)

  val generate_3d : outdir:string -> Wire.Everparse.t list -> unit
  (** [generate_3d ~outdir schemas] generates [.3d] files from Wire modules.

      Raises [Invalid_argument] before writing any file if a schema name does
      not satisfy {!Wire.Private.Everparse.validate_output_name}, or if two
      schemas would generate the same [.3d] file or C identifier. A collision
      names both codecs: the second write would otherwise silently replace the
      first, leaving that codec's FFI stubs running against another spec's
      verified C. Names collide after capitalization ([header] and [Header]) and
      after EverParse's identifier mangling ([TMFrame] and [Tmframe]). The same
      checks guard {!generate_c}, {!generate_dune}, {!write_external_typedefs}
      and {!write_fields}. *)

  val generate_dune :
    outdir:string -> package:string -> Wire.Everparse.t list -> unit
  (** [generate_dune ~outdir ~package schemas] writes [dune.inc] listing the
      build, runtest, and install rules for the generated C artifacts. The
      [runtest] rules regenerate every committed [.3d] file and [dune.inc] into
      [.gen] targets and diff them, so source changes cannot leave those
      hermetic artifacts stale. *)

  val run_everparse :
    ?quiet:bool -> outdir:string -> Wire.Everparse.t list -> unit
  (** [run_everparse ?quiet ~outdir schemas] invokes EverParse on the [.3d]
      files of [schemas] in [outdir], each in a {!pool} job, and copies into
      [outdir] the files EverParse wrote for the module, with [EverParse.h] and
      [EverParseEndianness.h].

      Each run's output is captured. If [quiet] is [true] (the default), it is
      shown only for a run that fails; if [quiet] is [false], every run's output
      is printed, in the order of [schemas], once all have succeeded.

      A [<Name>.provenance] file records the BLAKE2b-256 digest of [<Name>.3d]
      and the EverParse version that generated the C. Generated [dune.inc] rules
      recompute that digest during [runtest] and fail on a mismatch, so C
      staleness is detected without running EverParse. The failure is
      deliberately not promotable: only regenerating the C may refresh the
      stamp.

      The executable, output directory, and schema filenames are passed directly
      to EverParse without shell interpretation.

      Raises [Failure] naming every [.3d] file EverParse rejected, each with its
      run's output. Requires [everparse-3d.exe] in PATH. *)

  val check_provenance : outdir:string -> string list -> unit
  (** [check_provenance ~outdir three_d_files] recomputes the BLAKE2b-256 digest
      of each [.3d] in [outdir] and raises [Failure] if it differs from the
      digest recorded in the matching [<Name>.provenance] stamp, which means the
      committed C came from a different spec. Needs no [everparse-3d.exe]. *)

  val max_jobs : unit -> int
  (** [max_jobs ()] is how many jobs {!pool} runs at once: the value of the
      environment variable [WIRE_3D_JOBS], else the smaller of 4 and the number
      of cores, which bounds the memory the F* processes take. Raises [Failure]
      when [WIRE_3D_JOBS] is not a positive integer. *)

  val pool : (string * (string -> unit)) list -> (string list, string) result
  (** [pool jobs] runs each [(name, job)] of [jobs] as [job dir], in a process
      of its own, at most [max_jobs ()] at once. [dir] is a fresh directory of
      the job's own, removed when it ends: concurrent [everparse-3d.exe] runs
      race on the intermediate files EverParse writes beside its output, so a
      job runs it there and copies out the files it keeps. The standard output
      and error of a job, and of what it starts, go to a log of its own, which
      the message of an exception the job raises ends. [pool jobs] is [Ok] of
      every log, in the order of [jobs], when every job returned, else [Error]
      of [name:] and the log of each job that raised or whose process died, in
      that order. Where [Unix.fork] is missing (Windows) the jobs run one after
      the other in this process. {!run_everparse} and {!batch_check} run
      EverParse through it. *)

  val rm_rf : string -> unit
  (** [rm_rf dir] removes [dir] and everything under it, not following symbolic
      links, ignoring errors. *)

  val run_command : string -> string list -> int * string
  (** [run_command exe args] runs [exe], found in [PATH] when it names no
      directory, with [args] and without a shell, and is its exit code, or 128
      plus the signal that stopped it, and what it wrote on its standard output
      and error. *)

  val batch_check : Wire.Everparse.t list -> (unit, string) result
  (** [batch_check schemas] verifies every schema through EverParse (one [.3d]
      module each, accepted iff F* verifies it), the way EverParse's own corpus
      is tested, each in a {!pool} job, and discards the generated C. Returns
      [Ok ()] iff EverParse accepts every schema, else [Error] naming the
      offending schema(s) with their captured diagnostics. Schemas must have
      distinct names (one [.3d] module each; {!generate_3d} rejects a
      collision). Paths and filenames are passed without shell interpretation.
      Requires [everparse-3d.exe] in PATH. *)

  val write_external_typedefs : outdir:string -> Wire.Everparse.t list -> unit
  (** [write_external_typedefs ~outdir schemas] writes the default
      [<Name>_ExternalTypedefs.h] for each schema that uses the WireCtx
      contract, declaring [WIRECTX] as a forward reference to the matching
      [<Name>Fields] visitor struct. *)

  val check_visitor_names : Wire.Everparse.t -> unit
  (** [check_visitor_names s] raises [Invalid_argument] naming a field of [s]
      whose name is not an identifier, which names no member or [_IDX_] macro of
      its default visitor. {!write_fields} runs it first. *)

  val write_fields : outdir:string -> Wire.Everparse.t list -> unit
  (** [write_fields ~outdir schemas] writes the default [<Name>_Fields.{c,h}]
      visitor for each schema that uses the WireCtx contract: a typed struct
      (one member per named field, {!Wire.Private.Everparse.visitor_member}),
      the [<NAME>_IDX_<FIELD>] macro of each field's index, the field's name
      upper-cased, and the [<Name>Set*] switch dispatchers that populate it.
      Where two names upper-case alike, the later one's macro takes the first of
      [<FIELD>_2], [<FIELD>_3], ... free in the visitor
      ({!Wire.Private.Names.apart}): [X] and [x] are the members [X] and [x] and
      the macros [<NAME>_IDX_X] and [<NAME>_IDX_X_2]. *)

  val generate_c : ?quiet:bool -> outdir:string -> Wire.Everparse.t list -> unit
  (** [generate_c ?quiet ~outdir schemas] invokes EverParse on existing [.3d]
      files to produce C parsers and generates [test.c].

      The EverParse-emitted [<Name>CheckWire<Codec>] wrapper is hardened after
      generation: it returns [FALSE] unless the validator consumed the whole
      buffer, so a valid record followed by trailing bytes is rejected. The raw
      [<Name>ValidateWire<Codec>] function keeps EverParse's prefix semantics
      and returns the consumed position.

      If [quiet] is [true] (the default), EverParse output is suppressed. If
      [quiet] is [false], EverParse stdout/stderr are left visible.

      Requires EverParse in PATH. *)

  val harden_wrapper_source : string -> string
  (** [harden_wrapper_source src] is the EverParse wrapper [src] with its
      success tail rewritten to also require that the validator consumed the
      whole buffer, which is the rewrite {!generate_c} applies to each emitted
      wrapper. The validator's status variable is read out of [src], as its name
      varies between EverParse releases.

      Raises [Failure] if [src] is neither a wrapper shape this recognizes nor
      one already carrying its own consumption check, rather than returning a
      prefix recognizer. *)

  val generate_standalone :
    ?quiet:bool ->
    ?name:string ->
    outdir:string ->
    package:string ->
    packed list ->
    unit
  (** [generate_standalone ?quiet ?name ~outdir ~package codecs] runs the
      documentation pipeline: project each codec in documentation mode, merge
      them into one [<Name>.3d], and (when [everparse-3d.exe] is available)
      compile it to a single validator-only [<Name>.c] (no [_Fields] visitor, no
      FFI). The file base is [name] when given, else [package], normalised to a
      CamelCase identifier (["my-pkg"] becomes [MyPkg]); [package] always names
      the opam package. The generated [<Name>CheckWire<Codec>] wrappers validate
      the whole buffer, rejecting trailing bytes (see {!generate_c}). Only the
      checked wrapper header [<Name>Wrapper.h] is installed as the public C API;
      the raw [<Name>Validate*] entrypoints (which take an unguarded
      [StartPosition]) stay build-internal, linked into the archive but not
      shipped as a header. *)

  val generate_dune_standalone :
    ?name:string -> outdir:string -> package:string -> packed list -> unit
  (** [generate_dune_standalone ?name ~outdir ~package codecs] writes a
      [dune.inc] for the single-file documentation build: a rule that compiles
      the committed [<Name>.3d] to [<Name>.c], a rule that builds the validator
      into an installed [lib<name>.a] archive, a [runtest] rule that runs the
      differential self-check (see {!generate_corpus} / {!generate_agree}), and
      an install stanza (under opam [package]) for the spec, parser, and
      archive. The [runtest] rules also regenerate the committed [.3d] and
      [dune.inc] into [.gen] targets and diff them; neither committed file is a
      rule target, so a schema that drifted from its codec fails [runtest]
      instead of being overwritten, and [dune promote] writes the new bytes on
      request. [name] defaults to [package]; see {!generate_standalone}.

      The [c/] archive builds and installs in every dune context through that
      context's own toolchain ([%{ocaml-config:c_compiler}], the [ocaml-config]
      partial linker, and the binutils that compiler resolves), so a cross build
      produces and installs a target-native archive rather than the host's. Only
      the host-side steps are gated on [(= %{context_name} default)]:
      regenerating the committed [.3d]/C from [everparse-3d.exe], and the
      [agree] differential test, which runs a built validator on the build
      machine. *)

  val wrapper_symbols : string -> packed list -> string list
  (** [wrapper_symbols base codecs] is the [<Base>CheckWire<Codec>] wrapper C
      symbol for each codec, computed exactly as EverParse names them. These are
      the only symbols a standalone archive exports; the raw [<Base>Validate*]
      validators are localized (see {!archive_link_steps}). *)

  val archive_link_steps :
    macos:bool ->
    pack_linker:string ->
    objcopy:string ->
    ar:string ->
    archive:string ->
    base:string ->
    wrappers:string list ->
    string list
  (** [archive_link_steps ~macos ~pack_linker ~objcopy ~ar ~archive ~base
       ~wrappers] is the post-compile shell commands that fold [<base>.o] and
      [<base>Wrapper.o] into [archive] exporting only [wrappers] and localizing
      the raw validators. Platform specific ([macos] localizes during the
      partial link with [pack_linker], elsewhere [objcopy] does it after). The
      tool commands are parameters so the emitted dune rule can pass the build
      context's toolchain (cross tools in a cross context) while the
      symbol-hiding test passes the host's; both share this one definition of
      the localize logic. *)

  val generate_corpus : ?count:int -> Format.formatter -> packed list -> unit
  (** [generate_corpus ?count ppf codecs] prints, for each codec, [count] inputs
      as [<codec> <params> <hex> <verdict>] lines, where [verdict] is [1] when
      the OCaml codec accepts the bytes (decodes, validates, and the record
      spans the whole input, as the [Check] wrapper requires) and [0] otherwise,
      [<params>] is the comma-separated input parameter values ([-] when the
      codec takes none), and [<hex>] is [-] for the empty input. [count] must be
      at least two. This is the oracle half of the doc pipeline's differential
      self-check; {!main}'s [corpus] subcommand calls it on stdout.

      The inputs come from four streams: accepting seeds, built by writing the
      values each constrained field's own declaration names (see
      {!Wire.Private.Everparse.Raw.field_seeds}) at the offsets the codec's
      parse errors report; boundary inputs, each seed with one constrained field
      set to each of those values and its immediate neighbours; mutants of the
      seeds; and uniformly drawn bytes at lengths biased around the codec's
      minimum size.

      Uniform bytes alone are vacuous for a codec that pins a field:
      [magic == 0x53504F53] leaves one accepting value in [2^32], so every input
      is a reject and the differential holds equally for a validator that
      rejects everything. [generate_corpus] therefore raises [Failure] rather
      than emit a corpus with nothing on one side of the accept/reject boundary,
      naming the codec and tally. A constraint
      {!Wire.Private.Everparse.Raw.field_seeds} cannot describe needs a
      hand-written corpus. *)

  val generate_agree :
    ?name:string -> outdir:string -> package:string -> packed list -> unit
  (** [generate_agree ?name ~outdir ~package codecs] writes [agree.c] into
      [outdir]: a C program that replays a {!generate_corpus} corpus through the
      EverParse-generated validators and exits nonzero on any input where the
      validator's accept/reject decision differs from the recorded verdict. A
      [<hex>] that is not an even number of hex digits, in either case, stops it
      with ["bad hex"] and exit code 2. It names each [<Name>CheckWire<Codec>]
      helper the way EverParse does and includes the generated
      [<Name>Wrapper.h], so {!generate_standalone} (or [everparse-3d.exe]) must
      have run before [agree.c] is compiled. *)

  val tool :
    ?win32:bool ->
    ?getenv:(string -> string option) ->
    ?executable:(string -> bool) ->
    string ->
    string option
  (** [tool ?win32 ?getenv ?executable name] is the EverParse executable [name],
      found as {!Wire_3d.tool} finds the 3D compiler: the first that
      [executable] accepts in a directory of [PATH] (split on [';'] when
      [win32], on [':'] otherwise), then in [.local/everparse/bin] under [HOME]
      and under [USERPROFILE]. [win32], [getenv] and [executable] default to
      those of this process. [Wire_asn1] and [Wire_cbor] find their tools with
      it. *)

  val get_tool : string -> string
  (** [get_tool name] is [tool name]. Raises [Failure] naming [name] and where
      it was looked for when it is nowhere. *)

  val everparse_fstar : string -> string
  (** [everparse_fstar exe] is the [fstar.exe] beside the EverParse tool [exe]
      when it is executable, else [fstar.exe], which PATH resolves. *)

  val custard_flags : string -> string list
  (** [custard_flags fstar] are the flags that make an EverParse tool run the F*
      executable [fstar] through a script that raises [--custard_norm_budget],
      whose default stops Custard, the C extraction of EverParse, on large
      records. The script is in the temporary directory, under a name derived
      from its contents. They are [[]] on Windows, where the script cannot run.
  *)

  val copy_file : src:string -> dst:string -> unit
  (** [copy_file ~src ~dst] writes the contents of [src] to [dst]. *)

  val absolute_path : string -> string
  (** [absolute_path path] is [path], made absolute against the current
      directory when it is relative. *)

  val run_pool : ?quiet:bool -> (string * (string -> unit)) list -> unit
  (** [run_pool ?quiet jobs] runs {!pool}[ jobs] and prints every job's log
      unless [quiet] (the default). Raises [Failure] with the error of {!pool}.
  *)

  val verify :
    ?env:string array ->
    outdir:string ->
    name:string ->
    input:string ->
    missing:(string -> string option) ->
    string ->
    string list ->
    unit
  (** [verify ?env ~outdir ~name ~input ~missing exe args] runs [exe] with
      [args] and the environment [env] (by default this process's), without a
      shell, in a {!pool} job, and prints its standard output and error, then
      [<name>: <verdict>]: [refused with code <n>] when it exits with [n <> 0],
      [why] when [missing output] is [Some why], else [verified in <s>s]. The
      output and the verdict are also written to [<name>.log] in [outdir], which
      outlives a failed run. Raises [Failure] naming [exe], [input] and the
      verdict unless it is [verified]. [Wire_asn1] and [Wire_cbor] run their
      tools with it. *)

  val ensure_dir : string -> unit
  (** [ensure_dir path] creates the directory [path] if it does not exist. *)

  val strict_cc_flags : string
  (** [strict_cc_flags] are the strict C11 [cc] flags the generated dune rule
      and the end-to-end test compile the EverParse C with. *)

  val everparse_type_defines : string
  (** [everparse_type_defines] are the preprocessor [-D] flags mapping each 3D
      integer type ([UINT16BE], ...) to its host-order C type, needed to compile
      the wrapper of a parameterized validator, whose parameters EverParse types
      with the 3D names. *)

  val pool_in_process :
    (string * (string -> unit)) list -> (string list, string) result
  (** [pool_in_process jobs] runs [jobs] one after the other in this process and
      is what {!pool} would be where [Unix.fork] is missing (Windows). *)

  val has_custard : string -> bool
  (** [has_custard version] is [true] iff [version], as [3d.exe --version]
      prints it, names an EverParse that extracts C through Custard, v2026.10 or
      later, which {!custard_flags} runs. *)
end
