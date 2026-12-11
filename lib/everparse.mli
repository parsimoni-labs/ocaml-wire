(** EverParse 3D export derived from wire descriptions.

    The main path is {!project} and {!write}. For unusual 3D constructs that
    have no codec equivalent yet, use {!Raw}.

    {2 3D projection rules}

    Wire types project to EverParse 3D struct fields. Each named field gets a
    [<Name>Set*] callback (schema-prefixed per type family: [<Name>SetU8],
    [<Name>SetU16BE], ...) that extracts its value during validation. The
    default visitor {!Wire_3d} ships, [<Name>_Fields.c], switches on the field
    index to populate a typed [<Name>Fields] struct; consumers that want a
    different layout supply their own visitor.

    Two EverParse limitations shape the projection:

    + EverParse coalesces adjacent bitfields into a single base word. Callbacks
      must fire per sub-field as each is parsed, so bitfields use the [:act]
      form (fires unconditionally) rather than [:on-success] (fires only after
      the entire coalesced word validates).
    + 3D has no field-level [if]/[else] syntax. Dynamic optional fields are
      expressed as [[:byte-size ((cond) ? n : 0)]], which conditionally includes
      [n] bytes or zero bytes depending on a previously-parsed field.

    {b Scalar fields} ([uint8], [uint16be], ...) project to their 3D equivalents
    ([UINT8], [UINT16BE], ...) with an [:on-success] action:
    [{:on-success <Name>Set*(ctx, idx, Name); return true; }].

    {b Bitfields} ([bits ~width:n base]) project to [BASE Name : n] with an
    [:act] action: [{:act <Name>Set*(ctx, idx, Name); }].

    {b Byte-size fields} ([byte_array], [byte_slice], [repeat], and dynamic
    [optional]) project to [UINT8 Name[:byte-size expr]] with an [:on-success]
    action:
    [{:on-success var pos = field_pos_32; <Name>SetBytes(ctx, idx, pos); return
     true; }], where [pos] is the field's position in the input the validator
    reads, counted from the start of the buffer it is given.

    {b Dynamic optional} ([optional cond inner]) where [cond] is not a literal
    bool projects to [TYPE Name[:byte-size ((cond) ? inner_size : 0)]] where
    [TYPE] is the 3D base type of [inner] and [inner_size] its fixed wire size.

    {b Static optional} ([optional (Bool true) inner]) projects as the inner
    field directly; [optional (Bool false) _] projects as [UINT8[:byte-size 0]]
    (zero bytes).

    {b Constraints} project as [{{ expr }}] on the field. Constraints are not
    supported on [[:byte-size]] fields; they should be placed on the field whose
    value the expression references. *)

type t = {
  name : string;
  module_ : Types.module_;
  wire_size : int option;
  source : Types.struct_ option;
      (** Pre-[ffi_decls] source struct, [Some] for codec-derived schemas and
          [None] for raw-module schemas. Used by downstream codegen to walk
          named fields without parsing back the post-[ffi_decls] output. *)
}
(** A named 3D schema with its module and wire size ([None] for variable-size
    schemas). *)

val pp : Format.formatter -> t -> unit
(** Pretty-print a schema summary. *)

val validate_output_name : string -> unit
(** [validate_output_name name] accepts portable ASCII identifiers beginning
    with a letter or underscore and containing only letters, digits, and
    underscores, except case-insensitive filesystem device names such as [NUL]
    and [COM1].

    Raises [Invalid_argument] for any other name. Writers apply this check to
    every output name before opening a file. *)

val filename : t -> string
(** [filename s] is the [.3d] output filename for schema [s]. EverParse requires
    filenames to start with a capital letter. Raises [Invalid_argument] when
    [s]'s name does not satisfy {!validate_output_name}. *)

val uses_wire_ctx : t -> bool
(** [uses_wire_ctx s] is [true] when the schema declares the [WireCtx] extern
    typedef, meaning its generated C header [#include]s
    [<Name>_ExternalTypedefs.h]. Schemas built via {!project} /
    {!Raw.project_struct} always satisfy this; raw modules assembled via
    {!Raw.of_module} do so only if they explicitly declare the extern typedef.
*)

type visitor_field = {
  name : string;  (** Field name as declared in the codec. *)
  idx : int;  (** Index passed to the [WireSet*] callback. *)
  c_type : string;
      (** C type for the generated struct member: {!field-val_c_type}. *)
  setter : string;  (** [WireSet*] name that extracts this field. *)
  val_c_type : string;  (** C type of the value argument to the setter. *)
}
(** Visitor info: the data needed by a concrete [WIRECTX] implementation (e.g.
    {!Wire_3d}'s [<Name>_Fields] default visitor) to materialise a typed struct
    plus [WireSet*] switch dispatchers from a schema. *)

val visitor_member : string -> string
(** [visitor_member name] is the visitor struct member a field named [name]
    takes: [name] escaped against C's keywords and the macros of the headers the
    visitor includes ([int_], [NULL_], and [int__] for [int_]), so distinct
    names stay distinct members. *)

val visitor_fields : t -> visitor_field list
(** [visitor_fields s] enumerates the visitor's members in index order: the
    named fields of the source struct in declaration order and, when the struct
    embeds another codec (as a field, under an optional or in a sized region),
    each scalar of every embedded codec and a [<path>_present] flag per
    optional, named by path ([ipv4_tcp_src_port]). An optional integer or float
    of an embedded codec follows its flag. A name or path that spells one of a
    member before it takes the first of [<path>_2], [<path>_3], ... that no
    other member takes ([Names.apart]): [ip_src] then [ip.src] are [ip_src] and
    [ip_src_2]. Returns [[]] for schemas without a {!field-source} struct. *)

val visitor_setters : t -> (string * string) list
(** [visitor_setters s] lists the unique [WireSet*] setters referenced by [s] as
    [(setter, val_c_type)] pairs. Each one needs an implementation in the
    visitor. *)

val extern_fn_names : t -> string list
(** [extern_fn_names s] lists the names of every extern function declared in the
    schema's module (the [WireSet*] setters). *)

type struct_ = Types.struct_
type decl = Types.decl
type decl_case = Types.decl_case
type module_ = Types.module_

type mode = [ `Ffi | `Standalone ]
(** How a codec projects to 3D. [`Standalone] (the default) emits a clean [.3d]
    that EverParse compiles to a standalone verified C parser, which also reads
    as a protocol specification. [`Ffi] emits the [WireCtx] extern and per-field
    setter callbacks ([WireSet*]), so the C validator is callable from OCaml and
    extracts every field through the visitor (used by benchmarks and
    differential testing). *)

val project : ?mode:mode -> 'r Codec.t -> t
(** [project ?mode codec] projects [codec] to a 3D schema; [mode] defaults to
    [`Standalone]. A DER value under [nested ~size] is a byte region of that
    size. The struct-level and raw entry points live in {!Raw}. *)

val entrypoint_struct : t -> struct_ option
(** [entrypoint_struct s] returns the entrypoint typedef struct in the schema's
    module, if any. Returns [None] for schemas without an entrypoint. *)

type field_action_form = No_action | On_act | On_success

val equal_field_action_form : field_action_form -> field_action_form -> bool
(** Structural equality on field action forms. *)

val field_action_forms :
  struct_ -> (string option * bool * field_action_form) list
(** [field_action_forms st] enumerates the fields of [st] in declaration order.
    Each tuple is [(name, is_bitfield, action_form)]: {!field-name} is [None]
    for anonymous fields; [is_bitfield] is [true] if the field's type is (or
    reduces to) a bitfield; [action_form] is the currently attached action kind.
    Used by tests to assert the [map_field_action] invariant: bitfields must
    carry {!constructor-On_act}, scalars {!constructor-On_success}, anonymous
    fields {!constructor-No_action}. *)

val write : ?mode:mode -> outdir:string -> ?name:string -> t list -> unit
(** [write ?mode ~outdir ?name ts] writes the projected schemas to [outdir].
    With [`Ffi], one [.3d] per schema (its file name taken from the schema) and
    [~name] is ignored. With [`Standalone] (the default), the schemas are merged
    into a single [<name>.3d] -- a type shared across several codecs is emitted
    once -- so a whole protocol family reads as one spec, and [~name] is
    required. A sub-codec packed as a codec of its own and also reached through
    another codec's field is one such shared type; the surviving declaration
    keeps the entrypoint marker and the doc comment either copy carried, so it
    still gets a validator of its own. Raises [Invalid_argument] if two schemas
    declare different types under the same name, since one merged spec cannot
    honour both. *)

module Raw : sig
  type nonrec struct_ = struct_
  type field = Field.packed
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
  (** Top-level typedef declaration. *)

  val define : string -> int -> decl
  (** Top-level integer definition. *)

  val extern_fn : string -> Types.param list -> 'a Types.typ -> decl
  (** External function declaration used by 3D actions. *)

  val extern_probe : ?init:bool -> string -> decl
  (** External probe declaration. *)

  val enum_decl : string -> (string * int) list -> 'a Types.typ -> decl
  (** Top-level enum declaration. *)

  val decl_case : int -> 'a Types.typ -> decl_case
  (** One tagged case in a top-level casetype declaration. *)

  val decl_default : 'a Types.typ -> decl_case
  (** Default case in a top-level casetype declaration. *)

  val casetype_decl :
    string -> Types.param list -> 'a Types.typ -> decl_case list -> decl
  (** Top-level casetype declaration. *)

  val module_ : ?doc:string -> decl list -> module_
  (** Build a 3D module from declarations. *)

  val to_3d : ?enum_as_type:bool -> module_ -> string
  (** Render a 3D module to text. With [~enum_as_type:true] an enum field
      renders as its named 3D enum type rather than the base type plus a
      membership refinement. *)

  val to_3d_file : ?enum_as_type:bool -> string -> module_ -> unit
  (** Write a rendered 3D module to a file. See {!to_3d} for [enum_as_type]. *)

  val struct_of_codec : 'r Codec.t -> struct_
  (** Lower a codec to its 3D struct, the intermediate the stubs and benchmark
      codegen operate on. *)

  val project_struct : ?mode:mode -> struct_ -> t
  (** [project_struct ?mode s] is {!project} on an already-lowered struct. *)

  val field :
    string ->
    ?constraint_:bool Types.expr ->
    ?action:Action.t ->
    'a Types.typ ->
    field
  (** Named field returning a packed field value. *)

  val anon_field : 'a Types.typ -> field
  (** Anonymous field in a 3D struct. *)

  val field_ref : field -> int Types.expr
  (** Expression referencing a named field by name. *)

  val struct_ : string -> field list -> struct_
  (** Non-parameterised 3D struct. *)

  val struct_name : struct_ -> string
  (** Name of a struct declaration. *)

  val field_names : struct_ -> string list
  (** Named field names in declaration order. *)

  val struct_project :
    struct_ -> name:string -> keep:Field.packed list -> struct_
  (** [struct_project s ~name ~keep] keeps only the fields in [keep], making all
      others anonymous. *)

  (** What the [Ffi] visitor member of a field holds: an integer, a 64-bit
      integer, the bits of a float, or the offset of the field from the start of
      the record. *)
  type ocaml_kind = Int | Int64 | Float32 | Float64 | Offset

  val field_kinds : struct_ -> (string * ocaml_kind) list
  (** The fields with a visitor member, each with what its member holds. A field
      absent in every record ([~present:false]) has none. *)

  val members : struct_ -> (string * string) list
  (** [members s] is the visitor member of each field of [s] that has one, by
      the field's name: its name, or, where the path of a field of a codec it
      embeds before it spells that name ([ip.src] before [ip_src]), the name
      taken apart, as {!visitor_fields} names it ([ip_src_2]). The member is not
      escaped against C's keywords ({!visitor_member}). *)

  type int_slot = Types.int_slot = { width : int; endian : Types.endian }
  (** Byte width and order of a whole-byte integer field on the wire. *)

  type field_seed = Types.field_seed = {
    field : string;
    slot : int_slot;
    values : int64 list;
  }
  (** A field whose own declaration singles out particular wire values. *)

  val int_slots : struct_ -> (string * int_slot) list
  (** [int_slots s] is the byte slot of every named whole-byte integer field of
      [s], in declaration order. Bitfields (their base word is shared), floats,
      byte spans and composites have no slot of their own and are left out.
      {!field_seeds} is this same set narrowed to the fields whose declaration
      singles out particular values. *)

  val field_seeds : struct_ -> field_seed list
  (** [field_seeds s] is, for each named whole-byte integer field of [s] whose
      any refinement in the record compares against a value, the byte slot it
      occupies and those values: the constant an equality or inequality names,
      the values either side of an ordering boundary, and the members of a
      closed enumeration. A refinement is credited to the field it compares
      rather than to the field carrying it, and a struct-level [where] is read
      where the projection puts it, so a field's values are the ones the
      generated validator tests it against. A casetype field seeds too: its tag
      is parsed at the start of the field's own bytes, so the slot is the tag's
      and the values are the case indices. Bitfields are omitted because their
      base word is shared, so a byte offset alone cannot seed one.

      The list over-approximates: it names candidates worth trying, not values
      the description is guaranteed to admit, so a consumer must run each
      through the codec to learn the verdict. *)

  val struct_params : struct_ -> Types.param list
  (** Formal parameters of a struct. *)

  val input_param_names : struct_ -> string list
  (** Names of the input (non-mutable) parameters, in declaration order, which
      is the order the generated validator and its wrapper take them. *)

  val input_param_c_types : struct_ -> string list
  (** C type of each input (non-mutable) parameter, in declaration order, e.g.
      [["uint8_t"; "uint16_t"]]. Matches the widths the generated validator
      wrapper takes, so a caller can build the wrapper call without reading the
      generated header. *)

  val param_c_types : struct_ -> [ `Input of string | `Output of string ] list
  (** [param_c_types s] is, for each parameter of [s] in declaration order, its
      C type: an input's is the type the generated validator wrapper takes
      ({!input_param_c_types}), an output's the type of the cell the wrapper
      takes a pointer to. *)

  val struct_typ : struct_ -> unit Types.typ
  (** View a 3D struct as a wire type. *)

  val param : string -> 'a Types.typ -> Types.param
  (** Immutable parameter declaration. *)

  val mutable_param : string -> 'a Types.typ -> Types.param
  (** Mutable parameter declaration. *)

  val param_struct :
    string ->
    Types.param list ->
    ?where:bool Types.expr ->
    field list ->
    struct_
  (** Parameterised 3D struct. *)

  val apply : 'a Types.typ -> int Types.expr list -> 'a Types.typ
  (** Apply a parameterised type to integer arguments. *)

  val type_ref : string -> 'a Types.typ
  (** Unqualified type reference. *)

  val qualified_ref : string -> string -> 'a Types.typ
  (** Qualified type reference. *)

  val pp_typ : Format.formatter -> 'a Types.typ -> unit
  (** Pretty-printer for 3D-facing type syntax. *)

  val pp_module : Format.formatter -> module_ -> unit
  (** Pretty-printer for 3D modules. *)

  val struct_size : struct_ -> int option
  (** Fixed wire size of a struct, if known statically. *)

  val of_module : name:string -> module_:module_ -> wire_size:int -> t
  (** Wrap an existing 3D module as a schema. *)
end
