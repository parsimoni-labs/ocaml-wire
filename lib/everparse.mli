(** EverParse 3D export derived from wire descriptions.

    The main path is {!project} and {!write}. {!Raw} builds a 3D construct no
    codec expresses.

    {2 3D projection rules}

    Wire types project to EverParse 3D struct fields. Each named field gets a
    [<Name>Set*] callback ([<Name>SetU8], [<Name>SetU16BE], ...) that extracts
    its value during validation. The default visitor {!Wire_3d} ships,
    [<Name>_Fields.c], switches on the field index to fill a [<Name>Fields]
    struct; a caller wanting another layout writes its own visitor.

    Two EverParse limits shape the projection:

    + EverParse coalesces adjacent bitfields into one base word, so a bitfield
      takes the [:act] form, which runs for each bitfield, and not
      [:on-success], which runs once the word validates.
    + 3D has no field-level [if]/[else]. An optional field is
      [[:byte-size ((cond) ? n : 0)]], [n] or zero bytes depending on an earlier
      field.

    {b Scalar fields} ([uint8], [uint16be], ...) project to their 3D equivalents
    ([UINT8], [UINT16BE], ...) with an [:on-success] action:
    [{:on-success <Name>Set*(ctx, idx, Name); return true; }].

    {b Bitfields} ([bits ~width:n base]) project to [BASE Name : n] with an
    [:act] action: [{:act <Name>Set*(ctx, idx, Name); }].

    {b Byte-size fields} ([byte_array], [byte_slice], [repeat], and an
    [optional] whose presence the bytes decide) project to
    [UINT8 Name[:byte-size expr]] with an [:on-success] action:
    [{:on-success var pos = field_pos_32; <Name>SetBytes(ctx, idx, pos); return
     true; }], where [pos] is the field's position from the start of the buffer.

    {b Dynamic optional} ([optional cond inner]) where [cond] is not a literal
    bool projects to [TYPE Name[:byte-size ((cond) ? inner_size : 0)]] where
    [TYPE] is the 3D base type of [inner] and [inner_size] its fixed wire size.

    {b Static optional} ([optional (Bool true) inner]) projects as the inner
    field directly; [optional (Bool false) _] projects as [UINT8[:byte-size 0]]
    (zero bytes).

    {b Constraints} project as [{{ expr }}] on the field. A constraint goes on
    the field whose value it reads, not on a [[:byte-size]] field. *)

type t = {
  name : string;
  module_ : Types.module_;
  wire_size : int option;
  source : Types.struct_ option;
      (** The struct the schema was projected from, before its setters were
          added; [None] for a schema built by {!Raw.of_module}. *)
}
(** A named 3D schema with its module and wire size ([None] for variable-size
    schemas). *)

val pp : Format.formatter -> t -> unit
(** [pp ppf s] prints the name and wire size of [s]. *)

val validate_output_name : string -> unit
(** [validate_output_name name] checks that [name] is an ASCII identifier
    ([[A-Za-z_][A-Za-z0-9_]*]) and not a Windows device name such as [NUL] or
    [COM1], in any case.

    @raise Invalid_argument for any other name. *)

val filename : t -> string
(** [filename s] is the name of [s], capitalised as EverParse requires, with the
    [.3d] extension.

    @raise Invalid_argument if {!validate_output_name} refuses the name. *)

val uses_wire_ctx : t -> bool
(** [uses_wire_ctx s] is [true] iff [s] declares the [WireCtx] extern typedef,
    so that its C header includes [<Name>_ExternalTypedefs.h]. A schema
    projected with [`Ffi] does. *)

type visitor_field = {
  name : string;  (** Field name as declared in the codec. *)
  idx : int;  (** Index passed to the [WireSet*] callback. *)
  c_type : string;
      (** C type for the generated struct member: {!field-val_c_type}. *)
  setter : string;  (** [WireSet*] name that extracts this field. *)
  val_c_type : string;  (** C type of the value argument to the setter. *)
}
(** The type for a visitor member, from which a [WIRECTX] implementation such as
    {!Wire_3d}'s [<Name>_Fields] writes its struct and setters. *)

val visitor_member : string -> string
(** [visitor_member name] is the visitor struct member a field named [name]
    takes: [name] escaped against C's keywords and the macros of the headers the
    visitor includes ([int_], [NULL_], and [int__] for [int_]), so distinct
    names stay distinct members. *)

val visitor_fields : t -> visitor_field list
(** [visitor_fields s] is the visitor's members in index order: the named fields
    of {!field-source} and, for each codec it embeds as a field, under an
    optional or in a sized region, each field of that codec and a
    [<path>_present] flag per optional, named by path ([ipv4_tcp_src_port]). A
    path that spells an earlier member takes the first free [<path>_2],
    [<path>_3], ...: [ip_src] then [ip.src] are [ip_src] and [ip_src_2]. This is
    [[]] when [s] has no {!field-source}. *)

val visitor_setters : t -> (string * string) list
(** [visitor_setters s] is the [(setter, val_c_type)] of each distinct setter
    [s] calls, which the visitor implements. *)

val extern_fn_names : t -> string list
(** [extern_fn_names s] is the names of the extern functions [s] declares. *)

type struct_ = Types.struct_
type decl = Types.decl
type decl_case = Types.decl_case
type module_ = Types.module_

type mode = [ `Ffi | `Standalone ]
(** The type for projection modes. [`Standalone] is the [.3d] of the format
    alone, which EverParse compiles to a validator. [`Ffi] adds the [WireCtx]
    extern and a setter call per field, so the validator extracts each field
    through the visitor. *)

val project : ?mode:mode -> 'r Codec.t -> t
(** [project ?mode codec] projects [codec] to a 3D schema; [mode] defaults to
    [`Standalone]. A DER value under [nested ~size] is a byte region of that
    size. The struct-level and raw entry points live in {!Raw}. *)

val entrypoint_struct : t -> struct_ option
(** [entrypoint_struct s] is the struct of the entrypoint typedef of [s], if
    any. *)

type field_action_form = No_action | On_act | On_success

val equal_field_action_form : field_action_form -> field_action_form -> bool
(** [equal_field_action_form a b] is [true] iff [a] and [b] are the same. *)

val field_action_forms :
  struct_ -> (string option * bool * field_action_form) list
(** [field_action_forms st] is [(name, is_bitfield, form)] for each field of
    [st] in declaration order, [name] being [None] for an anonymous field and
    [form] the kind of its action. *)

type layout = [ `Separate | `Merged of string ]
(** The type for how {!write} lays schemas out in files. *)

val write : layout:layout -> outdir:string -> t list -> unit
(** [write ~layout ~outdir ts] writes [ts] to [outdir]: with [`Separate], one
    [.3d] per schema, and with [`Merged name], one [<name>.3d] declaring each
    type once. A sub-codec that one schema packs on its own keeps its validator.

    @raise Invalid_argument
      if two schemas declare different types under one name. *)

module Raw : sig
  type nonrec struct_ = struct_
  type field = Field.any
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
  (** [struct_of_codec c] is the 3D struct of [c]. *)

  val project_struct : ?mode:mode -> struct_ -> t
  (** [project_struct ?mode s] is {!project} on an already-lowered struct. *)

  val field :
    string ->
    ?constraint_:bool Types.expr ->
    ?action:Action.t ->
    'a Types.typ ->
    field
  (** [field name t] is the field [name] of type [t]. *)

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

  val struct_project : struct_ -> name:string -> keep:Field.any list -> struct_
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
  (** [int_slots s] is the byte slot of each named whole-byte integer field of
      [s], in declaration order. A bitfield shares its word and has none. *)

  val field_seeds : struct_ -> field_seed list
  (** [field_seeds s] is, for each field of [int_slots s] that a refinement of
      [s] compares with a value, its slot and those values: the constant of an
      equality, the values either side of an ordering, and the cases of a closed
      enum. A casetype's tag seeds with the case indices, and a
      [byte_array_where] a one-byte slot with the values its per-byte condition
      compares the byte with. A value is a candidate, which the codec may still
      refuse. *)

  val struct_params : struct_ -> Types.param list
  (** Formal parameters of a struct. *)

  val input_param_names : struct_ -> string list
  (** [input_param_names s] is the names of the input parameters of [s], in the
      order the validator takes them. *)

  val input_param_c_types : struct_ -> string list
  (** [input_param_c_types s] is the C type the validator wrapper takes for each
      input parameter of [s], such as [["uint8_t"; "uint16_t"]]. *)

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
