type 'a t = {
  id : int;
  name : string;
  typ : 'a Types.typ;
  constraint_ : bool Types.expr option;
  action : Types.action option;
  doc : string option;
}

let id_counter = Atomic.make 0

type 'a anon = { anon_typ : 'a Types.typ }

let pp ppf f = Fmt.pf ppf "%s" f.name

let reject_no_int64_slot ~combinator name typ =
  if not (Types.has_int64_slot typ) then
    Fmt.invalid_arg
      "Wire.Field.%s: field %S does not have a full-width int64 validation slot"
      combinator name

(* A DER component or a CBOR member has no integer view and no action hook:
   [Asn1] or [Cbor] reads it, and would drop either. *)
let reject_refined_der name typ ~refined =
  match typ with
  | Types.Der _ when refined ->
      Fmt.invalid_arg
        "Wire.Field.make: field %S is an ASN.1 component, which takes no \
         constraint and no action: DER has no expression over its components"
        name
  | Types.Cbor _ when refined ->
      Fmt.invalid_arg
        "Wire.Field.make: field %S is a CBOR member, which takes no constraint \
         and no action: CDDL has no expression over its members"
        name
  | _ -> ()

(* The constraint is a function of the field it constrains, so the field is
   made first, without it. A constraint cannot read {!Types.Previous}, which no
   backend projects. *)
let where_ w f =
  let e = w f in
  Reduce.outside e;
  e

let make name ?where ?action ?doc typ =
  reject_refined_der name typ
    ~refined:(Option.is_some where || Option.is_some action);
  let id = Atomic.fetch_and_add id_counter 1 in
  let f = { id; name; typ; constraint_ = None; action; doc } in
  match where with
  | None -> f
  | Some w -> { f with constraint_ = Some (where_ w f) }

(* The decorations are fields, not types, so none can be nested inside an
   [array], where 3D has no projection for it. EverParse refines no field whose
   presence the bytes decide and no list, so only [optional_or] takes a
   [where]. *)
let optional name ?action ~present typ =
  make name ?action (Types.optional present typ)

let optional_or name ?where ?action ~present ~default typ =
  let f = make name ?action (Types.optional_or present ~default typ) in
  match where with
  | None -> f
  | Some w -> { f with constraint_ = Some (where_ w f) }

(* A sub-codec ending in a greedy field, at any depth, cannot be a repeat
   element: its first element would consume everything. *)
let codec_ends_greedy = Types.struct_ends_greedy

(* Types decodable as a casetype case body inside a repeat: the set
   [Codec_elem.read_elem] handles. A lone [bits] field and a bounded
   [zeroterm_at_most] are allowed, since the casetype packs them after its tag
   with a fixed footprint. *)
let rec is_repeat_case_body : type a. a Types.typ -> bool =
 fun typ ->
  let open Types in
  match typ with
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ | Int8 | Int16 _ | Int32 _ | Int64 _
  | Float32 _ | Float64 _ | Unit | Zeroterm | Bits _ ->
      true
  | Uint_var { size = Int _; _ } -> true
  | Byte_array { size = Int _ } | Byte_slice { size = Int _ } -> true
  | Zeroterm_at_most { size = Int _ } -> true
  | Codec { codec_struct; _ } -> not (codec_ends_greedy codec_struct)
  | Casetype { cases; _ } ->
      List.for_all
        (fun (Case_branch { cb_inner; _ }) -> is_repeat_case_body cb_inner)
        cases
  | Map { inner; _ } -> is_repeat_case_body inner
  | Where { inner; _ } -> is_repeat_case_body inner
  | Enum { base; _ } -> is_repeat_case_body base
  | _ -> false

(* An element [repeat] can both project to 3D and decode one at a time: a
   fixed-width scalar or byte span, a NUL-terminated string, or a self-bounded
   sub-codec or casetype, seen through [Map], [Where] and [Enum]. A sub-codec
   must also be [nz]: EverParse projects [repeat] as a byte-budget list of the
   codec's struct, and a list over a possibly empty element does not extract. *)
let rec is_repeat_element : type a. a Types.typ -> bool =
 fun typ ->
  let open Types in
  match typ with
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ | Int8 | Int16 _ | Int32 _ | Int64 _
  | Float32 _ | Float64 _ | Zeroterm ->
      true
  (* The loop sizes an element before it reads it, from its declaration: a
     [uint_var] whose width is not a literal has no size there. *)
  | Uint_var { size = Int n; _ } -> n > 0
  (* A 0-width element, [Unit] or a byte span of literal size zero, projects to
     a zero-size list element that EverParse refuses to extract. *)
  | Byte_array { size = Int n } | Byte_slice { size = Int n } -> n > 0
  | Codec { codec_struct; _ } ->
      (not (codec_ends_greedy codec_struct)) && Types.struct_nz codec_struct
  | Casetype { cases; _ } ->
      List.for_all
        (fun (Case_branch { cb_inner; _ }) -> is_repeat_case_body cb_inner)
        cases
  | Map { inner; _ } -> is_repeat_element inner
  | Where { inner; _ } -> is_repeat_element inner
  | Enum { base; _ } -> is_repeat_element base
  | _ -> false

let reject_unprojectable_repeat ~combinator typ =
  if not (is_repeat_element typ) then
    Fmt.invalid_arg
      "Wire.%s: element type does not project to 3D as a repeat element -- the \
       byte-budget loop only supports fixed-width scalars, byte spans of at \
       least one byte, NUL-terminated strings, and self-bounded sub-codecs and \
       casetypes. A sub-codec is not self-bounded when its tail is an \
       all_bytes / all_zeros field, its own or one it embeds: the first \
       element would take the whole budget."
      combinator

let repeat name ?action ~size typ =
  reject_unprojectable_repeat ~combinator:"repeat" typ;
  make name ?action (Types.repeat ~size typ)

let repeat_seq name ?action ~seq ~size typ =
  reject_unprojectable_repeat ~combinator:"repeat_seq" typ;
  make name ?action (Types.repeat_seq seq ~size typ)

let union name ?action ?doc ~on ~casetype cases =
  make name ?action ?doc
    (Types.union casetype ~tag:on.typ ~on:(Types.Ref (Types.I, on.name)) cases)

let anon typ = { anon_typ = typ }
let ref f = Types.Ref (Types.I, f.name)

let int64 f =
  reject_no_int64_slot ~combinator:"int64" f.name f.typ;
  Types.Ref (Types.I64, f.name)

let name f = f.name
let id f = f.id
let typ f = f.typ
let where f = f.constraint_
let action f = f.action
let doc f = f.doc

type any = Named : 'a t -> any | Anon : 'a anon -> any

let decl_of_any = function
  | Named f ->
      Types.field f.name ?constraint_:f.constraint_ ?action:f.action ?doc:f.doc
        f.typ
  | Anon a -> Types.anon_field a.anon_typ
