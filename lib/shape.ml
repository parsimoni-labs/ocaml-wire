open Types

(* Why a field consumes the rest of the buffer, for the message, or [None] when
   it does not. Beside the greedy leaves, a named casetype field dispatching on
   a non-integer tag counts: the projection rewrites it into its tag plus an
   [all_bytes] body ({!Types.split_string_casetype_fields}), which is as
   unbounded as writing that body by hand. That rewrite runs when the codec is
   projected, after this guard, so the shape has to be read off the tag here;
   left to EverParse it parses and then fails F* verification with a kind error
   on generated code. The tag test is the rewrite's own: a tag with an integer
   view dispatches as an integer, anything else is split. *)
let greedy_cause (Types.Field f) =
  match (f.field_name, f.field_typ) with
  | Some _, Types.Casetype { tag; _ } when not (Types.is_int_representable tag)
    ->
      Some "a casetype dispatching on a non-integer tag"
  | _ when Types.ends_greedy f.field_typ ->
      Some "all_bytes / all_zeros, or a sub-codec ending in one"
  | _ -> None

(* A greedy field consumes the rest of the buffer, so it is only meaningful as
   the last field: an earlier one starves every field after it (and 3D's
   [:consume-all] must be last too). This also covers an embedded sub-codec
   ending in a greedy field, whose tail would otherwise swallow the following
   field's bytes. Reject it at construction rather than silently truncating
   later fields at decode. *)
let reject_greedy_not_last name fields =
  let rec check = function
    | [] | [ _ ] -> ()
    | (Types.Field f as field) :: rest ->
        (match greedy_cause field with
        | None -> ()
        | Some cause ->
            Fmt.invalid_arg
              "Codec.v %s: a field that consumes the rest of the buffer (%s) \
               must be the last field, but %s is followed by more fields"
              name cause
              (Option.value ~default:"<anon>" f.field_name));
        check rest
  in
  check fields

(* EverParse issue #321: a direct [[:zeroterm]] field extracts when it is the
   struct's only field, but adding any sibling creates a KaRaMeL bundling cycle.
   Follow the wrappers whose projection keeps that suffix; a dynamic [optional]
   instead projects through a separate casetype, while [optional_or] keeps the
   inner field on the wire and therefore keeps its suffix. *)
let rec renders_zeroterm : type a. a Types.typ -> bool = function
  | Types.Zeroterm -> true
  | Types.Map { inner; _ } -> renders_zeroterm inner
  | Types.Where { inner; _ } -> renders_zeroterm inner
  | Types.Enum { base; _ } -> renders_zeroterm base
  | Types.Optional { present = Types.Bool true; inner } ->
      renders_zeroterm inner
  | Types.Optional_or { present = Types.Bool true; inner; _ } ->
      renders_zeroterm inner
  | Types.Optional_or { present = Types.Bool false; _ } -> false
  | Types.Optional_or { inner; _ } -> renders_zeroterm inner
  | _ -> false

let reject_zeroterm_with_sibling name = function
  | [] | [ _ ] -> ()
  | fields ->
      List.iter
        (fun (Types.Field f) ->
          if renders_zeroterm f.field_typ then
            Fmt.invalid_arg
              "Codec.v %s: zeroterm field %s has a sibling, but EverParse \
               cannot extract that struct (project-everest/everparse#321). Use \
               zeroterm_at_most or put zeroterm in a one-field codec."
              name
              (Option.value ~default:"<anon>" f.field_name))
        fields

(* A [where true] is elided by the projection (no refinement is emitted), so it
   is a harmless no-op wrapper even inside a container. Only a non-trivial cond
   emits a refined element, which is what EverParse rejects. *)
let rec any_real_where : type a. a Types.typ -> bool = function
  | Types.Where { cond = Types.Bool true; inner } -> any_real_where inner
  | Types.Where _ -> true
  | Types.Map { inner; _ } -> any_real_where inner
  | Types.Enum { base; _ } -> any_real_where base
  | Types.Array { elem; _ } -> any_real_where elem
  | Types.Repeat { elem; _ } -> any_real_where elem
  | Types.Optional { inner; _ } -> any_real_where inner
  | Types.Optional_or { inner; _ } -> any_real_where inner
  | Types.Single_elem { elem; _ } -> any_real_where elem
  | _ -> false

(* A [Wire.where] is expressible in 3D only as a top-level field refinement
   ([UINT8 g { cond }], which projects and is enforced). Inside a container the
   projection emits invalid 3D that 3d.exe rejects ([UINT8 { cond } vals[N]] for
   an array element, [UINT8 { cond } opt[:byte-size ...]] for an optional inner):
   an element refinement cannot reference the outer field it needs. Such a where
   would ship a codec whose [.3d] does not compile while OCaml decode silently
   drops the constraint, so reject it at construction. *)
let reject_nested_where name fields =
  let fail fname =
    Fmt.invalid_arg
      "Codec.v %s: field %s puts a Wire.where inside a container element; a \
       where projects to 3D only as a top-level field refinement, so this \
       shape has no verified validator. Move the constraint to the field \
       itself or a codec ~where."
      name fname
  in
  let check_cases : type a k. string -> (a, k) Types.case_branch list -> unit =
   fun fname cases ->
    List.iter
      (fun (Types.Case_branch { cb_inner; _ }) ->
        if any_real_where cb_inner then fail fname)
      cases
  in
  let rec check_typ : type a. string -> a Types.typ -> unit =
   fun fname t ->
    match t with
    | Types.Where { inner; _ } -> check_typ fname inner
    | Types.Map { inner; _ } -> check_typ fname inner
    | Types.Enum { base; _ } -> check_typ fname base
    | Types.Array { elem; _ } -> if any_real_where elem then fail fname
    | Types.Repeat { elem; _ } -> if any_real_where elem then fail fname
    | Types.Single_elem { elem; _ } -> if any_real_where elem then fail fname
    | Types.Optional { inner; _ } -> if any_real_where inner then fail fname
    | Types.Optional_or { inner; _ } -> if any_real_where inner then fail fname
    (* A [where] as a case body projects to [case k: T { cond } v;], which is
       not valid 3D (a refinement is not allowed on a case body), unlike a
       top-level field refinement. Reject a non-trivial one. *)
    | Types.Casetype { cases; _ } -> check_cases fname cases
    | Types.Union { cases; _ } -> check_cases fname cases
    | _ -> ()
  in
  List.iter
    (fun (Types.Field f) ->
      check_typ (Option.value ~default:"<anon>" f.field_name) f.field_typ)
    fields

(* Whether 3D refuses a refinement after a field of this type. EverParse takes
   [{ cond }] only on a field it reads as a scalar: a [[:byte-size]] / array /
   zeroterm span is refused as "Non-scalar field 'X' cannot be refined with
   constraints", and a sub-codec, casetype or dynamic optional (which projects
   to one of those) is refused for want of a reader. A statically-absent
   optional projects to a 0-byte [unit] field carrying no refinement at all, so
   it takes one harmlessly. Everything not listed keeps its diagnostic with
   EverParse, so this cannot refuse a field 3D would have refined. *)
let rec refinement_rejected : type a. a Types.typ -> bool = function
  | Types.All_bytes | Types.All_zeros | Types.Zeroterm
  | Types.Zeroterm_at_most _ | Types.Byte_array _ | Types.Byte_array_where _
  | Types.Byte_slice _ | Types.Uint_var _ | Types.Array _ | Types.Repeat _
  | Types.Single_elem _ | Types.Codec _ | Types.Casetype _ | Types.Union _ ->
      true
  | Types.Optional { present = Types.Bool false; _ }
  | Types.Optional_or { present = Types.Bool false; _ } ->
      false
  | Types.Optional { present = Types.Bool true; inner } ->
      refinement_rejected inner
  | Types.Optional _ -> true
  (* A dynamic [optional_or] occupies its inner's bytes either way, so it
     renders as the inner field does. *)
  | Types.Optional_or { inner; _ } -> refinement_rejected inner
  | Types.Map { inner; _ } -> refinement_rejected inner
  | Types.Enum { base; _ } -> refinement_rejected base
  | Types.Where { inner; _ } -> refinement_rejected inner
  | _ -> false

(* Whether the projection lifts a [where] out of the type and into the field's
   refinement, which it does from the top and from under the [enum] / [map]
   wrappers it sees through. Such a [where] lands exactly where a
   [~constraint_] does, so it meets the same rule. *)
let rec lifts_where : type a. a Types.typ -> bool = function
  | Types.Where _ -> true
  | Types.Enum { base; _ } -> lifts_where base
  | Types.Map { inner; _ } -> lifts_where inner
  | _ -> false

(* A [~constraint_] or [~self_constraint] renders as a refinement on the field
   it is written on, which 3D allows only on a scalar. On a byte span, an array,
   a sub-codec or a casetype the generated [.3d] does not compile, while OCaml
   decode still enforces the predicate, so the two halves would disagree on
   exactly the inputs the constraint exists to reject. *)
let reject_refined_non_scalar name fields =
  List.iter
    (fun (Types.Field f) ->
      if
        (Option.is_some f.constraint_ || lifts_where f.field_typ)
        && refinement_rejected f.field_typ
      then
        Fmt.invalid_arg
          "Codec.v %s: field %s carries a constraint, but EverParse refines \
           only scalar fields: a byte span, array, sub-codec or casetype field \
           has no verified validator with one. Put the constraint on a scalar \
           field the expression reads."
          name
          (Option.value ~default:"<anon>" f.field_name))
    fields

let reject_duplicate_field_names name fields =
  let seen = Hashtbl.create (List.length fields) in
  List.iter
    (fun (Types.Field f) ->
      match f.field_name with
      | None -> ()
      | Some field when Hashtbl.mem seen field ->
          Fmt.invalid_arg "Codec.v %S: duplicate field name %S" name field
      | Some field -> Hashtbl.add seen field ())
    fields

(* The ASN.1 component or CBOR member a type holds, if any, under any wrapper a
   binary codec reads through. *)
let rec member_in : type a. a Types.typ -> [ `Der | `Cbor ] option = function
  | Types.Der _ -> Some `Der
  | Types.Cbor _ -> Some `Cbor
  | Types.Map { inner; _ } -> member_in inner
  | Types.Where { inner; _ } -> member_in inner
  | Types.Optional { inner; _ } -> member_in inner
  | Types.Optional_or { inner; _ } -> member_in inner
  | Types.Enum { base; _ } -> member_in base
  | Types.Apply { typ; _ } -> member_in typ
  | Types.Array { elem; _ } -> member_in elem
  | Types.Repeat { elem; _ } -> member_in elem
  | Types.Single_elem { elem; _ } -> member_in elem
  | Types.Casetype { tag; cases; _ } -> (
      match member_in tag with Some m -> Some m | None -> cases_member cases)
  | Types.Union { cases; _ } -> cases_member cases
  | _ -> None

and cases_member : type a k.
    (a, k) Types.case_branch list -> [ `Der | `Cbor ] option =
 fun cases ->
  List.find_map
    (fun (Types.Case_branch { cb_inner; _ }) -> member_in cb_inner)
    cases

(* A component of [Asn1.sequence] has a DER tag and length, and a member of
   [Cbor.record] or [Cbor.tuple] a CBOR head and a place its record decides:
   a binary record has no reader for either, and 3D no type. *)
let reject_der_fields name fields =
  List.iter
    (fun (Types.Field f) ->
      let field = Option.value ~default:"<anon>" f.field_name in
      match member_in f.field_typ with
      | None -> ()
      | Some `Der ->
          Fmt.invalid_arg
            "Codec.v %s: field %s holds an ASN.1 component, which only \
             Asn1.sequence and Asn1.set read; a DER value enters a binary \
             record as nested ~size (codec (Asn1.codec t))"
            name field
      | Some `Cbor ->
          Fmt.invalid_arg
            "Codec.v %s: field %s holds a CBOR member, which only Cbor.record \
             and Cbor.tuple read; a CBOR value enters a binary record as \
             nested ~size (codec (Cbor.codec t))"
            name field)
    fields

(* The DER or CBOR codec a type holds anywhere but as the whole of a [nested]
   region, under the wrappers a value passes through. *)
let rec outside_nested : type a.
    nested:bool -> a Types.typ -> [ `Der | `Cbor ] option =
 fun ~nested -> function
  | Types.Codec { codec_struct; _ } ->
      if nested then None else Types.backend codec_struct
  | Types.Single_elem { elem; at_most; _ } ->
      outside_nested ~nested:(not at_most) elem
  | Types.Map { inner; _ } -> outside_nested ~nested inner
  | Types.Where { inner; _ } -> outside_nested ~nested inner
  | Types.Optional { inner; _ } -> outside_nested ~nested:false inner
  | Types.Optional_or { inner; _ } -> outside_nested ~nested:false inner
  | Types.Apply { typ; _ } -> outside_nested ~nested:false typ
  | Types.Array { elem; _ } -> outside_nested ~nested:false elem
  | Types.Repeat { elem; _ } -> outside_nested ~nested:false elem
  | Types.Casetype { cases; _ } -> cases_outside_nested cases
  | Types.Union { cases; _ } -> cases_outside_nested cases
  | _ -> None

and cases_outside_nested : type a k.
    (a, k) Types.case_branch list -> [ `Der | `Cbor ] option =
 fun cases ->
  List.find_map
    (fun (Types.Case_branch { cb_inner; _ }) ->
      outside_nested ~nested:false cb_inner)
    cases

(* A DER or CBOR value has a length of its own, which 3D cannot read: a binary
   record hands it the region [nested ~size] bounds, and the DER or CBOR
   validator must consume all of it (docs/asn1.md and docs/cbor.md, Backend
   selection). *)
let reject_outside_nested name fields =
  List.iter
    (fun (Types.Field f) ->
      let field = Option.value ~default:"<anon>" f.field_name in
      match outside_nested ~nested:false f.field_typ with
      | None -> ()
      | Some `Der ->
          Fmt.invalid_arg
            "Codec.v %s: field %s holds a DER codec outside nested ~size; a \
             DER value enters a binary record as nested ~size (codec \
             (Asn1.codec t)), which hands its validator exactly the region it \
             must consume"
            name field
      | Some `Cbor ->
          Fmt.invalid_arg
            "Codec.v %s: field %s holds a CBOR codec outside nested ~size; a \
             CBOR value enters a binary record as nested ~size (codec \
             (Cbor.codec t)), which hands its validator exactly the region it \
             must consume"
            name field)
    fields

(* A case body may read the fields before its casetype and the codec's
   parameters, which the casetype's declaration takes after its tag. The codec
   binds them where the casetype or union is a field of the record (seen
   through [map], [where] and [enum]); under an optional, in an array, a repeat
   or a sized region, or inside another case body, a body is read with no
   record around it. *)
let rec case_reads : type a. a Types.typ -> bool = function
  | Casetype { cases; _ } -> Types.case_args cases <> [] || bodies_read cases
  | Union { cases; _ } -> Types.case_args cases <> [] || bodies_read cases
  | Map { inner; _ } -> case_reads inner
  | Where { inner; _ } -> case_reads inner
  | Optional { inner; _ } -> case_reads inner
  | Optional_or { inner; _ } -> case_reads inner
  | Enum { base; _ } -> case_reads base
  | Single_elem { elem; _ } -> case_reads elem
  | Array { elem; _ } -> case_reads elem
  | Repeat { elem; _ } -> case_reads elem
  | Apply { typ; _ } -> case_reads typ
  | _ -> false

and bodies_read : type a k. (a, k) Types.case_branch list -> bool =
 fun cases ->
  List.exists
    (fun (Types.Case_branch { cb_inner; _ }) -> case_reads cb_inner)
    cases

let rec misplaced_case_read : type a. a Types.typ -> bool = function
  | Map { inner; _ } -> misplaced_case_read inner
  | Where { inner; _ } -> misplaced_case_read inner
  | Enum { base; _ } -> misplaced_case_read base
  | Casetype { cases; _ } -> bodies_read cases
  | Union { cases; _ } -> bodies_read cases
  | t -> case_reads t

let reject_misplaced_case_read name fields =
  List.iter
    (fun (Types.Field f) ->
      if misplaced_case_read f.field_typ then
        Fmt.invalid_arg
          "Codec.v %s: field %s holds a casetype or union whose case bodies \
           read a field of the record or a parameter, under an optional, in an \
           array, a repeat or a sized region, or inside another case body; \
           such a body is read with the record's values only where its \
           casetype or union is a field of the record"
          name
          (Option.value ~default:"<anon>" f.field_name))
    fields

(* The combinator of a span whose size is not a literal, or [None]. A field
   compiles its own size against the record, but a [nested] element is read,
   written and measured inside its region with no record around it, so only a
   literal size answers there. 3D projects the shape; OCaml has no reader or
   writer for it. *)
let rec unsized_element : type a. a Types.typ -> string option = function
  | Types.Byte_array { size = Types.Int _ }
  | Types.Byte_slice { size = Types.Int _ }
  | Types.Byte_array_where { size = Types.Int _; _ }
  | Types.Zeroterm_at_most { size = Types.Int _ }
  | Types.Uint_var { size = Types.Int _; _ }
  | Types.Single_elem { size = Types.Int _; _ }
  | Types.Array { len = Types.Int _; _ } ->
      None
  | Types.Byte_array _ -> Some "byte_array"
  | Types.Byte_slice _ -> Some "byte_slice"
  | Types.Byte_array_where _ -> Some "byte_array_where"
  | Types.Zeroterm_at_most _ -> Some "zeroterm_at_most"
  | Types.Uint_var _ -> Some "uint_var"
  | Types.Single_elem _ -> Some "nested"
  | Types.Array _ -> Some "array"
  | Types.Map { inner; _ } -> unsized_element inner
  | Types.Where { inner; _ } -> unsized_element inner
  | Types.Enum { base; _ } -> unsized_element base
  | _ -> None

(* The two shapes whose size OCaml reads only as a literal: the count of an
   [array], and the size of a [nested] element. *)
let rec unsized_part : type a. a Types.typ -> string option = function
  | Types.Array { len = Types.Int _; elem; _ } -> unsized_part elem
  | Types.Array _ ->
      Some
        "is an array whose length is not a literal; an array reads a literal \
         count of fixed-width elements, so bound a counted list with \
         Field.repeat ~size:(count * element width)"
  | Types.Single_elem { elem; _ } -> (
      match unsized_element elem with
      | Some combinator ->
          Fmt.kstr Option.some
            "holds a nested %s whose size is not a literal; a nested element \
             is read and written without the record its size reads, so give \
             the element a literal size, or drop the nested and size the %s \
             itself"
            combinator combinator
      | None -> unsized_part elem)
  | Types.Map { inner; _ } -> unsized_part inner
  | Types.Where { inner; _ } -> unsized_part inner
  | Types.Enum { base; _ } -> unsized_part base
  | Types.Optional { inner; _ } -> unsized_part inner
  | Types.Optional_or { inner; _ } -> unsized_part inner
  | _ -> None

let reject_unread_sizes name fields =
  List.iter
    (fun (Types.Field f) ->
      match unsized_part f.field_typ with
      | None -> ()
      | Some why ->
          Fmt.invalid_arg "Codec.v %s: field %s %s." name
            (Option.value ~default:"<anon>" f.field_name)
            why)
    fields

let reject_invalid_codec_shape ?where name fields =
  reject_der_fields name fields;
  reject_outside_nested name fields;
  reject_duplicate_field_names name fields;
  reject_greedy_not_last name fields;
  reject_zeroterm_with_sibling name fields;
  reject_nested_where name fields;
  reject_refined_non_scalar name fields;
  reject_misplaced_case_read name fields;
  try check_fields where (bound_regions where fields)
  with Invalid_argument msg -> Fmt.invalid_arg "Codec.v %S: %s" name msg
