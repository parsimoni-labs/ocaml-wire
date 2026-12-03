open Dsl

(* Encoded byte size of [v] under [typ], computed from the value rather
   than from a buffer. Mirrors [field_wire_size] for fixed cases and
   reads the value for variable byte fields. Sub-codecs delegate to the
   value-driven [codec_size_of_value] baked in at codec construction.

   A size that names an input parameter resolves through the context, and one
   that names a sibling field through [field], which the codec holding the
   value supplies from the record being encoded. *)

(* The nodes of a size expression that only the context, the record or the
   buffer can answer. A conditional is one node: the value never settles it. *)
let rec size_leaves (e : int expr) : int expr list =
  match e with
  | Int _ -> []
  | Ref _ | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos | If_then_else _
  | Previous _ ->
      [ e ]
  | Add (a, b)
  | Sub (a, b)
  | Mul (a, b)
  | Div (a, b)
  | Mod (a, b)
  | Land (a, b)
  | Lor (a, b)
  | Lxor (a, b)
  | Lsl (a, b)
  | Lsr (a, b) ->
      size_leaves a @ size_leaves b
  | Lnot a | Cast (_, a) -> size_leaves a

(* A field whose byte extent neither the context nor the record resolves cannot
   be measured from the value alone. Returning 0 would under-report the whole
   field, and a caller sizing a buffer from that answer writes past it, so
   refuse instead, naming the first leaf that does not answer. When every leaf
   answers, the arithmetic left the int range. *)
let unresolved_size ~field ctx size what =
  let leaves = size_leaves size in
  let unbound = function
    | Param_ref p as e when Option.is_none (size_in_ctx ctx e) -> Some p.name
    | _ -> None
  and unread = function
    | Ref (_, name) when Option.is_none (field name) -> Some name
    | _ -> None
  and answers = function Ref _ | Param_ref _ -> true | _ -> false in
  match (List.find_map unbound leaves, List.find_map unread leaves) with
  | Some p, _ ->
      Fmt.invalid_arg
        "Codec.size: the %s field's size reads the input parameter %s, which \
         is unbound; pass ?env with it bound."
        what p
  | None, Some f ->
      Fmt.invalid_arg
        "Codec.size: the %s field's size reads the field %s, which has no \
         integer value where the size is measured."
        what f
  | None, None when List.for_all answers leaves ->
      Fmt.invalid_arg "Codec.size: the %s field's size does not fit an int."
        what
  | None, None ->
      Fmt.invalid_arg
        "Codec.size: the %s field's size reads a position, a type's size or a \
         condition, which the value alone does not settle."
        what

let resolved_size ?(field = fun _ -> None) ctx size what =
  match size_in_ctx ~field ctx size with
  | Some n -> n
  | None -> unresolved_size ~field ctx size what

let rec size_of_typ_value : type a.
    ?field:(string -> int option) -> eval_ctx -> a typ -> a -> int =
 fun ?field ctx typ v ->
  match typ with
  | Uint8 -> 1
  | Uint16 _ -> 2
  | Uint32 _ -> 4
  | Uint64 _ -> 8
  | Int8 -> 1
  | Int16 _ -> 2
  | Int32 _ -> 4
  | Int64 _ -> 8
  | Float32 _ -> 4
  | Float64 _ -> 8
  | Bits { base = U8; _ } -> 1
  | Bits { base = U16 _; _ } -> 2
  | Bits { base = U32 _; _ } -> 4
  | Unit -> 0
  | All_bytes -> String.length v
  | All_zeros -> String.length v
  | Zeroterm -> String.length v + 1
  | Zeroterm_at_most { size = Int n } -> n
  | Zeroterm_at_most { size } ->
      resolved_size ?field ctx size "zeroterm_at_most"
  | Byte_array { size = Int n } -> n
  | Byte_array _ -> String.length v
  | Byte_array_where { size = Int n; _ } -> n
  | Byte_array_where _ -> String.length v
  | Byte_slice { size = Int n } -> n
  | Byte_slice _ -> Bytesrw.Bytes.Slice.length v
  | Uint_var { size = Int n; _ } -> n
  | Uint_var { size; _ } -> resolved_size ?field ctx size "uint_var"
  | Map { inner; encode; _ } -> size_of_typ_value ?field ctx inner (encode v)
  | Where { inner; _ } -> size_of_typ_value ?field ctx inner v
  | Enum { base; _ } -> size_of_typ_value ?field ctx base v
  | Optional { present = Bool true; inner } ->
      size_of_typ_value ?field ctx inner (Option.get v)
  | Optional { present = Bool false; _ } -> 0
  | Optional { inner; _ } -> (
      (* Dynamic gate: value drives presence at encode time. The
         buffer-driven [present_fn] is the decode-side oracle and would
         disagree with [v] here, so consult [v] directly. *)
      match v with
      | Some inner_v -> size_of_typ_value ?field ctx inner inner_v
      | None -> 0)
  | Optional_or { present = Bool true; inner; _ } ->
      size_of_typ_value ?field ctx inner v
  | Optional_or { present = Bool false; _ } -> 0
  | Optional_or { inner; _ } ->
      (* Dynamic gate: encode always has a value (the default fills in
         for [None]); the encoder writes the inner regardless of what
         the runtime gate would have said at decode. *)
      size_of_typ_value ?field ctx inner v
  | Codec { codec_size_of_value; _ } -> codec_size_of_value ctx v
  | Single_elem { size = Int n; elem; at_most } ->
      let actual = size_of_typ_value ?field ctx elem v in
      check_nested_size ~at_most ~expected:n ~actual;
      n
  | Single_elem { size; elem; at_most } ->
      let n = resolved_size ?field ctx size "nested" in
      let actual = size_of_typ_value ?field ctx elem v in
      check_nested_size ~at_most ~expected:n ~actual;
      n
  | Repeat { size = Int expected; elem; seq } ->
      exact_repeat_elements seq ~expected
        ~size_of:(size_of_typ_value ctx elem)
        v
      |> List.fold_left (fun total (_, size) -> total + size) 0
  | Repeat { size; elem; seq = Seq_map s } -> (
      (* The budget is what the description declares the region to be; when the
         context or the record resolves it, encode is held to it here as it is
         for a literal. A repeat measured apart from its record has only the
         elements' own extent to answer with. *)
      match size_in_ctx ?field ctx size with
      | Some expected ->
          exact_repeat_elements (Seq_map s) ~expected
            ~size_of:(size_of_typ_value ctx elem)
            v
          |> List.fold_left (fun total (_, size) -> total + size) 0
      | None ->
          let total = Stdlib.ref 0 in
          s.iter (fun e -> total := !total + size_of_typ_value ctx elem e) v;
          !total)
  | Array { len = Int expected; elem; seq } ->
      exact_array_elements seq ~expected v
      |> List.fold_left
           (fun total value -> total + size_of_typ_value ctx elem value)
           0
  | Array { len; elem; seq = Seq_map s } -> (
      match size_in_ctx ?field ctx len with
      | Some expected ->
          exact_array_elements (Seq_map s) ~expected v
          |> List.fold_left
               (fun total value -> total + size_of_typ_value ctx elem value)
               0
      | None ->
          let total = Stdlib.ref 0 in
          s.iter (fun e -> total := !total + size_of_typ_value ctx elem e) v;
          !total)
  | Apply { typ; _ } -> size_of_typ_value ?field ctx typ v
  | Casetype { tag; cases; _ } ->
      (* Tag bytes plus the matched case's body: find the branch whose
         [project] accepts [v], then size its inner from the projected body.
         Without this the value-driven size dropped the whole casetype to 0,
         so [Codec.size] under-allocated and [encode] ran off the
         buffer. A value no branch projects has no size for the same reason it
         has no bytes, and says so rather than answering with the tag width a
         caller would then allocate for. *)
      let tag_size = Option.value ~default:0 (Pp_3d.inner_wire_size tag) in
      let rec find = function
        | [] -> Encode_guard.raise_no_matching_case ()
        | Case_branch { cb_inner; cb_project; _ } :: rest -> (
            match cb_project v with
            | Some (_tag, body) ->
                tag_size + size_of_typ_value ?field ctx cb_inner body
            | None -> find rest)
      in
      find cases
  | Union { cases; _ } ->
      (* The tag is another field's bytes: the union is its body alone. *)
      let rec find = function
        | [] -> Encode_guard.raise_no_matching_case ()
        | Case_branch { cb_inner; cb_project; _ } :: rest -> (
            match cb_project v with
            | Some (_tag, body) -> size_of_typ_value ?field ctx cb_inner body
            | None -> find rest)
      in
      find cases
  | Struct _ -> 0
  | Type_ref _ -> 0
  | Qualified_ref _ -> 0
  | Der _ ->
      invalid_arg
        "Layout.size_of_typ_value: a DER component has no binary layout"
  | Cbor _ ->
      invalid_arg "Layout.size_of_typ_value: a CBOR member has no binary layout"

(* Whether measuring a value of [typ] reads a size that is not a literal, so
   that [size_of_typ_value] may need the record's fields to resolve it: the
   branches above that pass [field] on, down to a [resolved_size] or to the
   bound of a repeat or an array. *)
let rec sized_by_field : type a. a typ -> bool = function
  | Zeroterm_at_most { size = Int _ } | Uint_var { size = Int _; _ } -> false
  | Zeroterm_at_most _ | Uint_var _ -> true
  | Repeat { size = Int _; _ } | Array { len = Int _; _ } -> false
  | Repeat _ | Array _ -> true
  | Single_elem { size = Int _; elem; _ } -> sized_by_field elem
  | Single_elem _ -> true
  | Map { inner; _ } -> sized_by_field inner
  | Where { inner; _ } -> sized_by_field inner
  | Optional { inner; _ } -> sized_by_field inner
  | Optional_or { inner; _ } -> sized_by_field inner
  | Enum { base; _ } -> sized_by_field base
  | Apply { typ; _ } -> sized_by_field typ
  | Casetype { cases; _ } -> List.exists case_sized_by_field cases
  | Union { cases; _ } -> List.exists case_sized_by_field cases
  | _ -> false

and case_sized_by_field : type a k. (a, k) case_branch -> bool =
 fun (Case_branch { cb_inner; _ }) -> sized_by_field cb_inner

(* An array of a literal count of fixed-width elements is a byte count too. *)
let array_len ~combinator len elem =
  match (literal_size ~combinator len, Lower_3d.field_wire_size elem) with
  | Int n, Some k when k > 0 && n > Sys.max_string_length / k ->
      Fmt.invalid_arg
        "Wire.%s: %d elements of %d bytes are more than a buffer can hold"
        combinator n k
  | len, _ -> len

let array ~len elem =
  reject_decoration ~combinator:"array" elem;
  reject_bitfield_element ~combinator:"array" elem;
  reject_non_array_element ~combinator:"array" elem;
  (Array { len = array_len ~combinator:"array" len elem; elem; seq = seq_list }
    : _ typ)

let array_seq seq ~len elem =
  reject_decoration ~combinator:"array_seq" elem;
  reject_bitfield_element ~combinator:"array_seq" elem;
  reject_non_array_element ~combinator:"array_seq" elem;
  (Array { len = array_len ~combinator:"array_seq" len elem; elem; seq }
    : _ typ)

let rec c_type_of : type a. a typ -> string = function
  | Uint8 | Bits { base = U8; _ } -> "uint8_t"
  | Uint16 _ | Bits { base = U16 _; _ } -> "uint16_t"
  | Uint32 _ | Bits { base = U32 _; _ } -> "uint32_t"
  | Uint64 _ -> "uint64_t"
  (* Signed types project to UINT* in 3D so EverParse only sees unsigned
     widths; the same width drives the C field type. *)
  | Int8 -> "uint8_t"
  | Int16 _ -> "uint16_t"
  | Int32 _ -> "uint32_t"
  | Int64 _ -> "uint64_t"
  (* Floats are also projected as the same-width UINT* in 3D, since the
     verified parser sees the bit pattern; the float reinterpretation is
     OCaml-side. *)
  | Float32 _ -> "uint32_t"
  | Float64 _ -> "uint64_t"
  (* A wrapper does not change the wire bytes, so the C type is the inner
     type's. *)
  | Map { inner; _ } -> c_type_of inner
  | Enum { base; _ } -> c_type_of base
  | Where { inner; _ } -> c_type_of inner
  | Optional { inner; _ } -> c_type_of inner
  | Optional_or { inner; _ } -> c_type_of inner
  (* No wildcard, so that a new constructor has to be placed by hand. A
     field of one of these reaches C as the offset it starts at. *)
  | Uint_var _ | Unit | All_bytes | All_zeros | Zeroterm | Zeroterm_at_most _
  | Array _ | Byte_array _ | Byte_array_where _ | Byte_slice _ | Single_elem _
  | Casetype _ | Struct _ | Type_ref _ | Qualified_ref _ | Apply _ | Codec _
  | Repeat _ | Union _ | Der _ | Cbor _ ->
      "uint32_t"

let ml_type_of : type a. a typ -> string = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint_var _ | Bits _ -> "int"
  | Uint64 _ -> "int64"
  | Int8 | Int16 _ | Int32 _ -> "int"
  | Int64 _ -> "int64"
  | Float32 _ | Float64 _ -> "float"
  | _ -> "int"
