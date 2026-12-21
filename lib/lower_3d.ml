open Dsl

(* [shape] is a string, since a [decl] holds closures and cannot be compared. *)
let claim_name seen ~kind name shape =
  match Hashtbl.find_opt seen name with
  | None ->
      Hashtbl.add seen name shape;
      true
  | Some first when String.equal first shape -> false
  | Some _ ->
      Fmt.invalid_arg
        "Wire: two different %s are named %S; every reference to it resolves \
         to one of them, so rename one"
        kind name

(* A tag whose value is 64 bits on the wire, which 3D's [UINT64] holds. *)
let rec is_64_bit : type a. a typ -> bool = function
  | Uint64 _ | Int64 _ -> true
  | Enum { base; _ } -> is_64_bit base
  | Map { inner; _ } -> is_64_bit inner
  | Where { inner; _ } -> is_64_bit inner
  | Single_elem { elem; _ } -> is_64_bit elem
  | Apply { typ; _ } -> is_64_bit typ
  | _ -> false

(* The width of a signed tag narrower than 64 bits, whose labels 3D reads as
   their bit patterns. *)
let rec signed_width : type a. a typ -> int option = function
  | Int8 -> Some 8
  | Int16 _ -> Some 16
  | Int32 _ -> Some 32
  | Enum { base; _ } -> signed_width base
  | Map { inner; _ } -> signed_width inner
  | Where { inner; _ } -> signed_width inner
  | Single_elem { elem; _ } -> signed_width elem
  | Apply { typ; _ } -> signed_width typ
  | _ -> None

(* [v], a value of the integer type [t], as 3D reads it, unsigned: a negative
   value of a signed type narrower than 64 bits as its bit pattern in that
   width. A 64-bit value is its own bit pattern. *)
let bit_pattern : type a. a typ -> int64 -> int64 =
 fun t v ->
  match signed_width t with
  | Some n -> Int64.logand v (Int64.pred (Int64.shift_left 1L n))
  | None -> v

let fits_native w =
  Int64.compare w 0L >= 0 && Int64.equal (Int64.of_int (Int64.to_int w)) w

(* The label of a case in 3D's switch: its tag's value on the wire,
   {!Dsl.case_label}, as 3D reads it, its {!bit_pattern}: an unsigned 64-bit
   literal where the native int does not hold it. *)
let case_index_to_expr : type k. k typ -> case_label -> packed_expr =
 fun tag label ->
  let bits w =
    let w = bit_pattern tag w in
    if fits_native w then Pack_expr (Int (Int64.to_int w))
    else if is_64_bit tag then Pack_expr (Int64 w)
    else
      invalid_arg
        "Wire.casetype: a case index does not fit this platform's native int"
  in
  match label with
  | Label n when n >= 0 -> Pack_expr (Int n)
  | Label n -> bits (Int64.of_int n)
  | Wide w -> bits w
  | Default -> invalid_arg "Lower_3d.case_index_to_expr: the default case"

(* The tag a dispatch takes, the unsigned type of its width for a signed tag:
   3D reads one as its bit pattern, which the labels of [case_index_to_expr]
   are, so the tag passes whole to the dispatch. An enum over a signed base is
   the enum of the same constants over that unsigned type. *)
let rec unsigned_tag : type k. k typ -> packed_typ option = function
  | Int8 -> Some (Pack_typ Uint8)
  | Int16 e -> Some (Pack_typ (Uint16 e))
  | Int32 e -> Some (Pack_typ (Uint32 e))
  | Int64 e -> Some (Pack_typ (Uint64 e))
  | Map { inner; _ } -> unsigned_tag inner
  | Enum { name; base; cases; closed } ->
      let pattern (c, v) =
        let w = bit_pattern base (Int64.of_int v) in
        if fits_native w then (c, Int64.to_int w)
        else
          Fmt.invalid_arg
            "Wire.enum %s: the constant %S does not fit this platform's native \
             int"
            name c
      in
      Option.map
        (fun (Pack_typ base) ->
          Pack_typ (Enum { name; base; cases = List.map pattern cases; closed }))
        (unsigned_tag base)
  | _ -> None

let dispatch_tag : type k. k typ -> packed_typ =
 fun tag -> Option.value (unsigned_tag tag) ~default:(Pack_typ tag)

(* The integer an enum is carried by, as part of its shape: two enums with
   the same cases over different bases declare different 3D types. *)
let rec int_base_tag : type a. a typ -> string = function
  | Uint8 -> "u8"
  | Int8 -> "i8"
  | Uint16 Little -> "u16"
  | Uint16 Big -> "u16be"
  | Int16 Little -> "i16"
  | Int16 Big -> "i16be"
  | Uint32 Little -> "u32"
  | Uint32 Big -> "u32be"
  | Int32 Little -> "i32"
  | Int32 Big -> "i32be"
  | Uint64 Little -> "u64"
  | Uint64 Big -> "u64be"
  | Int64 Little -> "i64"
  | Int64 Big -> "i64be"
  | Uint_var { endian = Little; _ } -> "uv"
  | Uint_var { endian = Big; _ } -> "uvbe"
  | Bits { width; base = U8; _ } -> "bits8_" ^ string_of_int width
  | Bits { width; base = U16 _; _ } -> "bits16_" ^ string_of_int width
  | Bits { width; base = U32 _; _ } -> "bits32_" ^ string_of_int width
  | Map { inner; _ } -> int_base_tag inner
  | Where { inner; _ } -> int_base_tag inner
  | Apply { typ; _ } -> int_base_tag typ
  | Enum { base; _ } -> int_base_tag base
  | _ -> invalid_arg "Wire: an enum over a non-integer base"

(* The shape of an enum is its 3D declaration: its unsigned base and the bit
   patterns of its constants, the same for an enum over a signed base and its
   [unsigned_tag]. *)
let enum_shape base cases =
  let (Pack_typ u) = dispatch_tag base in
  int_base_tag u ^ "|"
  ^ String.concat ","
      (List.map
         (fun (n, v) -> Fmt.str "%s=%Lu" n (bit_pattern base (Int64.of_int v)))
         cases)

let record_enum seen decls name cases base =
  if claim_name seen ~kind:"enums" name (enum_shape base cases) then
    decls := Enum_decl { name; cases; base = Pack_typ base } :: !decls

(* An open enum is declared too, so that its named codes are in the .3d. An
   enum over a bitfield or a big-endian base has no 3D enum type. *)
let enum_decls (s : struct_) : decl list =
  let seen : (string, string) Hashtbl.t = Hashtbl.create 4 in
  let decls = Stdlib.ref [] in
  let is_bits : type a. a typ -> bool = function
    | Bits _ -> true
    | _ -> false
  in
  List.iter
    (fun (Field f) ->
      let rec extract : type a. a typ -> unit = function
        | Enum { name; cases; base; _ }
          when (not (is_bits base)) && not (enum_base_is_be base) ->
            record_enum seen decls name cases base
        | Map { inner; _ } -> extract inner
        | Where { inner; _ } -> extract inner
        | Array { elem; _ } -> extract elem
        | Repeat { elem; _ } -> extract elem
        | Optional { inner; _ } -> extract inner
        | Optional_or { inner; _ } -> extract inner
        | Single_elem { elem; _ } -> extract elem
        | _ -> ()
      in
      extract f.field_typ)
    s.fields;
  List.rev !decls

let rec closed_enum_elem : type a.
    a typ -> (string * packed_typ * int list) option = function
  | Enum { name; base; cases; closed = true } ->
      Some (name, Pack_typ base, List.map snd cases)
  | Map { inner; _ } -> closed_enum_elem inner
  | Where { inner; _ } -> closed_enum_elem inner
  | Apply { typ; _ } -> closed_enum_elem typ
  | _ -> None

(* An array element prints as its enum type only over a one-byte base; a
   repeat element never does. *)
let closed_enum_elem_wide : type a. a typ -> bool =
 fun elem ->
  match closed_enum_elem elem with
  | Some (_, Pack_typ Uint8, _) | Some (_, Pack_typ Int8, _) -> false
  | Some _ -> true
  | None -> false

let enum_elem_struct_name name = "_EnumElt_" ^ name

let enum_membership_cond var = function
  | [] -> None
  | v0 :: rest ->
      Some
        (List.fold_left
           (fun acc v -> Or (acc, Eq (Ref (I, var), Int v)))
           (Eq (Ref (I, var), Int v0))
           rest)

(* The field is the base, refined by membership, so it needs no 3D enum and
   holds for a wide or big-endian base. *)
let enum_elem_struct_decl name (Pack_typ base) cases =
  match enum_membership_cond "v" cases with
  | None -> None
  | Some cond ->
      Some
        (typedef
           (struct_
              (enum_elem_struct_name name)
              [ field "v" ~constraint_:cond base ]))

let emit_enum_elem_struct seen acc elem =
  match closed_enum_elem elem with
  | Some (name, base, (_ :: _ as cases)) ->
      let sname = enum_elem_struct_name name in
      let (Pack_typ b) = base in
      if
        claim_name seen ~kind:"enum element structs" sname
          (int_base_tag b ^ "|"
          ^ String.concat "," (List.map string_of_int cases))
      then
        Option.iter
          (fun d -> acc := d :: !acc)
          (enum_elem_struct_decl name base cases)
  | _ -> ()

let list_elem_pp : type a.
    a typ -> fallback:(Format.formatter -> unit) -> Format.formatter -> unit =
 fun elem ~fallback ->
  match closed_enum_elem elem with
  | Some (name, _, _ :: _) ->
      fun ppf -> Fmt.string ppf (enum_elem_struct_name name)
  | _ -> fallback

let decl_case_of_branch : type a k. k typ -> (a, k) case_branch -> decl_case =
 fun tag (Case_branch { cb_tag; cb_label; cb_inner; _ }) ->
  let tag_expr =
    match cb_tag with
    | None -> None
    | Some _ -> Some (case_index_to_expr tag cb_label)
  in
  (tag_expr, Pack_typ cb_inner)

(* What a use site passes for [formals]: each by name, resolved in the scope
   that applies the declaration. *)
let formal_args formals =
  List.map (fun (p : param) -> Pack_expr (Ref (I, p.param_name))) formals

(* The dispatch table of a casetype or a union: a 3D casetype parameterised on
   the tag value, named [tag_name], then on [formals], the values its case
   bodies read from the enclosing struct. *)
let casetype_dispatch : type a k.
    ?tag_name:string ->
    ?formals:param list ->
    string ->
    k typ ->
    (a, k) case_branch list ->
    decl =
 fun ?(tag_name = "tag") ?(formals = []) name tag cases ->
  let (Pack_typ t) = dispatch_tag tag in
  Casetype_decl
    {
      name;
      params = param tag_name t :: formals;
      tag = Pack_typ tag;
      cases = List.map (decl_case_of_branch tag) cases;
    }

(* A 3D casetype takes its tag as a parameter, so a [casetype "Foo"] is the
   dispatch [Foo_Body] and the struct [Foo] of its tag and [Foo_Body(tag)]. *)
let casetype_pair : type a k.
    ?tag_name:string ->
    ?formals:param list ->
    string ->
    k typ ->
    (a, k) case_branch list ->
    decl * decl =
 fun ?(tag_name = "tag") ?(formals = []) name tag cases ->
  let body_name = name ^ "_Body" in
  let dispatch = casetype_dispatch ~tag_name ~formals body_name tag cases in
  let tag_field =
    let (Pack_typ t) = dispatch_tag tag in
    field tag_name t
  in
  let body_field =
    field "body"
      (Apply
         {
           typ = Type_ref body_name;
           args = Pack_expr (Ref (I, tag_name)) :: formal_args formals;
         })
  in
  let wrapper = typedef (param_struct name formals [ tag_field; body_field ]) in
  (dispatch, wrapper)

let repeat_elem_struct : type a. a typ -> string option = function
  | Zeroterm -> Some "ZtElem"
  | _ -> None

let endian_tag = function Little -> "l" | Big -> "b"

let bitfield_base_tag = function
  | U8 -> "u8"
  | U16 e -> "u16" ^ endian_tag e
  | U32 e -> "u32" ^ endian_tag e

let bit_order_tag = function Msb_first -> "m" | Lsb_first -> "l"

let cast_tag = function
  | `U8 -> "8"
  | `U16 -> "16"
  | `U32 -> "32"
  | `U64 -> "64"

(* A decimal literal as an identifier fragment: a negative one leads with [m],
   since [-] is no part of an identifier. *)
let literal_tag s =
  if String.length s > 0 && s.[0] = '-' then
    "m" ^ String.sub s 1 (String.length s - 1)
  else s

(* An [elt_var] is bound in its refined-byte struct, and its counter would tell
   two spans of one shape apart. *)
let is_elt_var name = String.starts_with ~prefix:elt_var_prefix name

(* An identifier fragment naming the shape of [typ], equal for equal shapes
   only, so the match is total. With it come the formals a wrapper over [typ]
   declares, since a wrapper is a 3D scope of its own: a field the size reads
   becomes a [UINT32], the type 3D gives a byte-size, and a parameter keeps its
   type. *)
let rec wrap_shape : type a. a typ -> string * param list =
 fun typ ->
  let plain tag = (tag, []) in
  let sized prefix size =
    let tag, formals = expr_shape size in
    (prefix ^ tag, formals)
  in
  let over prefix size elem =
    let stag, sformals = expr_shape size in
    let etag, eformals = wrap_shape elem in
    (Fmt.str "%s%s_%s" prefix stag etag, sformals @ eformals)
  in
  match typ with
  | Uint8 -> plain "u8"
  | Uint16 e -> plain ("u16" ^ endian_tag e)
  | Uint32 e -> plain ("u32" ^ endian_tag e)
  | Uint64 e -> plain ("u64" ^ endian_tag e)
  | Int8 -> plain "i8"
  | Int16 e -> plain ("i16" ^ endian_tag e)
  | Int32 e -> plain ("i32" ^ endian_tag e)
  | Int64 e -> plain ("i64" ^ endian_tag e)
  | Float32 e -> plain ("f32" ^ endian_tag e)
  | Float64 e -> plain ("f64" ^ endian_tag e)
  | Uint_var { size; endian } -> sized ("uv" ^ endian_tag endian) size
  | Bits { width; base; bit_order } ->
      Fmt.kstr plain "bf%d%s%s" width (bitfield_base_tag base)
        (bit_order_tag bit_order)
  | Unit -> plain "unit"
  | All_bytes -> plain "all"
  | All_zeros -> plain "zeros"
  | Zeroterm -> plain "zt"
  | Zeroterm_at_most { size } -> sized "ztam" size
  | Byte_array { size } -> sized "ba" size
  | Byte_slice { size } -> sized "bs" size
  | Byte_array_where { size; cond; _ } ->
      (* [cond] resolves in the [_RefByte_*] struct, so it lifts nothing. *)
      let stag, sformals = expr_shape size in
      let ctag, _ = expr_shape cond in
      (Fmt.str "rb%s_%s" stag ctag, sformals)
  | Where { cond; inner } ->
      let ctag, cformals = expr_shape cond in
      let itag, iformals = wrap_shape inner in
      (Fmt.str "w%s_%s" ctag itag, cformals @ iformals)
  | Array { len; elem; _ } -> over "arr" len elem
  | Single_elem { size; elem; at_most } ->
      over (if at_most then "seam" else "se") size elem
  | Repeat { size; elem; _ } -> over "rep" size elem
  | Optional { present; inner } ->
      let ptag, pformals = expr_shape present in
      let itag, iformals = wrap_shape inner in
      (Fmt.str "opt%s_%s" ptag itag, pformals @ iformals)
  | Optional_or { present; inner; _ } ->
      let ptag, pformals = expr_shape present in
      let itag, iformals = wrap_shape inner in
      (Fmt.str "optd%s_%s" ptag itag, pformals @ iformals)
  | Enum { name; _ } -> plain ("e" ^ name)
  | Casetype { name; cases; _ } -> (name, cases_shape cases)
  | Union { name; on; cases; _ } ->
      let otag, oformals = expr_shape on in
      (Fmt.str "%s_%s" name otag, oformals @ cases_shape cases)
  | Struct { name; _ } -> plain name
  | Type_ref name -> plain name
  | Qualified_ref { module_; name } -> plain (module_ ^ "_" ^ name)
  | Map { inner; _ } -> wrap_shape inner
  | Apply { typ; args } ->
      let ttag, _ = wrap_shape typ in
      let atags, aformals =
        List.split (List.map (fun (Pack_expr e) -> expr_shape e) args)
      in
      (Fmt.str "ap%s_%s" ttag (String.concat "_" atags), List.concat aformals)
  | Codec { codec_name; codec_struct; _ } -> (codec_name, codec_struct.params)
  | Der _ -> invalid_arg "Wire: an ASN.1 component has no 3D projection"
  | Cbor _ -> invalid_arg "Wire: a CBOR member has no 3D projection"

and cases_shape : type a k. (a, k) case_branch list -> param list =
 fun cases ->
  List.concat_map
    (fun (Case_branch { cb_inner; _ }) -> snd (wrap_shape cb_inner))
    cases

and expr_shape : type a. a expr -> string * param list =
 fun e ->
  let un op x =
    let tag, formals = expr_shape x in
    (Fmt.str "%s_%s" op tag, formals)
  in
  let bin : type b c. string -> b expr -> c expr -> string * param list =
   fun op x y ->
    let xtag, xformals = expr_shape x in
    let ytag, yformals = expr_shape y in
    (Fmt.str "%s_%s_%s" op xtag ytag, xformals @ yformals)
  in
  match e with
  | Int n -> (literal_tag (string_of_int n), [])
  | Int64 n -> ("l" ^ literal_tag (Int64.to_string n), [])
  | Bool b -> ((if b then "true" else "false"), [])
  | Ref (_, name) when is_elt_var name -> ("elt", [])
  | Ref (_, name) -> (name, [ param name uint32 ])
  | Param_ref p ->
      ( "p" ^ p.name,
        [
          {
            param_name = p.name;
            param_typ = p.packed_typ;
            mutable_ = p.mutable_;
          };
        ] )
  | Sizeof t -> ("sz" ^ fst (wrap_shape t), [])
  | Sizeof_this -> ("szthis", [])
  | Field_pos -> ("fpos", [])
  | Add (a, b) -> bin "add" a b
  | Sub (a, b) -> bin "sub" a b
  | Mul (a, b) -> bin "mul" a b
  | Div (a, b) -> bin "div" a b
  | Mod (a, b) -> bin "mod" a b
  | Land (a, b) -> bin "land" a b
  | Lor (a, b) -> bin "lor" a b
  | Lxor (a, b) -> bin "lxor" a b
  | Lnot a -> un "lnot" a
  | Lsl (a, b) -> bin "lsl" a b
  | Lsr (a, b) -> bin "lsr" a b
  | Land64 (a, b) -> bin "land64" a b
  | Lsr64 (a, b) -> bin "lsr64" a b
  | Eq (a, b) -> bin "eq" a b
  | Ne (a, b) -> bin "ne" a b
  | Lt (a, b) -> bin "lt" a b
  | Le (a, b) -> bin "le" a b
  | Gt (a, b) -> bin "gt" a b
  | Ge (a, b) -> bin "ge" a b
  | And (a, b) -> bin "and" a b
  | Or (a, b) -> bin "or" a b
  | Not a -> un "not" a
  | Cast (w, a) -> un ("cast" ^ cast_tag w) a
  | If_then_else (c, t, f) ->
      let ctag, cformals = expr_shape c in
      let ttag, tformals = expr_shape t in
      let ftag, fformals = expr_shape f in
      (Fmt.str "ite_%s_%s_%s" ctag ttag ftag, cformals @ tformals @ fformals)
  | Previous _ -> previous_outside ()
  | Accumulator _ -> accumulator_outside ()

let wrap_tag t = fst (wrap_shape t)

(* First occurrence of each name wins, so a declaration and its use sites
   agree on the order of its formals. *)
let dedup_formals formals =
  let seen = Hashtbl.create 4 in
  List.filter
    (fun (p : param) ->
      if Hashtbl.mem seen p.param_name then false
      else (
        Hashtbl.add seen p.param_name ();
        true))
    formals

let wrap_formals t = dedup_formals (snd (wrap_shape t))
let case_formals cases = dedup_formals (cases_shape cases)
let case_args cases = formal_args (case_formals cases)

(* The dispatch's own tag parameter, renamed when a body reads a field named
   [tag], which would otherwise resolve to the tag. *)
let case_tag_name formals =
  if List.exists (fun (p : param) -> p.param_name = "tag") formals then "_tag"
  else "tag"

(* The size of a case body, seen through the wrappers that keep its bytes. *)
let rec case_size : type a. a typ -> int expr option = function
  | Byte_array { size } | Byte_slice { size } | Zeroterm_at_most { size } ->
      Some size
  | Byte_array_where { size; _ } -> Some size
  | Uint_var { size; _ } -> Some size
  | Single_elem { size; _ } -> Some size
  | Array { len; _ } -> Some len
  | Map { inner; _ } -> case_size inner
  | Where { inner; _ } -> case_size inner
  | Enum { base; _ } -> case_size base
  | _ -> None

(* A casetype has no [where], so a body needing a guard is a struct of its
   own. *)
let case_guard t =
  match case_size t with Some (Sub (a, b)) -> Some (Ge (a, b)) | _ -> None

let case_body_name t = "CaseBody_" ^ wrap_tag t

(* The branch as its dispatch reads it: through the declaration of its body
   when the body needs a guard. *)
let guarded_branch : type a k. (a, k) case_branch -> (a, k) case_branch =
 fun (Case_branch { cb_tag; cb_label; cb_inner; cb_inject; cb_project } as b) ->
  match case_guard cb_inner with
  | None -> b
  | Some _ ->
      let args = formal_args (wrap_formals cb_inner) in
      Case_branch
        {
          cb_tag;
          cb_label;
          cb_inner = Apply { typ = Type_ref (case_body_name cb_inner); args };
          cb_inject;
          cb_project;
        }

let synth_ref name = function
  | [] -> Type_ref name
  | formals -> Apply { typ = Type_ref name; args = formal_args formals }

(* 3D's [byte-size-single-element-array] takes a single type token: any other
   element is wrapped in a struct [{ v : inner }]. *)
let rec single_elem_struct : type a. a typ -> string option = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ | Int8 | Int16 _ | Int32 _ | Int64 _
  | Float32 _ | Float64 _ | Codec _ | Casetype _ ->
      None
  | Map { inner; _ } -> single_elem_struct inner
  | Where { inner; _ } -> single_elem_struct inner
  | Enum { name; _ } -> Some ("Se_" ^ name)
  | other -> Some ("Se_" ^ wrap_tag other)

(* As a byte-budget list, a region under an optional would parse its element
   more than once. *)
let rec optional_region : type a. a typ -> bool = function
  | Single_elem _ -> true
  | Map { inner; _ } -> optional_region inner
  | Where { inner; _ } -> optional_region inner
  | _ -> false

let optional_region_name inner = "OptRegion_" ^ wrap_tag inner

let region_bound : type a. a typ -> bool expr option * a typ = function
  | Where { cond; inner = Single_elem _ as region } -> (Some cond, region)
  | Map ({ inner = Where { cond; inner = Single_elem _ as region }; _ } as m) ->
      (Some cond, Map { m with inner = region })
  | t -> (None, t)

(* A region over a scalar is the scalar and padding, not an exact-parser
   combinator, whose erased parser kind can leak into the extracted C. *)
let primitive_width : type a. a typ -> int option = function
  | Uint8 | Int8 -> Some 1
  | Uint16 _ | Int16 _ -> Some 2
  | Uint32 _ | Int32 _ | Float32 _ -> Some 4
  | Uint64 _ | Int64 _ | Float64 _ -> Some 8
  | _ -> None

let rec field_wire_size : type a. a typ -> int option = function
  | Uint_var { size = Int n; _ } -> Some n
  | Uint_var _ -> None
  | Bits { base; _ } -> (
      match base with U8 -> Some 1 | U16 _ -> Some 2 | U32 _ -> Some 4)
  | Unit -> Some 0
  | Byte_array { size = Int n }
  | Byte_array_where { size = Int n; _ }
  | Byte_slice { size = Int n }
  | Zeroterm_at_most { size = Int n } ->
      Some n
  | Where { inner; _ } -> field_wire_size inner
  | Enum { base; _ } -> field_wire_size base
  | Map { inner; _ } -> field_wire_size inner
  | Codec { codec_fixed_size; _ } -> codec_fixed_size
  | Optional { present = Bool true; inner } -> field_wire_size inner
  | Optional { present = Bool false; _ } -> Some 0
  | Optional _ -> None
  | Optional_or { present = Bool true; inner; _ } -> field_wire_size inner
  | Optional_or { present = Bool false; _ } -> Some 0
  | Optional_or _ -> None
  | Repeat _ -> None
  | Array { len = Int n; elem; _ } -> (
      match field_wire_size elem with Some k -> Some (n * k) | None -> None)
  | t -> primitive_width t

let rec inner_wire_size : type a. a typ -> int option = function
  | Bits { base = U8; _ } -> Some 1
  | Bits { base = U16 _; _ } -> Some 2
  | Bits { base = U32 _; _ } -> Some 4
  | Unit -> Some 0
  | Map { inner; _ } -> inner_wire_size inner
  | Enum { base; _ } -> inner_wire_size base
  | Where { inner; _ } -> inner_wire_size inner
  | Codec { codec_fixed_size = Some n; _ } -> Some n
  | t -> primitive_width t

let rec index_bound_of : type a. a typ -> int option = function
  | Map { index_bound = Some _ as b; _ } -> b
  | Map { inner; index_bound = None; _ } -> index_bound_of inner
  | Where { inner; _ } -> index_bound_of inner
  | Apply { typ; _ } -> index_bound_of typ
  | _ -> None

(* Named after the bound, so equal bounds share one refined byte. *)
let index_bound_elt : type a. a typ -> (string * bool expr) option =
 fun elem ->
  match (inner_wire_size elem, index_bound_of elem) with
  | Some 1, Some bound ->
      let elt_var = Fmt.str "%slk%d" elt_var_prefix bound in
      Some (elt_var, Lt (Ref (I, elt_var), Int bound))
  | _ -> None

let backend (s : struct_) =
  List.find_map
    (fun (Field f) ->
      match f.field_typ with
      | Der _ -> Some `Der
      | Cbor _ -> Some `Cbor
      | _ -> None)
    s.fields

(* A [where true] constrains nothing and projects to nothing, so it is seen
   through; any other [where] under [nested] is refused when the codec is
   built ([Shape.reject_nested_where]). *)
let rec backend_value : type a. a typ -> [ `Der | `Cbor ] option = function
  | Codec { codec_struct; _ } -> backend codec_struct
  | Map { inner; _ } -> backend_value inner
  | Where { cond = Bool true; inner } -> backend_value inner
  | _ -> None

let byte_region t = Option.is_some (backend_value t)

let primitive_region : type a.
    a typ -> (int expr * packed_typ * int * bool) option = function
  | Single_elem { size; elem; at_most } ->
      Option.map
        (fun n -> (size, Pack_typ elem, n, at_most))
        (primitive_width elem)
  | _ -> None

let primitive_region_name : type a. a typ -> string = function
  | Single_elem { elem; at_most; _ } ->
      (if at_most then "ScalarRegionAtMost_" else "ScalarRegionExact_")
      ^ wrap_tag elem
  | _ -> invalid_arg "Types.primitive_region_name"

let primitive_region_decl typ (_, Pack_typ elem, width, at_most) =
  let size = Ref (I, "_region_size") in
  let where = if at_most then Ge (size, Int width) else Eq (size, Int width) in
  let fields = [ field "_value" elem ] in
  let fields =
    if at_most then
      fields
      @ [ field "_padding" (Byte_array { size = Sub (size, Int width) }) ]
    else fields
  in
  typedef
    (param_struct
       (primitive_region_name typ)
       [ param "_region_size" (Uint32 Little) ]
       ~where fields)

let optional_casetype_name : type a. a typ -> string =
 fun inner ->
  let rec base : type a. a typ -> string = function
    | Codec { codec_name; _ } -> codec_name
    | Casetype { name; _ } -> name
    | Map { inner; _ } -> base inner
    | Where { inner; _ } -> base inner
    | Apply { typ; _ } -> base typ
    | _ -> "Inner"
  in
  if optional_region inner then "Opt_" ^ wrap_tag inner else "Opt_" ^ base inner

(* The gate casetype is a 3D scope of its own, so it declares the formals of
   the sub-codec it applies. It walks the wrappers [optional_casetype_name]
   walks; an [apply] carries its own arguments. *)
let rec optional_casetype_formals : type a. a typ -> param list = function
  | inner when optional_region inner -> wrap_formals inner
  | Codec { codec_struct; _ } -> codec_struct.params
  | Map { inner; _ } -> optional_casetype_formals inner
  | Where { inner; _ } -> optional_casetype_formals inner
  | _ -> []

let optional_casetype_args : type a. a typ -> packed_expr list =
 fun inner -> formal_args (optional_casetype_formals inner)

(* [case 0], the absent case, is a 0-byte field: an empty case body is a 3D
   syntax error. *)
let optional_casetype_decl : type a. string -> a typ -> decl =
 fun name inner ->
  Casetype_decl
    {
      name;
      params = param "present" Uint8 :: optional_casetype_formals inner;
      tag = Pack_typ Uint8;
      cases =
        [
          (Some (Pack_expr (Int 0)), Pack_typ (Byte_array { size = Int 0 }));
          ( None,
            if optional_region inner then
              Pack_typ
                (synth_ref (optional_region_name inner) (wrap_formals inner))
            else Pack_typ inner );
        ];
    }

(* The refined byte a wrapper holds, which is declared before the wrapper. *)
let rec wrapper_refined_byte : type a. a typ -> (string * bool expr) option =
  function
  | Byte_array_where { elt_var; cond; _ } -> Some (elt_var, cond)
  | Map { inner; _ } -> wrapper_refined_byte inner
  | Where { inner; _ } -> wrapper_refined_byte inner
  | _ -> None

(* [refined_byte_typedefs] walks only the entrypoint's own fields: a refined
   byte under a sub-codec, an array element or a case body is declared here. *)
let emit_refined_byte seen acc elt_var cond =
  let synth = synth_name_of_elt_var elt_var in
  if claim_name seen ~kind:"refined bytes" synth (fst (expr_shape cond)) then
    acc :=
      typedef (struct_ synth [ field elt_var ~constraint_:cond uint8 ]) :: !acc

let emit_index_bound seen acc elem =
  Option.iter
    (fun (elt_var, cond) -> emit_refined_byte seen acc elt_var cond)
    (index_bound_elt elem)

let codec_shape name (st : struct_) =
  name ^ "|"
  ^ String.concat ","
      (List.map
         (fun (Field f) ->
           Option.value ~default:"_" f.field_name ^ ":" ^ wrap_tag f.field_typ)
         st.fields)

let emit_wrapper seen acc name elem =
  if claim_name seen ~kind:"element wrappers" name (wrap_tag elem) then begin
    (match wrapper_refined_byte elem with
    | Some (elt_var, cond) -> emit_refined_byte seen acc elt_var cond
    | None -> ());
    acc :=
      (let bound, region = region_bound elem in
       let sub =
         match region with
         | Single_elem { size = Sub (a, b); _ } -> Some (Ge (a, b))
         | _ -> None
       in
       let where =
         match (bound, sub) with
         | Some b, Some s -> Some (And (b, s))
         | Some c, None | None, Some c -> Some c
         | None, None -> None
       in
       typedef
         (param_struct name (wrap_formals elem) ?where [ field "v" region ]))
      :: !acc
  end

let casetype_shape tag cases =
  wrap_tag tag ^ "|"
  ^ String.concat ","
      (List.map
         (fun branch ->
           let tag_opt, Pack_typ body = decl_case_of_branch tag branch in
           (match tag_opt with
             | None -> "default"
             | Some (Pack_expr e) -> fst (expr_shape e))
           ^ ":" ^ wrap_tag body)
         cases)

let emit_single_elem seen acc typ elem =
  match primitive_region typ with
  | Some info ->
      let name = primitive_region_name typ in
      if claim_name seen ~kind:"scalar regions" name name then
        acc := primitive_region_decl typ info :: !acc
  | None ->
      Option.iter
        (fun n -> emit_wrapper seen acc n elem)
        (single_elem_struct elem)

let emit_repeat_elem seen acc elem =
  emit_index_bound seen acc elem;
  emit_enum_elem_struct seen acc elem

let emit_case_bodies : type a k.
    (string, string) Hashtbl.t ->
    decl list Stdlib.ref ->
    (a, k) case_branch list ->
    unit =
 fun seen acc cases ->
  List.iter
    (fun (Case_branch { cb_inner; _ }) ->
      match case_guard cb_inner with
      | None -> ()
      | Some where ->
          let name = case_body_name cb_inner in
          if claim_name seen ~kind:"case bodies" name (wrap_tag cb_inner) then
            acc :=
              typedef
                (param_struct name (wrap_formals cb_inner) ~where
                   [ field "v" cb_inner ])
              :: !acc)
    cases

(* A union's tag is a field of the enclosing struct, so a union ([own] false)
   has no wrapper: the field applies the dispatch to the tag. *)
let emit_cases : type a k.
    (string, string) Hashtbl.t ->
    decl list Stdlib.ref ->
    own:bool ->
    string ->
    k typ ->
    (a, k) case_branch list ->
    unit =
 fun seen acc ~own name tag cases ->
  emit_case_bodies seen acc cases;
  let formals = case_formals cases in
  let tag_name = case_tag_name formals in
  let cases = List.map guarded_branch cases in
  if own then
    let dispatch, wrapper = casetype_pair ~tag_name ~formals name tag cases in
    acc := wrapper :: dispatch :: !acc
  else acc := casetype_dispatch ~tag_name ~formals name tag cases :: !acc

let rec collect_casetype_decls : type a.
    (string, string) Hashtbl.t -> decl list Stdlib.ref -> a typ -> unit =
 fun seen acc typ ->
  let extract : type b. b typ -> unit =
   fun t -> collect_casetype_decls seen acc t
  in
  match typ with
  | Casetype { name; tag; cases } ->
      if claim_name seen ~kind:"casetypes" name (casetype_shape tag cases) then begin
        (* The bodies' declarations come before the dispatch naming them. *)
        List.iter (fun (Case_branch { cb_inner; _ }) -> extract cb_inner) cases;
        emit_cases seen acc ~own:true name tag cases
      end
  | Union { name; tag; cases; _ } ->
      if
        claim_name seen ~kind:"casetypes" name
          ("union|" ^ casetype_shape tag cases)
      then begin
        List.iter (fun (Case_branch { cb_inner; _ }) -> extract cb_inner) cases;
        emit_cases seen acc ~own:false name tag cases
      end
  | Codec { codec_name; codec_struct; _ } ->
      if
        claim_name seen ~kind:"sub-codecs" codec_name
          (codec_shape codec_name codec_struct)
      then begin
        List.iter (fun (Field f) -> extract f.field_typ) codec_struct.fields;
        acc := typedef codec_struct :: !acc
      end
  | Map { inner; _ } -> extract inner
  | Where { inner; _ } -> extract inner
  | Optional { inner; _ }
    when optional_region inner || not (has_wire_size_expr inner) ->
      extract inner;
      if optional_region inner then
        emit_wrapper seen acc (optional_region_name inner) inner;
      let opt_name = optional_casetype_name inner in
      if claim_name seen ~kind:"optional casetypes" opt_name (wrap_tag inner)
      then acc := optional_casetype_decl opt_name inner :: !acc
  | Optional { inner; _ } ->
      extract inner;
      emit_enum_elem_struct seen acc inner
  | Optional_or { inner; _ } -> extract inner
  | Apply { typ; _ } -> extract typ
  | Repeat { elem; _ } ->
      extract elem;
      emit_repeat_elem seen acc elem;
      Option.iter
        (fun n -> emit_wrapper seen acc n elem)
        (repeat_elem_struct elem)
  | Array { elem; _ } ->
      extract elem;
      emit_index_bound seen acc elem;
      if closed_enum_elem_wide elem then emit_enum_elem_struct seen acc elem
  (* Bytes to 3D: everparse-asn1 or evercddl checks what they hold. *)
  | Single_elem { elem; at_most = false; _ } when byte_region elem -> ()
  | Single_elem { elem; _ } as typ ->
      extract elem;
      emit_single_elem seen acc typ elem
  | Byte_array_where { elt_var; cond; _ } ->
      emit_refined_byte seen acc elt_var cond
  | _ -> ()

let casetype_decls_of_struct (s : struct_) : decl list =
  let seen = Hashtbl.create 4 in
  let acc = Stdlib.ref [] in
  List.iter
    (fun (Field f) -> collect_casetype_decls seen acc f.field_typ)
    s.fields;
  List.rev !acc

let decl_name = function
  | Enum_decl { name; _ } -> Some name
  | Casetype_decl { name; _ } -> Some name
  | Typedef { struct_ = { name; _ }; _ } -> Some name
  | _ -> None

(* [enums] holds the shape of every enum the module declares, so two different
   enums under one name are refused wherever they sit. *)
let absorb_candidate enums (acc_rev, seen) e =
  (match e with
  | Enum_decl { name; cases; base = Pack_typ base } ->
      ignore (claim_name enums ~kind:"enums" name (enum_shape base cases))
  | _ -> ());
  match decl_name e with
  | None -> (acc_rev, seen)
  | Some n when List.mem n seen -> (acc_rev, seen)
  | Some n -> (e :: acc_rev, n :: seen)

(* A typedef needs the enums its fields name, and those of every sub-codec it
   brings in. *)
let absorb_typedef_dependencies enums acc d =
  match d with
  | Typedef { struct_; _ } ->
      let nested = casetype_decls_of_struct struct_ in
      let nested_enums =
        List.concat_map
          (function Typedef { struct_ = s; _ } -> enum_decls s | _ -> [])
          nested
      in
      let candidates = enum_decls struct_ @ nested_enums @ nested in
      List.fold_left (absorb_candidate enums) acc candidates
  | _ -> acc

let module_ ?doc decls =
  (* The declarations a declaration of [decls] needs and [decls] lacks go just
     before it, after the declarations of [decls] they may name, in the order
     [casetype_decls_of_struct] gives them: a dispatch before its wrapper. *)
  let already_declared =
    List.filter_map decl_name decls |> List.fold_left (fun acc n -> n :: acc) []
  in
  let enums = Hashtbl.create 4 in
  List.iter
    (function
      | Enum_decl { name; cases; base = Pack_typ base } ->
          ignore (claim_name enums ~kind:"enums" name (enum_shape base cases))
      | _ -> ())
    decls;
  let decls_rev, _ =
    List.fold_left
      (fun (acc, seen) d ->
        let extra_rev, seen = absorb_typedef_dependencies enums ([], seen) d in
        (d :: (extra_rev @ acc), seen))
      ([], already_declared) decls
  in
  { doc; decls = List.rev decls_rev }

(* 3D takes one refinement after a field's name, so a [where] under an [enum]
   or a [map] joins it too. *)
let rec extract_where_constraint : type a. a typ -> bool expr option * a typ =
 fun typ ->
  match typ with
  | Where { cond; inner } -> (
      match extract_where_constraint inner with
      | Some c2, inner' -> (Some (And (cond, c2)), inner')
      | None, inner' -> (Some cond, inner'))
  | Enum ({ base; _ } as e) -> (
      match extract_where_constraint base with
      | None, _ -> (None, typ)
      | Some c, base' -> (Some c, Enum { e with base = base' }))
  | Map ({ inner; _ } as m) -> (
      match extract_where_constraint inner with
      | None, _ -> (None, typ)
      | Some c, inner' -> (Some c, Map { m with inner = inner' }))
  | _ -> (None, typ)

let combine_constraints a b =
  match (a, b) with
  | None, x | x, None -> x
  | Some a, Some b -> Some (And (a, b))

let rec widenable_unsigned : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint32 _ -> true
  | Map { inner; _ } -> widenable_unsigned inner
  | Enum { base; _ } -> widenable_unsigned base
  | Where { inner; _ } -> widenable_unsigned inner
  | _ -> false

let rec collect_refs : type a. a expr -> string list = function
  | Int _ | Int64 _ | Bool _ | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos
  | Accumulator _ ->
      []
  | Ref (_, name) -> [ name ]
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
      collect_refs a @ collect_refs b
  | Land64 (a, b) -> collect_refs a @ collect_refs b
  | Lsr64 (a, b) -> collect_refs a @ collect_refs b
  | Lnot a -> collect_refs a
  | Lt (a, b) -> collect_refs_packed a @ collect_refs_packed b
  | Le (a, b) -> collect_refs_packed a @ collect_refs_packed b
  | Gt (a, b) -> collect_refs_packed a @ collect_refs_packed b
  | Ge (a, b) -> collect_refs_packed a @ collect_refs_packed b
  | And (a, b) | Or (a, b) -> collect_refs a @ collect_refs b
  | Not a -> collect_refs a
  | Cast (_, a) -> collect_refs a
  | If_then_else (c, a, b) -> collect_refs c @ collect_refs a @ collect_refs b
  | Previous (first, a) -> collect_refs first @ collect_refs a
  | Eq (a, b) -> collect_refs_packed a @ collect_refs_packed b
  | Ne (a, b) -> collect_refs_packed a @ collect_refs_packed b

and collect_refs_packed : type a. a expr -> string list =
 fun e -> collect_refs e

let attach_where_to_target w target fields =
  List.map
    (fun (Field f as field) ->
      if f.field_name = Some target then
        let constraint_ = combine_constraints f.constraint_ (Some w) in
        Field { f with constraint_ }
      else field)
    fields

let last_referenced_field names fields =
  List.fold_left
    (fun acc (Field f) ->
      match f.field_name with
      | Some n when List.mem n names -> Some n
      | _ -> acc)
    None fields

let lower_where_to_field_constraint where fields =
  match where with
  | None -> (None, fields)
  | Some w ->
      let refs = collect_refs w in
      let field_names =
        List.filter_map (fun (Field f) -> f.field_name) fields
      in
      let referenced = List.filter (fun r -> List.mem r field_names) refs in
      if referenced = [] then (Some w, fields)
      else
        (* Every field the constraint reads is parsed by the last one. *)
        let target =
          match last_referenced_field referenced fields with
          | Some n -> n
          | None -> List.hd (List.rev referenced)
        in
        (None, attach_where_to_target w target fields)
