open Wire.Private
module T = Types

(* The record as 3D lays it out, read field by field, and the proof that the
   reading is the parser 3d.exe writes for the projection: [<M>.Flat], which
   depends on the schema alone. *)

exception Refused of string

let fail_unsupported fmt = Fmt.kstr (fun s -> raise (Refused s)) fmt

(* The kind of a field's type, as a refusal names it. *)
let rec shape : type a. a T.typ -> string = function
  | T.Uint8 | Uint16 Big | Uint32 Big -> "an integer"
  | Uint16 Little | Uint32 Little | Uint64 Little -> "a little-endian integer"
  | Uint64 Big -> "a 64-bit integer"
  | Int8 | Int16 _ | Int32 _ | Int64 _ -> "a signed integer"
  | Uint_var _ -> "an integer of a computed width"
  | Float32 _ | Float64 _ -> "a float"
  | Bits _ -> "a bitfield"
  | Unit -> "a unit"
  | All_bytes | All_zeros -> "the remaining bytes"
  | Zeroterm | Zeroterm_at_most _ -> "a NUL-terminated string"
  | Where { inner; _ } -> shape inner ^ " under a constraint"
  | Array _ -> "an array"
  | Byte_array _ | Byte_array_where _ | Byte_slice _ -> "a byte string"
  | Single_elem _ -> "a region"
  | Enum _ -> "an enumeration"
  | Casetype _ -> "a casetype"
  | Union _ -> "a union"
  | Struct _ -> "a struct"
  | Type_ref _ | Qualified_ref _ -> "a type reference"
  | Map { inner; _ } -> "a map of " ^ shape inner
  | Apply _ -> "a parameterised type"
  | Codec _ -> "a codec"
  | Optional _ | Optional_or _ -> "an optional field"
  | Repeat _ -> "a repetition"
  | Der _ -> "a DER type"
  | Cbor _ -> "a CBOR type"

let label name = Names.ocaml_label name

type kind = Int | Int64 | Bool | Option | Float32 | Float64
type output = { name : string; kind : kind }

let type_of o =
  match o.kind with
  | Int -> "P.int"
  | Int64 -> "P.int64"
  | Bool -> "bool"
  | Option -> "option P.int"
  | Float32 -> "P.float32"
  | Float64 -> "P.float64"

(* A field of the 3D struct, or a word of bitfields 3D packs into one: its
   variable in the reading, its size in bytes, its refinements and the
   scalars it holds, each as a name, the label the module gives it and the
   F* text of its value from the variable. A byte array has no variable. *)
type elem = {
  var : string option;
  size : int T.expr;
  conds : bool T.expr list;
  typed : bool;
      (** Its refinements are those of its 3D type, which 3D's value of the
          struct does not pair with the fields after it. *)
  scalars : (string * string * (string -> string)) list;
  carrier : string;
  load : string;  (** The reading of its bytes: [be] or [le]. *)
  sign : int option;
      (** Its scalar is the two's complement value of that many bits, which 3D
          reads unsigned: its constraints are of the unsigned value. *)
  bools : string list;
      (** The scalars a [bool] map reads: [true] for any value but 0. *)
  float : string option;
      (** Its scalar is a float of 32 or 64 bits, [float32] or [float64]: 3D
          reads its bits, which [P.<float>_of_bits] hands out. *)
  chosen : (bool T.expr * string) option;
      (** Its scalar is an optional field's of a default: the bytes are read
          whatever the condition says, which hands out their value where it
          holds and the default, this F* text, where it does not. *)
  elems : (int * string option) option;
      (** Its bytes are a list of elements of that many bytes each, of that 3D
          type, or of a struct of words where there is none, any of whose values
          is valid: 3D's list of them holds exactly when its size is a multiple
          of their width. *)
}

(* An item of a 3D struct, which names its field by the label the module
   gives it: a word or a byte array; a nested codec, a struct of its own; an
   optional codec, a casetype on its condition whose case holds the codec or
   the region it lies in; a region holding a codec; a presence, which 3D
   folds into the size of the bytes after it; a field that is never on the
   wire, a unit in 3D, whose value is a constant; a scan of the bytes from
   where it starts, which has no value a reading hands out; a list of [size]
   bytes of elements of [stride] bytes each, the words of [fields] at
   constant offsets, which each must pass the checks of. *)
type item =
  | Word of elem
  | Scan of scan
  | Sub of { label : string; fields : T.field list }
  | Opt of { label : string; present : bool T.expr; body : body }
  | Region of region
  | Flag of { label : string; cond : bool T.expr }
  | Const of { label : string; value : string }
  | Cases of { label : string; tag : elem; arms : arm list }
  | Elems of {
      name : string;
      size : int T.expr;
      stride : int;
      fields : T.field list;
    }

and body = Codec_body of T.field list | Region_body of region

(* The bytes to the end of the window, which 3D reads as [all_bytes], or
   as [all_zeros] where each must be zero; a NUL-terminated string, which
   3D reads as [zeroterm], or in a region of [n] bytes as
   [zeroterm-byte-size-at-most n]. *)
and scan = All | Zeros | Nul of int option

and region = {
  size : int T.expr;
  at_most : bool;
  fields : T.field list;
  where : bool T.expr option;
}

(* A case of a casetype the codec tries, in order: its label, as the module
   names its outputs, its tag, [None] for the default, and its body, a
   field whose label is that one; a body of a size [a - b] is a struct of
   its own, under the [where] [a >= b], as [Lower_3d.case_guard] declares
   it. *)
and arm = {
  label : string;
  k : int option;
  fields : T.field list;
  guard : bool T.expr option;
}

let ident name =
  "f_"
  ^ String.map
      (function
        | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c | _ -> '_')
      name

let base_bytes = function T.U8 -> 1 | T.U16 _ -> 2 | T.U32 _ -> 4

let base_carrier = function
  | T.U8 -> "P.of_u8"
  | T.U16 _ -> "P.of_u16"
  | T.U32 _ -> "P.of_u32"

(* The reading of a word of bitfields: 3D reads it as the integer of its
   bytes in their order. *)
let base_load = function
  | T.U8 | T.U16 T.Big | T.U32 T.Big -> "be"
  | T.U16 T.Little | T.U32 T.Little -> "le"

(* Whether the projection reads an enumeration of base [t] as a 3D enum
   type, as [Pp_3d.enum_type_name] decides: not over a bitfield nor over a
   big-endian integer. *)
let enum_type : type a. a T.typ -> bool = function
  | T.Bits _ -> false
  | T.Uint16 Big | T.Uint32 Big | T.Uint64 Big -> false
  | T.Int16 Big | T.Int32 Big | T.Int64 Big -> false
  | T.Uint_var { endian = Big; _ } -> false
  | _ -> true

(* That the field [name]'s value is one of [cases], as [Pp_3d] states it. *)
let member ?name cases =
  match (name, List.map snd cases) with
  | _, [] -> []
  | None, _ -> fail_unsupported "the F* reading of an anonymous enumeration"
  | Some n, c :: cs ->
      let eq c : bool T.expr = T.Eq (T.Ref (T.I, n), T.Int c) in
      [ List.fold_left (fun acc c -> T.Or (acc, eq c)) (eq c) cs ]

(* The width in bits of a scalar, as [Pp_3d.bit_width_of] reads it. *)
let rec bit_width : type a. a T.typ -> int option = function
  | T.Bits { width; _ } -> Some width
  | T.Uint8 | T.Int8 -> Some 8
  | T.Uint16 _ | T.Int16 _ -> Some 16
  | T.Uint32 _ | T.Int32 _ -> Some 32
  | T.Uint64 _ | T.Int64 _ -> Some 64
  | T.Map { inner; _ } -> bit_width inner
  | T.Where { inner; _ } -> bit_width inner
  | T.Apply { typ; _ } -> bit_width typ
  | T.Enum { base; _ } -> bit_width base
  | _ -> None

(* The label of a case as the tag reads, unsigned as 3D reads it: a negative
   one is its bit pattern in the tag's width. *)
let bit_pattern : type k. k T.typ -> int64 -> int =
 fun tag k ->
  let k =
    match bit_width tag with
    | Some n when n < 64 && Int64.compare k 0L < 0 ->
        Int64.logand k (Int64.pred (Int64.shift_left 1L n))
    | _ -> k
  in
  if Int64.compare k 0L >= 0 && Int64.(equal (of_int (to_int k)) k) then
    Int64.to_int k
  else fail_unsupported "a case tag no int holds"

(* Whether a field is a [bool] map, which the fold hands out as a [bool]. *)
let rec is_bit : type a. a T.typ -> bool = function
  | T.Map { kind = T.Bit; _ } -> true
  | T.Where { inner; _ } -> is_bit inner
  | _ -> false

(* A field's own type under the wrappers that do not change its bytes, the
   refinements a [Where] adds and those of its type. *)
let rec unwrap : type a.
    ?name:string ->
    a T.typ ->
    T.packed_typ * bool T.expr list * bool T.expr list =
 fun ?name -> function
  | T.Map { inner; index_bound; _ } as t ->
      (* The projection reads a map as its value on the wire, one of [n]
         cases refined below [n] in the field, as [Pp_3d.lookup_bound_cond]
         states it, unless the cases cover every value of its width. *)
      let t', conds, typed = unwrap ?name inner in
      let bound =
        match (index_bound, name, bit_width t) with
        | None, _, _ -> []
        | Some n, _, Some w when w >= 1 && w < 62 && n = 1 lsl w -> []
        | Some n, Some v, _ -> [ T.Lt (T.Ref (T.I, v), T.Int n) ]
        | Some _, None, _ ->
            fail_unsupported "the F* reading of an anonymous lookup"
      in
      (t', conds @ bound, typed)
  | T.Where { cond; inner } ->
      let t, conds, typed = unwrap ?name inner in
      (t, cond :: conds, typed)
  | T.Enum { base; cases; closed; _ } ->
      (* The projection reads an enumeration as its base, a closed one
         refined by the membership of its value in the cases: in the type,
         a 3D enum, where it has one, else in the field. *)
      let (T.Pack_typ b as t), conds, typed = unwrap ?name base in
      let member = if closed then member ?name cases else [] in
      if enum_type b then (t, conds, typed @ member)
      else (t, conds @ member, typed)
  | t -> (T.Pack_typ t, [], [])

(* A whole-word field 3D reads as an unsigned integer: its size, the
   carrier of 3D's value, the reading of its bytes and, for a signed field,
   its width in bits. *)
let scalar (T.Pack_typ t) =
  match t with
  | T.Uint8 -> Some (1, "P.of_u8", "be", None)
  | T.Uint16 T.Big -> Some (2, "P.of_u16", "be", None)
  | T.Uint32 T.Big -> Some (4, "P.of_u32", "be", None)
  | T.Int8 -> Some (1, "P.of_u8", "be", Some 8)
  | T.Int16 T.Big -> Some (2, "P.of_u16", "be", Some 16)
  | T.Int32 T.Big -> Some (4, "P.of_u32", "be", Some 32)
  | T.Uint16 T.Little -> Some (2, "P.of_u16", "le", None)
  | T.Uint32 T.Little -> Some (4, "P.of_u32", "le", None)
  | T.Int16 T.Little -> Some (2, "P.of_u16", "le", Some 16)
  | T.Int32 T.Little -> Some (4, "P.of_u32", "le", Some 32)
  | T.Uint64 T.Big | T.Int64 T.Big -> Some (8, "P.of_u64", "be", None)
  | T.Uint64 T.Little | T.Int64 T.Little -> Some (8, "P.of_u64", "le", None)
  | T.Float32 T.Big -> Some (4, "P.of_u32", "be", None)
  | T.Float32 T.Little -> Some (4, "P.of_u32", "le", None)
  | T.Float64 T.Big -> Some (8, "P.of_u64", "be", None)
  | T.Float64 T.Little -> Some (8, "P.of_u64", "le", None)
  | T.Uint_var { size = T.Int n; endian } when n >= 1 && n <= 7 ->
      (* 3D reads it as an array of its bytes. *)
      let load = match endian with T.Big -> "be" | T.Little -> "le" in
      Some (n, Fmt.str "P.of_bytes_%s %d" load n, load, None)
  | _ -> None

(* The float a field of type [t] is, which 3D reads as its bits. *)
let float_name (T.Pack_typ t) =
  match t with
  | T.Float32 _ -> Some "float32"
  | T.Float64 _ -> Some "float64"
  | _ -> None

let codec_fields : type a. a T.typ -> T.field list option = function
  | T.Codec { codec_struct; _ } ->
      if codec_struct.params <> [] || Option.is_some codec_struct.where then
        fail_unsupported "the F* reading of a parameterised codec";
      Some codec_struct.fields
  | _ -> None

(* The region of [size] bytes holding a codec; one whose size is a
   difference states that the difference is not negative, as the wrapper
   struct the projection names it in does. *)
let region : type a. a T.typ -> region option = function
  | T.Single_elem { size; elem; at_most } -> (
      let T.Pack_typ elem, _, _ = unwrap elem in
      match codec_fields elem with
      | Some fields ->
          let where =
            match size with T.Sub (a, b) -> Some (T.Ge (a, b)) | _ -> None
          in
          Some { size; at_most; fields; where }
      | None ->
          fail_unsupported "the F* reading of a region of other than a codec")
  | _ -> None

(* [size] bytes, with no variable. *)
let bytes size =
  Word
    {
      var = None;
      size;
      conds = [];
      typed = false;
      scalars = [];
      carrier = "";
      load = "be";
      sign = None;
      bools = [];
      float = None;
      chosen = None;
      elems = None;
    }

(* The F* text of the value [v] of an integer or a [bool] field. *)
let rec default_text : type a. a T.typ -> a -> string option =
 fun t v ->
  match t with
  | T.Map { kind = T.Bit; _ } -> Some (string_of_bool v)
  | T.Map { inner; encode; _ } -> default_text inner (encode v)
  | T.Where { inner; _ } -> default_text inner v
  | T.Enum { base; _ } -> default_text base v
  | T.Uint64 _ | T.Int64 _ -> None
  | t ->
      Option.map
        (fun n -> if n < 0 then Fmt.str "(%d)" n else string_of_int n)
        (T.int_of t v)

(* The width and the 3D type of an element of a list of [t] any bytes
   fill, which 3D reads as its bits for a float and as its bytes for an
   integer of a computed width. *)
let elem_type : type a. a T.typ -> (int * string) option = function
  | T.Uint8 | T.Int8 -> Some (1, "UINT8")
  | T.Uint_var { size = T.Int n; _ } when n >= 1 && n <= 7 -> Some (1, "UINT8")
  | T.Uint16 T.Big | T.Int16 T.Big -> Some (2, "UINT16BE")
  | T.Uint32 T.Big | T.Int32 T.Big | T.Float32 T.Big -> Some (4, "UINT32BE")
  | T.Uint64 T.Big | T.Int64 T.Big | T.Float64 T.Big -> Some (8, "UINT64BE")
  | T.Uint16 T.Little | T.Int16 T.Little -> Some (2, "UINT16")
  | T.Uint32 T.Little | T.Int32 T.Little | T.Float32 T.Little ->
      Some (4, "UINT32")
  | T.Uint64 T.Little | T.Int64 T.Little | T.Float64 T.Little ->
      Some (8, "UINT64")
  | _ -> None

(* A list of elements in [size k] bytes, its elements [k] bytes each: one
   of elements of a fixed width with no condition, any bytes of the right
   size, a scalar or a record of [words] whose items are words of no
   condition; otherwise [Elems], each element a scalar or a record of
   words of a constant size, read with its conditions. 3D reads an integer
   of a computed width as its bytes. *)
let list : type a.
    words:(T.field list -> item list) ->
    name:string ->
    what:string ->
    (int -> int T.expr) ->
    a T.typ ->
    item =
 fun ~words ~name ~what size elem ->
  let T.Pack_typ t, conds, typed = unwrap ~name elem in
  let refuse () =
    fail_unsupported "the F* reading of the field %s, %s" name what
  in
  let free = function
    | Word { conds = []; size = T.Int _; elems = None; _ } -> true
    | _ -> false
  in
  let fixed = function
    | Word { size = T.Int _; elems = None; _ } -> true
    | _ -> false
  in
  (* The fields of an element: those of its record, or itself as a field
     of the list's name, which its conditions read. *)
  let fields, stride =
    match (t, scalar (T.Pack_typ t)) with
    | T.Codec { codec_fixed_size = Some k; _ }, _ when k > 0 ->
        (Option.get (codec_fields t), k)
    | _, Some (k, _, _, _) -> ([ T.field name elem ], k)
    | _ -> refuse ()
  in
  (* The width and the 3D type of an element: a record is a struct; an
     integer of a computed width is not read as a list. *)
  let width, base =
    match (elem_type t, t) with
    | Some (w, b), _ -> (w, Some b)
    | None, T.Codec _ -> (stride, None)
    | None, _ -> refuse ()
  in
  let items = words fields in
  if not (List.for_all fixed items) then refuse ();
  if conds <> [] || typed <> [] || not (List.for_all free items) then
    (* Elements with checks: 3D's list holds where each passes them. *)
    Elems { name; size = size stride; stride; fields }
  else
    match bytes (size stride) with
    | Word e when width > 1 || Option.is_none base ->
        Word { e with elems = Some (width, base) }
    | item -> item

(* The size 3D gives the body of a case, as [Lower_3d] writes it: one of
   [a - b] bytes is a struct that holds when [a >= b]. *)
let rec case_size : type w. w T.typ -> int T.expr option = function
  | T.Byte_array { size } | T.Byte_slice { size } -> Some size
  | T.Zeroterm_at_most { size } | T.Byte_array_where { size; _ } -> Some size
  | T.Uint_var { size; _ } | T.Single_elem { size; _ } -> Some size
  | T.Array { len; _ } -> Some len
  | T.Map { inner; _ } -> case_size inner
  | T.Where { inner; _ } -> case_size inner
  | T.Enum { base; _ } -> case_size base
  | _ -> None

(* The name of the field of a case labelled [l] in the casetype [name]: a
   keyword escaped is the label of the keyword. *)
let case_field name l =
  let n = String.length l in
  if label l = l then l
  else if n > 1 && l.[n - 1] = '_' && label (String.sub l 0 (n - 1)) = l then
    String.sub l 0 (n - 1)
  else fail_unsupported "the F* reading of the case %s of %s" l name

(* The items of the optional field [name], labelled [label], of [inner]
   where [present] holds. *)
let optional_items : type a.
    name:string -> label:string -> bool T.expr -> a T.typ -> item list =
 fun ~name ~label present inner ->
  let T.Pack_typ inner, _, _ = unwrap inner in
  match (inner, codec_fields inner, region inner) with
  | T.Codec { codec_fixed_size = Some _; _ }, _, _ ->
      fail_unsupported
        "the F* reading of an optional codec of a fixed size, which 3D reads \
         as a list"
  | _, Some fields, _ -> [ Opt { label; present; body = Codec_body fields } ]
  | _, _, Some r -> [ Opt { label; present; body = Region_body r } ]
  | (T.Byte_array { size } | T.Byte_slice { size }), _, _ ->
      [
        Flag { label; cond = present };
        bytes (T.If_then_else (present, size, T.Int 0));
      ]
  | _ ->
      fail_unsupported "the F* reading of the optional field %s, %s" name
        (shape inner)

(* The word of the scalar field [f] of type [t], [member] its name and its
   label, under [conds]. *)
let word ~conds ~typed (T.Field f) member t =
  match (scalar t, member) with
  | Some (size, carrier, load, sign), Some (name, label) ->
      Word
        {
          var = Some (ident name);
          size = T.Int size;
          conds;
          typed;
          scalars = [ (name, label, fun v -> v) ];
          carrier;
          load;
          sign;
          bools = (if is_bit f.field_typ then [ name ] else []);
          float = float_name t;
          chosen = None;
          elems = None;
        }
  | _ ->
      let (T.Pack_typ t) = t in
      fail_unsupported "the F* reading of the field %s, %s"
        (Option.value ~default:"_" f.field_name)
        (shape t)

(* The label the module gives each of [fields], in order, kept apart as
   {!Names.labels} keeps them: [None] for an anonymous field. *)
let labelled fields =
  List.combine fields
    (Names.labels (List.map (fun (T.Field f) -> f.field_name) fields))

(* The items of the struct's [fields]: consecutive bitfields of one base
   and bit order that fit its word share one, the first declared at the most
   significant bits for [Msb_first]. *)
let rec layout group fields = items group (labelled fields)

(* The items of [fields], each with its label. *)
and items group fields =
  match (fields, group) with
  | [], None -> []
  | [], Some _ -> close group []
  | ((T.Field f, l) :: rest as fields), _ -> (
      let typ, wheres, typed = unwrap ?name:f.field_name f.field_typ in
      let field = wheres @ Option.to_list f.constraint_ in
      let conds = field @ typed in
      let name () =
        match f.field_name with
        | Some n -> n
        | None -> fail_unsupported "the F* reading of an anonymous field"
      in
      let label () =
        match l with
        | Some l -> l
        | None -> fail_unsupported "the F* reading of an anonymous field"
      in
      let member = Option.map (fun n -> (n, label ())) f.field_name in
      match typ with
      | T.Pack_typ (T.Bits { width; base; bit_order }) -> (
          let total = 8 * base_bytes base in
          match group with
          | Some (b, o, used, members, gconds)
            when T.equal_bitfield_base b base
                 && T.equal_bit_order o bit_order
                 && used + width <= total ->
              let member = (member, used, width, is_bit f.field_typ) in
              items
                (Some (b, o, used + width, member :: members, gconds @ conds))
                rest
          | Some _ -> close group fields
          | None ->
              items
                (Some
                   ( base,
                     bit_order,
                     width,
                     [ (member, 0, width, is_bit f.field_typ) ],
                     conds ))
                rest)
      | _ when Option.is_some group -> close group fields
      | _ when conds <> [] && Option.is_none (scalar typ) ->
          fail_unsupported "the F* reading of a refined composite field"
      | T.Pack_typ (T.Byte_array { size } | T.Byte_slice { size }) ->
          bytes size :: items None rest
      | T.Pack_typ T.All_bytes -> Scan All :: items None rest
      | T.Pack_typ T.All_zeros -> Scan Zeros :: items None rest
      | T.Pack_typ T.Zeroterm -> Scan (Nul None) :: items None rest
      | T.Pack_typ (T.Zeroterm_at_most { size = T.Int n }) ->
          Scan (Nul (Some n)) :: items None rest
      | T.Pack_typ (T.Codec _ as t) ->
          let fields = Option.get (codec_fields t) in
          Sub { label = label (); fields } :: items None rest
      | T.Pack_typ (T.Single_elem _ as t) ->
          Region (Option.get (region t)) :: items None rest
      | T.Pack_typ (T.Repeat { size; elem; _ }) ->
          list ~words:(layout None) ~name:(name ()) ~what:"a repetition"
            (fun _ -> size)
            elem
          :: items None rest
      | T.Pack_typ (T.Array { len; elem; _ }) ->
          let size k = T.Mul (len, T.Int k) in
          list ~words:(layout None) ~name:(name ()) ~what:"an array" size elem
          :: items None rest
      | T.Pack_typ (T.Casetype { tag; cases; _ }) ->
          casetype ~name:(name ()) ~label:(label ()) tag cases
          :: items None rest
      | T.Pack_typ (T.Optional { present; inner }) ->
          let opt =
            optional_items ~name:(name ()) ~label:(label ()) present inner
          in
          opt @ items None rest
      | T.Pack_typ (T.Optional_or { present; inner; default }) ->
          let name = name () in
          optional_or ~name ~label:(label ()) present
            (T.Field { f with field_typ = inner })
            (default_text inner default)
          :: items None rest
      | t ->
          let word = word ~conds ~typed:(field = []) (T.Field f) member t in
          word :: items None rest)

(* An optional field of a default whose inner field is [field], labelled
   [label]: its bytes are on the wire whatever [present] says, as 3D reads
   them, but where [present] is [false], which 3D reads as a unit. *)
and optional_or ~name ~label present field value =
  let value =
    match value with
    | Some d -> d
    | None ->
        fail_unsupported
          "the F* reading of the field %s, an optional field of a default \
           other than an integer of up to 63 bits"
          name
  in
  match present with
  | T.Bool false -> Const { label; value }
  | _ -> (
      let chosen =
        match present with T.Bool true -> None | _ -> Some (present, value)
      in
      match items None [ (field, Some label) ] with
      | [ Word ({ scalars = [ (n, _, _) ]; _ } as e) ] when n = name ->
          Word { e with chosen }
      | _ ->
          fail_unsupported "the F* reading of the field %s, an optional field"
            name)

(* A casetype labelled [label]: its tag, a word 3D reads first, then the
   body the tag selects, as 3D's casetype on it tests its cases in order;
   one with no default refuses every other tag. *)
and casetype : type a k.
    name:string -> label:string -> k T.typ -> (a, k) T.case_branch list -> item
    =
 fun ~name ~label tag cases ->
  let word =
    match
      layout None
        [
          T.Field
            {
              field_name = Some name;
              field_typ = tag;
              constraint_ = None;
              action = None;
              field_doc = None;
            };
        ]
    with
    | [ Word ({ var = Some _; scalars = [ _ ]; _ } as e) ] -> e
    | _ -> fail_unsupported "the F* reading of the tag of the casetype %s" name
  in
  let arm (ctor, k, T.Pack_typ inner) =
    let label = String.lowercase_ascii ctor in
    let field =
      T.Field
        {
          field_name = Some (case_field name label);
          field_typ = inner;
          constraint_ = None;
          action = None;
          field_doc = None;
        }
    in
    let guard =
      match case_size inner with
      | Some (T.Sub (a, b)) -> Some (T.Ge (a, b))
      | _ -> None
    in
    let k = Option.map (bit_pattern tag) k in
    { label; k; fields = [ field ]; guard }
  in
  let arms = List.map arm (Wire_gen.Plan.case_labels tag cases) in
  Cases { label; tag = word; arms }

and close group rest =
  match group with
  | None -> items None rest
  | Some (base, order, _, members, conds) ->
      let total = 8 * base_bytes base in
      let first =
        List.find_map (fun (m, _, _, _) -> Option.map fst m) (List.rev members)
      in
      let var = "b" ^ ident (Option.value ~default:"word" first) in
      let scalars =
        List.filter_map
          (fun (member, used, width, _) ->
            let lo =
              match order with
              | T.Msb_first -> total - used - width
              | T.Lsb_first -> used
            in
            Option.map
              (fun (n, l) ->
                (n, l, fun v -> Fmt.str "(P.bits %s %d %d)" v lo width))
              member)
          (List.rev members)
      in
      Word
        {
          var = Some var;
          size = T.Int (base_bytes base);
          conds;
          typed = false;
          scalars;
          carrier = base_carrier base;
          load = base_load base;
          sign = None;
          bools =
            List.filter_map
              (fun (m, _, _, b) -> if b then Option.map fst m else None)
              members;
          float = None;
          chosen = None;
          elems = None;
        }
      :: items None rest

(* {2 Printing} *)

(* The power of two [m + 1], when [m] is one less than it. *)
let mask m =
  if m > 0 && m < max_int && m land (m + 1) = 0 then Some (m + 1) else None

(* The power of two [m + 1] of 64 bits, as an unsigned decimal, when [m]
   is one less than it. *)
let mask64 m =
  if
    (not (Int64.equal m 0L))
    && (not (Int64.equal m (-1L)))
    && Int64.equal (Int64.logand m (Int64.add m 1L)) 0L
  then Fmt.kstr Option.some "%Lu" (Int64.add m 1L)
  else None

(* What an expression reads, and the masks of 64 bits it applies, which
   its reading states a lemma of. *)
type leaf = Name of string | Mask64 of int64

let rec leaves : type a. a T.expr -> leaf list = function
  | T.Ref (_, v) -> [ Name v ]
  | T.Land64 (a, T.Int64 m) when Option.is_some (mask64 m) ->
      Mask64 m :: leaves a
  | T.Add (a, b) | T.Sub (a, b) | T.Mul (a, b) -> leaves a @ leaves b
  | T.Div (a, b) | T.Mod (a, b) -> leaves a @ leaves b
  | T.Land (a, b) | T.Lsl (a, b) | T.Lsr (a, b) -> leaves a @ leaves b
  | T.Land64 (a, b) -> leaves a @ leaves b
  | T.Lsr64 (a, b) -> leaves a @ leaves b
  | T.If_then_else (c, a, b) -> leaves c @ leaves a @ leaves b
  | T.Eq (a, b) -> leaves a @ leaves b
  | T.Ne (a, b) -> leaves a @ leaves b
  | T.Lt (a, b) -> leaves a @ leaves b
  | T.Le (a, b) -> leaves a @ leaves b
  | T.Gt (a, b) -> leaves a @ leaves b
  | T.Ge (a, b) -> leaves a @ leaves b
  | T.And (a, b) | T.Or (a, b) -> leaves a @ leaves b
  | T.Not a -> leaves a
  | _ -> []

let refs e =
  List.filter_map (function Name n -> Some n | Mask64 _ -> None) (leaves e)

(* [e] as F* over the reading, each field [v] read as [env v]. *)
let rec fexpr : type a. (string -> string) -> a T.expr -> string =
 fun env e ->
  let p : type b. b T.expr -> string = fun x -> fexpr env x in
  let op o a b = Fmt.str "(%s %s %s)" (p a) o (p b) in
  match e with
  | T.Int n -> if n < 0 then Fmt.str "(%d)" n else string_of_int n
  | T.Int64 n -> Fmt.str "%Lu" n
  | T.Bool b -> string_of_bool b
  | T.Ref (_, v) -> env v
  | T.Add (a, b) -> op "+" a b
  | T.Sub (a, b) -> op "-" a b
  | T.Mul (a, b) -> op "*" a b
  | T.Div (a, b) -> op "/" a b
  | T.Mod (a, b) -> op "%" a b
  | T.Lsl (a, T.Int k) when k >= 0 && k < 62 ->
      Fmt.str "(%s * %d)" (p a) (1 lsl k)
  | T.Land (a, T.Int m) when Option.is_some (mask m) ->
      Fmt.str "(%s %% %d)" (p a) (Option.get (mask m))
  | T.Lsr (a, T.Int k) when k >= 0 && k < 64 -> Fmt.str "(%s / pow2 %d)" (p a) k
  | T.Land64 (a, T.Int64 m) when Option.is_some (mask64 m) ->
      Fmt.str "(%s %% %s)" (p a) (Option.get (mask64 m))
  | T.Lsr64 (a, T.Int k) when k >= 0 && k < 64 ->
      Fmt.str "(%s / pow2 %d)" (p a) k
  | T.If_then_else (c, a, b) ->
      Fmt.str "(if %s then %s else %s)" (p c) (p a) (p b)
  | T.Eq (a, b) -> op "=" a b
  | T.Ne (a, b) -> op "<>" a b
  | T.Lt (a, b) -> op "<" a b
  | T.Le (a, b) -> op "<=" a b
  | T.Gt (a, b) -> op ">" a b
  | T.Ge (a, b) -> op ">=" a b
  | T.And (a, b) -> op "&&" a b
  | T.Or (a, b) -> op "||" a b
  | T.Not a -> Fmt.str "(not %s)" (p a)
  | _ -> fail_unsupported "the F* reading of %a" T.pp_expr e

(* The output [y] of a scalar of [e], its default where [e] chooses one. *)
let choose env e y =
  match e.chosen with
  | None -> y
  | Some (c, d) -> Fmt.str "(if %s then %s else %s)" (fexpr env c) y d

(* The name of the output of the label [l] under [path], as the module names
   its accessor: one that would name a value of the module takes a suffix. *)
let output_name path l =
  Names.escape
    (Wire_gen.Parts.own_names @ Wire_gen.Records.root_names)
    (String.concat "_" (path @ [ l ]))

let body_fields = function
  | Codec_body fields -> fields
  | Region_body r -> r.fields

(* The outputs of [items] under [path], each with its value where the
   optional field they lie under is absent. *)
let rec absent path items =
  List.concat_map
    (function
      | Word e ->
          List.map (fun (_, l, _) -> (output_name path l, "0")) e.scalars
      | Scan _ -> []
      | Flag { label; _ } ->
          [ (output_name (path @ [ label ]) "present", "false") ]
      | Const { label; value } -> [ (output_name path label, value) ]
      | Sub { label; fields } -> absent (path @ [ label ]) (layout None fields)
      | Region r -> absent path (layout None r.fields)
      | Opt { label; body; _ } ->
          let path = path @ [ label ] in
          (output_name path "present", "false")
          :: absent path (layout None (body_fields body))
      | Cases { label; arms; _ } ->
          List.concat_map (absent_arm (path @ [ label ])) arms
      | Elems _ -> [])
    items

(* The outputs of the case [a] of a casetype under [path] where the tag
   selects another. *)
and absent_arm path a =
  (output_name (path @ [ a.label ]) "present", "false")
  :: absent path (layout None a.fields)

(* {3 The reading} *)

(* The F* text of a position: a variable plus a constant. *)
let pos_text = function
  | None, at -> string_of_int at
  | Some v, 0 -> v
  | Some v, at -> Fmt.str "(%s + %d)" v at

(* The reading of [items] from the position [pos] of [s], in a window that
   ends at [lim], under [path]; [env] reads a field of the struct, [outs]
   holds each output read so far. [k] writes what follows, from where the
   items end. Each optional field writes [k] in both its branches. A size
   is not negative where 3D reads it, as an unsigned word; the reading
   refuses one that is, which its proof shows never happens, so that each
   position is plainly one. *)
type reader = {
  ppf : Format.formatter;
  fresh : string -> string;
  set : (string * string) list;
      (** The outputs a writer sets, each read as the variable that holds the
          value written. *)
  fixed : (string, unit) Hashtbl.t;
      (** The positions no byte decides: a constant offset past items of
          constant sizes. *)
}

(* Whether no byte decides [pos]. *)
let fixed r = function None, _ -> true | Some v, _ -> Hashtbl.mem r.fixed v

(* The output of the scalar [n] of [e] whose unsigned value is [x]. *)
let signed e n x =
  if List.mem n e.bools then Fmt.str "(%s <> 0)" x
  else
    match (e.float, e.sign) with
    | Some f, _ -> Fmt.str "(P.%s_of_bits %s)" f x
    | None, None -> x
    | None, Some w -> Fmt.str "(P.signed %s %d)" x w

(* The outputs of a word read as [v], each with its name, its unsigned
   value, which a constraint reads, and its output, by its name: each one a
   writer sets is the value it wrote. *)
let scalars r ~path e v =
  List.map
    (fun (n, l, f) ->
      let o = output_name path l in
      match (List.assoc_opt o r.set, e.sign) with
      | Some x, _ when List.mem n e.bools ->
          (n, Fmt.str "(if %s then 1 else 0)" x, o, x)
      | Some x, _ when Option.is_some e.float ->
          (n, Fmt.str "(P.%s_bits %s)" (Option.get e.float) x, o, x)
      | Some x, None -> (n, x, o, x)
      | Some x, Some w -> (n, Fmt.str "(%s %% %d)" x (1 lsl w), o, x)
      | None, _ -> (n, f v, o, signed e n (f v)))
    e.scalars

(* The position after the word [e] at [pos], which the reading tests is in
   the window that ends at [lim]. *)
let bounds r ~lookup ~lim (e : elem) pos =
  match e.size with
  | T.Int n ->
      let var, at = pos in
      let next = (var, at + n) in
      Fmt.pf r.ppf "if %s < %s then invalid () else@\n" lim (pos_text next);
      next
  | size ->
      let p = r.fresh "p" in
      if fixed r pos && refs size = [] then Hashtbl.replace r.fixed p ();
      Fmt.pf r.ppf "let %s = %s + %s in@\n" p (pos_text pos) (fexpr lookup size);
      Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" p
        (pos_text pos) lim p;
      (Some p, 0)

(* The position after the scan [c] at [pos], whose bytes the reading
   tests as 3D does. *)
let scan r ~lim c pos =
  let at = pos_text pos in
  match c with
  | All -> (Some lim, 0)
  | Zeros ->
      Fmt.pf r.ppf "if not (R.zeros_in s %s (%s - %s)) then invalid () else@\n"
        at lim at;
      (Some lim, 0)
  | Nul None ->
      let q = r.fresh "q" and p = r.fresh "p" in
      Fmt.pf r.ppf
        "let %s = R.nul_in s %s (%s - %s) in@\n\
         if %s < 0 then invalid () else@\n\
         let %s = %s + %s in@\n"
        q at lim at q p at q;
      (Some p, 0)
  | Nul (Some n) ->
      let var, k = pos in
      let next = (var, k + n) in
      Fmt.pf r.ppf
        "if %s < %s then invalid () else@\n\
         if R.nul_in s %s %d < 0 then invalid () else@\n"
        lim (pos_text next) at n;
      next

(* The value [env] binds to the name [n]. *)
let bound env n =
  match List.assoc_opt n env with
  | Some v -> v
  | None -> fail_unsupported "the F* reading of %s" n

let rec read r ~path ~env ~lim items pos outs k =
  let lookup = bound env in
  match items with
  | [] -> k pos outs
  | Word e :: rest ->
      let next = bounds r ~lookup ~lim e pos in
      let env, outs =
        match (e.var, e.size) with
        | Some v, T.Int n ->
            let v = r.fresh v in
            Fmt.pf r.ppf "let %s = %s s %s %d in@\n" v e.load (pos_text pos) n;
            let values = scalars r ~path e v in
            ( List.map (fun (n, x, _, _) -> (n, x)) values @ env,
              outs
              @ List.map (fun (_, _, o, y) -> (o, choose lookup e y)) values )
        | _ -> (env, outs)
      in
      let lookup = bound env in
      if e.conds <> [] then
        Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
          (String.concat " && " (List.map (fexpr lookup) e.conds));
      Option.iter
        (fun (w, _) ->
          Fmt.pf r.ppf "if %s %% %d <> 0 then invalid () else@\n"
            (fexpr lookup e.size) w)
        e.elems;
      read r ~path ~env ~lim rest next outs k
  | Scan c :: rest -> read r ~path ~env ~lim rest (scan r ~lim c pos) outs k
  | Flag { label; cond } :: rest ->
      let outs =
        outs @ [ (output_name (path @ [ label ]) "present", fexpr lookup cond) ]
      in
      read r ~path ~env ~lim rest pos outs k
  | Const { label; value } :: rest ->
      read r ~path ~env ~lim rest pos
        (outs @ [ (output_name path label, value) ])
        k
  | Sub { label; fields } :: rest ->
      read r ~path:(path @ [ label ]) ~env:[] ~lim (layout None fields) pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Region g :: rest ->
      read_region r ~path ~env ~lim g pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Opt { label; present; body } :: rest ->
      let inner = path @ [ label ] in
      let after pos outs = read r ~path ~env ~lim rest pos outs k in
      Fmt.pf r.ppf "if %s then (@\n" (fexpr lookup present);
      let outs' = outs @ [ (output_name inner "present", "true") ] in
      (match body with
      | Codec_body fields ->
          read r ~path:inner ~env:[] ~lim (layout None fields) pos outs' after
      | Region_body g -> read_region r ~path:inner ~env ~lim g pos outs' after);
      Fmt.pf r.ppf ") else (@\n";
      after pos (outs @ absent path [ Opt { label; present; body } ]);
      Fmt.pf r.ppf ")@\n"
  | Cases { label; tag; arms } :: rest ->
      read_cases r ~path ~env ~lim ~label ~tag arms pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Elems { name; size; stride; fields } :: rest ->
      let next = read_elems r ~lookup ~lim ~name ~size ~stride fields pos in
      read r ~path ~env ~lim rest next outs k

(* A list of [size] bytes at [pos] of elements of [stride] bytes, each
   read in its own bytes as [fields]: a whole number of them, each passing
   its checks, as WireGen.Loop.all tests them. *)
and read_elems r ~lookup ~lim ~name ~size ~stride fields pos =
  (* Z3 takes 3D's list for this test where its start or its size is a
     constant, and not where the bytes decide both. *)
  if (not (fixed r pos)) && refs size <> [] then
    fail_unsupported
      "the F* reading of the field %s, a list of elements with checks whose \
       start and size the bytes decide"
      name;
  let p = r.fresh "p" and e = r.fresh "e" in
  if fixed r pos && refs size = [] then Hashtbl.replace r.fixed p ();
  let at = pos_text pos and n = fexpr lookup size in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" p at n;
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" p at lim p;
  Fmt.pf r.ppf "if %s %% %d <> 0 then invalid () else@\n" n stride;
  Fmt.pf r.ppf
    "if not (WireGen.Loop.all %s %s %d () (fun (%s:WireGen.Loop.at %s %s %d) ->@\n\
     let invalid () = false in@\n"
    at p stride e at p stride;
  read r ~path:[] ~env:[] ~lim:(Fmt.str "(%s + %d)" e stride)
    (layout None fields) (Some e, 0) [] (fun _ _ -> Fmt.pf r.ppf "true@\n");
  Fmt.pf r.ppf ") %s) then invalid () else@\n" at;
  (Some p, 0)

(* A casetype at [pos]: its tag, then the body of the case it selects,
   the walk going on with [after] after it. *)
and read_cases r ~path ~env ~lim ~label ~tag arms pos outs after =
  let lookup = bound env in
  let inner = path @ [ label ] in
  let n = match tag.size with T.Int n -> n | _ -> assert false in
  let var, at = pos in
  let next = (var, at + n) in
  Fmt.pf r.ppf "if %s < %s then invalid () else@\n" lim (pos_text next);
  let v = r.fresh (Option.get tag.var) in
  Fmt.pf r.ppf "let %s = %s s %s %d in@\n" v tag.load (pos_text pos) n;
  let t = List.map (fun (n, _, f) -> (n, f v)) tag.scalars in
  if tag.conds <> [] then
    Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
      (String.concat " && "
         (List.map (fexpr (fun n -> List.assoc n t)) tag.conds));
  let tv = snd (List.hd t) in
  let others a =
    List.concat_map (absent_arm inner) (List.filter (( != ) a) arms)
  in
  let body a =
    let outs =
      outs
      @ [ (output_name (inner @ [ a.label ]) "present", "true") ]
      @ others a
    in
    Option.iter
      (fun w ->
        Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
      a.guard;
    read r ~path:inner ~env ~lim (layout None a.fields) next outs after
  in
  let rec go = function
    | [] -> Fmt.pf r.ppf "invalid ()@\n"
    | ({ k = None; _ } as a) :: _ -> body a
    | ({ k = Some c; _ } as a) :: rest ->
        Fmt.pf r.ppf "if %s = %d then (@\n" tv c;
        body a;
        Fmt.pf r.ppf ") else (@\n";
        go rest;
        Fmt.pf r.ppf ")@\n"
  in
  go arms

(* A region of [g.size] bytes at [pos], its codec read in a window that
   ends where the region does, the walk going on after it. *)
and read_region r ~path ~env ~lim g pos outs k =
  let lookup = bound env in
  Option.iter
    (fun w -> Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
    g.where;
  let e = r.fresh "w" in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" e (pos_text pos) (fexpr lookup g.size);
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" e (pos_text pos)
    lim e;
  read r ~path ~env:[] ~lim:e (layout None g.fields) pos outs (fun cp outs ->
      if not g.at_most then
        Fmt.pf r.ppf "if %s <> %s then invalid () else@\n" (pos_text cp) e;
      k (Some e, 0) outs)

(* {3 The answer}

   Each output read from the value 3d.exe's parser builds: a struct is a
   pair for each item but the last, dependent where the item is refined, not
   by its type, or a later one reads it; a casetype is [t_ite], an optional field present
   in its second case; a region's codec is the first of a pair. *)

let rec names_read items =
  List.concat_map
    (function
      | Word e -> refs e.size @ List.concat_map refs e.conds
      | Flag { cond; _ } -> refs cond
      | Scan _ -> []
      | Opt { present; body = Region_body g; _ } ->
          refs present @ refs g.size @ Option.fold ~none:[] ~some:refs g.where
      | Opt { present; _ } -> refs present
      | Region g -> refs g.size @ Option.fold ~none:[] ~some:refs g.where
      | Cases { arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              Option.fold ~none:[] ~some:refs a.guard
              @ names_read (layout None a.fields))
            arms
      | Elems { size; _ } -> refs size
      | Sub _ | Const _ -> [])
    items

(* The items with a component in the value: a presence has none. *)
let components = List.filter (function Flag _ -> false | _ -> true)

(* The pattern of a struct of [items], binding each component to a fresh
   variable, with the variables. *)
let pattern fresh items =
  let items = components items in
  let vars = List.map (fun _ -> fresh "c") items in
  let rec go = function
    | [] -> "()"
    | [ (_, x) ] -> x
    | (i, x) :: rest ->
        let later = names_read (List.map fst rest) in
        let read =
          match i with
          | Word e ->
              (e.conds <> [] && not e.typed)
              || List.exists (fun (n, _, _) -> List.mem n later) e.scalars
          | _ -> false
        in
        if read then Fmt.str "(| %s, %s |)" x (go rest)
        else Fmt.str "(%s, %s)" x (go rest)
  in
  (go (List.combine items vars), List.combine items vars)

(* The F* text of [xs] as nested pairs, [sep] between two. *)
let rec nest sep = function
  | [] -> "()"
  | [ x ] -> x
  | x :: rest -> Fmt.str "(%s%s%s)" x sep (nest sep rest)

(* The outputs of [items], read from the struct value [x]: the bindings that
   destructure [x], each [let ... in], and each output as an expression of
   the variables they bind. [types] gives the F* type of an output by its
   name. *)
let rec answers fresh ~types ~path x items =
  let pat, comps = pattern fresh items in
  let binds, outs = read_outputs fresh ~types ~path comps items in
  (Fmt.str "let %s = %s in" pat x :: binds, outs)

(* The bindings and outputs of [items], whose components [comps] bind. *)
and read_outputs fresh ~types ~path comps items =
  let env = ref [] in
  let lookup n =
    match List.assoc_opt n !env with
    | Some v -> v
    | None -> fail_unsupported "the F* reading of %s" n
  in
  let comp i = List.assq i comps in
  let parts =
    List.map
      (fun i ->
        match i with
        | Word { var = None; _ } | Scan _ -> ([], [])
        | Word e ->
            let read (n, l, f) =
              (n, l, Fmt.kstr f "(%s %s)" e.carrier (comp i))
            in
            let values = List.map read e.scalars in
            env := List.map (fun (n, _, v) -> (n, v)) values @ !env;
            ( [],
              List.map
                (fun (n, l, v) ->
                  (output_name path l, choose lookup e (signed e n v)))
                values )
        | Flag { label; cond } ->
            ( [],
              [ (output_name (path @ [ label ]) "present", fexpr lookup cond) ]
            )
        | Const { label; value } -> ([], [ (output_name path label, value) ])
        | Sub { label; fields } ->
            answers fresh ~types ~path:(path @ [ label ]) (comp i)
              (layout None fields)
        | Region g ->
            let v = fresh "v" in
            let binds, outs =
              answers fresh ~types ~path v (layout None g.fields)
            in
            (Fmt.str "let (%s, _) = %s in" v (comp i) :: binds, outs)
        | Opt { label; body; _ } ->
            optional fresh ~types ~path ~label ~body ~absent:(absent path [ i ])
              (comp i)
        | Cases { label; arms; _ } ->
            ([], switch fresh ~types ~path:(path @ [ label ]) arms (comp i))
        | Elems _ -> ([], []))
      items
  in
  (List.concat_map fst parts, List.concat_map snd parts)

(* The outputs of a casetype whose value is [c]: its tag and the value of
   its cases, a [t_ite] on the test of each case in turn, the default's
   value the last. *)
and switch fresh ~types ~path arms c =
  let t = fresh "t" and b = fresh "b" in
  let under e = Fmt.str "(let (| %s, %s |) = %s in %s)" t b c e in
  (* The value of the case [a] in [x], the value of the cases from [arms]
     on: [hit] of its value where it holds, [miss] elsewhere. *)
  let rec select a ~hit ~miss x = function
    | [] -> miss
    | [ ({ k = None; _ } as d) ] -> if d == a then hit x else miss
    | arm :: rest ->
        let y = fresh "y" in
        let here = if arm == a then hit y else miss in
        let next = if arm == a then miss else select a ~hit ~miss y rest in
        Fmt.str "(WireGen.Lib3d.ite_split %s (fun _ %s -> %s) (fun _ %s -> %s))"
          x y here y next
  in
  List.concat_map
    (fun a ->
      let inner = path @ [ a.label ] in
      let absent = absent path (layout None a.fields) in
      let present = select a ~hit:(fun _ -> "true") ~miss:"false" b arms in
      (output_name inner "present", under present)
      :: List.map
           (fun (n, _) ->
             let hit x =
               let v = fresh "v" in
               let binds, outs =
                 answers fresh ~types ~path v (layout None a.fields)
               in
               let e = String.concat " " (binds @ [ List.assoc n outs ]) in
               match a.guard with
               | None -> Fmt.str "(let %s = %s in %s)" v x e
               | Some _ -> Fmt.str "(let (| _, %s |) = %s in %s)" v x e
             in
             (n, under (select a ~hit ~miss:(List.assoc n absent) b arms)))
           absent)
    arms

(* The outputs of an optional field whose casetype value is [c]: present
   in its second case, whose value holds the codec or its region. One
   binding reads them all, a tuple of the presence and each output used, so
   that the case's value is destructured once, not once per output. *)
and optional fresh ~types ~path ~label ~body ~absent c =
  let inner = path @ [ label ] in
  let b = fresh "b" in
  let v, fields, region =
    match body with
    | Codec_body fields -> (b, fields, [])
    | Region_body g ->
        let v = fresh "v" in
        let pat =
          if Option.is_some g.where then Fmt.str "(| _, (%s, _) |)" v
          else Fmt.str "(%s, _)" v
        in
        (v, g.fields, [ Fmt.str "let %s = %s in" pat b ])
  in
  let binds, outs = answers fresh ~types ~path:inner v (layout None fields) in
  let present = output_name inner "present" in
  let used =
    (present, "bool", "false", "true")
    :: List.filter_map
         (fun (n, e) ->
           Option.map (fun t -> (n, t, List.assoc n absent, e)) (types n))
         outs
  in
  let vars = List.map (fun (n, _, _, _) -> (n, fresh "o")) used in
  let field f = List.map f used in
  let bind =
    Fmt.str
      "let %s = WireGen.Lib3d.ite_case #_ #_ #_ #%s %s (fun _ -> %s) (fun _ %s \
       -> %s) in"
      (nest ", " (List.map snd vars))
      (nest " & " (field (fun (_, t, _, _) -> t)))
      c
      (nest ", " (field (fun (_, _, d, _) -> d)))
      b
      (String.concat " "
         (region @ binds @ [ nest ", " (field (fun (_, _, _, e) -> e)) ]))
  in
  ([ bind ], vars)

(* {3 The modules' text} *)

(* The valid arguments: each output, by its name. *)
(* An optional output [p_x] is [Some] of [x] read where the optional
   field [p] is present, [None] where it is absent; the output of a case
   of a casetype, [Some] where its own presence holds. *)
let optional name values =
  let rec prefixes i =
    match String.rindex_from_opt name i '_' with
    | None -> []
    | Some j -> String.sub name 0 j :: (if j = 0 then [] else prefixes (j - 1))
  in
  let present =
    List.find_map
      (fun p -> List.assoc_opt (p ^ "_present") values)
      (name :: prefixes (String.length name - 1))
  in
  match (present, List.assoc_opt name values) with
  | Some p, Some v -> Fmt.str "(if %s then Some (%s) else None)" p v
  | _ -> fail_unsupported "the F* reading of the optional output %s" name

let arguments outputs values =
  List.map
    (fun (o : output) ->
      match o.kind with
      | Option -> optional o.name values
      | Int | Int64 | Bool | Float32 | Float64 -> (
          match List.assoc_opt o.name values with
          | Some v -> v
          | None -> fail_unsupported "the F* reading of the output %s" o.name))
    outputs

(* The type of [valid]: an [int] for each output, a [bool] for a
   presence. *)
let valid_type outputs =
  match outputs with
  | [] -> "unit -> r"
  | outputs -> String.concat " -> " (List.map type_of outputs @ [ "r" ])

let fresh () =
  let n = ref 0 in
  fun s ->
    incr n;
    Fmt.str "%s%d" s !n

let set_name names =
  "flat_set_"
  ^ String.concat "_"
      (List.map
         (String.map (function
           | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c
           | _ -> '_'))
         names)

(* Whether a word is a 64-bit one. *)
let is_wide e = e.carrier = "P.of_u64"

(* Whether a word is an integer 3D reads as an array of its bytes. *)
let is_bytes e = String.starts_with ~prefix:"P.of_bytes_" e.carrier

(* The outputs of [items] under [path] read as a 64-bit pattern. *)
let rec wide_outputs path items =
  List.concat_map
    (function
      | Word e when is_wide e && Option.is_none e.float ->
          List.map (fun (_, l, _) -> output_name path l) e.scalars
      | Word _ | Flag _ | Const _ | Scan _ | Elems _ -> []
      | Sub { label; fields } ->
          wide_outputs (path @ [ label ]) (layout None fields)
      | Region r -> wide_outputs path (layout None r.fields)
      | Opt { label; body; _ } ->
          wide_outputs (path @ [ label ]) (layout None (body_fields body))
      | Cases { label; arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              wide_outputs (path @ [ label ]) (layout None a.fields))
            arms)
    items

let wide (st : T.struct_) = wide_outputs [] (layout None st.fields)

let pp_flat ?(set = []) ppf ~outputs items =
  let xs = List.mapi (fun i n -> (n, Fmt.str "x%d" i)) set in
  Fmt.pf ppf
    "let %s (#r:Type) %s(invalid:unit -> r) (valid:%s) (s:bytes) : r =@\n\
    \  let len = Seq.length s in@\n"
    (if set = [] then "flat" else set_name set)
    (String.concat ""
       (List.map
          (fun (n, x) ->
            let kind =
              List.find_map
                (fun o -> if o.name = n then Some o.kind else None)
                outputs
            in
            Fmt.str "(%s:%s) " x
              (match kind with
              | Some ((Int64 | Bool | Float32 | Float64) as kind) ->
                  type_of { name = n; kind }
              | _ -> "P.int"))
          xs))
    (valid_type outputs);
  let b = Buffer.create 4096 in
  let r =
    {
      ppf = Format.formatter_of_buffer b;
      fresh = fresh ();
      set = xs;
      fixed = Hashtbl.create 8;
    }
  in
  read r ~path:[] ~env:[] ~lim:"len" items (None, 0) [] (fun _ outs ->
      Fmt.pf r.ppf "valid %s@\n"
        (match arguments outputs outs with
        | [] -> "()"
        | args -> String.concat " " args));
  Format.pp_print_flush r.ppf ();
  List.iter
    (fun line -> if line <> "" then Fmt.pf ppf "  %s@\n" line)
    (String.split_on_char '\n' (Buffer.contents b))

(* [answer], the value read at [value_nf] and destructured once at the top:
   each pattern typed at [value] normalises the whole of [value] again,
   which is most of the cost of a record of many fields. *)
let pp_answer ppf ~outputs items =
  let fresh = fresh () in
  let types n =
    match List.find_opt (fun (o : output) -> o.name = n) outputs with
    | Some { kind = Option; _ } -> Some "P.int"
    | Some o -> Some (type_of o)
    | None -> if String.ends_with ~suffix:"present" n then Some "bool" else None
  in
  let pat, comps = pattern fresh items in
  let binds, outs = read_outputs fresh ~types ~path:[] comps items in
  Fmt.pf ppf
    "let answer #r invalid valid o =@\n\
    \  match o with@\n\
    \  | None -> invalid ()@\n\
    \  | Some v ->@\n\
    \    let v : value_nf = coerce_eq () v in@\n\
    \    let %s = v in@\n\
     %a    valid %s@\n"
    pat
    Fmt.(list ~sep:nop (fun ppf b -> pf ppf "    %s@\n" b))
    binds
    (match arguments outputs outs with
    | [] -> "()"
    | args -> String.concat "\n      " args)

let header ppf ~codec ~m what =
  Fmt.pf ppf
    "module %s@\n\
     @\n\
     (* Generated by Wire_fstar from %s: %s. Do not edit: generate it again \
     when the codec changes. *)@\n\
     @\n"
    m codec what

(* Whether [items] read a word [p] holds of. *)
let rec reads p items =
  List.exists
    (function
      | Word e -> p e
      | Flag _ | Const _ | Scan _ -> false
      | Sub { fields; _ } | Region { fields; _ } | Elems { fields; _ } ->
          reads p (layout None fields)
      | Opt { body; _ } -> reads p (layout None (body_fields body))
      | Cases { tag; arms; _ } ->
          p tag
          || List.exists (fun (a : arm) -> reads p (layout None a.fields)) arms)
    items

(* Whether [items] read a little-endian, a 64-bit or a byte array word,
   whose rules are in WireGen.Ints: a reading loads that module only where
   it needs it. *)
let ints = reads (fun e -> e.load = "le" || is_wide e || is_bytes e)

(* Whether [items] read the scan [p] holds of. *)
let rec scans p items =
  List.exists
    (function
      | Scan c -> p c
      | Word _ | Flag _ | Const _ | Elems _ -> false
      | Sub { fields; _ } | Region { fields; _ } -> scans p (layout None fields)
      | Opt { body; _ } -> scans p (layout None (body_fields body))
      | Cases { arms; _ } ->
          List.exists (fun (a : arm) -> scans p (layout None a.fields)) arms)
    items

(* Whether [items] read a scan that tests its bytes, which the reading
   states with WireGen.Runtime's [nul_in] or [zeros_in]. *)
let tests items = scans (function Nul _ | Zeros -> true | All -> false) items

(* Whether [items] hold an optional field inside another, [inside] one
   already. *)
let rec nested_optional ~inside items =
  List.exists
    (function
      | Opt { body; _ } ->
          inside
          || nested_optional ~inside:true (layout None (body_fields body))
      | Word _ | Flag _ | Const _ | Scan _ | Elems _ -> false
      | Sub { fields; _ } | Region { fields; _ } ->
          nested_optional ~inside (layout None fields)
      | Cases { arms; _ } ->
          List.exists
            (fun (a : arm) -> nested_optional ~inside (layout None a.fields))
            arms)
    items

(* Whether the check the generated code walks tests the sign of the
   record's offset before the scans of [items] that test their bytes: it
   does where a scan starts the record, or where it loads the field that
   does, but not where it only scans, so a scan past the start of a record
   none of whose fields it loads reads at an offset F* cannot take to be in
   the buffer. *)
let scans_first items =
  let read = names_read items in
  let rec go = function
    | Scan _ :: rest -> not (tests rest)
    | Word e :: _ when List.exists (fun (n, _, _) -> List.mem n read) e.scalars
      ->
        true
    | Sub { fields; _ } :: rest -> go (layout None fields) && not (tests rest)
    | items -> not (tests items)
  in
  go items

let open_ints ppf items = if ints items then Fmt.pf ppf "open WireGen.Ints@\n"

let open_runtime ppf items =
  if tests items then Fmt.pf ppf "module R = WireGen.Runtime@\n"

(* The steps that write out the type of the value 3d.exe's parser builds,
   but for the types of [EverParse3d.Prelude]. *)
let value_steps ~m =
  Fmt.str
    "[delta_only [`%%EverParse3d.Interpreter.as_type;\n\
    \         `%%EverParse3d.Interpreter.dtyp_as_type;\n\
    \         `%%EverParse3d.Interpreter.itype_as_type;\n\
    \         `%%EverParse3d.Interpreter.type_of_binding;\n\
    \         `%%EverParse3d.Interpreter.mk_dtyp_app;\n\
    \         `%%EverParse3d.Interpreter.coerce];\n\
    \        delta_namespace [\"%s\"]; zeta; iota; primops]"
    m

(* The masks of 64 bits the expressions of [items] apply, those of their
   structs included. *)
let rec masks items =
  let of_leaves l =
    List.filter_map (function Mask64 m -> Some m | Name _ -> None) l
  in
  let of_opt = Option.fold ~none:[] ~some:leaves in
  let word (e : elem) =
    of_leaves (leaves e.size @ List.concat_map leaves e.conds)
  in
  let region (g : region) =
    of_leaves (leaves g.size @ of_opt g.where) @ masks (layout None g.fields)
  in
  List.concat_map
    (function
      | Word e -> word e
      | Flag { cond; _ } -> of_leaves (leaves cond)
      | Const _ | Scan _ -> []
      | Sub { fields; _ } -> masks (layout None fields)
      | Region g -> region g
      | Opt { present; body = Codec_body fields; _ } ->
          of_leaves (leaves present) @ masks (layout None fields)
      | Opt { present; body = Region_body g; _ } ->
          of_leaves (leaves present) @ region g
      | Cases { tag; arms; _ } ->
          word tag
          @ List.concat_map
              (fun (a : arm) ->
                of_leaves (of_opt a.guard) @ masks (layout None a.fields))
              arms
      | Elems { size; fields; _ } ->
          of_leaves (leaves size) @ masks (layout None fields))
    items

(* A mask [m] of the low bits of a 64-bit word is the remainder by
   [m + 1], as both 3D's [&] and OCaml's [Int64.logand] apply it. *)
let pp_mask ppf m =
  let rec bits n m =
    if Int64.equal m 0L then n else bits (n + 1) (Int64.shift_right_logical m 1)
  in
  let p = Option.get (mask64 m) in
  Fmt.pf ppf
    "@\n\
     let logand_%Lu (a:FStar.UInt.uint_t 64)@\n\
    \  : Lemma (FStar.UInt.logand #64 a %Lu == a %% %s)@\n\
    \          [SMTPat (FStar.UInt.logand #64 a %Lu)]@\n\
    \  = assert_norm (pow2 %d == %s);@\n\
    \    FStar.UInt.logand_mask #64 a %d@\n"
    m m p m (bits 0 m) p (bits 0 m)

let interface ~codec ~m ~tag ~outputs ~sets items =
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(m ^ ".Flat")
        "the parser 3d.exe writes for its 3D projection, read field by field";
      Fmt.pf ppf "open WireGen.Lib@\n%a%a" open_ints items open_runtime items;
      Fmt.pf ppf "module P = WireGen.OCaml@\n";
      List.iter (pp_mask ppf) (List.sort_uniq Int64.compare (masks items));
      Fmt.pf ppf
        "@\n\
         (* The value 3d.exe's parser builds, its type written out but for \
         Prelude's types. *)@\n\
         let value : Type0 =@\n\
        \  norm %s@\n\
        \    (EverParse3d.Interpreter.as_type (%s.def'____%s ()))@\n\
         @\n\
         val spec (s:bytes) : GTot (option value)@\n\
         @\n\
         val answer (#r:Type) (invalid:unit -> r) (valid:%s) (o:option value) \
         : r@\n\
         @\n"
        (value_steps ~m) m tag (valid_type outputs);
      pp_flat ppf ~outputs items;
      List.iter
        (fun set ->
          Fmt.pf ppf
            "@\n\
             (* The reading of a record whose %s a writer set: what it wrote \
             in place of what it read. *)@\n"
            (String.concat ", " set);
          pp_flat ~set ppf ~outputs items)
        sets;
      Fmt.pf ppf
        "@\n\
         val flat_is_3d (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
        \  : Lemma (answer invalid valid (spec s) == flat invalid valid s)@\n"
        (valid_type outputs))
    ()

(* The combinators of 3D a reading needs and WireGen.Lib does not state,
   which name the 3D parsers at their own kind: only a friend of
   [EverParse3d.Prelude] may, so each reading states them. A byte array of
   [n] bytes is [parse_nlist] of UINT8, which holds exactly when there are
   [n] bytes, and takes them; a region of at most [n] bytes parses its
   contents on its first [n] bytes, and takes them; a struct's precondition
   is a unit, which takes no byte. [Tac.unfold_flat] unfolds
   [parse____UINT8] to [parse_u8], and a pair hands its second parser the
   rest of the bytes as a bare parser, so a byte array is stated at each. *)
let combinators =
  "let nlist_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPat (LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s)]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let nlist_parse_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let at_most_eq (n:U32.t) #nz #wk (#k:EP.parser_kind nz wk) #t (p:EP.parser \
   k t) (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) s ==\n\
  \           (if Seq.length s < U32.v n then None\n\
  \            else match (p <: LP.bare_parser t) (Seq.slice s 0 (U32.v n)) with\n\
  \              | None -> None\n\
  \              | Some (v, c) ->\n\
  \                Some ((v, Seq.slice (Seq.slice s 0 (U32.v n)) c (U32.v n)), \
   U32.v n)))\n\
  \          [SMTPat ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most \
   n t)) s)]\n\
  \  = if Seq.length s >= U32.v n then\n\
  \      LowParse.Spec.Combinators.nondep_then_eq p EP.parse_all_bytes \
   (Seq.slice s 0 (U32.v n))\n\n\
   let unit_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_unit <: LP.bare_parser unit) s == Some ((), 0))\n\
  \          [SMTPat ((EP.parse_unit <: LP.bare_parser unit) s)]\n\
  \  = ()\n"

(* [all_bytes], which takes every byte left, for a reading that reads it. *)
let all_bytes =
  "\n\
   let all_bytes_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s == Some \
   (s, Seq.length s))\n\
  \          [SMTPat ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s)]\n\
  \  = ()\n"

(* [all_zeros], every byte left where each is zero, for a reading that
   reads it: by induction on the bytes, as LowParse's list of bytes each
   filtered. *)
let all_zeros =
  "\n\
   let zero_u8 = LowParse.Spec.Combinators.parse_filter \
   LowParse.Spec.Int.parse_u8 EP.is_zero\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec zeros_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (LowParse.Spec.List.parse_list zero_u8) \
   s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          (decreases (Seq.length s))\n\
  \  = LowParse.Spec.List.parse_list_eq zero_u8 s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Combinators.parse_filter_eq LowParse.Spec.Int.parse_u8 \
   EP.is_zero s;\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      zeros_parse (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let zeros_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse EP.parse_all_zeros s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          [SMTPatOr [[SMTPat (LP.parse EP.parse_all_zeros s)];\n\
  \                     [SMTPat ((EP.parse_all_zeros <: LP.bare_parser \
   EP.all_zeros) s)]]]\n\
  \  = zeros_parse s\n"

(* [zeroterm], the bytes up to the first zero, that one included, for a
   reading that reads it: by induction on the bytes, as LowParse's list up
   to a terminator, which [string_prf] names once for Z3. *)
let nul_terminated =
  "\n\
   let string_prf\n\
  \  : LowParse.Spec.ListUpTo.consumes_if_not_cond (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8\n\
  \  = fun _ _ _ -> ()\n\n\
   let string_up_to (s:LP.bytes)\n\
  \  : Lemma (LP.parse (EP.parse_string #EverParse3d.Kinds.kind____UINT8 \
   #EP.___UINT8 LowParse.Spec.Int.parse_u8 0uy) s ==\n\
  \           LP.parse (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \             LowParse.Spec.Int.parse_u8 string_prf) s)\n\
  \  = assert (EP.parse_string #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 \
   LowParse.Spec.Int.parse_u8 0uy ==\n\
  \            LP.weaken EverParse3d.Kinds.parse_string_kind\n\
  \              (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \                 LowParse.Spec.Int.parse_u8 string_prf))\n\
  \      by (FStar.Tactics.norm [delta_only [`%EP.parse_string; `%string_prf]];\n\
  \          FStar.Tactics.trefl ())\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec string_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          (decreases (Seq.length s))\n\
  \  = string_up_to s;\n\
  \    LowParse.Spec.ListUpTo.parse_list_up_to_eq (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8 string_prf s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      string_parse (Seq.slice s 1 (Seq.length s));\n\
  \      string_up_to (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let string_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s)];\n\
  \                     [SMTPat ((EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy <: LP.bare_parser (EP.cstring EP.___UINT8 0uy)) s)]]]\n\
  \  = string_parse s\n"

(* The value of a byte array, which a reading of an integer of a computed
   width reads. *)
let byte_values =
  "\n\
   let nlist_u8_value (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (match LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s with\n\
  \           | Some (l, _) -> be (Seq.seq_of_list l) 0 (U32.v n) == be s 0 \
   (U32.v n) /\\\n\
  \                            le (Seq.seq_of_list l) 0 (U32.v n) == le s 0 \
   (U32.v n)\n\
  \           | None -> True)\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = WireGen.Ints.fldata_u8_value (U32.v n) s\n"

(* The lists of [items] of elements wider than a byte, by their width and
   3D type, [None] for a struct. *)
let rec lists items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Word e -> Option.to_list e.elems
         | Flag _ | Const _ | Scan _ | Elems _ -> []
         | Sub { fields; _ } | Region { fields; _ } ->
             lists (layout None fields)
         | Opt { body; _ } -> lists (layout None (body_fields body))
         | Cases { arms; _ } ->
             List.concat_map
               (fun (a : arm) -> lists (layout None a.fields))
               arms)
       items)

(* A list of [n] bytes of the elements of any parser that any [w] bytes
   fill, a struct of words 3D reads with no condition. The lemma names [w],
   which the reading's test of [n] names: Z3 takes [n % w] for the same
   remainder by the parser's size only where that size is [w] itself. *)
let nlist_total w =
  Fmt.str
    "\n\
     let nlist_total_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires LowParse.Spec.List.serialize_list_precond k /\\\n\
    \                    k.LP.parser_kind_low == %d /\\\n\
    \                    k.LP.parser_kind_high == Some k.LP.parser_kind_low /\\\n\
    \                    k.LP.parser_kind_metadata == Some \
     LP.ParserKindMetadataTotal)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==> Seq.length s >= U32.v n /\\ U32.v n %% \
     %d == 0) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = fldata_list_total p (U32.v n) s\n"
    w w w

(* The strides of the lists of [items] of elements with checks. *)
let rec checked_lists items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Elems { stride; _ } -> [ stride ]
         | Word _ | Flag _ | Const _ | Scan _ -> []
         | Sub { fields; _ } | Region { fields; _ } ->
             checked_lists (layout None fields)
         | Opt { body; _ } -> checked_lists (layout None (body_fields body))
         | Cases { arms; _ } ->
             List.concat_map
               (fun (a : arm) -> checked_lists (layout None a.fields))
               arms)
       items)

(* A list of [n] bytes of the elements of [w] bytes of any parser of a
   constant size, which holds where each element does, named by [w] as
   [nlist_total] is. *)
let nlist_all w =
  Fmt.str
    "\n\
     let nlist_all_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires WireGen.Loop.const_size k /\\ k.LP.parser_kind_low == \
     %d)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==>\n\
    \                     (U32.v n <= Seq.length s && U32.v n %% %d = 0 &&\n\
    \                      WireGen.Loop.holds 0 (U32.v n) %d ()\n\
    \                        (WireGen.Loop.parsed p s 0 (U32.v n) %d) 0)) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = WireGen.Loop.fldata_all p (U32.v n) s\n"
    w w w w w

(* A list of [n] bytes of elements of the 3D type [base], [w] bytes each,
   at the two forms a reading meets, as [nlist_u8] states that of bytes. *)
let list_base w base =
  let lowparse, value =
    match base with
    | "UINT16BE" -> ("LowParse.Spec.Int.parse_u16", "FStar.UInt16.t")
    | "UINT32BE" -> ("LowParse.Spec.Int.parse_u32", "FStar.UInt32.t")
    | "UINT64BE" -> ("LowParse.Spec.Int.parse_u64", "FStar.UInt64.t")
    | "UINT16" -> ("LowParse.Spec.BoundedInt.parse_u16_le", "FStar.UInt16.t")
    | "UINT32" -> ("LowParse.Spec.BoundedInt.parse_u32_le", "FStar.UInt32.t")
    | "UINT64" -> ("LowParse.Spec.Int.parse_u64_le", "FStar.UInt64.t")
    | b -> fail_unsupported "the F* reading of a list of %s" b
  in
  let nlist p = Fmt.str "EP.parse_nlist n c #_ #EP.kind____%s %s" base p in
  Fmt.str
    "\n\
     let nlist_%s (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
     (s:LP.bytes)\n\
    \  : Lemma (let r = LP.parse (%s) s in\n\
    \           (Some? r <==> Seq.length s >= U32.v n /\\ U32.v n %% %d == 0) \
     /\\\n\
    \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat ((%s <: LP.bare_parser (EP.nlist n %s)) s)]]]\n\
    \  = fldata_list_total EP.parse____%s (U32.v n) s\n"
    (String.lowercase_ascii base)
    (nlist ("EP.parse____" ^ base))
    w
    (nlist ("EP.parse____" ^ base))
    (nlist lowparse) (nlist lowparse) value base

(* The lemma of a list of the reading: of elements of a 3D type, or of a
   struct, any list of a total parser of a constant size. *)
let list_values = function
  | w, None -> nlist_total w
  | w, Some base -> list_base w base

(* [value] normalised once, here where [friend] shows 3d.exe's definitions:
   [value] itself is the normalisation of the 3D type, done again at each
   use. Its rlimit is for the arithmetic of 3D's types, checked again in
   their normal form. *)
let value_nf =
  "#push-options \"--z3rlimit 50 --fuel 0 --ifuel 0\"\n\
   let value_nf : Type0 =\n\
  \  FStar.Tactics.synth_by_tactic (fun () ->\n\
  \    FStar.Tactics.exact\n\
  \      (FStar.Tactics.norm_term [delta_only [`%value]] (`value)))\n\
   #pop-options\n"

(* The bytes of the words before the first item of a size the bytes
   decide: every reading shorter than them is invalid. *)
let rec fixed_prefix = function
  | Word { size = T.Int n; _ } :: rest -> n + fixed_prefix rest
  | Const _ :: rest -> fixed_prefix rest
  | _ -> 0

(* [flat_is_3d], one query per side of the length of the fixed prefix, so
   that Z3 need not tell each short buffer from a long one in one query. *)
let pp_flat_is_3d ppf ~m items =
  let goal = "answer invalid valid (spec s) == flat invalid valid s" in
  let by = Fmt.str "by (WireGen.Tac.unfold_flat [\"%s\"])" m in
  (* A scan's value is a list of bytes, which Z3 takes apart with one more
     inversion. *)
  Fmt.pf ppf "@\n#push-options \"--z3rlimit 400 --fuel 1 --ifuel %d\"@\n"
    (if tests items then 2 else 1);
  Fmt.pf ppf "let flat_is_3d #r invalid valid s =@\n";
  (match fixed_prefix items with
  | 0 -> Fmt.pf ppf "  assert (%s)@\n    %s@\n" goal by
  | n ->
      Fmt.pf ppf
        "  if Seq.length s < %d then@\n\
        \    assert (Seq.length s < %d ==> %s)@\n\
        \      %s@\n\
        \  else@\n\
        \    assert (Seq.length s >= %d ==> %s)@\n\
        \      %s@\n"
        n n goal by n goal by);
  Fmt.pf ppf "#pop-options@\n"

let implementation ~codec ~m ~tag ~outputs items =
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(m ^ ".Flat")
        "the parser 3d.exe writes for its 3D projection, read field by field";
      Fmt.pf ppf
        "friend EverParse3d.Prelude@\n\
         friend %s@\n\
         @\n\
         open WireGen.Lib@\n\
         %a%amodule P = WireGen.OCaml@\n\
         module LP = LowParse.Spec.Base@\n\
         module EP = EverParse3d.Prelude@\n\
         module U32 = FStar.UInt32@\n\
         @\n\
         %s@\n\
         let spec (s:bytes) : GTot (option value) =@\n\
        \  match LP.parse (%s.parser____%s ()) s with@\n\
        \  | None -> None@\n\
        \  | Some (v, _) ->@\n\
        \    norm_spec %s@\n\
        \      (EverParse3d.Interpreter.as_type (%s.def'____%s ()));@\n\
        \    Some (coerce_eq () v)@\n\
         @\n\
         %s@\n"
        m open_ints items open_runtime items
        (combinators
        ^ (if reads is_bytes items then byte_values else "")
        ^ (if scans (( = ) All) items then all_bytes else "")
        ^ (if scans (( = ) Zeros) items then all_zeros else "")
        ^ (if scans (function Nul _ -> true | _ -> false) items then
             nul_terminated
           else "")
        ^ String.concat "" (List.map list_values (lists items))
        ^ String.concat "" (List.map nlist_all (checked_lists items)))
        m tag (value_steps ~m) m tag value_nf;
      pp_answer ppf ~outputs items;
      pp_flat_is_3d ppf ~m items)
    ()

let files ~codec ~outputs ?(sets = []) (st : T.struct_) =
  if st.params <> [] || Option.is_some st.where then
    fail_unsupported "the F* reading of a parameterised struct";
  if not (Names.is_identifier st.name) then
    fail_unsupported "the F* reading of the struct %S" st.name;
  let items = layout None st.fields in
  if not (scans_first items) then
    fail_unsupported
      "the F* reading of a scan past the start of its record, which the check \
       reads at an offset whose sign it leaves to its caller";
  if nested_optional ~inside:false items then
    fail_unsupported
      "the F* reading of an optional field inside another: F* ran past an hour \
       on the parser 3d.exe writes for one (an Ethernet frame of an IPv4 \
       packet of TCP or UDP)";
  let tag = Types.struct_tag_name st.name in
  [
    (codec ^ ".Flat.fsti", interface ~codec ~m:codec ~tag ~outputs ~sets items);
    (codec ^ ".Flat.fst", implementation ~codec ~m:codec ~tag ~outputs items);
  ]
