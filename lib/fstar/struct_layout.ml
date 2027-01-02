open Wire.Private
module T = Types

(* The items of a record as 3D lays it out, which [Flat] reads field by
   field, each with the 3D type it is a value of where it is one of its
   own. *)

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
  opt : (bool T.expr * int * string) option;
      (** Its scalar is an optional field's, of that many bytes of that 3D type,
          on the wire where the condition holds: 3D reads a list of none or one
          value of it. *)
  widths : (string * int) list;
      (** The width in bits of each scalar, by its name. *)
}

(* An item of a 3D struct, which names its field by the label the module
   gives it: a word or a byte array; a nested codec, a struct of its own; an
   optional codec, a casetype on its condition whose case holds the codec or
   the region it lies in; a region holding a codec; a presence, which 3D
   folds into the size of the bytes after it; a field that is never on the
   wire, a unit in 3D, whose value is a constant; a scan of the bytes from
   where it starts, which has no value a reading hands out; a list of [size]
   bytes of elements of [stride] bytes each, the words of [fields] at
   constant offsets, which each must pass the checks of. A 3D type is named
   as 3d.exe's F* names it, [_Opt_<name>] or [___Wire<name>]: a nested
   codec is the struct [node]; an optional one the casetype [node] on its
   presence and [formals], whose case applies the type [child] to
   [child_formals], the codec's struct or the struct of its region. *)
type item =
  | Word of elem
  | Scan of scan
  | Sub of { label : string; fields : T.field list; node : string }
  | Opt of {
      label : string;
      present : bool T.expr;
      body : body;
      node : string;
      formals : T.param list;
      child : string;
      child_formals : T.param list;
    }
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
  codec : string;  (** The 3D struct of its codec. *)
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

(* The name 3d.exe's F* gives the 3D type [name]: one 3D declares with a
   leading underscore keeps it, any other takes three. *)
let fstar_name name =
  if String.length name > 0 && name.[0] = '_' then name else "___" ^ name

(* The 3D struct of the codec [t], as 3d.exe's F* names it. *)
let rec codec_node : type a. a T.typ -> string = function
  | T.Codec { codec_struct; _ } ->
      fstar_name (Types.struct_tag_name codec_struct.name)
  | T.Map { inner; _ } -> codec_node inner
  | T.Where { inner; _ } -> codec_node inner
  | _ -> fail_unsupported "the F* reading of a region of other than a codec"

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
          Some { size; at_most; fields; where; codec = codec_node elem }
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
      opt = None;
      widths = [];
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
          opt = None;
          widths = [ (name, 8 * size) ];
        }
  | _ ->
      let (T.Pack_typ t) = t in
      fail_unsupported "the F* reading of the field %s, %s"
        (Option.value ~default:"_" f.field_name)
        (shape t)

(* The 3D type of the scalar of an optional field, which 3D reads as a
   list of none or one of it: an unsigned integer of up to 32 bits. *)
let opt_base : type a. a T.typ -> string option = function
  | T.Uint8 -> Some "UINT8"
  | T.Uint16 T.Big -> Some "UINT16BE"
  | T.Uint32 T.Big -> Some "UINT32BE"
  | T.Uint16 T.Little -> Some "UINT16"
  | T.Uint32 T.Little -> Some "UINT32"
  | _ -> None

(* The items of the optional field [name], labelled [label], whose inner
   field is [field], on the wire where [present] holds: a codec is a
   casetype on [present]; a byte string a size of none where it does not
   hold; an integer of no condition is 3D's list of none or one of it, its
   presence then its value, read where [present] holds. *)
let optional_items ~name ~label present (T.Field f as field) =
  let T.Pack_typ inner, wheres, typed = unwrap ~name f.field_typ in
  let refuse () =
    fail_unsupported "the F* reading of the optional field %s, %s" name
      (shape inner)
  in
  let opt body =
    let node = fstar_name ("_" ^ Types.optional_casetype_name f.field_typ) in
    let formals = Types.optional_casetype_formals f.field_typ in
    let child, child_formals =
      if Types.optional_region f.field_typ then
        ( fstar_name
            (Types.struct_tag_name (Types.optional_region_name f.field_typ)),
          Types.wrap_formals f.field_typ )
      else (codec_node f.field_typ, formals)
    in
    [ Opt { label; present; body; node; formals; child; child_formals } ]
  in
  match (inner, codec_fields inner, region inner) with
  | T.Codec { codec_fixed_size = Some _; _ }, _, _ ->
      fail_unsupported
        "the F* reading of an optional codec of a fixed size, which 3D reads \
         as a list"
  | _, Some fields, _ -> opt (Codec_body fields)
  | _, _, Some r ->
      (* The struct 3D declares for the region tests its conditions, then
         the bound of its size. *)
      let where =
        match (List.rev wheres, r.where) with
        | [], w -> w
        | c :: cs, w ->
            let c = List.fold_left (fun a b -> T.And (b, a)) c cs in
            Some (match w with None -> c | Some w -> T.And (c, w))
      in
      opt (Region_body { r with where })
  | (T.Byte_array { size } | T.Byte_slice { size }), _, _ ->
      [
        Flag { label; cond = present };
        bytes (T.If_then_else (present, size, T.Int 0));
      ]
  | _ -> (
      match (opt_base inner, wheres @ typed) with
      | Some base, [] -> (
          match
            word ~conds:[] ~typed:false field
              (Some (name, label))
              (T.Pack_typ inner)
          with
          | Word
              ({ size = T.Int k; float = None; sign = None; bools = []; _ } as e)
            ->
              [
                Flag { label; cond = present };
                Word
                  {
                    e with
                    size = T.If_then_else (present, T.Int k, T.Int 0);
                    opt = Some (present, k, base);
                  };
              ]
          | _ -> refuse ())
      | _ -> refuse ())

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
          Sub { label = label (); fields; node = codec_node t }
          :: items None rest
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
            optional_items ~name:(name ()) ~label:(label ()) present
              (T.Field { f with field_typ = inner })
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
          opt = None;
          widths =
            List.filter_map
              (fun (m, _, width, _) -> Option.map (fun (n, _) -> (n, width)) m)
              members;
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

(* The name of the output [l] under [path] relative to a 3D type the
   record holds a value of: its labels joined, which {!output_name}
   escapes once the path from the record is known. *)
let raw_name path l = String.concat "_" (path @ [ l ])

(* The outputs of [items] under [path], each with its value where the
   optional field they lie under is absent, [name] naming each. *)
let rec absent ?(name = output_name) path items =
  List.concat_map
    (function
      | Word e ->
          List.map
            (fun (n, l, _) ->
              (name path l, if List.mem n e.bools then "false" else "0"))
            e.scalars
      | Scan _ -> []
      | Flag { label; _ } -> [ (name (path @ [ label ]) "present", "false") ]
      | Const { label; value } -> [ (name path label, value) ]
      | Sub { label; fields; _ } ->
          absent ~name (path @ [ label ]) (layout None fields)
      | Region r -> absent ~name path (layout None r.fields)
      | Opt { label; body; _ } ->
          let path = path @ [ label ] in
          (name path "present", "false")
          :: absent ~name path (layout None (body_fields body))
      | Cases { label; arms; _ } ->
          List.concat_map (absent_arm ~name (path @ [ label ])) arms
      | Elems _ -> [])
    items

(* The outputs of the case [a] of a casetype under [path] where the tag
   selects another. *)
and absent_arm ?(name = output_name) path a =
  (name (path @ [ a.label ]) "present", "false")
  :: absent ~name path (layout None a.fields)
