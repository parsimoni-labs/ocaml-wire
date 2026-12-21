open Wire.Private
module T = Types

(* The record as 3D lays it out, read field by field, and the proof that the
   reading is the parser 3d.exe writes for the projection: [<M>.Flat], which
   depends on the schema alone. Moved from [Fstar_module], which goes with
   [Wire_ocaml.fstar]. *)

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
   scalars it holds, each as a name and the F* text of its value from the
   variable. A byte array has no variable. *)
type elem = {
  var : string option;
  size : int T.expr;
  conds : bool T.expr list;
  typed : bool;
      (** Its refinements are those of its 3D type, which 3D's value of the
          struct does not pair with the fields after it. *)
  scalars : (string * (string -> string)) list;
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
  opt : (bool T.expr * int * string) option;
      (** Its scalar is an optional field's, of that many bytes, on the wire
          where the condition holds: 3D reads a list of none or one value of
          that 3D type. *)
}

(* An item of a 3D struct: a word or a byte array; a nested codec, a struct
   of its own; an optional codec, a casetype on its condition whose case
   holds the codec or the region it lies in; a region holding a codec; a
   presence, which 3D folds into the size of the bytes after it; a field
   that is never on the wire, a unit in 3D, whose value is a constant; the
   bytes to the end of the window, which 3D reads as [all_bytes]. *)
type item =
  | Word of elem
  | Rest
  | Sub of { name : string; fields : T.field list }
  | Opt of { name : string; present : bool T.expr; body : body }
  | Region of region
  | Flag of { name : string; cond : bool T.expr }
  | Const of { name : string; value : string }

and body = Codec_body of T.field list | Region_body of region

and region = {
  size : int T.expr;
  at_most : bool;
  fields : T.field list;
  where : bool T.expr option;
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
      opt = None;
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

(* The 3D type of the scalar of an optional field, which 3D reads as a
   list of none or one of it: an integer of up to 32 bits. *)
let list_base : type a. a T.typ -> string option = function
  | T.Uint8 | T.Int8 -> Some "UINT8"
  | T.Uint16 T.Big | T.Int16 T.Big -> Some "UINT16BE"
  | T.Uint32 T.Big | T.Int32 T.Big -> Some "UINT32BE"
  | T.Uint16 T.Little | T.Int16 T.Little -> Some "UINT16"
  | T.Uint32 T.Little | T.Int32 T.Little -> Some "UINT32"
  | _ -> None

(* The items of the struct's [fields]: consecutive bitfields of one base
   and bit order that fit its word share one, the first declared at the most
   significant bits for [Msb_first]. *)
let rec layout group fields =
  match (fields, group) with
  | [], None -> []
  | [], Some _ -> close group []
  | (T.Field f :: rest as fields), _ -> (
      let typ, wheres, typed = unwrap ?name:f.field_name f.field_typ in
      let field = wheres @ Option.to_list f.constraint_ in
      let conds = field @ typed in
      let named = Option.map ident f.field_name in
      let name () =
        match f.field_name with
        | Some n -> n
        | None -> fail_unsupported "the F* reading of an anonymous field"
      in
      match typ with
      | T.Pack_typ (T.Bits { width; base; bit_order }) -> (
          let total = 8 * base_bytes base in
          match group with
          | Some (b, o, used, members, gconds)
            when T.equal_bitfield_base b base
                 && T.equal_bit_order o bit_order
                 && used + width <= total ->
              let member = (f.field_name, used, width, is_bit f.field_typ) in
              layout
                (Some (b, o, used + width, member :: members, gconds @ conds))
                rest
          | Some _ -> close group fields
          | None ->
              layout
                (Some
                   ( base,
                     bit_order,
                     width,
                     [ (f.field_name, 0, width, is_bit f.field_typ) ],
                     conds ))
                rest)
      | _ when Option.is_some group -> close group fields
      | _ when conds <> [] && Option.is_none (scalar typ) ->
          fail_unsupported "the F* reading of a refined composite field"
      | T.Pack_typ (T.Byte_array { size } | T.Byte_slice { size }) ->
          bytes size :: layout None rest
      | T.Pack_typ T.All_bytes -> Rest :: layout None rest
      | T.Pack_typ (T.Codec _ as t) ->
          let fields = Option.get (codec_fields t) in
          Sub { name = name (); fields } :: layout None rest
      | T.Pack_typ (T.Single_elem _ as t) ->
          Region (Option.get (region t)) :: layout None rest
      | T.Pack_typ (T.Optional { present; inner }) ->
          let items =
            optional_items ~name:(name ()) present
              (T.Field { f with field_typ = inner })
          in
          items @ layout None rest
      | T.Pack_typ (T.Optional_or { present; inner; default }) ->
          let name = name () in
          optional_or ~name present
            (T.Field { f with field_typ = inner })
            (default_text inner default)
          :: layout None rest
      | t -> (
          match (scalar t, named, f.field_name) with
          | Some (size, carrier, load, sign), Some var, Some name ->
              Word
                {
                  var = Some var;
                  size = T.Int size;
                  conds;
                  typed = field = [];
                  scalars = [ (name, fun v -> v) ];
                  carrier;
                  load;
                  sign;
                  bools = (if is_bit f.field_typ then [ name ] else []);
                  float = float_name t;
                  chosen = None;
                  opt = None;
                }
              :: layout None rest
          | _ ->
              let (T.Pack_typ t) = t in
              fail_unsupported "the F* reading of the field %s, %s"
                (Option.value ~default:"_" f.field_name)
                (shape t)))

(* An optional field whose inner field is [field]: a codec is a casetype on
   [present] and a byte string a size of none where it does not hold; an
   integer is 3D's list of none or one of it, its presence then its value,
   read where [present] holds. *)
and optional_items ~name present (T.Field f as field) =
  let T.Pack_typ inner, _, _ = unwrap f.field_typ in
  match (inner, codec_fields inner, region inner) with
  | T.Codec { codec_fixed_size = Some _; _ }, _, _ ->
      fail_unsupported
        "the F* reading of an optional codec of a fixed size, which 3D reads \
         as a list"
  | _, Some fields, _ -> [ Opt { name; present; body = Codec_body fields } ]
  | _, _, Some r -> [ Opt { name; present; body = Region_body r } ]
  | (T.Byte_array { size } | T.Byte_slice { size }), _, _ ->
      [
        Flag { name; cond = present };
        bytes (T.If_then_else (present, size, T.Int 0));
      ]
  | _ -> (
      match (list_base inner, layout None [ field ]) with
      | ( Some base,
          [
            Word
              ({
                 size = T.Int k;
                 conds = [];
                 scalars = [ (n, _) ];
                 float = None;
                 _;
               } as e);
          ] )
        when n = name ->
          [
            Flag { name; cond = present };
            Word
              {
                e with
                size = T.If_then_else (present, T.Int k, T.Int 0);
                opt = Some (present, k, base);
              };
          ]
      | _ ->
          fail_unsupported "the F* reading of the optional field %s, %s" name
            (shape inner))

(* An optional field of a default whose inner field is [field]: its bytes
   are on the wire whatever [present] says, as 3D reads them, but where
   [present] is [false], which 3D reads as a unit. *)
and optional_or ~name present field value =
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
  | T.Bool false -> Const { name; value }
  | _ -> (
      let chosen =
        match present with T.Bool true -> None | _ -> Some (present, value)
      in
      match layout None [ field ] with
      | [ Word ({ scalars = [ (n, _) ]; _ } as e) ] when n = name ->
          Word { e with chosen }
      | _ ->
          fail_unsupported "the F* reading of the field %s, an optional field"
            name)

and close group rest =
  match group with
  | None -> layout None rest
  | Some (base, order, _, members, conds) ->
      let total = 8 * base_bytes base in
      let first = List.find_map (fun (n, _, _, _) -> n) (List.rev members) in
      let var = "b" ^ ident (Option.value ~default:"word" first) in
      let scalars =
        List.filter_map
          (fun (name, used, width, _) ->
            let lo =
              match order with
              | T.Msb_first -> total - used - width
              | T.Lsb_first -> used
            in
            Option.map
              (fun n -> (n, fun v -> Fmt.str "(P.bits %s %d %d)" v lo width))
              name)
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
            List.filter_map (fun (n, _, _, b) -> if b then n else None) members;
          float = None;
          chosen = None;
          opt = None;
        }
      :: layout None rest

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
  | T.Land64 (a, T.Int64 m) when Option.is_some (mask64 m) ->
      Fmt.str "(%s %% %s)" (p a) (Option.get (mask64 m))
  | T.Lsr (a, T.Int k) when k >= 0 && k < 64 -> Fmt.str "(%s / pow2 %d)" (p a) k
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

(* The name of an output under [path], as the module names its accessor:
   one that would name a value of the module takes a suffix. *)
let output_name path name =
  Names.escape
    (Wire_gen.Parts.own_names @ Wire_gen.Records.root_names)
    (String.concat "_" (path @ [ label name ]))

let body_fields = function
  | Codec_body fields -> fields
  | Region_body r -> r.fields

(* The outputs of [items] under [path], each with its value where the
   optional field they lie under is absent. *)
let rec absent path items =
  List.concat_map
    (function
      | Word e -> List.map (fun (n, _) -> (output_name path n, "0")) e.scalars
      | Rest -> []
      | Flag { name; _ } ->
          [ (output_name (path @ [ label name ]) "present", "false") ]
      | Const { name; value } -> [ (output_name path name, value) ]
      | Sub { name; fields } ->
          absent (path @ [ label name ]) (layout None fields)
      | Region r -> absent path (layout None r.fields)
      | Opt { name; body; _ } ->
          let path = path @ [ label name ] in
          (output_name path "present", "false")
          :: absent path (layout None (body_fields body)))
    items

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
}

(* The output of the scalar [n] of [e] whose unsigned value is [x]. *)
let signed e n x =
  if List.mem n e.bools then Fmt.str "(%s <> 0)" x
  else
    match (e.float, e.sign) with
    | Some f, _ -> Fmt.str "(P.%s_of_bits %s)" f x
    | None, None -> x
    | None, Some w -> Fmt.str "(P.signed %s %d)" x w

(* The outputs of a word read as [v], each with its unsigned value, which
   a constraint reads, and its output: each one a writer sets is the value
   it wrote. *)
let scalars r ~path e v =
  List.map
    (fun (n, f) ->
      match (List.assoc_opt (output_name path n) r.set, e.sign) with
      | Some x, _ when List.mem n e.bools ->
          (n, Fmt.str "(if %s then 1 else 0)" x, x)
      | Some x, _ when Option.is_some e.float ->
          (n, Fmt.str "(P.%s_bits %s)" (Option.get e.float) x, x)
      | Some x, None -> (n, x, x)
      | Some x, Some w -> (n, Fmt.str "(%s %% %d)" x (1 lsl w), x)
      | None, _ -> (n, f v, signed e n (f v)))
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
      Fmt.pf r.ppf "let %s = %s + %s in@\n" p (pos_text pos) (fexpr lookup size);
      Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" p
        (pos_text pos) lim p;
      (Some p, 0)

(* The values of the word [e] at [pos], in the scope [env] and the
   outputs [outs]. *)
let read_word r ~path ~lookup ~env e pos outs =
  let value v text =
    let v = r.fresh v in
    Fmt.pf r.ppf "let %s = %s in@\n" v text;
    let values = scalars r ~path e v in
    ( List.map (fun (n, x, _) -> (n, x)) values @ env,
      outs
      @ List.map
          (fun (n, _, y) -> (output_name path n, choose lookup e y))
          values )
  in
  match (e.var, e.size, e.opt) with
  | Some v, T.Int n, _ -> value v (Fmt.str "%s s %s %d" e.load (pos_text pos) n)
  | Some v, _, Some (c, n, _) ->
      value v
        (Fmt.str "(if %s then %s s %s %d else 0)" (fexpr lookup c) e.load
           (pos_text pos) n)
  | _ -> (env, outs)

let rec read r ~path ~env ~lim items pos outs k =
  let lookup n =
    match List.assoc_opt n env with
    | Some v -> v
    | None -> fail_unsupported "the F* reading of %s" n
  in
  match items with
  | [] -> k pos outs
  | Word e :: rest ->
      let next = bounds r ~lookup ~lim e pos in
      let env, outs = read_word r ~path ~lookup ~env e pos outs in
      let lookup n =
        match List.assoc_opt n env with
        | Some v -> v
        | None -> fail_unsupported "the F* reading of %s" n
      in
      if e.conds <> [] then
        Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
          (String.concat " && " (List.map (fexpr lookup) e.conds));
      read r ~path ~env ~lim rest next outs k
  | Rest :: rest -> read r ~path ~env ~lim rest (Some lim, 0) outs k
  | Flag { name; cond } :: rest ->
      let outs =
        outs
        @ [ (output_name (path @ [ label name ]) "present", fexpr lookup cond) ]
      in
      read r ~path ~env ~lim rest pos outs k
  | Const { name; value } :: rest ->
      read r ~path ~env ~lim rest pos
        (outs @ [ (output_name path name, value) ])
        k
  | Sub { name; fields } :: rest ->
      read r
        ~path:(path @ [ label name ])
        ~env:[] ~lim (layout None fields) pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Region g :: rest ->
      read_region r ~path ~env ~lim g pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Opt { name; present; body } :: rest ->
      let inner = path @ [ label name ] in
      let after pos outs = read r ~path ~env ~lim rest pos outs k in
      Fmt.pf r.ppf "if %s then (@\n" (fexpr lookup present);
      let outs' = outs @ [ (output_name inner "present", "true") ] in
      (match body with
      | Codec_body fields ->
          read r ~path:inner ~env:[] ~lim (layout None fields) pos outs' after
      | Region_body g -> read_region r ~path:inner ~env ~lim g pos outs' after);
      Fmt.pf r.ppf ") else (@\n";
      after pos (outs @ absent path [ Opt { name; present; body } ]);
      Fmt.pf r.ppf ")@\n"

(* A region of [g.size] bytes at [pos], its codec read in a window that
   ends where the region does, the walk going on after it. *)
and read_region r ~path ~env ~lim g pos outs k =
  let lookup n =
    match List.assoc_opt n env with
    | Some v -> v
    | None -> fail_unsupported "the F* reading of %s" n
  in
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

let names_read items =
  List.concat_map
    (function
      | Word e -> refs e.size @ List.concat_map refs e.conds
      | Flag { cond; _ } -> refs cond
      | Rest -> []
      | Opt { present; body = Region_body g; _ } ->
          refs present @ refs g.size @ Option.fold ~none:[] ~some:refs g.where
      | Opt { present; _ } -> refs present
      | Region g -> refs g.size @ Option.fold ~none:[] ~some:refs g.where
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
              || List.exists (fun (n, _) -> List.mem n later) e.scalars
          | _ -> false
        in
        if read then Fmt.str "(| %s, %s |)" x (go rest)
        else Fmt.str "(%s, %s)" x (go rest)
  in
  (go (List.combine items vars), List.combine items vars)

(* Each output of [items], read from the struct value [x], as an
   expression that destructures [x]. *)
let rec answers fresh ~path x items =
  let pat, comps = pattern fresh items in
  let under e = Fmt.str "(let %s = %s in %s)" pat x e in
  let env = ref [] in
  let lookup n =
    match List.assoc_opt n !env with
    | Some v -> v
    | None -> fail_unsupported "the F* reading of %s" n
  in
  let comp i = List.assq i comps in
  List.concat_map
    (fun i ->
      match i with
      | Word { var = None; _ } | Rest -> []
      | Word e ->
          let read (n, f) =
            let under c = under (f c) in
            match e.opt with
            | None -> (n, Fmt.kstr under "(%s %s)" e.carrier (comp i))
            | Some _ ->
                let x = fresh "x" in
                ( n,
                  Fmt.kstr under "(match %s with | [%s] -> %s %s | _ -> 0)"
                    (comp i) x e.carrier x )
          in
          let values = List.map read e.scalars in
          env := values @ !env;
          List.map
            (fun (n, v) -> (output_name path n, choose lookup e (signed e n v)))
            values
      | Flag { name; cond } ->
          [ (output_name (path @ [ label name ]) "present", fexpr lookup cond) ]
      | Const { name; value } -> [ (output_name path name, value) ]
      | Sub { name; fields } ->
          List.map
            (fun (n, v) -> (n, under v))
            (answers fresh
               ~path:(path @ [ label name ])
               (comp i) (layout None fields))
      | Region g ->
          let v = fresh "v" in
          List.map
            (fun (n, e) ->
              (n, Fmt.kstr under "(let (%s, _) = %s in %s)" v (comp i) e))
            (answers fresh ~path v (layout None g.fields))
      | Opt { name; body; _ } ->
          optional fresh ~path ~under ~name ~body ~absent:(absent path [ i ])
            (comp i))
    items

(* The outputs of an optional field whose casetype value is [c]: present
   in its second case, whose value holds the codec or its region. *)
and optional fresh ~path ~under ~name ~body ~absent c =
  let inner = path @ [ label name ] in
  let b = fresh "b" in
  let v, fields, wrap =
    match body with
    | Codec_body fields -> (b, fields, Fun.id)
    | Region_body g ->
        let v = fresh "v" in
        let pat =
          if Option.is_some g.where then Fmt.str "(| _, (%s, _) |)" v
          else Fmt.str "(%s, _)" v
        in
        (v, g.fields, fun e -> Fmt.str "(let %s = %s in %s)" pat b e)
  in
  let case default e =
    Fmt.kstr under "(WireGen.Lib3d.ite_case %s (fun _ -> %s) (fun _ %s -> %s))"
      c default b (wrap e)
  in
  (output_name inner "present", case "false" "true")
  :: List.map
       (fun (n, e) -> (n, case (List.assoc n absent) e))
       (answers fresh ~path:inner v (layout None fields))

(* {3 The modules' text} *)

(* The valid arguments: each output, by its name. *)
(* An optional output [p_x] is [Some] of [x] read where the optional
   field [p] is present, [None] where it is absent; that of an optional
   scalar [x], where [x] itself is. *)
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

(* The name of the reading of a record a writer set [names] of. *)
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
          List.map (fun (n, _) -> output_name path n) e.scalars
      | Word _ | Flag _ | Const _ | Rest -> []
      | Sub { name; fields } ->
          wide_outputs (path @ [ label name ]) (layout None fields)
      | Region r -> wide_outputs path (layout None r.fields)
      | Opt { name; body; _ } ->
          wide_outputs (path @ [ label name ]) (layout None (body_fields body)))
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
  let r = { ppf = Format.formatter_of_buffer b; fresh = fresh (); set = xs } in
  read r ~path:[] ~env:[] ~lim:"len" items (None, 0) [] (fun _ outs ->
      Fmt.pf r.ppf "valid %s@\n"
        (match arguments outputs outs with
        | [] -> "()"
        | args -> String.concat " " args));
  Format.pp_print_flush r.ppf ();
  List.iter
    (fun line -> if line <> "" then Fmt.pf ppf "  %s@\n" line)
    (String.split_on_char '\n' (Buffer.contents b))

let pp_answer ppf ~outputs items =
  let outs = answers (fresh ()) ~path:[] "v" items in
  Fmt.pf ppf
    "let answer #r invalid valid o =@\n\
    \  match o with@\n\
    \  | None -> invalid ()@\n\
    \  | Some v ->@\n\
    \    valid %s@\n"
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
      | Flag _ | Const _ | Rest -> false
      | Sub { fields; _ } | Region { fields; _ } -> reads p (layout None fields)
      | Opt { body; _ } -> reads p (layout None (body_fields body)))
    items

(* Whether [items] read a little-endian, a 64-bit or a byte array word,
   whose rules are in WireGen.Ints: a reading loads that module only where
   it needs it. *)
let ints = reads (fun e -> e.load = "le" || is_wide e || is_bytes e)
let open_ints ppf items = if ints items then Fmt.pf ppf "open WireGen.Ints@\n"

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
  let region (g : region) =
    of_leaves (leaves g.size @ Option.fold ~none:[] ~some:leaves g.where)
    @ masks (layout None g.fields)
  in
  List.concat_map
    (function
      | Word e -> of_leaves (leaves e.size @ List.concat_map leaves e.conds)
      | Flag { cond; _ } -> of_leaves (leaves cond)
      | Const _ | Rest -> []
      | Sub { fields; _ } -> masks (layout None fields)
      | Region g -> region g
      | Opt { present; body = Codec_body fields; _ } ->
          of_leaves (leaves present) @ masks (layout None fields)
      | Opt { present; body = Region_body g; _ } ->
          of_leaves (leaves present) @ region g)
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
      Fmt.pf ppf "open WireGen.Lib@\n%a" open_ints items;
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

(* Whether [items] take the bytes to the end of a window. *)
let rec rests items =
  List.exists
    (function
      | Rest -> true
      | Word _ | Flag _ | Const _ -> false
      | Sub { fields; _ } | Region { fields; _ } -> rests (layout None fields)
      | Opt { body; _ } -> rests (layout None (body_fields body)))
    items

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

(* The bytes of the words before the first item of a size the bytes
   decide: every reading shorter than them is invalid. *)
let rec fixed_prefix = function
  | Word { size = T.Int n; _ } :: rest -> n + fixed_prefix rest
  | Const _ :: rest -> fixed_prefix rest
  | _ -> 0

(* The optional scalars of [items], by their 3D type and width. *)
let rec opts items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Word { opt = Some (_, k, base); _ } -> [ (base, k) ]
         | Word _ | Flag _ | Const _ | Rest -> []
         | Sub { fields; _ } | Region { fields; _ } -> opts (layout None fields)
         | Opt { body; _ } -> opts (layout None (body_fields body)))
       items)

(* 3D's list of the optional scalar of the 3D type [base], of [k] bytes,
   at the three forms a reading meets: none in no byte, else the value of
   its [k] bytes. *)
let opt_values (base, k) =
  let lowparse, value, load =
    match base with
    | "UINT8" -> ("LowParse.Spec.Int.parse_u8", "FStar.UInt8", "be")
    | "UINT16BE" -> ("LowParse.Spec.Int.parse_u16", "FStar.UInt16", "be")
    | "UINT32BE" -> ("LowParse.Spec.Int.parse_u32", "FStar.UInt32", "be")
    | "UINT16" -> ("LowParse.Spec.BoundedInt.parse_u16_le", "FStar.UInt16", "le")
    | "UINT32" -> ("LowParse.Spec.BoundedInt.parse_u32_le", "FStar.UInt32", "le")
    | b -> fail_unsupported "the F* reading of an optional %s" b
  in
  let nlist p = Fmt.str "EP.parse_nlist n c #_ #EP.kind____%s %s" base p in
  let own = nlist ("EP.parse____" ^ base) in
  Fmt.str
    "\n\
     let nlist_one_%s (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
     (s:LP.bytes)\n\
    \  : Lemma (let r = LP.parse (%s) s in\n\
    \           (U32.v n == 0 ==> r == Some ([], 0)) /\\\n\
    \           (U32.v n == %d ==>\n\
    \              r == (if Seq.length s >= %d then Some ([%s.uint_to_t (%s s \
     0 %d)], %d) else None)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat ((%s <: LP.bare_parser (EP.nlist n %s.t)) \
     s)]]]\n\
    \  = if U32.v n = 0 then fldata_list_none EP.parse____%s s\n\
    \    else if U32.v n = %d then fldata_list_one EP.parse____%s %d s\n"
    (String.lowercase_ascii base)
    own k k value load k k own (nlist lowparse) (nlist lowparse) value base k
    base k

(* [flat_is_3d], one query per side of the length of the fixed prefix: Z3
   then needs not tell each short buffer from a long one in one query,
   which costs IPv4 460 s of CPU in one query and 134 s in two. *)
let pp_flat_is_3d ppf ~m items =
  let goal = "answer invalid valid (spec s) == flat invalid valid s" in
  let by = Fmt.str "by (WireGen.Tac.unfold_flat [\"%s\"])" m in
  Fmt.pf ppf "@\n#push-options \"--z3rlimit 400 --fuel 1 --ifuel 1\"@\n";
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
         %amodule P = WireGen.OCaml@\n\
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
         @\n"
        m open_ints items
        (combinators
        ^ (if reads is_bytes items then byte_values else "")
        ^ (if rests items then all_bytes else "")
        ^ String.concat "" (List.map opt_values (opts items)))
        m tag (value_steps ~m) m tag;
      pp_answer ppf ~outputs items;
      pp_flat_is_3d ppf ~m items)
    ()

let files ~codec ~outputs ?(sets = []) (st : T.struct_) =
  if st.params <> [] || Option.is_some st.where then
    fail_unsupported "the F* reading of a parameterised struct";
  if not (Names.is_identifier st.name) then
    fail_unsupported "the F* reading of the struct %S" st.name;
  let items = layout None st.fields in
  let tag = Types.struct_tag_name st.name in
  [
    (codec ^ ".Flat.fsti", interface ~codec ~m:codec ~tag ~outputs ~sets items);
    (codec ^ ".Flat.fst", implementation ~codec ~m:codec ~tag ~outputs items);
  ]
