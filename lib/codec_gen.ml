(* What generated modules check of the codec they come from: its digest,
   its field readers and maps, and the scans and frames of its folds. *)

open Codec

let to_struct = to_struct

(* An [int] as a type the proof says is [int]. *)
let[@inline] cast : type a. (a, int) Type.eq -> int -> a = fun Type.Equal v -> v
let uint8 x = cast UInt8.int_eq x
let uint16 x = cast UInt16.int_eq x
let int8 x = cast SInt8.int_eq x
let int16 x = cast SInt16.int_eq x

(* A description of a codec that changes whenever anything the generated code
   relies on changes: each integer's width, sign and byte order, each
   bitfield's width, base word and bit order, each enum's cases, and every
   refinement, size and expression in full. A [map]'s functions cannot be
   compared, so the generated code checks each map by identity when it loads.
   [version] names the format and what the generator assumes beyond it, such
   as how bitfields pack and in which order checks run: bump it when either
   changes. *)
let version = "wire-ocaml-1"
let endian = function Types.Little -> "le" | Types.Big -> "be"

let base = function
  | Types.U8 -> "8"
  | Types.U16 e -> "16" ^ endian e
  | Types.U32 e -> "32" ^ endian e

let order = function Types.Msb_first -> "msb" | Types.Lsb_first -> "lsb"

let cast = function
  | `U8 -> "u8"
  | `U16 -> "u16"
  | `U32 -> "u32"
  | `U64 -> "u64"

let pp_quoted = Fmt.(option ~none:(any "-") (fmt "%S"))

let rec describe_expr : type a. a Types.expr Fmt.t =
 fun ppf e ->
  let op1 tag a = Fmt.pf ppf "%s(%a)" tag describe_expr a in
  let op2 : type x y. string -> x Types.expr -> y Types.expr -> unit =
   fun tag a b -> Fmt.pf ppf "%s(%a,%a)" tag describe_expr a describe_expr b
  in
  match e with
  | Types.Int n -> Fmt.pf ppf "%d" n
  | Types.Int64 n -> Fmt.pf ppf "%LdL" n
  | Types.Bool b -> Fmt.bool ppf b
  | Types.Ref (Types.I, n) -> Fmt.pf ppf "ref(%S)" n
  | Types.Ref (Types.I64, n) -> Fmt.pf ppf "ref64(%S)" n
  | Types.Param_ref p -> Fmt.pf ppf "param(%S)" p.name
  | Types.Sizeof t -> Fmt.pf ppf "sizeof(%a)" describe t
  | Types.Sizeof_this -> Fmt.string ppf "sizeof_this"
  | Types.Field_pos -> Fmt.string ppf "field_pos"
  | Types.Add (a, b) -> op2 "add" a b
  | Types.Sub (a, b) -> op2 "sub" a b
  | Types.Mul (a, b) -> op2 "mul" a b
  | Types.Div (a, b) -> op2 "div" a b
  | Types.Mod (a, b) -> op2 "mod" a b
  | Types.Land (a, b) -> op2 "land" a b
  | Types.Lor (a, b) -> op2 "lor" a b
  | Types.Lxor (a, b) -> op2 "lxor" a b
  | Types.Lnot a -> op1 "lnot" a
  | Types.Lsl (a, b) -> op2 "lsl" a b
  | Types.Lsr (a, b) -> op2 "lsr" a b
  | Types.Land64 (a, b) -> op2 "land64" a b
  | Types.Lsr64 (a, b) -> op2 "lsr64" a b
  | Types.Eq (a, b) -> op2 "eq" a b
  | Types.Ne (a, b) -> op2 "ne" a b
  | Types.Lt (a, b) -> op2 "lt" a b
  | Types.Le (a, b) -> op2 "le" a b
  | Types.Gt (a, b) -> op2 "gt" a b
  | Types.Ge (a, b) -> op2 "ge" a b
  | Types.And (a, b) -> op2 "and" a b
  | Types.Or (a, b) -> op2 "or" a b
  | Types.Not a -> op1 "not" a
  | Types.Cast (c, a) -> op1 ("cast_" ^ cast c) a
  | Types.If_then_else (c, a, b) ->
      Fmt.pf ppf "if(%a,%a,%a)" describe_expr c describe_expr a describe_expr b
  | Types.Previous (first, a) ->
      Fmt.pf ppf "previous(%a,%a)" describe_expr first describe_expr a
  | Types.Accumulator _ -> Fmt.string ppf "acc"

(* The types the generator specialises, spelled out; any other is refused
   before its code is written, so its tag alone is enough. *)
and describe : type a. a Types.typ Fmt.t =
 fun ppf t ->
  let expr = describe_expr in
  match t with
  | Types.Uint8 -> Fmt.string ppf "u8"
  | Types.Int8 -> Fmt.string ppf "i8"
  | Types.Uint16 e -> Fmt.pf ppf "u16%s" (endian e)
  | Types.Int16 e -> Fmt.pf ppf "i16%s" (endian e)
  | Types.Uint32 e -> Fmt.pf ppf "u32%s" (endian e)
  | Types.Int32 e -> Fmt.pf ppf "i32%s" (endian e)
  | Types.Uint64 e -> Fmt.pf ppf "u64%s" (endian e)
  | Types.Int64 e -> Fmt.pf ppf "i64%s" (endian e)
  | Types.Float32 e -> Fmt.pf ppf "f32%s" (endian e)
  | Types.Float64 e -> Fmt.pf ppf "f64%s" (endian e)
  | Types.Uint_var { size; endian = e } ->
      Fmt.pf ppf "uvar%s(%a)" (endian e) expr size
  | Types.Bits { width; base = w; bit_order } ->
      Fmt.pf ppf "bits(%d,%s,%s)" width (base w) (order bit_order)
  | Types.Where { cond; inner } ->
      Fmt.pf ppf "where(%a,%a)" expr cond describe inner
  | Types.Byte_array { size } -> Fmt.pf ppf "bytes(%a)" expr size
  | Types.Byte_slice { size } -> Fmt.pf ppf "slice(%a)" expr size
  | Types.Byte_array_where { size; elt_var; cond; _ } ->
      Fmt.pf ppf "bytes_where(%a,%S,%a)" expr size elt_var expr cond
  | Types.Enum { name; cases; base = inner; closed } ->
      Fmt.pf ppf "enum(%S,%b,[%a],%a)" name closed
        Fmt.(list ~sep:(any ";") (pair ~sep:(any "=") (fmt "%S") int))
        cases describe inner
  | Types.Map { inner; index_bound; _ } ->
      Fmt.pf ppf "map(%a,%a)"
        Fmt.(option ~none:(any "-") int)
        index_bound describe inner
  | Types.Optional { present; inner } ->
      Fmt.pf ppf "optional(%a,%a)" expr present describe inner
  | Types.Codec { codec_name; codec_struct; _ } ->
      Fmt.pf ppf "codec(%S,%a)" codec_name describe_struct codec_struct
  | _ -> Fmt.string ppf "other"

and describe_struct ppf (s : Types.struct_) =
  Fmt.pf ppf "struct(%S,%d,%a)" s.name (List.length s.params)
    Fmt.(option ~none:(any "-") describe_expr)
    s.where;
  List.iter
    (fun (Types.Field f) ->
      Fmt.pf ppf "[%a:%a:%a:%b]" pp_quoted f.field_name describe f.field_typ
        Fmt.(option ~none:(any "-") describe_expr)
        f.constraint_ (Option.is_some f.action))
    s.fields

let digest t =
  Digest.to_hex
    (Fmt.kstr Digest.string "%s:%a" version describe_struct (to_struct t))

let check t d =
  if not (String.equal (digest t) d) then
    Fmt.invalid_arg
      "Wire: the generated code for %s is out of date with its codec; generate \
       it again"
      (Codec.name t)

type 'b field_k = {
  k : 'a. 'a Types.typ -> (bytes -> int -> ('a, Error.t) result) -> 'b;
}

(* The reader [Codec.get] makes for a field, found by its name. *)
let with_field_reader t name { k } =
  List.find_map
    (fun (Types.Field f) ->
      if f.field_name <> Some name then None
      else
        let typ = f.field_typ in
        Option.map (fun field -> k typ (get t field)) (named_field t name typ))
    (to_struct t).fields

(* A map's functions, typed through its inner type: the wire value is read
   as an [int] (or an [int32] for a 32-bit field), and [dec] decodes it as
   the codec does, the index bound of a lookup checked and a failure placed at
   [at]. *)
type ('w, 'a) map = {
  dec : at:int -> 'w -> 'a;
  get : at:int -> field:string -> 'w -> ('a, Error.t) result;
  enc : 'a -> 'w;
}

let map_get decode ~at ~field x =
  match decode ~at x with
  | a -> Ok a
  | exception exn when Types.is_parse_error exn ->
      let e = Types.parse_error_of exn in
      Error (Errors.within field e)

type 'w view = { of_raw : int -> 'w; to_raw : 'w -> int }
type 'w view32 = { of_raw32 : int32 -> 'w; to_raw32 : 'w -> int32 }

let rec int_view : type w. w Types.typ -> w view option = function
  | Types.Uint8 -> Some { of_raw = uint8; to_raw = UInt8.to_int }
  | Types.Int8 -> Some { of_raw = int8; to_raw = SInt8.to_int }
  | Types.Uint16 _ -> Some { of_raw = uint16; to_raw = UInt16.to_int }
  | Types.Int16 _ -> Some { of_raw = int16; to_raw = SInt16.to_int }
  | Types.Bits _ -> Some { of_raw = Fun.id; to_raw = Fun.id }
  | Types.Where { inner; _ } -> int_view inner
  | Types.Enum { base; _ } -> int_view base
  | _ -> None

let rec int32_view : type w. w Types.typ -> w view32 option = function
  | Types.Uint32 _ ->
      Some { of_raw32 = UInt32.of_int32; to_raw32 = UInt32.to_int32 }
  | Types.Int32 _ ->
      Some { of_raw32 = SInt32.of_int32; to_raw32 = SInt32.to_int32 }
  | Types.Where { inner; _ } -> int32_view inner
  | Types.Enum { base; _ } -> int32_view base
  | _ -> None

let not_a_map () = invalid_arg "Wire: not a map over an integer"

let map_int : type a. a Types.typ -> (int, a) map = function
  | Types.Map { inner; decode; encode; index_bound; _ } -> (
      match int_view inner with
      | Some v ->
          let decode = Types.map_decode ~index_bound decode in
          let dec ~at x = decode ~at (v.of_raw x) in
          { dec; get = map_get dec; enc = (fun a -> v.to_raw (encode a)) }
      | None -> not_a_map ())
  | _ -> not_a_map ()

let map_int32 : type a. a Types.typ -> (int32, a) map = function
  | Types.Map { inner; decode; encode; index_bound; _ } -> (
      match int32_view inner with
      | Some v ->
          let decode = Types.map_decode ~index_bound decode in
          let dec ~at x = decode ~at (v.of_raw32 x) in
          { dec; get = map_get dec; enc = (fun a -> v.to_raw32 (encode a)) }
      | None -> not_a_map ())
  | _ -> not_a_map ()

let map_id : type a. a Types.typ -> int option = function
  | Types.Map { map_id; _ } -> Some map_id
  | _ -> None

let check_map t name typ =
  let holds =
    List.exists
      (fun (Types.Field f) ->
        f.field_name = Some name
        && Option.is_some (map_id typ)
        && map_id f.field_typ = map_id typ)
      (to_struct t).fields
  in
  if not holds then
    Fmt.invalid_arg
      "Wire: the generated code for %s names a map its field %s no longer has; \
       generate it again"
      (Codec.name t) name

let paths (type k r) (c : r t) (fields : (_, k, r) Defs.t) =
  let rec go : type f. (f, k, r) Defs.t -> string list list = function
    | [] -> []
    | d :: rest ->
        ignore (View.field c d : (_, r) rfield);
        def_path d :: go rest
  in
  go fields

let scan c =
  let s = to_struct c in
  ignore (Scan_outputs.names s : (string * bool) list);
  fun buf off len ->
    if off < 0 || len < 0 || len > Bytes.length buf - off then None
    else
      let frame = Bytes.sub buf off len in
      match validate c frame 0 with
      | Ok () -> Some (Scan_outputs.values (Scan_outputs.read s frame 0))
      | Error _ -> None

let frames ~name buf off len ~stride ~init f =
  if stride <= 0 || off < 0 || len < 0 || len > Bytes.length buf - off then
    invalid_arg (name ^ ": invalid frame bounds or stride");
  let rec go acc i =
    if i = len / stride then acc
    else go (f acc (off + (i * stride)) stride) (i + 1)
  in
  go init 0

let index ~name ~offs ~lens ~init f =
  if Array.length offs <> Array.length lens then
    invalid_arg (name ^ ": offs and lens differ in length");
  let rec go acc i =
    if i = Array.length offs then acc else go (f acc offs.(i) lens.(i)) (i + 1)
  in
  go init 0
