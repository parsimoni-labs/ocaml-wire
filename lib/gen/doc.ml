open Wire.Private
open Layout
module T = Types
open Plan

(* {1 What the docs say of a field} *)

let endian = function T.Big -> "big-endian" | T.Little -> "little-endian"
let sign signed = if signed then "signed" else "unsigned"

let word = function
  | T.U8 -> "the byte"
  | T.U16 e -> Fmt.str "the %s 16-bit word" (endian e)
  | T.U32 e -> Fmt.str "the %s 32-bit word" (endian e)

let where f =
  match f.store with
  | Int { width = 8; signed; _ } ->
      Fmt.str "%s 8-bit integer at offset %d" (sign signed) f.offset
  | Int { width; endian = e; signed } ->
      Fmt.str "%s %s %d-bit integer at offset %d" (endian e) (sign signed) width
        f.offset
  | Bits { base; shift; width = 1 } ->
      Fmt.str "bit %d of %s at offset %d" shift (word base) f.offset
  | Bits { base; shift; width } ->
      Fmt.str "bits %d to %d of %s at offset %d" shift
        (shift + width - 1)
        (word base) f.offset
  | Bytes n -> Fmt.str "%d bytes at offset %d" n f.offset
  | Num { kind = Uint; bytes = 1; _ } ->
      Fmt.str "unsigned integer of 1 byte at offset %d" f.offset
  | Num { kind = Uint; bytes; endian = e } ->
      Fmt.str "%s unsigned integer of %d bytes at offset %d" (endian e) bytes
        f.offset
  | Num { kind = Float; bytes; endian = e } ->
      Fmt.str "%s %d-bit float at offset %d" (endian e) (8 * bytes) f.offset
  | Num { kind = (Uint64 | Sint64) as kind; endian = e; _ } ->
      Fmt.str "%s %s 64-bit integer at offset %d" (endian e)
        (sign (kind = Sint64))
        f.offset

(* An expression of the codec in OCaml syntax, each variable under the name
   [name] gives it. *)
let rec pp_expr : type a. (string -> string) -> a T.expr Fmt.t =
 fun name ppf e ->
  let operand : type b. b T.expr Fmt.t =
   fun ppf e ->
    match e with
    | T.Int n when n >= 0 -> pp_expr name ppf e
    | T.Int64 _ | T.Bool _ | T.Ref _ | T.Param_ref _ | T.Sizeof _
    | T.Sizeof_this | T.Field_pos ->
        pp_expr name ppf e
    | _ -> Fmt.pf ppf "(%a)" (pp_expr name) e
  in
  let infix : type b c. b T.expr -> string -> c T.expr -> unit =
   fun a op b -> Fmt.pf ppf "%a %s %a" operand a op operand b
  in
  match e with
  | T.Int n when n < 0 -> Fmt.pf ppf "(%d)" n
  | T.Int n -> Fmt.int ppf n
  | T.Int64 n -> Fmt.pf ppf "%LdL" n
  | T.Bool b -> Fmt.bool ppf b
  | T.Ref (_, v) -> Fmt.string ppf (name v)
  | T.Param_ref p -> Fmt.string ppf p.name
  | T.Sizeof t -> (
      match T.field_wire_size t with
      | Some n -> Fmt.int ppf n
      | None -> Fmt.string ppf "size")
  | T.Sizeof_this -> Fmt.string ppf "size"
  | T.Field_pos -> Fmt.string ppf "offset"
  | T.Add (a, b) -> infix a "+" b
  | T.Sub (a, b) -> infix a "-" b
  | T.Mul (a, b) -> infix a "*" b
  | T.Div (a, b) -> infix a "/" b
  | T.Mod (a, b) -> infix a "mod" b
  | T.Land (a, b) -> infix a "land" b
  | T.Land64 (a, b) -> infix a "land" b
  | T.Lor (a, b) -> infix a "lor" b
  | T.Lxor (a, b) -> infix a "lxor" b
  | T.Lnot a -> Fmt.pf ppf "lnot %a" operand a
  | T.Lsl (a, b) -> infix a "lsl" b
  | T.Lsr (a, b) -> infix a "lsr" b
  | T.Lsr64 (a, b) -> infix a "lsr" b
  | T.Eq (a, b) -> infix a "=" b
  | T.Ne (a, b) -> infix a "<>" b
  | T.Lt (a, b) -> infix a "<" b
  | T.Le (a, b) -> infix a "<=" b
  | T.Gt (a, b) -> infix a ">" b
  | T.Ge (a, b) -> infix a ">=" b
  | T.And (a, b) -> infix a "&&" b
  | T.Or (a, b) -> infix a "||" b
  | T.Not a -> Fmt.pf ppf "not %a" operand a
  | T.Cast (`U8, a) -> Fmt.pf ppf "%a land 0xff" operand a
  | T.Cast (`U16, a) -> Fmt.pf ppf "%a land 0xffff" operand a
  | T.Cast (`U32, a) -> Fmt.pf ppf "%a land 0xffffffff" operand a
  | T.Cast (`U64, a) -> pp_expr name ppf a
  | T.If_then_else (c, a, b) ->
      Fmt.pf ppf "if %a then %a else %a" (pp_expr name) c operand a operand b
  | T.Previous (first, a) ->
      Fmt.pf ppf "previous ~first:%a %a" operand first operand a

(* The OCaml label of each plan variable. *)
let namer fields =
  let labels = List.map (fun f -> (f.id, f.label)) fields in
  fun v -> Option.value ~default:v (List.assoc_opt v labels)

let or_list = function
  | [] -> ""
  | [ x ] -> x
  | xs ->
      let rev = List.rev xs in
      String.concat ", " (List.rev (List.tl rev)) ^ " or " ^ List.hd rev

(* What a field holds: where it sits, then what the codec checks of it. *)
let describe ~name ~maps f =
  let checks =
    List.filter_map
      (fun c ->
        match c.kind with
        | Enum _ | Where -> None
        | Constraint | Tag -> Fmt.kstr Option.some "[%a]" (pp_expr name) c.cond)
      f.checks
  in
  let enum =
    match f.enum with
    | Some (_, valid) ->
        [ "one of " ^ or_list (List.map (fun v -> Fmt.str "[%d]" v) valid) ]
    | None -> []
  in
  let map =
    match f.map with
    | Some path ->
        [ Fmt.str "read through [%s] as a [%s]" path (List.assoc path maps) ]
    | None -> []
  in
  let clauses =
    (match checks with
      | [] -> []
      | cs -> [ "where " ^ String.concat " and " cs ])
    @ enum @ map
  in
  Fmt.str "{- [%s], %s%s.}" f.label (where f)
    (String.concat "" (List.map (( ^ ) ", ") clauses))

(* {1 The module} *)

(* The fields of a record of constant size, in wire order. *)
let fields (plan : Plan.t) =
  List.concat_map (function Prefix (fs, _) -> fs | _ -> []) plan.nodes

let modl ~codec ~record ~maps = function
  | Some ((plan : Plan.t), size) ->
      let fields = fields plan in
      let name = namer fields in
      let bits =
        List.exists
          (fun f -> match f.store with Bits _ -> true | _ -> false)
          fields
      in
      let wheres =
        List.filter_map (function Test e -> Some e | _ -> None) plan.nodes
      in
      Fmt.str
        "%s records.\n\n\
         The records of [%s], checked, decoded and encoded as the codec does, \
         with its errors, by code that links [wire.runtime] only%s. A record \
         is %d bytes; its fields, in wire order%s:\n\
         {ul\n\
         %s}\n\
         %s\n\
         A check or a decoder answers the codec's error, a \
         [Wire_runtime.Error.t], and never raises it; a write raises \
         [Invalid_argument] where the codec's encoder does."
        record codec
        (if maps = [] then "" else " and the maps of its fields")
        size
        (if bits then ", bits numbered from 0 the least significant" else "")
        (String.concat "\n" (List.map (describe ~name ~maps) fields))
        (String.concat ""
           (List.map
              (fun e ->
                Fmt.str "A record is valid iff [%a].\n" (pp_expr name) e)
              wheres))
  | None ->
      Fmt.str
        "%s records.\n\n\
         The records of [%s], checked, decoded and encoded as the codec does, \
         with its errors, by code that links [wire.runtime] only: a check, its \
         view and the accessor of each field, which read a record in place, \
         and the decoder and encoder of whole records. A check, a decoder or \
         an accessor never raises on bad input: a check refuses it, a decoder \
         answers the codec's error."
        record codec
