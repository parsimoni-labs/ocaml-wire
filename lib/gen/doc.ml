open Wire.Private
open Layout
module T = Types
open Plan

(* {1 Markup} *)

let code (t : Target.t) s = if t.rustdoc then "`" ^ s ^ "`" else "[" ^ s ^ "]"

let link (t : Target.t) s =
  if t.rustdoc then "[`" ^ s ^ "`]" else "{!" ^ s ^ "}"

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

(* An expression of the codec in OCaml syntax, or Rust's where [rust],
   each variable under the name [name] gives it. *)
let rec pp_expr : type a. ?rust:bool -> (string -> string) -> a T.expr Fmt.t =
 fun ?(rust = false) name ppf e ->
  let pp ppf e = pp_expr ~rust name ppf e in
  let operand : type b. b T.expr Fmt.t =
   fun ppf e ->
    match e with
    | T.Int n when n >= 0 -> pp ppf e
    | T.Int64 _ | T.Bool _ | T.Ref _ | T.Param_ref _ | T.Sizeof _
    | T.Sizeof_this | T.Field_pos ->
        pp ppf e
    | _ -> Fmt.pf ppf "(%a)" pp e
  in
  let infix : type b c. b T.expr -> string * string -> c T.expr -> unit =
   fun a (ml, rs) b ->
    Fmt.pf ppf "%a %s %a" operand a (if rust then rs else ml) operand b
  in
  let prefix ml rs a = Fmt.pf ppf "%s%a" (if rust then rs else ml) operand a in
  let mask a m =
    Fmt.pf ppf "%a %s %s" operand a (if rust then "&" else "land") m
  in
  match e with
  | T.Int n when n < 0 -> Fmt.pf ppf "(%d)" n
  | T.Int n -> Fmt.int ppf n
  | T.Int64 n -> if rust then Fmt.pf ppf "%Ld" n else Fmt.pf ppf "%LdL" n
  | T.Bool b -> Fmt.bool ppf b
  | T.Ref (_, v) -> Fmt.string ppf (name v)
  | T.Param_ref p -> Fmt.string ppf p.name
  | T.Sizeof t -> (
      match T.field_wire_size t with
      | Some n -> Fmt.int ppf n
      | None -> Fmt.string ppf "size")
  | T.Sizeof_this -> Fmt.string ppf "size"
  | T.Field_pos -> Fmt.string ppf "offset"
  | T.Add (a, b) -> infix a ("+", "+") b
  | T.Sub (a, b) -> infix a ("-", "-") b
  | T.Mul (a, b) -> infix a ("*", "*") b
  | T.Div (a, b) -> infix a ("/", "/") b
  | T.Mod (a, b) -> infix a ("mod", "%") b
  | T.Land (a, b) -> infix a ("land", "&") b
  | T.Land64 (a, b) -> infix a ("land", "&") b
  | T.Lor (a, b) -> infix a ("lor", "|") b
  | T.Lxor (a, b) -> infix a ("lxor", "^") b
  | T.Lnot a -> prefix "lnot " "!" a
  | T.Lsl (a, b) -> infix a ("lsl", "<<") b
  | T.Lsr (a, b) -> infix a ("lsr", ">>") b
  | T.Lsr64 (a, b) -> infix a ("lsr", ">>") b
  | T.Eq (a, b) -> infix a ("=", "==") b
  | T.Ne (a, b) -> infix a ("<>", "!=") b
  | T.Lt (a, b) -> infix a ("<", "<") b
  | T.Le (a, b) -> infix a ("<=", "<=") b
  | T.Gt (a, b) -> infix a (">", ">") b
  | T.Ge (a, b) -> infix a (">=", ">=") b
  | T.And (a, b) -> infix a ("&&", "&&") b
  | T.Or (a, b) -> infix a ("||", "||") b
  | T.Not a -> prefix "not " "!" a
  | T.Cast (`U8, a) -> mask a "0xff"
  | T.Cast (`U16, a) -> mask a "0xffff"
  | T.Cast (`U32, a) -> mask a "0xffffffff"
  | T.Cast (`U64, a) -> pp ppf a
  | T.If_then_else (c, a, b) ->
      if rust then
        Fmt.pf ppf "if %a { %a } else { %a }" pp c operand a operand b
      else Fmt.pf ppf "if %a then %a else %a" pp c operand a operand b
  | T.Previous (first, a) ->
      Fmt.pf ppf "previous ~first:%a %a" operand first operand a
  | T.Accumulator _ -> Fmt.string ppf "acc"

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
let describe (t : Target.t) ~name ~maps f =
  let rust = t.rustdoc in
  let checks =
    List.filter_map
      (fun c ->
        match c.kind with
        | Enum _ | Where -> None
        | Constraint | Tag ->
            Some (code t (Fmt.str "%a" (pp_expr ~rust name) c.cond)))
      f.checks
  in
  let enum =
    match f.enum with
    | Some (_, valid) ->
        [
          "one of "
          ^ or_list (List.map (fun v -> code t (string_of_int v)) valid);
        ]
    | None -> []
  in
  let map =
    match f.map with
    | Some path ->
        [
          Fmt.str "read through %s as a %s" (code t path)
            (code t (List.assoc path maps));
        ]
    | None -> []
  in
  let clauses =
    (match checks with
      | [] -> []
      | cs -> [ "where " ^ String.concat " and " cs ])
    @ enum @ map
  in
  let item =
    Fmt.str "%s, %s%s" (code t f.label) (where f)
      (String.concat "" (List.map (( ^ ) ", ") clauses))
  in
  if rust then Fmt.str "- %s." item else Fmt.str "{- %s.}" item

(* {1 The module} *)

(* The fields of a record of constant size, in wire order. *)
let fields (plan : Plan.t) =
  List.concat_map (function Prefix (fs, _) -> fs | _ -> []) plan.nodes

(* What the code of [t] needs to build, with [lists] where an accessor
   answers a list. *)
let needs ?(lists = false) (t : Target.t) =
  if not t.rustdoc then "links [wire.runtime] only"
  else if lists then "needs `core`, and `alloc` for its lists"
  else "needs nothing but `core`"

(* The list of [items] in [t]'s markup. *)
let list (t : Target.t) items =
  if t.rustdoc then "\n" ^ String.concat "\n" items
  else "{ul\n" ^ String.concat "\n" items ^ "}"

(* What the members of a module of [t] answer on bad input. *)
let errors (t : Target.t) =
  if t.rustdoc then
    "A check or a decoder answers the error of bad bytes as an [`Error`], the \
     one `Wire.View.check` answers for the codec, and never panics on its \
     input; [`encode`] answers an [`Error`] for a record `Wire.Codec.encode` \
     refuses."
  else
    "A check or a decoder answers the error of bad bytes as a \
     {!Wire_runtime.Error.t}, the one [Wire.View.check] answers for the codec, \
     and never raises; {!val-encode} raises [Invalid_argument] where \
     [Wire.Codec.encode] does."

let is_bits f = match f.store with Bits _ -> true | _ -> false

let rec has_bits nodes =
  List.exists
    (function
      | Prefix (fs, _) -> List.exists is_bits fs
      | Gate (_, _, _, ns) | Region (_, _, ns) | Elems { body = ns; _ } ->
          has_bits ns
      | Act a -> is_bits a.field
      | Span _ | Test _ | Tail _ -> false)
    nodes

let rec has_elems nodes =
  List.exists
    (function
      | Elems _ -> true
      | Gate (_, _, _, ns) | Region (_, _, ns) -> has_elems ns
      | Prefix _ | Act _ | Span _ | Test _ | Tail _ -> false)
    nodes

let modl (t : Target.t) ~codec ~record ~maps ~walk = function
  | Some ((plan : Plan.t), size) ->
      let fields = fields plan in
      let name = namer fields in
      let bits = List.exists is_bits fields in
      let wheres =
        List.filter_map (function Test e -> Some e | _ -> None) plan.nodes
      in
      let valid =
        List.map
          (fun e ->
            Fmt.str "A record is valid iff %s.\n"
              (code t (Fmt.str "%a" (pp_expr ~rust:t.rustdoc name) e)))
          wheres
      in
      Fmt.str
        "%s records.\n\n\
         The records of %s, checked, decoded and encoded as the codec does, \
         with its errors, by code that %s%s. A record is %d bytes; its fields, \
         in wire order%s:\n\
         %s\n\
         %s\n\
         %s"
        record (code t codec) (needs t)
        (if maps = [] then "" else " and the maps of its fields")
        size
        (if bits then ", bits numbered from 0 the least significant" else "")
        (list t (List.map (describe t ~name ~maps) fields))
        (String.concat "" valid) (errors t)
  | None ->
      let bits =
        match walk with
        | Some (w : Plan.t) when has_bits w.nodes ->
            " Bits are numbered from 0, the least significant."
        | _ -> ""
      in
      let lists =
        match walk with Some (w : Plan.t) -> has_elems w.nodes | None -> false
      in
      Fmt.str
        "%s records.\n\n\
         The records of %s, checked, decoded and encoded as the codec does, \
         with its errors, by code that %s: a check, its view and the accessor \
         of each field, which read a record in place, and the decoder and \
         encoder of whole records.%s A check, a decoder or an accessor never \
         %s on bad input: a check or a decoder answers its error as %s, the \
         one %s answers for the codec."
        record (code t codec) (needs ~lists t) bits
        (if t.rustdoc then "panics" else "raises")
        (if t.rustdoc then "an [`Error`]" else "a {!Wire_runtime.Error.t}")
        (code t "Wire.View.check")
