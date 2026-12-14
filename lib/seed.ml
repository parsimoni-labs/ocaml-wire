open Dsl

type int_slot = { width : int; endian : endian }
type field_seed = { field : string; slot : int_slot; values : int64 list }

(* A bitfield shares its base word with its neighbours, so a byte offset alone
   cannot seed it. *)
let rec int_slot_of_typ : type a. a typ -> int_slot option = function
  | Uint8 | Int8 -> Some { width = 1; endian = Big }
  | Uint16 e | Int16 e -> Some { width = 2; endian = e }
  | Uint32 e | Int32 e -> Some { width = 4; endian = e }
  | Uint64 e | Int64 e -> Some { width = 8; endian = e }
  | Uint_var { size = Int width; endian } -> Some { width; endian }
  | Enum { base; _ } -> int_slot_of_typ base
  | Where { inner; _ } -> int_slot_of_typ inner
  | Map { inner; _ } -> int_slot_of_typ inner
  | Optional { inner; _ } -> int_slot_of_typ inner
  | Optional_or { inner; _ } -> int_slot_of_typ inner
  | _ -> None

let neighbours k =
  let before = if Int64.equal k Int64.min_int then [] else [ Int64.pred k ] in
  let after = if Int64.equal k Int64.max_int then [] else [ Int64.succ k ] in
  before @ (k :: after)

(* The values [e] names for each field it compares: an equality names its
   value, an ordering the values either side of its boundary, and a conjunction
   or disjunction those of its operands. A literal belongs to the field it is
   compared with, not to the field carrying the refinement:
   [UINT8 d { (len < 2) }] names a value for [len]. *)
let constraint_bindings (e : bool expr) : (string * int64 list) list =
  let named : type a. a expr -> string option = function
    | Ref (_, n) -> Some n
    | _ -> None
  in
  let literal : type a. a expr -> int64 option = function
    | Int k -> Some (Int64.of_int k)
    | Int64 k -> Some k
    | _ -> None
  in
  let against : type a. a expr -> a expr -> (string * int64) option =
   fun x y ->
    match (named x, literal y) with
    | Some n, Some k -> Some (n, k)
    | _ -> (
        match (named y, literal x) with
        | Some n, Some k -> Some (n, k)
        | _ -> None)
  in
  let bind f a b =
    match against a b with Some (n, k) -> [ (n, f k) ] | None -> []
  in
  let rec go : bool expr -> (string * int64 list) list = function
    | And (a, b) | Or (a, b) -> go a @ go b
    | Not a -> go a
    | Eq (a, b) -> bind (fun k -> [ k ]) a b
    | Ne (a, b) -> bind (fun k -> [ k ]) a b
    | Lt (a, b) -> bind neighbours a b
    | Le (a, b) -> bind neighbours a b
    | Gt (a, b) -> bind neighbours a b
    | Ge (a, b) -> bind neighbours a b
    | _ -> []
  in
  go e

(* A closed enumeration lists every value the field may take. *)
let rec enum_seed_values : type a. a typ -> int64 list = function
  | Enum { cases; closed = true; _ } ->
      List.map (fun (_, value) -> Int64.of_int value) cases
  (* A [lookup] admits the indices into its table; its two ends are enough,
     since the seeder also tries the values either side of each. *)
  | Map { index_bound = Some n; _ } when n > 0 ->
      if n = 1 then [ 0L ] else [ 0L; Int64.of_int (n - 1) ]
  | Where { inner; _ } -> enum_seed_values inner
  | Map { inner; _ } -> enum_seed_values inner
  | Optional { inner; _ } -> enum_seed_values inner
  | Optional_or { inner; _ } -> enum_seed_values inner
  | _ -> []

let rec typ_bindings : type a. a typ -> (string * int64 list) list = function
  | Where { cond; inner } -> constraint_bindings cond @ typ_bindings inner
  | Map { inner; _ } -> typ_bindings inner
  | Optional { inner; _ } -> typ_bindings inner
  | Optional_or { inner; _ } -> typ_bindings inner
  | _ -> []

let int_slots s =
  List.filter_map
    (fun (Field f) ->
      match (f.field_name, int_slot_of_typ f.field_typ) with
      | Some name, Some slot -> Some (name, slot)
      | _ -> None)
    s.fields

(* The wire value of a tag constant as an [int64], not through [int_of]: a
   four-byte magic overflows [int] on a 31-bit target. A signed value keeps its
   sign. *)
let rec tag_wire_value : type k. k typ -> k -> int64 option =
 fun typ k ->
  match typ with
  | Uint8 -> Some (Int64.of_int (UInt8.to_int k))
  | Int8 -> Some (Int64.of_int (SInt8.to_int k))
  | Uint16 _ -> Some (Int64.of_int (UInt16.to_int k))
  | Int16 _ -> Some (Int64.of_int (SInt16.to_int k))
  | Uint32 _ ->
      Some (Int64.logand (Int64.of_int32 (UInt32.to_int32 k)) 0xFFFF_FFFFL)
  | Int32 _ -> Some (Int64.of_int32 (SInt32.to_int32 k))
  | Uint64 _ -> Some (UInt64.to_int64 k)
  | Int64 _ -> Some k
  | Uint_var _ -> Some (Optint.Int63.to_int64 k)
  | Bits _ -> Some (Int64.of_int k)
  | Enum { base; _ } -> tag_wire_value base k
  | Where { inner; _ } -> tag_wire_value inner k
  | Map { inner; encode; _ } -> tag_wire_value inner (encode k)
  | Single_elem { elem; _ } -> tag_wire_value elem k
  | Apply { typ; _ } -> tag_wire_value typ k
  | _ -> None

(* A casetype parses its tag at the start of its own bytes, so it seeds like an
   integer: the slot is the tag's and the values are the case indices. A
   [default] branch names no value. *)
let rec casetype_tag_seed : type a. a typ -> (int_slot * int64 list) option =
  function
  | Casetype { tag; cases; _ } ->
      let index (Case_branch { cb_tag; _ }) =
        Option.bind cb_tag (tag_wire_value tag)
      in
      Option.map
        (fun slot -> (slot, List.filter_map index cases))
        (int_slot_of_typ tag)
  (* A union reports an unclaimed tag at the tag field's bytes, so it seeds
     them the same way. *)
  | Union { tag; cases; _ } ->
      let index (Case_branch { cb_tag; _ }) =
        Option.bind cb_tag (tag_wire_value tag)
      in
      Option.map
        (fun slot -> (slot, List.filter_map index cases))
        (int_slot_of_typ tag)
  | Where { inner; _ } -> casetype_tag_seed inner
  | Map { inner; _ } -> casetype_tag_seed inner
  | Optional { inner; _ } -> casetype_tag_seed inner
  | Optional_or { inner; _ } -> casetype_tag_seed inner
  | _ -> None

(* A refused [byte_array_where] names the byte that failed, so its seed is one
   byte wide, drawn from the values its per-byte condition compares with. *)
let rec refined_byte_seed : type a. a typ -> (int_slot * int64 list) option =
  function
  | Byte_array_where { elt_var; cond; _ } ->
      let values =
        List.concat_map
          (fun (n, vs) -> if String.equal n elt_var then vs else [])
          (constraint_bindings cond)
      in
      Some ({ width = 1; endian = Big }, values)
  | Single_elem { elem; _ } -> refined_byte_seed elem
  | Where { inner; _ } -> refined_byte_seed inner
  | Map { inner; _ } -> refined_byte_seed inner
  | _ -> None

let field_seeds s =
  (* The projection lowers a struct-level [where] onto the last field it
     references, and so does the seeder. *)
  let _, fields = Lower_3d.lower_where_to_field_constraint s.where s.fields in
  let bindings =
    List.concat_map
      (fun (Field f) ->
        (match f.constraint_ with
          | Some c -> constraint_bindings c
          | None -> [])
        @ typ_bindings f.field_typ)
      fields
  in
  let named name =
    List.concat_map
      (fun (n, vs) -> if String.equal n name then vs else [])
      bindings
  in
  let seed name slot values =
    match List.sort_uniq Int64.compare values with
    | [] -> None
    | values -> Some { field = name; slot; values }
  in
  let of_field (Field f) =
    match (f.field_name, int_slot_of_typ f.field_typ) with
    | Some name, Some slot ->
        seed name slot (named name @ enum_seed_values f.field_typ)
    | Some name, None -> (
        match casetype_tag_seed f.field_typ with
        | Some (slot, values) -> seed name slot values
        | None -> (
            match refined_byte_seed f.field_typ with
            | Some (slot, values) -> seed name slot values
            | None -> None))
    | None, _ -> None
  in
  List.filter_map of_field fields
