type endian = Little | Big
type bit_order = Msb_first | Lsb_first

let equal_endian a b =
  match (a, b) with
  | Little, Little | Big, Big -> true
  | Little, Big | Big, Little -> false

let equal_bit_order a b =
  match (a, b) with
  | Msb_first, Msb_first | Lsb_first, Lsb_first -> true
  | Msb_first, Lsb_first | Lsb_first, Msb_first -> false

type ('elt, 'seq) seq_map =
  | Seq_map : {
      empty : 'b;
      add : 'b -> 'elt -> 'b;
      finish : 'b -> 'seq;
      iter : ('elt -> unit) -> 'seq -> unit;
    }
      -> ('elt, 'seq) seq_map

type param_input
type param_output

type bindings = {
  param : string -> int;
  set_param : string -> int -> unit;
  param64 : string -> int64;
  set_param64 : string -> int64 -> unit;
}

(* [Unbound] is an immediate and [checked_unbound] and [rechecked_unbound] are
   static blocks, so a decode or encode without parameters allocates no
   context. *)
type eval_ctx =
  | Unbound
  | Bound of bindings
  | Checked of eval_ctx
  | Rechecked of eval_ctx

let unbound_eval_ctx = Unbound

let eval_ctx ?(set_param = fun _ _ -> ()) ?(param64 = fun _ -> 0L)
    ?(set_param64 = fun _ _ -> ()) param =
  Bound { param; set_param; param64; set_param64 }

let checked_unbound = Checked Unbound

let checked_eval_ctx = function
  | Unbound -> checked_unbound
  | Checked _ as ctx -> ctx
  | (Bound _ | Rechecked _) as ctx -> Checked ctx

let rec is_checked = function
  | Checked _ -> true
  | Rechecked ctx -> is_checked ctx
  | Unbound | Bound _ -> false

let rechecked_unbound = Rechecked Unbound

let rechecked_eval_ctx = function
  | Unbound -> rechecked_unbound
  | Rechecked _ as ctx -> ctx
  | (Bound _ | Checked _) as ctx -> Rechecked ctx

let rec is_rechecked = function
  | Rechecked _ -> true
  | Checked ctx -> is_rechecked ctx
  | Unbound | Bound _ -> false

type cursor = {
  wbuf : bytes;
  mutable wbase : int;
  mutable wpos : int;
  mutable wend : Input_end.t;
  mutable wgates : int;
}

type _ codec_ref = ..
type _ der = ..
type _ cbor = ..

type 'r walk = {
  wvalue : cursor -> 'r;
  wskip : bytes -> int -> int -> Input_end.t -> int;
  wnames : cursor -> 'r;
}

exception Unwalked

let rec eval_param ctx name =
  match ctx with
  | Unbound -> 0
  | Bound b -> b.param name
  | Checked ctx | Rechecked ctx -> eval_param ctx name

let rec eval_set_param ctx name value =
  match ctx with
  | Unbound -> ()
  | Bound b -> b.set_param name value
  | Checked ctx | Rechecked ctx -> eval_set_param ctx name value

let rec eval_param64 ctx name =
  match ctx with
  | Unbound -> 0L
  | Bound b -> b.param64 name
  | Checked ctx | Rechecked ctx -> eval_param64 ctx name

let rec eval_set_param64 ctx name value =
  match ctx with
  | Unbound -> ()
  | Bound b -> b.set_param64 name value
  | Checked ctx | Rechecked ctx -> eval_set_param64 ctx name value

(* Declared before [typ], so that [typ]'s [Where] and [Field] constructors win
   type-directed disambiguation below. *)
type predicate = Error.predicate = Where | Field | Action | Per_byte
type consumption = [ `Prefix | `All ]

type error_kind = Error.kind =
  | Unexpected_eof of { expected : int; got : int }
  | Trailing_bytes of int
  | Invalid_enum of { value : int; valid : int list }
  | Invalid_tag of int64
  | Missing_terminator
  | Non_zero_padding
  | Value_out_of_range of { value : int64 }
  | Zero_divisor
  | Constraint_failed of { which : predicate; value : int64 option }
  | Encoding_rule of string

type parse_error = Error.t = {
  at : int;
  field : string list;
  kind : error_kind;
}

let raise_parse_error = Errors.fail
let is_parse_error = Errors.is_error
let parse_error_of = Errors.error_of
let raise_error ~at kind = raise_parse_error { at; field = []; kind }

let check_consumption mode ~consumed ~available =
  match mode with
  | `Prefix -> ()
  | `All when consumed = available -> ()
  | `All -> raise_error ~at:consumed (Trailing_bytes (available - consumed))

let raise_eof ~at ~expected ~got =
  raise_error ~at (Unexpected_eof { expected; got })

let raise_invalid_tag ~at tag = raise_error ~at (Invalid_tag tag)
let unplaced = -1
let raise_unplaced kind = raise_error ~at:unplaced kind

let place ~at (e : parse_error) =
  if e.at = unplaced then raise_parse_error { e with at }
  else raise_parse_error e

(* [index_bound] marks exactly the maps whose [decode] rejects anything, so
   every other map keeps the bare call. *)
let map_decode ~index_bound decode =
  match index_bound with
  | None -> fun ~at:_ v -> decode v
  | Some _ -> (
      fun ~at v ->
        try decode v
        with exn when is_parse_error exn -> place ~at (parse_error_of exn))

let within name f =
  try f ()
  with exn when is_parse_error exn ->
    raise_parse_error (Errors.within name (parse_error_of exn))

let relocate_at ~at f =
  try f () with exn when is_parse_error exn -> place ~at (parse_error_of exn)

let raise_invalid_enum ~at ~value ~valid =
  raise_error ~at (Invalid_enum { value; valid })

let raise_missing_terminator ~at = raise_error ~at Missing_terminator
let raise_non_zero_padding ~at = raise_error ~at Non_zero_padding

let raise_out_of_range ~at value =
  raise_error ~at (Value_out_of_range { value })

let raise_constraint ~at ~which ?value () =
  raise_error ~at (Constraint_failed { which; value })

type _ map_kind = Functions : 'a map_kind | Bit : bool map_kind

type ('a, 'k) param_handle = {
  id : int;
  name : string;
  typ : 'a typ;
  packed_typ : packed_typ;
  mutable_ : bool;
}

and packed_typ = Pack_typ : 'a typ -> packed_typ
and _ ref_kind = I : int ref_kind | I64 : int64 ref_kind

and _ expr =
  | Int : int -> int expr
  | Int64 : int64 -> int64 expr
  | Bool : bool -> bool expr
  | Ref : 'a ref_kind * string -> 'a expr
  | Param_ref : ('a, 'k) param_handle -> int expr
  | Sizeof : 'a typ -> int expr
  | Sizeof_this : int expr
  | Field_pos : int expr
  | Add : int expr * int expr -> int expr
  | Sub : int expr * int expr -> int expr
  | Mul : int expr * int expr -> int expr
  | Div : int expr * int expr -> int expr
  | Mod : int expr * int expr -> int expr
  | Land : int expr * int expr -> int expr
  | Lor : int expr * int expr -> int expr
  | Lxor : int expr * int expr -> int expr
  | Lnot : int expr -> int expr
  | Lsl : int expr * int expr -> int expr
  | Lsr : int expr * int expr -> int expr
  | Land64 : int64 expr * int64 expr -> int64 expr
  | Lsr64 : int64 expr * int expr -> int64 expr
  | Eq : 'a expr * 'a expr -> bool expr
  | Ne : 'a expr * 'a expr -> bool expr
  | Lt : 'a expr * 'a expr -> bool expr
  | Le : 'a expr * 'a expr -> bool expr
  | Gt : 'a expr * 'a expr -> bool expr
  | Ge : 'a expr * 'a expr -> bool expr
  | And : bool expr * bool expr -> bool expr
  | Or : bool expr * bool expr -> bool expr
  | Not : bool expr -> bool expr
  | Cast : [ `U8 | `U16 | `U32 | `U64 ] * int expr -> int expr
  | If_then_else : bool expr * int expr * int expr -> int expr
  | Previous : int expr * int expr -> int expr
  | Accumulator : int -> int expr

and bitfield_base = U8 | U16 of endian | U32 of endian

and _ typ =
  | Uint8 : UInt8.t typ
  | Uint16 : endian -> UInt16.t typ
  | Uint32 : endian -> UInt32.t typ
  | Uint64 : endian -> UInt64.t typ
  | Int8 : SInt8.t typ
  | Int16 : endian -> SInt16.t typ
  | Int32 : endian -> SInt32.t typ
  | Int64 : endian -> int64 typ
  | Float32 : endian -> float typ
  | Float64 : endian -> float typ
  | Uint_var : { size : int expr; endian : endian } -> UInt63.t typ
  | Bits : {
      width : int;
      base : bitfield_base;
      bit_order : bit_order;
    }
      -> int typ
  | Unit : unit typ
  | All_bytes : string typ
  | All_zeros : string typ
  | Zeroterm : string typ
  | Zeroterm_at_most : { size : int expr } -> string typ
  | Where : { cond : bool expr; inner : 'a typ } -> 'a typ
  | Array : {
      len : int expr;
      elem : 'a typ;
      seq : ('a, 'seq) seq_map;
    }
      -> 'seq typ
  | Byte_array : { size : int expr } -> string typ
  | Byte_array_where : {
      size : int expr;
      elt_var : string;
      cond : bool expr;
      test : (int -> bool) option Atomic.t;
    }
      -> string typ
  | Byte_slice : { size : int expr } -> Bytesrw.Bytes.Slice.t typ
  | Single_elem : { size : int expr; elem : 'a typ; at_most : bool } -> 'a typ
  | Enum : {
      name : string;
      cases : (string * int) list;
      base : 'a typ;
      closed : bool;
    }
      -> 'a typ
  | Casetype : {
      name : string;
      tag : 'k typ;
      cases : ('a, 'k) case_branch list;
    }
      -> 'a typ
  | Union : {
      name : string;
      tag : 'k typ;
      on : int expr;
      cases : ('a, 'k) case_branch list;
    }
      -> 'a typ
  | Struct : struct_ -> unit typ
  | Type_ref : string -> 'a typ
  | Qualified_ref : { module_ : string; name : string } -> 'a typ
  | Map : {
      inner : 'w typ;
      decode : 'w -> 'a;
      encode : 'a -> 'w;
      kind : 'a map_kind;
      index_bound : int option;
      map_id : int;
    }
      -> 'a typ
  | Apply : { typ : 'a typ; args : packed_expr list } -> 'a typ
  | Codec : {
      codec_name : string;
      codec_id : int;
      codec_decode : eval_ctx -> Input_end.t -> bytes -> int -> 'r;
      codec_validate : eval_ctx -> Input_end.t -> bytes -> int -> unit;
      codec_validate_sized :
        eval_ctx -> Input_end.t -> bytes -> int -> int -> unit;
      codec_check_end : Input_end.t -> bytes -> int -> int;
      codec_walk : 'r walk option;
      codec_encode : 'r -> eval_ctx -> bytes -> int -> int;
      codec_fixed_size : int option;
      codec_min_size : int;
      codec_size_of : eval_ctx -> Input_end.t -> bytes -> int -> int;
      codec_size_of_value : eval_ctx -> 'r -> int;
      codec_field_readers :
        (string * (eval_ctx -> Input_end.t -> bytes -> int -> int)) list;
      codec_returns_slice : bool;
      codec_struct : struct_;
      codec_ref : 'r codec_ref;
    }
      -> 'r typ
  | Optional : { present : bool expr; inner : 'a typ } -> 'a option typ
  | Optional_or : {
      present : bool expr;
      inner : 'a typ;
      default : 'a;
    }
      -> 'a typ
  | Repeat : {
      size : int expr;
      elem : 'a typ;
      seq : ('a, 'seq) seq_map;
    }
      -> 'seq typ
  | Der : 'a der -> 'a typ
  | Cbor : 'a cbor -> 'a typ

and ('a, 'k) case_branch =
  | Case_branch : {
      cb_tag : 'k option;
      cb_label : case_label;
      cb_inner : 'w typ;
      cb_inject : 'k -> 'w -> 'a;
      cb_project : 'a -> ('k * 'w) option;
    }
      -> ('a, 'k) case_branch

and case_label = Default | Label of int | Wide of int64
and packed_expr = Pack_expr : 'a expr -> packed_expr

and struct_ = {
  name : string;
  params : param list;
  where : bool expr option;
  fields : field list;
}

and field =
  | Field : {
      field_name : string option;
      field_typ : 'a typ;
      constraint_ : bool expr option;
      action : action option;
      field_doc : string option;
    }
      -> field

and param = { param_name : string; param_typ : packed_typ; mutable_ : bool }
and action = Success of action_stmt list | Act of action_stmt list

and action_stmt =
  | Assign : ('a, param_output) param_handle * int expr -> action_stmt
  | Extern_call of string * string list
  | Return of bool expr
  | Abort
  | If of bool expr * action_stmt list * action_stmt list option
  | Var of string * int expr
  | Field_pos_32 of string

type param_env = {
  codec_id : int;
  names : string array;
  slots : int array;
  bound : bool array;
  wide : bool array;
  wides : int64 array;
}

let int n = Int n
let true_ = Bool true
let false_ = Bool false
let ref name = Ref (I, name)
let sizeof t = Sizeof t
let sizeof_this = Sizeof_this
let field_pos = Field_pos

let previous_outside () =
  invalid_arg
    "Wire: Expr.previous reads the record before, which only a Reduce \
     expression reads"

let accumulator_outside () =
  invalid_arg
    "Wire: the running value of a Reduce.fold is read only by the step of that \
     fold"

module Expr = struct
  let int64 n = Int64 n
  let ( + ) a b = Add (a, b)
  let ( - ) a b = Sub (a, b)
  let ( * ) a b = Mul (a, b)
  let ( / ) a b = Div (a, b)
  let ( mod ) a b = Mod (a, b)
  let ( land ) a b = Land (a, b)
  let land64 a b = Land64 (a, b)
  let lsr64 a b = Lsr64 (a, b)
  let ( lor ) a b = Lor (a, b)
  let ( lxor ) a b = Lxor (a, b)
  let lnot a = Lnot a
  let ( lsl ) a b = Lsl (a, b)
  let ( lsr ) a b = Lsr (a, b)
  let ( = ) a b = Eq (a, b)
  let ( <> ) a b = Ne (a, b)
  let ( < ) a b = Lt (a, b)
  let ( <= ) a b = Le (a, b)
  let ( > ) a b = Gt (a, b)
  let ( >= ) a b = Ge (a, b)
  let ( && ) a b = And (a, b)
  let ( || ) a b = Or (a, b)
  let not a = Not a
  let if_then_else c t e = If_then_else (c, t, e)
  let previous ~first e = Previous (first, e)
  let to_uint8 e = Cast (`U8, e)
  let to_uint16 e = Cast (`U16, e)
  let to_uint32 e = Cast (`U32, e)
  let to_uint64 e = Cast (`U64, e)
end

(* Constant folding answers [None] on overflow, which leaves the expression
   symbolic rather than folding it to a value it does not denote. *)
let const_add a b =
  let s = a + b in
  if Arith.add_overflows a b s then None else Some s

let const_sub a b =
  let d = a - b in
  if Arith.sub_overflows a b d then None else Some d

let const_mul a b =
  let p = a * b in
  if Arith.mul_overflows a b p then None else Some p

let checked_add = Arith.checked_add
let checked_sub = Arith.checked_sub
let checked_mul = Arith.checked_mul

let[@inline] checked_div a b =
  if b = 0 then raise_unplaced Zero_divisor else a / b

let[@inline] checked_mod a b =
  if b = 0 then raise_unplaced Zero_divisor else a mod b

(* [min_int / -1] is the one division whose true result is not representable;
   OCaml returns [min_int] for it rather than trapping. *)
let const_div a b =
  if b = 0 || (a = min_int && b = -1) then None else Some (a / b)

let const_rem a b =
  if b = 0 || (a = min_int && b = -1) then None else Some (a mod b)

let const_shift_left a b =
  if b >= 0 && b < Sys.int_size && (a lsl b) asr b = a then Some (a lsl b)
  else None

let const_shift_right a b =
  if b >= 0 && b < Sys.int_size then Some (a lsr b) else None

let const_cast width v =
  match width with
  | `U8 -> v land 0xFF
  | `U16 -> v land 0xFFFF
  | `U32 -> v land UInt32.mask32
  | `U64 -> v

(* [leaf] resolves the nodes arithmetic cannot: nothing when folding a
   constant at construction, a bound parameter when sizing a value at encode.
   [Sizeof] stays symbolic so that 3D prints [sizeof(T)]. *)
let rec int_expr_with : (int expr -> int option) -> int expr -> int option =
 fun leaf e ->
  match e with
  | Int n -> Some n
  | Ref _ | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos -> leaf e
  | Previous _ -> previous_outside ()
  | Accumulator _ -> accumulator_outside ()
  | Add (a, b) -> int_binop leaf const_add a b
  | Sub (a, b) -> int_binop leaf const_sub a b
  | Mul (a, b) -> int_binop leaf const_mul a b
  | Div (a, b) -> int_binop leaf const_div a b
  | Mod (a, b) -> int_binop leaf const_rem a b
  | Land (a, b) -> int_binop leaf (fun a b -> Some (a land b)) a b
  | Lor (a, b) -> int_binop leaf (fun a b -> Some (a lor b)) a b
  | Lxor (a, b) -> int_binop leaf (fun a b -> Some (a lxor b)) a b
  | Lnot a -> Option.map lnot (int_expr_with leaf a)
  | Lsl (a, b) -> int_binop leaf const_shift_left a b
  | Lsr (a, b) -> int_binop leaf const_shift_right a b
  | Cast (width, e) -> Option.map (const_cast width) (int_expr_with leaf e)
  (* A constant condition would need the same pass over [bool expr]; leave the
     whole node symbolic. *)
  | If_then_else _ -> None

and int_binop leaf f a b =
  match (int_expr_with leaf a, int_expr_with leaf b) with
  | Some a, Some b -> f a b
  | None, _ | _, None -> None

let const_int_expr e = int_expr_with (fun _ -> None) e

let rec param_in_ctx ctx name =
  match ctx with
  | Unbound -> None
  | Checked ctx | Rechecked ctx -> param_in_ctx ctx name
  | Bound _ -> Some (eval_param ctx name)

let size_in_ctx ?(field = fun _ -> None) ctx e =
  int_expr_with
    (function
      | Param_ref p -> param_in_ctx ctx p.name
      | Ref (_, name) -> field name
      | _ -> None)
    e

(* The fast paths and range guards key on a literal [Int n] size, so every
   constructor taking a size folds it: [Expr.(int 2 + int 2)] becomes [int 4]. *)
let fold_size e = match const_int_expr e with Some n -> Int n | None -> e

let literal_size ~combinator e =
  match fold_size e with
  | Int n when n < 0 || n > Sys.max_string_length ->
      Fmt.invalid_arg "Wire.%s: size %d is not a byte count a buffer can hold"
        combinator n
  | e -> e

let uint8 = Uint8
let uint16 = Uint16 Little
let uint16be = Uint16 Big
let uint32 = Uint32 Little
let uint32be = Uint32 Big
let uint64 = Uint64 Little
let uint64be = Uint64 Big
let int8 = Int8
let int16 = Int16 Little
let int16be = Int16 Big
let int32 = Int32 Little
let int32be = Int32 Big
let (int64 : int64 typ) = Int64 Little
let (int64be : int64 typ) = Int64 Big
let float32 = Float32 Little
let float32be = Float32 Big
let float64 = Float64 Little
let float64be = Float64 Big

let uint_typ name endian size =
  let size = fold_size size in
  (match size with
  | Int n when n < 1 || n > 7 ->
      Fmt.invalid_arg "%s: size must be 1-7, got %d" name n
  | _ -> ());
  Uint_var { size; endian }

let uint ?(endian = Big) size = uint_typ "uint" endian (Int size)
let uint_var ?(endian = Big) size = uint_typ "uint_var" endian size
let bf_uint8 = U8
let bf_uint16 = U16 Little
let bf_uint16be = U16 Big
let bf_uint32 = U32 Little
let bf_uint32be = U32 Big

let bitfield_base_bits : bitfield_base -> int = function
  | U8 -> 8
  | U16 _ -> 16
  | U32 _ -> 32

let equal_bitfield_base a b =
  match (a, b) with
  | U8, U8 -> true
  | U16 e1, U16 e2 | U32 e1, U32 e2 -> equal_endian e1 e2
  | (U8 | U16 _ | U32 _), _ -> false

let native_bit_order = function
  | U8 | U16 Little | U32 Little -> Lsb_first
  | U16 Big | U32 Big -> Msb_first

let bits ?(bit_order = Msb_first) ~width base =
  (* Outside [1, total], the OCaml shift and 3D's [base f : width] would read
     different values. *)
  let total = bitfield_base_bits base in
  if width < 1 || width > total then
    Fmt.invalid_arg
      "Wire.bits: width %d does not fit a %d-bit base (must be 1..%d)" width
      total total;
  (* Reached on a narrow-int target only (js_of_ocaml, wasm_of_ocaml). *)
  if width > Sys.int_size - 1 then
    Fmt.invalid_arg
      "Wire.bits: width %d does not fit this platform's %d-bit int" width
      Sys.int_size;
  Bits { width; base; bit_order }

let bit b = Bool.to_int b
let is_set n = n <> 0

(* [fail] answers for a value with no native [int]: [Some v] with its 64 bits
   when it is out of the native range, [None] for a type with no integer view.
   A value in range is returned unboxed. *)
let rec int_view : type a. fail:(int64 option -> int) -> a typ -> a -> int =
 fun ~fail typ v ->
  match typ with
  | Uint8 -> UInt8.to_int v
  | Uint16 _ -> UInt16.to_int v
  | Uint_var _ -> (
      if Sys.int_size > 56 then UInt63.to_int v
      else
        let w = Optint.Int63.to_int64 v in
        match Int64.unsigned_to_int w with Some n -> n | None -> fail (Some w))
  | Uint32 _ -> (
      if Sys.int_size > 32 then UInt32.to_int v
      else
        match Int32.unsigned_to_int (UInt32.to_int32 v) with
        | Some n -> n
        | None ->
            fail
              (Some
                 (Int64.logand
                    (Int64.of_int32 (UInt32.to_int32 v))
                    0xFFFF_FFFFL)))
  | Uint64 _ -> (
      match UInt64.to_int_opt v with
      | Some n -> n
      | None -> fail (Some (UInt64.to_int64 v)))
  | Int8 -> SInt8.to_int v
  | Int16 _ -> SInt16.to_int v
  | Int32 _ -> (
      match SInt32.to_int_opt v with
      | Some n -> n
      | None -> fail (Some (Int64.of_int32 (SInt32.to_int32 v))))
  | Int64 _ -> (
      match Int64.unsigned_to_int v with Some n -> n | None -> fail (Some v))
  | Bits _ -> v
  | Enum { base; _ } -> int_view ~fail base v
  | Where { inner; _ } -> int_view ~fail inner v
  | Single_elem { elem; _ } -> int_view ~fail elem v
  | Apply { typ; _ } -> int_view ~fail typ v
  | Map { inner; encode; _ } -> int_view ~fail inner (encode v)
  | Float32 _ | Float64 _ | Unit | All_bytes | All_zeros | Zeroterm
  | Zeroterm_at_most _ | Array _ | Byte_array _ | Byte_array_where _
  | Byte_slice _ | Casetype _ | Union _ | Struct _ | Type_ref _
  | Qualified_ref _ | Codec _ | Optional _ | Optional_or _ | Repeat _ | Der _
  | Cbor _ ->
      fail None

exception No_int_view

let no_int_view _ = raise_notrace No_int_view

let int_of typ v =
  match int_view ~fail:no_int_view typ v with
  | n -> Some n
  | exception No_int_view -> None

let rec int_view_is_total : type a. a typ -> bool = function
  | Uint8 | Int8 | Uint16 _ | Int16 _ | Bits _ -> true
  | Uint32 _ | Int32 _ -> Sys.int_size > 32
  | Uint64 _ | Int64 _ | Uint_var _ -> false
  | Enum { base; _ } -> int_view_is_total base
  | Where { inner; _ } -> int_view_is_total inner
  | Single_elem { elem; _ } -> int_view_is_total elem
  | Apply { typ; _ } -> int_view_is_total typ
  | Map { inner; _ } -> int_view_is_total inner
  | _ -> false

let rec has_int64_slot : type a. a typ -> bool = function
  | Uint64 _ | Int64 _ -> true
  (* [is_finite] and [is_nan] read the bit pattern of a float64 from the slot. *)
  | Float64 _ -> true
  | Where { inner; _ } -> has_int64_slot inner
  | Optional { inner; _ } -> has_int64_slot inner
  | Optional_or { inner; _ } -> has_int64_slot inner
  (* The slot holds the wire value before the map. *)
  | Map { inner; _ } -> has_int64_slot inner
  | Enum { base; _ } -> has_int64_slot base
  | _ -> false

(* A value beyond the native range comes from the input and stops at
   [Value_out_of_range]; a field with no integer view is a schema error. *)
let not_an_integer () =
  invalid_arg "Wire: non-integer field referenced where an integer is required"

let int_failed = function
  | Some value -> raise_unplaced (Value_out_of_range { value })
  | None -> not_an_integer ()

let to_int typ v = int_view ~fail:int_failed typ v

let rec of_int : type a. a typ -> int -> a =
 fun typ n ->
  match typ with
  | Uint8 -> UInt8.of_int n
  | Uint16 _ -> UInt16.of_int n
  | Uint_var _ -> UInt63.of_int n
  | Uint32 _ -> UInt32.of_int n
  | Uint64 _ -> UInt64.of_int n
  | Int8 -> SInt8.of_int n
  | Int16 _ -> SInt16.of_int n
  | Int32 _ -> SInt32.of_int n
  | Int64 _ -> Int64.of_int n
  | Float32 _ -> not_an_integer ()
  | Float64 _ -> not_an_integer ()
  | Bits _ -> n
  | Enum { base; _ } -> of_int base n
  | Where { inner; _ } -> of_int inner n
  | Single_elem { elem; _ } -> of_int elem n
  | Apply { typ; _ } -> of_int typ n
  | Map { inner; decode; _ } -> decode (of_int inner n)
  | Unit | All_bytes | All_zeros | Zeroterm | Zeroterm_at_most _ | Array _
  | Byte_array _ | Byte_array_where _ | Byte_slice _ | Casetype _ | Union _
  | Struct _ | Type_ref _ | Qualified_ref _ | Codec _ | Optional _
  | Optional_or _ | Repeat _ | Der _ | Cbor _ ->
      not_an_integer ()

let rec of_int64 : type a. a typ -> int64 -> a =
 fun typ n ->
  match typ with
  | Uint64 _ -> UInt64.of_int64 n
  | Int64 _ -> n
  | Uint32 _ -> UInt32.of_int32 (Int64.to_int32 n)
  | Int32 _ -> SInt32.of_int32 (Int64.to_int32 n)
  | Enum { base; _ } -> of_int64 base n
  | Where { inner; _ } -> of_int64 inner n
  | Single_elem { elem; _ } -> of_int64 elem n
  | Apply { typ; _ } -> of_int64 typ n
  | Map { inner; decode; _ } -> decode (of_int64 inner n)
  | _ -> of_int typ (Int64.to_int n)

let rec is_int_representable : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint_var _ | Uint32 _ | Uint64 _ | Int8 | Int16 _
  | Int32 _ | Int64 _ | Bits _ ->
      true
  | Enum { base; _ } -> is_int_representable base
  | Map { inner; _ } -> is_int_representable inner
  | Where { inner; _ } -> is_int_representable inner
  | Single_elem { elem; _ } -> is_int_representable elem
  | Apply { typ; _ } -> is_int_representable typ
  | _ -> false

let reject_non_integer ~combinator typ =
  if not (is_int_representable typ) then
    Fmt.invalid_arg "Wire.%s: base type must be an integer type" combinator

(* A field decoration projects to 3D only as the whole type of a struct
   field. *)
let rec is_field_decoration : type a. a typ -> bool = function
  | Optional _ | Optional_or _ | Repeat _ | Union _ -> true
  | Map { inner; _ } -> is_field_decoration inner
  | Where { inner; _ } -> is_field_decoration inner
  | Apply { typ; _ } -> is_field_decoration typ
  | _ -> false

let reject_decoration ~combinator t =
  if is_field_decoration t then
    Fmt.invalid_arg
      "Wire.%s: [optional]/[optional_or]/[repeat]/[union] are field \
       decorations and cannot appear nested inside [%s] -- attach them as the \
       field type directly via [Field.make]."
      combinator combinator

let map_ids = Atomic.make 0
let fresh_map_id () = Atomic.fetch_and_add map_ids 1

let map decode encode inner =
  reject_decoration ~combinator:"map" inner;
  Map
    {
      inner;
      decode;
      encode;
      kind = Functions;
      index_bound = None;
      map_id = fresh_map_id ();
    }

let bit_conv : type w. w typ -> (w -> bool) * (bool -> w) = function
  | Bits _ -> (is_set, bit)
  | inner ->
      (* A value with no native [int] is beyond its range, so not zero. *)
      let to_int = int_view ~fail:(fun _ -> 1) inner
      and of_int = of_int inner in
      ((fun v -> is_set (to_int v)), fun b -> of_int (bit b))

let bool inner =
  reject_non_integer ~combinator:"bit" inner;
  let decode, encode = bit_conv inner in
  Map
    {
      inner;
      decode;
      encode;
      kind = Bit;
      index_bound = None;
      map_id = fresh_map_id ();
    }

(* [-1] when [v] is not in [arr], so a lookup allocates nothing. *)
let rec variants_lookup arr v i =
  if i >= Array.length arr then -1
  else if arr.(i) = v then i
  else variants_lookup arr v (i + 1)

let cases variants inner =
  reject_non_integer ~combinator:"lookup" inner;
  let to_int = to_int inner and of_int = of_int inner in
  let arr = Array.of_list variants in
  let len = Array.length arr in
  let decode v =
    let n = to_int v in
    if n >= 0 && n < len then arr.(n)
    else raise_unplaced (Invalid_tag (Int64.of_int n))
  in
  let encode v =
    let i = variants_lookup arr v 0 in
    if i < 0 then invalid_arg "Wire.lookup: unknown variant" else of_int i
  in
  Map
    {
      inner;
      decode;
      encode;
      kind = Functions;
      index_bound = Some len;
      map_id = fresh_map_id ();
    }

let unit = Unit
let all_bytes = All_bytes
let all_zeros = All_zeros
let zeroterm = Zeroterm

let zeroterm_at_most ~size =
  Zeroterm_at_most { size = literal_size ~combinator:"zeroterm_at_most" size }

let where cond inner =
  reject_decoration ~combinator:"where" inner;
  Where { cond; inner }

let seq_list : ('a, 'a list) seq_map =
  Seq_map
    {
      empty = [];
      add = (fun acc x -> x :: acc);
      finish = List.rev;
      iter = List.iter;
    }

let sequence_elements (type a seq) (Seq_map s : (a, seq) seq_map) (values : seq)
    =
  let elements = Stdlib.ref [] in
  s.iter (fun value -> elements := value :: !elements) values;
  List.rev !elements

let exact_array_elements seq ~expected values =
  let elements = sequence_elements seq values in
  let actual = List.length elements in
  if actual <> expected then
    Fmt.invalid_arg "Wire.array: expected %d elements, got %d" expected actual;
  elements

let exact_repeat_elements seq ~expected ~size_of values =
  let sized =
    sequence_elements seq values
    |> List.map (fun value -> (value, size_of value))
  in
  let actual = List.fold_left (fun total (_, size) -> total + size) 0 sized in
  if actual <> expected then
    Fmt.invalid_arg
      "Wire.repeat: byte budget is %d but the elements span %d. The budget is \
       the region size the description declares, and encode holds the values \
       to it; if that size is not known where the codec is built, take it as a \
       Param.input and bind it per call rather than baking in a literal."
      expected actual;
  sized

(* Truncating or padding would put on the wire bytes the caller did not
   sign, hash or length-prefix. *)
let check_byte_field_size ~expected ~actual =
  if actual <> expected then Errors.byte_length ~expected ~actual

let check_nested_size ~at_most ~expected ~actual =
  if actual > expected then
    Fmt.invalid_arg "Wire.nested%s: region is %d bytes, value needs %d"
      (if at_most then "_at_most" else "")
      expected actual;
  if (not at_most) && actual <> expected then
    Fmt.invalid_arg "Wire.nested: expected %d bytes, got %d" expected actual

let rec has_wire_size_expr : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ -> true
  | Int8 | Int16 _ | Int32 _ | Int64 _ -> true
  | Float32 _ | Float64 _ -> true
  | Bits _ -> true
  | Unit -> true
  | Uint_var _ -> true
  | Byte_array _ | Byte_slice _ | Byte_array_where _ -> true
  | Single_elem _ -> true
  | Map { inner; _ } -> has_wire_size_expr inner
  | Enum { base; _ } -> has_wire_size_expr base
  | Where { inner; _ } -> has_wire_size_expr inner
  | Apply { typ; _ } -> has_wire_size_expr typ
  | Array { elem; _ } -> has_wire_size_expr elem
  | Codec { codec_fixed_size; _ } -> codec_fixed_size <> None
  | _ -> false

let rec nz : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ -> true
  | Int8 | Int16 _ | Int32 _ | Int64 _ -> true
  | Float32 _ | Float64 _ -> true
  | Bits _ -> true
  | Zeroterm -> true
  | Uint_var _ -> false (* a UINT8 byte-budget array in 3D *)
  | Zeroterm_at_most _ -> false
  | Byte_array _ | Byte_array_where _ | Byte_slice _ -> false
  | Unit -> false
  | All_bytes | All_zeros -> false
  | Array _ | Repeat _ -> false
  | Single_elem _ -> false
  | Optional _ | Optional_or _ -> false
  | Where { inner; _ } -> nz inner
  | Map { inner; _ } -> nz inner
  | Enum { base; _ } -> nz base
  | Apply { typ; _ } -> nz typ
  | Codec { codec_struct; _ } -> struct_nz codec_struct
  | Struct s -> struct_nz s
  | Casetype { tag; cases; _ } ->
      nz tag
      || List.for_all (fun (Case_branch { cb_inner; _ }) -> nz cb_inner) cases
  | Union { cases; _ } ->
      List.for_all (fun (Case_branch { cb_inner; _ }) -> nz cb_inner) cases
  | Type_ref _ | Qualified_ref _ | Der _ | Cbor _ -> false

and struct_nz (s : struct_) =
  List.exists (fun (Field f) -> nz f.field_typ) s.fields

(* An array element is fixed-width and read one at a time by the array loop.
   A sub-codec must also be [nz]: 3D projects the array as a byte-budget list
   of its struct, which does not extract over a possibly empty element. *)
let rec is_array_element : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ -> true
  | Int8 | Int16 _ | Int32 _ | Int64 _ -> true
  | Float32 _ | Float64 _ -> true
  (* EverParse rejects a zero-size array, so a byte span needs a positive
     literal size. [uint] and [uint_var] refuse a size below 1. *)
  | Uint_var { size = Int _; _ } -> true
  | Byte_array { size = Int n } | Byte_slice { size = Int n } -> n > 0
  | Codec { codec_fixed_size; codec_struct; _ } ->
      codec_fixed_size <> None && struct_nz codec_struct
  | Map { inner; _ } -> is_array_element inner
  | Where { inner; _ } -> is_array_element inner
  | Enum { base; _ } -> is_array_element base
  | _ -> false

let reject_non_array_element ~combinator t =
  if not (is_array_element t) then
    Fmt.invalid_arg
      "Wire.%s: element type is not a fixed-width array element -- 3D projects \
       %s as a count of fixed-size elements (a scalar, a byte span of at least \
       one byte, or a fixed-size sub-codec with at least one fixed-size \
       field); a nested region, refined span, zero-width span, variable inner, \
       or a sub-codec made only of byte-span fields has no array projection."
      combinator combinator

(* A self-delimiting inner decodes its own span, so an optional over one
   projects as a casetype on the gate rather than as a [byte-size] region. *)
let rec is_self_delimiting : type a. a typ -> bool = function
  | Codec _ -> true
  | Casetype _ -> true
  | Map { inner; _ } -> is_self_delimiting inner
  | Where { inner; _ } -> is_self_delimiting inner
  | Apply { typ; _ } -> is_self_delimiting typ
  | _ -> false

let reject_unprojectable_optional ~combinator t =
  if not (has_wire_size_expr t || is_self_delimiting t) then
    Fmt.invalid_arg
      "Wire.%s: inner type does not project to 3D -- it is neither byte-sized \
       nor self-delimiting."
      combinator combinator

let rec is_bitfield_element : type a. a typ -> bool = function
  | Bits _ -> true
  | Map { inner; _ } -> is_bitfield_element inner
  | Where { inner; _ } -> is_bitfield_element inner
  | Enum { base; _ } -> is_bitfield_element base
  | _ -> false

let reject_bitfield_element ~combinator t =
  if is_bitfield_element t then
    Fmt.invalid_arg
      "Wire.%s: a bitfield has no standalone element form (bits are packed \
       within an enclosing word); it cannot be an element of %s."
      combinator combinator

let rec is_greedy : type a. a typ -> bool = function
  | All_bytes | All_zeros -> true
  | Map { inner; _ } -> is_greedy inner
  | Where { inner; _ } -> is_greedy inner
  | Enum { base; _ } -> is_greedy base
  | _ -> false

let reject_greedy_case_body t =
  if is_greedy t then
    invalid_arg
      "Wire.casetype: a case body cannot be a bare all_bytes / all_zeros \
       greedy field; it has no determinate type. Wrap it in a sub-codec."

let rec ends_greedy : type a. a typ -> bool =
 fun t ->
  is_greedy t
  ||
  match t with
  | Codec { codec_struct; _ } -> struct_ends_greedy codec_struct
  | Casetype { cases; _ } ->
      List.exists
        (fun (Case_branch { cb_inner; _ }) -> ends_greedy cb_inner)
        cases
  | Map { inner; _ } -> ends_greedy inner
  | Where { inner; _ } -> ends_greedy inner
  | Enum { base; _ } -> ends_greedy base
  | Optional { present = Bool false; _ }
  | Optional_or { present = Bool false; _ } ->
      false
  | Optional { inner; _ } -> ends_greedy inner
  | Optional_or { inner; _ } -> ends_greedy inner
  | _ -> false

and struct_ends_greedy (s : struct_) =
  match List.rev s.fields with
  | Field f :: _ -> ends_greedy f.field_typ
  | [] -> false

let byte_array ~size =
  Byte_array { size = literal_size ~combinator:"byte_array" size }

let byte_array_where_counter = Atomic.make 0
let elt_var_prefix = "__elt_"

let byte_array_where ~size ~per_byte =
  let n = Atomic.fetch_and_add byte_array_where_counter 1 in
  let elt_var = elt_var_prefix ^ string_of_int n in
  let cond = per_byte (Ref (I, elt_var)) in
  Byte_array_where
    {
      size = literal_size ~combinator:"byte_array_where" size;
      elt_var;
      cond;
      test = Atomic.make None;
    }

let synth_name_of_elt_var ev =
  let plen = String.length elt_var_prefix in
  if String.length ev > plen && String.sub ev 0 plen = elt_var_prefix then
    "_RefByte_" ^ String.sub ev plen (String.length ev - plen)
  else "_RefByte_" ^ ev

let byte_slice ~size =
  Byte_slice { size = literal_size ~combinator:"byte_slice" size }

let optional present inner =
  reject_bitfield_element ~combinator:"optional" inner;
  reject_unprojectable_optional ~combinator:"optional" inner;
  Optional { present; inner }

let optional_or present ~default inner =
  reject_bitfield_element ~combinator:"optional_or" inner;
  reject_unprojectable_optional ~combinator:"optional_or" inner;
  Optional_or { present; inner; default }

(* 3D's [elem[:byte-size size]] parses elements until the budget is spent, so
   unlike an array element a repeat element may vary in size. *)
let repeat ~size elem =
  reject_decoration ~combinator:"repeat" elem;
  reject_bitfield_element ~combinator:"repeat" elem;
  Repeat { size = literal_size ~combinator:"repeat" size; elem; seq = seq_list }

let repeat_seq seq ~size elem =
  reject_decoration ~combinator:"repeat_seq" elem;
  reject_bitfield_element ~combinator:"repeat_seq" elem;
  Repeat { size = literal_size ~combinator:"repeat_seq" size; elem; seq }

let nested ~size elem =
  reject_bitfield_element ~combinator:"nested" elem;
  Single_elem
    { size = literal_size ~combinator:"nested" size; elem; at_most = false }

let nested_at_most ~size elem =
  reject_bitfield_element ~combinator:"nested_at_most" elem;
  Single_elem
    {
      size = literal_size ~combinator:"nested_at_most" size;
      elem;
      at_most = true;
    }

(* Whether the integer view of [t] can be negative: {!int_view} reads an
   unsigned integer and a 64-bit one as unsigned, as 3D does. *)
let rec int_view_signed : type a. a typ -> bool = function
  | Int8 | Int16 _ | Int32 _ -> true
  | Enum { base; _ } -> int_view_signed base
  | Where { inner; _ } -> int_view_signed inner
  | Single_elem { elem; _ } -> int_view_signed elem
  | Apply { typ; _ } -> int_view_signed typ
  | Map { inner; _ } -> int_view_signed inner
  | _ -> false

let reject_negative_case ~combinator name cases base =
  if not (int_view_signed base) then
    match List.find_opt (fun (_, v) -> v < 0) cases with
    | None -> ()
    | Some (c, v) ->
        Fmt.invalid_arg
          "Wire.%s %s: the case %S is %d, which its base never reads: an \
           unsigned or 64-bit integer reads as unsigned"
          combinator name c v

let enum name cases base =
  reject_non_integer ~combinator:"enum" base;
  reject_negative_case ~combinator:"enum" name cases base;
  Enum { name; cases; base; closed = true }

let enum_open name cases base =
  reject_non_integer ~combinator:"enum_open" base;
  reject_negative_case ~combinator:"enum_open" name cases base;
  Enum { name; cases; base; closed = false }

let variants name cases base =
  reject_non_integer ~combinator:"variants" base;
  let to_int = to_int base and of_int = of_int base in
  let enum_cases = List.mapi (fun i (s, _) -> (s, i)) cases in
  let arr = Array.of_list (List.map snd cases) in
  let len = Array.length arr in
  (* The closed enum below rejects a value outside [0, len) before [decode]
     runs. *)
  let decode v =
    let n = to_int v in
    if n >= 0 && n < len then arr.(n)
    else
      raise_unplaced (Invalid_enum { value = n; valid = List.init len Fun.id })
  in
  let encode v =
    let i = variants_lookup arr v 0 in
    if i < 0 then Fmt.invalid_arg "Wire.variants %s: unknown variant" name
    else of_int i
  in
  map decode encode (enum name enum_cases base)

type ('a, 'k) case_def =
  | Case_def : {
      cd_index : 'k option;
      cd_inner : 'w typ;
      cd_inject : 'w -> 'a;
      cd_project : 'a -> 'w option;
    }
      -> ('a, 'k) case_def
  | Default_def : {
      dd_inner : 'w typ;
      dd_inject : 'k -> 'w -> 'a;
      dd_project : 'a -> ('k * 'w) option;
    }
      -> ('a, 'k) case_def

let case ?index inner ~inject ~project =
  Case_def
    {
      cd_index = index;
      cd_inner = inner;
      cd_inject = inject;
      cd_project = project;
    }

let default inner ~inject ~project =
  Default_def { dd_inner = inner; dd_inject = inject; dd_project = project }

(* EverParse types the constants of a 3D [enum] at the little-endian width, so
   it rejects an enum over a big-endian base ("Expected UINT16BE, got
   UINT16"). *)
let enum_base_is_be : type a. a typ -> bool = function
  | Uint16 Big | Uint32 Big | Uint64 Big -> true
  | Int16 Big | Int32 Big | Int64 Big -> true
  | Uint_var { endian = Big; _ } -> true
  | _ -> false

(* A 3D [switch] dispatches on a 3D type: a [Uint_var] tag prints as
   [UINTBE(n)], which is none, and an enum over a big-endian base has no 3D
   enum to name the case labels. *)
let rec reject_unprojectable_casetype_tag : type k. k typ -> unit = function
  | Uint_var _ ->
      invalid_arg
        "Wire.casetype: a [uint size] or [uint_var size] tag has no 3D \
         projection; use a fixed-width integer, bitfield, or enum tag."
  | Enum { base; _ } when enum_base_is_be base ->
      invalid_arg
        "Wire.casetype: an enum over a big-endian base has no 3D casetype-tag \
         projection; use a little-endian or 1-byte enum base."
  | Map { inner; _ } -> reject_unprojectable_casetype_tag inner
  | Where { inner; _ } -> reject_unprojectable_casetype_tag inner
  | _ -> ()

exception Wide_value of int64

let wide_value = function
  | Some w -> raise_notrace (Wide_value w)
  | None -> not_an_integer ()

(* The label 3D's switch gives the case of tag [k]: [k] on the wire. *)
let case_label : type k. k typ -> k -> case_label =
 fun tag k ->
  match int_view ~fail:wide_value tag k with
  | n -> Label n
  | exception Wide_value w -> Wide w

let resolve_case : type a k.
    combinator:string -> k typ -> (a, k) case_def -> (a, k) case_branch =
 fun ~combinator tag -> function
  | Case_def { cd_index; cd_inner; cd_inject; cd_project } ->
      reject_decoration ~combinator cd_inner;
      reject_greedy_case_body cd_inner;
      let tag_val =
        match cd_index with
        | Some k -> k
        | None ->
            Fmt.invalid_arg
              "Wire.%s: every case must supply an explicit [~index]" combinator
      in
      Case_branch
        {
          cb_tag = Some tag_val;
          cb_label = case_label tag tag_val;
          cb_inner = cd_inner;
          cb_inject = (fun _matched body -> cd_inject body);
          cb_project =
            (fun a -> Option.map (fun w -> (tag_val, w)) (cd_project a));
        }
  | Default_def { dd_inner; dd_inject; dd_project } ->
      reject_decoration ~combinator dd_inner;
      reject_greedy_case_body dd_inner;
      Case_branch
        {
          cb_tag = None;
          cb_label = Default;
          cb_inner = dd_inner;
          cb_inject = dd_inject;
          cb_project = dd_project;
        }

let casetype name tag defs =
  if not (is_int_representable tag) then
    invalid_arg
      "Wire.casetype: the tag must be integer-valued, as 3D's switch \
       dispatches on an integer";
  reject_unprojectable_casetype_tag tag;
  Casetype
    {
      name;
      tag;
      cases = List.map (resolve_case ~combinator:"casetype" tag) defs;
    }

let union name ~tag ~on defs =
  if not (is_int_representable tag) then
    invalid_arg "Wire.Field.union: the tag field must be integer-valued";
  reject_unprojectable_casetype_tag tag;
  let cases = List.map (resolve_case ~combinator:"union" tag) defs in
  (* [on] is a native int, which a case of a wider index never equals. *)
  if
    List.exists
      (fun (Case_branch { cb_label; _ }) ->
        match cb_label with Wide _ -> true | Default | Label _ -> false)
      cases
  then
    invalid_arg
      "Wire.Field.union: a case index does not fit this platform's native int, \
       which [on] evaluates to";
  Union { name; tag; on; cases }

let field name ?constraint_ ?action ?doc typ =
  Field
    {
      field_name = Some name;
      field_typ = typ;
      constraint_;
      action;
      field_doc = doc;
    }

let anon_field typ =
  Field
    {
      field_name = None;
      field_typ = typ;
      constraint_ = None;
      action = None;
      field_doc = None;
    }

let struct_ name fields = { name; params = []; where = None; fields }
let struct_name (s : struct_) = s.name
let struct_typ s = Struct s
let field_names s = List.filter_map (fun (Field f) -> f.field_name) s.fields

let struct_project s ~name ~keep =
  let keep_names = List.filter_map (fun (Field f) -> f.field_name) keep in
  let fields =
    List.map
      (fun (Field f) ->
        match f.field_name with
        | Some n when List.mem n keep_names -> Field f
        | _ ->
            Field
              { f with field_name = None; constraint_ = None; action = None })
      s.fields
  in
  { s with name; fields }

let param name typ =
  { param_name = name; param_typ = Pack_typ typ; mutable_ = false }

let mutable_param name typ =
  { param_name = name; param_typ = Pack_typ typ; mutable_ = true }

let param_struct name params ?where fields = { name; params; where; fields }

let apply typ args =
  reject_decoration ~combinator:"apply" typ;
  Apply { typ; args = List.map (fun e -> Pack_expr e) args }

let type_ref name = Type_ref name
let qualified_ref module_ name = Qualified_ref { module_; name }
let on_success stmts = Success stmts
let on_act stmts = Act stmts
let assign (p : ('a, param_output) param_handle) e = Assign (p, e)
let return_bool e = Return e
let abort = Abort
let action_if cond then_ else_ = If (cond, then_, else_)
let var name e = Var (name, e)

type decl =
  | Typedef of {
      entrypoint : bool;
      export : bool;
      output : bool;
      extern_ : bool;
      doc : string option;
      struct_ : struct_;
    }
  | Define of { name : string; value : int }
  | Extern_fn of { name : string; params : param list; ret : packed_typ }
  | Extern_probe of { init : bool; name : string }
  | Enum_decl of {
      name : string;
      cases : (string * int) list;
      base : packed_typ;
    }
  | Casetype_decl of {
      name : string;
      params : param list;
      tag : packed_typ;
      cases : (packed_expr option * packed_typ) list;
    }

let typedef ?(entrypoint = false) ?(export = false) ?(output = false)
    ?(extern_ = false) ?doc struct_ =
  Typedef { entrypoint; export; output; extern_; doc; struct_ }

let define name value = Define { name; value }
let extern_fn name params ret = Extern_fn { name; params; ret = Pack_typ ret }
let extern_probe ?(init = false) name = Extern_probe { init; name }
let enum_decl name cases base = Enum_decl { name; cases; base = Pack_typ base }

type decl_case = packed_expr option * packed_typ

let decl_case tag typ = (Some (Pack_expr (Int tag)), Pack_typ typ)
let decl_default typ = (None, Pack_typ typ)

let casetype_decl name params tag cases =
  Casetype_decl { name; params; tag = Pack_typ tag; cases }

type module_ = { doc : string option; decls : decl list }
