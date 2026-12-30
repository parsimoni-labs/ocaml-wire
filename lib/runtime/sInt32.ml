type t = Carrier.t

let pp = Carrier.pp
let zero = Carrier.zero
let min_int = Carrier.of_int32 Int32.min_int
let max_int = Carrier.of_int32 Int32.max_int
let compare a b = Carrier.compare a b
let equal a b = Carrier.equal a b
let mask16 = Carrier.of_int 0xFFFF

(* Matching on [Carrier.is_immediate] lets each conversion use the native
   [int] where [Carrier.t] is one, so a read is one load and no call. *)
let le buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Bytes.get_int32_le buf off)
  | False -> Bytes.get_int32_le buf off

let be buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Bytes.get_int32_be buf off)
  | False -> Bytes.get_int32_be buf off

(* A wide native [int] holds numbers an int32 field cannot, and truncating
   one would write another legal value, so encoding refuses it. *)
let check_encode v =
  if compare v min_int < 0 || compare v max_int > 0 then
    invalid_arg
      ("Wire.encode: value " ^ Carrier.to_string v
     ^ " does not fit a signed 32-bit field")

(* Exact: every [t] holds a signed 32-bit value. *)
let[@inline] to_int32 (v : t) : int32 =
  match Carrier.is_immediate with True -> Int32.of_int v | False -> v

let[@inline] of_int32 (n : int32) : t =
  match Carrier.is_immediate with True -> Int32.to_int n | False -> n

let low16 v = Carrier.to_int (Carrier.logand v mask16)
let high16 v = low16 (Carrier.shift_right_logical v 16)

(* Every encoder writes an int32 through here, so the width check is here. *)
let set_le buf off v =
  check_encode v;
  Bytes.set_uint16_le buf off (low16 v);
  Bytes.set_uint16_le buf (off + 2) (high16 v)

let set_be buf off v =
  check_encode v;
  Bytes.set_uint16_be buf off (high16 v);
  Bytes.set_uint16_be buf (off + 2) (low16 v)

(* Optint's emulated conversions assume 31-bit ints and lose the sign on
   JavaScript's 32-bit ones. *)
let to_int v =
  if Sys.int_size = 32 then Int32.to_int (to_int32 v) else Carrier.to_int v

(* [Int32.to_int] truncates where the native [int] is narrower than 32 bits,
   which the round trip detects. *)
let to_int_opt v =
  let w = to_int32 v in
  let i = Int32.to_int w in
  if Int32.equal (Int32.of_int i) w then Some i else None

let in_range v = compare v min_int >= 0 && compare v max_int <= 0

let of_int n =
  if Sys.int_size <= 32 then of_int32 (Int32.of_int n)
  else
    let v = Carrier.of_int n in
    if not (in_range v) then
      invalid_arg
        ("Wire.SInt32.of_int: " ^ string_of_int n
       ^ " is not a signed 32-bit value");
    v

let of_int_opt n =
  if Sys.int_size <= 32 then Some (of_int32 (Int32.of_int n))
  else
    let v = Carrier.of_int n in
    if in_range v then Some v else None

let unsafe_le buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Unchecked.i32le buf off)
  | False -> Unchecked.i32le buf off

let unsafe_be buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Unchecked.i32be buf off)
  | False -> Unchecked.i32be buf off

let int_eq : (t, int) Type.eq option =
  match Carrier.is_immediate with True -> Some Type.Equal | False -> None
