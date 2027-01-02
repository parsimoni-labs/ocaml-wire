type t = Carrier.t

(* On a native [int] wider than 32 bits every uint32 is non-negative and the
   order is the natural one; on an [int32] carrier a value with bit 31 set is
   negative, so the comparison is unsigned. *)
let compare =
  if Sys.int_size > 32 then Carrier.compare
  else fun a b ->
    Int32.unsigned_compare (Carrier.to_int32 a) (Carrier.to_int32 b)

let equal a b = Carrier.equal a b
let zero = Carrier.zero
let pp = Carrier.pp
let mask16 = Carrier.of_int 0xFFFF

(* Computed at run time: an 0xFFFF_FFFF int literal lands in the bytecode as
   an out-of-range constant on a narrow-int target (wasm_of_ocaml warns). *)
let mask32 = Int64.to_int 0xFFFF_FFFFL
let field_mask = Carrier.of_int mask32

(* A wide native [int] holds numbers a uint32 field cannot, and masking one
   would write another legal value, so encoding refuses it. *)
let check_encode v =
  if not (Carrier.equal (Carrier.logand v field_mask) v) then
    invalid_arg
      ("Wire.encode: value " ^ Carrier.to_string v
     ^ " does not fit an unsigned 32-bit field")

let le buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Bytes.get_int32_le buf off) land mask32
  | False -> Bytes.get_int32_le buf off

let be buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Bytes.get_int32_be buf off) land mask32
  | False -> Bytes.get_int32_be buf off

let low16 v = Carrier.to_int (Carrier.logand v mask16)

(* Every encoder writes a uint32 through here, so the width check is
   here. *)
let set_le buf off v =
  check_encode v;
  Bytes.set_uint16_le buf off (low16 v);
  Bytes.set_uint16_le buf (off + 2) (low16 (Carrier.shift_right_logical v 16))

let set_be buf off v =
  check_encode v;
  Bytes.set_uint16_be buf off (low16 (Carrier.shift_right_logical v 16));
  Bytes.set_uint16_be buf (off + 2) (low16 v)

let to_int v = Carrier.to_int v

(* Where the native [int] is 32 bits or fewer, a value with bit 31 set (or bit
   30, on a 31-bit [int]) is past [max_int]. *)
let to_int_opt v =
  if Sys.int_size > 32 then Some (Carrier.to_int v)
  else
    let w = Carrier.to_int32 v in
    let i = Int32.to_int w in
    if Int32.compare w 0l >= 0 && Int32.equal (Int32.of_int i) w then Some i
    else None

(* Refuses a number the field cannot hold, which masking would turn into
   another legal value. *)
let of_int n =
  let v = Carrier.of_int (n land mask32) in
  if not (Carrier.equal (Carrier.of_int n) v) then
    invalid_arg
      ("Wire.UInt32.of_int: " ^ string_of_int n
     ^ " is not an unsigned 32-bit value");
  v

let of_int_opt n =
  let v = Carrier.of_int (n land mask32) in
  if Carrier.equal (Carrier.of_int n) v then Some v else None

let to_int32 (v : t) : int32 =
  match Carrier.is_immediate with True -> Int32.of_int v | False -> v

(* [Int32.to_int] keeps the sign, so a word with bit 31 set is masked to the
   value [le] decodes from the same bytes. *)
let of_int32 (n : int32) : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int n land mask32
  | False -> n

let min_int = zero
let max_int = of_int32 (-1l)

let unsafe_le buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Unchecked.i32le buf off) land mask32
  | False -> Unchecked.i32le buf off

let unsafe_be buf off : t =
  match Carrier.is_immediate with
  | True -> Int32.to_int (Unchecked.i32be buf off) land mask32
  | False -> Unchecked.i32be buf off

let int_eq : (t, int) Type.eq option =
  match Carrier.is_immediate with True -> Some Type.Equal | False -> None
