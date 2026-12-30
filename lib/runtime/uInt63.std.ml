(* The carrier of [uint] and [uint_var], at most 56 bits: [Optint.Int63], the
   native [int] on a 64-bit host and a boxed [int64] where it is narrower. *)

module I = Optint.Int63

type t = I.t

let pp = I.pp
let zero = I.zero
let min_int = I.zero
let max_int = I.max_int
let equal = I.equal
let compare = I.compare

let int_eq : (t, int) Type.eq option =
  match I.is_immediate with True -> Some Type.Equal | False -> None

(* A negative value, or one wider than the [size]-byte field, would lose its
   high bits and write another legal number, so encoding refuses it. *)
let check_encode ~size v =
  let too_wide =
    size < 8 && I.compare v (I.shift_left I.one (8 * max size 0)) >= 0
  in
  if I.compare v I.zero < 0 || too_wide then
    invalid_arg
      ("Wire.encode: value " ^ I.to_string v ^ " does not fit an unsigned "
     ^ string_of_int size ^ "-byte field")

let to_int = I.to_int

let to_int_opt v =
  let n = I.to_int v in
  if I.equal (I.of_int n) v then Some n else None

let unsafe_of_int = I.of_int

(* Every non-negative [int] is in range: the native [int] is at most 63 bits
   wide, the width of the carrier. *)
let of_int n =
  if n < 0 then
    invalid_arg
      ("Wire.UInt63.of_int: " ^ string_of_int n
     ^ " is not an unsigned 63-bit value");
  I.of_int n

let of_int_opt n = if n < 0 then None else Some (I.of_int n)

(* A 7-byte value needs 56 bits: a narrower native [int] reads through
   [Int64]. *)
let int_holds_7_bytes = Sys.int_size > 56

let int_be buf off size =
  let v = ref 0 in
  for i = 0 to size - 1 do
    v := (!v lsl 8) lor Bytes.get_uint8 buf (off + i)
  done;
  !v

let int_le buf off size =
  let v = ref 0 in
  for i = size - 1 downto 0 do
    v := (!v lsl 8) lor Bytes.get_uint8 buf (off + i)
  done;
  !v

let int64_be buf off size =
  let v = ref 0L in
  for i = 0 to size - 1 do
    v :=
      Int64.logor (Int64.shift_left !v 8)
        (Int64.of_int (Bytes.get_uint8 buf (off + i)))
  done;
  !v

let int64_le buf off size =
  let v = ref 0L in
  for i = size - 1 downto 0 do
    v :=
      Int64.logor (Int64.shift_left !v 8)
        (Int64.of_int (Bytes.get_uint8 buf (off + i)))
  done;
  !v

let be buf off ~size =
  if int_holds_7_bytes then I.of_int (int_be buf off size)
  else I.of_int64 (int64_be buf off size)

let le buf off ~size =
  if int_holds_7_bytes then I.of_int (int_le buf off size)
  else I.of_int64 (int64_le buf off size)

let byte_at v i =
  Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * i)) 0xFFL)

(* Every encoder writes a [uint] or [uint_var] through here, so the width
   check is here. *)
let set_be buf off ~size v =
  check_encode ~size v;
  let v = I.to_int64 v in
  for i = 0 to size - 1 do
    Bytes.set_uint8 buf (off + i) (byte_at v (size - 1 - i))
  done

let set_le buf off ~size v =
  check_encode ~size v;
  let v = I.to_int64 v in
  for i = 0 to size - 1 do
    Bytes.set_uint8 buf (off + i) (byte_at v i)
  done
