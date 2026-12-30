type t = int64

(* [Int64.compare] would rank 0xFFFF_FFFF_FFFF_FFFF, the largest value, below
   zero. *)
let compare = Int64.unsigned_compare
let equal = Int64.equal
let zero = 0L
let min_int = 0L
let max_int = -1L

(* Unsigned decimal: past [Int64.max_int] the carrier is negative, so the
   last digit comes off with an unsigned division first. *)
let to_string v =
  if Int64.compare v 0L >= 0 then Int64.to_string v
  else
    Int64.to_string (Int64.unsigned_div v 10L)
    ^ Int64.to_string (Int64.unsigned_rem v 10L)

let pp ppf v = Format.pp_print_string ppf (to_string v)
let le = Bytes.get_int64_le
let be = Bytes.get_int64_be
let set_le = Bytes.set_int64_le
let set_be = Bytes.set_int64_be
let[@inline] to_int64 v = v
let[@inline] of_int64 v = v
let to_int = Int64.to_int
let to_int_opt = Int64.unsigned_to_int

(* Refuses a negative [int] rather than read it as a value above 2^63:
   [of_int64] reinterprets a bit pattern. *)
let of_int n =
  if n < 0 then
    invalid_arg
      ("Wire.UInt64.of_int: " ^ string_of_int n
     ^ " is not an unsigned 64-bit value");
  Int64.of_int n

let of_int_opt n = if n < 0 then None else Some (Int64.of_int n)
