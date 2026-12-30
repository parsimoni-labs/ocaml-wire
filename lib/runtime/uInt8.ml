type t = int

let min_int = 0
let max_int = 0xFF
let zero = 0
let equal : t -> t -> bool = Int.equal
let compare : t -> t -> int = Int.compare
let pp = Format.pp_print_int

(* The one place the range is checked: every other path takes a [t]. *)
let[@inline never] out_of_range n =
  invalid_arg
    ("Wire.UInt8.of_int: " ^ string_of_int n ^ " is not an unsigned 8-bit value")

let[@inline] of_int n = if n lsr 8 <> 0 then out_of_range n else n
let of_int_opt n = if n < min_int || n > max_int then None else Some n
let to_int n = n

include Prims.Identity

let get buf off = Bytes.get_uint8 buf off
let set buf off n = Bytes.set_uint8 buf off n
let unsafe_get = Unchecked.u8
let int_eq : (t, int) Type.eq = Type.Equal
