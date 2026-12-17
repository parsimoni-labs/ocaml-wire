(* [UInt63] for OxCaml, which targets only 64-bit hosts: [Optint.Int63.t] is
   the native [int] there, and the operations are written on it, because
   [optint]'s interface cannot say its functions are [portable]. *)

type t = Optint.Int63.t

let eq : (t, int) Type.eq =
  match Optint.Int63.is_immediate with
  | True -> Type.Equal
  | False -> invalid_arg "Wire_runtime.UInt63: no 63-bit int"

let int_eq = Some eq
let[@inline] to_int (v : t) : int = match eq with Type.Equal -> v
let[@inline] unsafe_of_int (n : int) : t = match eq with Type.Equal -> n

let v n =
  if n < 0 then
    invalid_arg
      ("Wire.UInt63.v: " ^ string_of_int n ^ " is not an unsigned 63-bit value");
  unsafe_of_int n

let v_opt n = if n < 0 then None else Some (unsafe_of_int n)
let pp ppf v = Format.pp_print_int ppf (to_int v)
let zero = unsafe_of_int 0
let min_int = zero
let max_int = unsafe_of_int Stdlib.max_int
let equal a b = Int.equal (to_int a) (to_int b)
let compare a b = Int.compare (to_int a) (to_int b)
let to_int_opt v = Some (to_int v)

let check_encode ~size v =
  let v = to_int v in
  let too_wide = size < 8 && v >= 1 lsl (8 * max size 0) in
  if v < 0 || too_wide then
    invalid_arg
      ("Wire.encode: value " ^ string_of_int v ^ " does not fit an unsigned "
     ^ string_of_int size ^ "-byte field")

let be buf off ~size =
  let v = ref 0 in
  for i = 0 to size - 1 do
    v := (!v lsl 8) lor Bytes.get_uint8 buf (off + i)
  done;
  unsafe_of_int !v

let le buf off ~size =
  let v = ref 0 in
  for i = size - 1 downto 0 do
    v := (!v lsl 8) lor Bytes.get_uint8 buf (off + i)
  done;
  unsafe_of_int !v

let set_be buf off ~size v =
  check_encode ~size v;
  let v = to_int v in
  for i = 0 to size - 1 do
    Bytes.set_uint8 buf (off + i) ((v lsr (8 * (size - 1 - i))) land 0xff)
  done

let set_le buf off ~size v =
  check_encode ~size v;
  let v = to_int v in
  for i = 0 to size - 1 do
    Bytes.set_uint8 buf (off + i) ((v lsr (8 * i)) land 0xff)
  done
