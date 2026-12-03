(* A NaN has its exponent all ones and a mantissa that is not zero, whose top
   bit is the quiet bit. Hardware conversions differ on it: x86 and arm64 set
   the quiet bit and keep the rest, RISC-V answers one NaN for all of them. So
   a NaN is converted here: the 23 bits of a binary32 mantissa are the top 23
   of the binary64 one. *)

type t = float

let[@inline] of_bits b =
  if Int32.logand b Int32.max_int > 0x7F80_0000l then
    Int64.float_of_bits
      (Int64.logor
         (Int64.shift_left (Int64.of_int32 (Int32.logand b Int32.min_int)) 32)
         (Int64.logor 0x7FF0_0000_0000_0000L
            (Int64.shift_left (Int64.of_int32 (Int32.logand b 0x007F_FFFFl)) 29)))
  else Int32.float_of_bits b

let[@inline] to_bits x =
  let d = Int64.bits_of_float x in
  if Int64.logand d Int64.max_int > 0x7FF0_0000_0000_0000L then
    let payload =
      Int64.to_int32
        (Int64.shift_right_logical (Int64.logand d 0x000F_FFFF_FFFF_FFFFL) 29)
    in
    (* A payload only in the low 29 bits is lost: the NaN becomes quiet, since
       a mantissa of zero is an infinity. *)
    Int32.logor
      (Int32.logand
         (Int64.to_int32 (Int64.shift_right_logical d 32))
         Int32.min_int)
      (Int32.logor 0x7F80_0000l
         (if payload = 0l then 0x0040_0000l else payload))
  else Int32.bits_of_float x

let hex = "0123456789abcdef"

let pp ppf x =
  if Float.is_nan x then begin
    let b = to_bits x in
    Format.pp_print_string ppf "nan:";
    for i = 7 downto 0 do
      Format.pp_print_char ppf
        hex.[Int32.to_int
               (Int32.logand (Int32.shift_right_logical b (4 * i)) 15l)]
    done
  end
  else Format.pp_print_float ppf x
