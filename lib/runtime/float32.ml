(* A binary32 signalling NaN has its exponent all ones, its quiet bit clear and
   a payload that is not zero. The hardware widens it to a quiet binary64 NaN;
   here its 23 bits of mantissa become the top 23 of the binary64 one, as they
   do for a quiet NaN, and its quiet bit stays clear. *)

type t = float

let[@inline] of_bits b =
  if
    Int32.logand b 0x7FC0_0000l = 0x7F80_0000l
    && Int32.logand b 0x003F_FFFFl <> 0l
  then
    Int64.float_of_bits
      (Int64.logor
         (Int64.shift_left (Int64.of_int32 (Int32.logand b Int32.min_int)) 32)
         (Int64.logor 0x7FF0_0000_0000_0000L
            (Int64.shift_left (Int64.of_int32 (Int32.logand b 0x007F_FFFFl)) 29)))
  else Int32.float_of_bits b

let[@inline] to_bits x =
  let d = Int64.bits_of_float x in
  let payload =
    Int64.to_int32
      (Int64.shift_right_logical (Int64.logand d 0x000F_FFFF_FFFF_FFFFL) 29)
  in
  if
    Int64.logand d 0x7FF8_0000_0000_0000L = 0x7FF0_0000_0000_0000L
    && payload <> 0l
  then
    Int32.logor
      (Int32.logand
         (Int64.to_int32 (Int64.shift_right_logical d 32))
         Int32.min_int)
      (Int32.logor 0x7F80_0000l payload)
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
