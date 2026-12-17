open Dsl

let raise_no_matching_case () =
  invalid_arg "Wire.casetype: encoding a value no case matches"

(* Membership in a closed [enum], the one rule decode and encode share. *)
let enum_values cases = List.map snd cases

(* Decode scans the case list and builds the [valid] list of [Invalid_enum]
   only on failure: a repeat's element count is the sender's choice, so a
   member allocates nothing. *)
let rec enum_case_member cases (v : int) =
  match cases with
  | [] -> false
  | (_, x) :: rest -> x = v || enum_case_member rest v

let check_enum_decode ~at ~cases v =
  if not (enum_case_member cases v) then
    raise_invalid_enum ~at ~value:v ~valid:(enum_values cases)

let check_enum_encode = Errors.check_enum

(* [all_zeros] decodes only zero bytes, so a padding value carrying anything
   else round-trips to [Non_zero_padding]. *)
let check_all_zeros_encode s =
  String.iteri
    (fun i c ->
      if c <> '\000' then
        Fmt.invalid_arg
          "Wire.encode: all_zeros expected a zero byte at offset %d, got 0x%02x"
          i (Char.code c))
    s

let check_where_encode cond ok =
  if not ok then
    Fmt.invalid_arg "Wire.encode: value violates its where constraint %a"
      Pp_3d.pp_expr cond

(* A [zeroterm] string ends at its first NUL, so a value carrying one decodes
   back truncated. *)
let check_zeroterm_encode s =
  if String.contains s '\000' then
    invalid_arg "Wire.encode: zeroterm string contains a NUL byte"

(* [zeroterm_at_most] writes the string, its NUL and zero padding into a fixed
   region, so the value has to leave room for the terminator. *)
let check_zeroterm_region ~region ~len =
  if len + 1 > region then
    Fmt.invalid_arg
      "Wire.encode: zeroterm string needs %d bytes but region is %d" (len + 1)
      region

let check_unsigned_encode = Errors.check_unsigned
let set_int32_le = SInt32.set_le
let set_int32_be = SInt32.set_be
