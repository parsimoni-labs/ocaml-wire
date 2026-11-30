(* Tests for Float32: the bits of every binary32 value come back, a
   signalling NaN's too, and every other value converts as the Int32
   conversions do. *)

open Wire_runtime

let is_nan b =
  Int32.logand b 0x7F80_0000l = 0x7F80_0000l
  && Int32.logand b 0x007F_FFFFl <> 0l

let signalling b = is_nan b && Int32.logand b 0x0040_0000l = 0l

let check_bits b =
  let x = Float32.of_bits b in
  Alcotest.(check int32) (Fmt.str "%08lx comes back" b) b (Float32.to_bits x);
  if signalling b then
    Alcotest.(check bool) (Fmt.str "%08lx is a NaN" b) true (Float.is_nan x)
  else
    Alcotest.(check int64)
      (Fmt.str "%08lx as Int32.float_of_bits" b)
      (Int64.bits_of_float (Int32.float_of_bits b))
      (Int64.bits_of_float x)

let edges =
  [
    0l;
    0x8000_0000l;
    0x0000_0001l;
    0x007F_FFFFl;
    0x3F80_0000l;
    0x7F7F_FFFFl;
    0x7F80_0000l;
    0xFF80_0000l;
    0x7F80_0001l;
    0xFF80_0001l;
    0x7F9C_0019l;
    0x7FBF_FFFFl;
    0x7FC0_0000l;
    0x7FC1_2345l;
    0xFFFF_FFFFl;
  ]

let edges_test () = List.iter check_bits edges

let random () =
  Random.init 42;
  let sign () = if Random.bool () then Int32.min_int else 0l in
  for _ = 1 to 20_000 do
    check_bits (Int32.logor (sign ()) (Random.int32 Int32.max_int));
    check_bits
      (Int32.logor (sign ())
         (Int32.logor 0x7F80_0000l (Random.int32 0x007F_FFFFl)))
  done

(* A float that is not the widening of a binary32 rounds as
   [Int32.bits_of_float] rounds it, and a signalling binary64 NaN whose
   payload is only in its low 29 bits becomes the quiet NaN the hardware
   gives, not an infinity. *)
let narrowing () =
  List.iter
    (fun x ->
      Alcotest.(check int32)
        (Fmt.str "%h" x) (Int32.bits_of_float x) (Float32.to_bits x))
    [ 0.1; -1e300; 1e-300; Float.pi; Float.nan; Float.infinity ];
  let low = Int64.float_of_bits 0x7FF0_0000_0000_0001L in
  Alcotest.(check int32)
    "a low payload" (Int32.bits_of_float low) (Float32.to_bits low);
  Alcotest.(check bool)
    "a low payload is a NaN" true
    (is_nan (Float32.to_bits low))

let printer () =
  let str x = Fmt.str "%a" Float32.pp x in
  Alcotest.(check string) "1.5" "1.5" (str 1.5);
  Alcotest.(check string)
    "a signalling NaN" "nan:7f9c0019"
    (str (Float32.of_bits 0x7F9C_0019l))

let suite =
  ( "float32",
    [
      Alcotest.test_case "at the edges" `Quick edges_test;
      Alcotest.test_case "random bits" `Quick random;
      Alcotest.test_case "narrowing a float" `Quick narrowing;
      Alcotest.test_case "printing" `Quick printer;
    ] )
