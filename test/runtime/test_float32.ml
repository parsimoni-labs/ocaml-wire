(* Tests for Float32: the bits of every binary32 value come back, a NaN's too,
   and every other value converts as the Int32 conversions do. *)

open Wire_runtime

let is_nan b =
  Int32.logand b 0x7F80_0000l = 0x7F80_0000l
  && Int32.logand b 0x007F_FFFFl <> 0l

(* The binary64 NaN of the binary32 one [b], computed on integers: a hardware
   conversion keeps the payload on some architectures only. *)
let widened b =
  let sign = if b < 0l then Int64.min_int else 0L in
  Int64.logor sign
    (Int64.logor 0x7FF0_0000_0000_0000L
       (Int64.shift_left (Int64.of_int32 (Int32.logand b 0x007F_FFFFl)) 29))

let check_bits b =
  let x = Float32.of_bits b in
  Alcotest.(check int32) (Fmt.str "%08lx comes back" b) b (Float32.to_bits x);
  Alcotest.(check int64)
    (Fmt.str "%08lx widened" b)
    (if is_nan b then widened b else Int64.bits_of_float (Int32.float_of_bits b))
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
   payload is only in its low 29 bits becomes a quiet NaN of its sign, not an
   infinity. *)
let narrowing () =
  List.iter
    (fun x ->
      Alcotest.(check int32)
        (Fmt.str "%h" x) (Int32.bits_of_float x) (Float32.to_bits x))
    [ 0.1; -1e300; 1e-300; Float.pi; Float.nan; Float.infinity ];
  List.iter
    (fun (low, quiet) ->
      Alcotest.(check int32)
        (Fmt.str "%Lx has a low payload" low)
        quiet
        (Float32.to_bits (Int64.float_of_bits low)))
    [
      (0x7FF0_0000_0000_0001L, 0x7FC0_0000l);
      (0xFFF0_0000_0000_0001L, 0xFFC0_0000l);
    ]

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
