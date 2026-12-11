(* Tests for wire.ml: decoding and encoding one value of each type. *)

open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

(* The struct [s] validated as it would be decoded, from the start of
   [input]. *)
let validate_struct s input =
  Wire.Private.(validate_struct (validator_of_struct s))
    (Bytes.of_string input) 0

let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s
let uint8_testable = Alcotest.testable UInt8.pp UInt8.equal
let uint16_testable = Alcotest.testable UInt16.pp UInt16.equal

let test_expr_equality_operators () =
  let module T = Wire.Private.Types in
  let x = int 1 in
  let y = int 2 in
  let check_eq = function
    | T.Eq (T.Int 1, T.Int 2) -> ()
    | T.Bool b -> Alcotest.failf "Expr.(=) fell back to OCaml equality: %b" b
    | _ -> Alcotest.fail "Expr.(=) did not build Eq"
  in
  let check_ne = function
    | T.Ne (T.Int 1, T.Int 2) -> ()
    | T.Bool b -> Alcotest.failf "Expr.(<>) fell back to OCaml inequality: %b" b
    | _ -> Alcotest.fail "Expr.(<>) did not build Ne"
  in
  check_eq Expr.(x = y);
  check_ne Expr.(x <> y)

(* -- Parsing tests -- *)

let test_parse_uint8 () =
  let input = "\x42" in
  match decode_typ uint8 input with
  | Ok v -> Alcotest.(check int) "uint8 value" 0x42 (UInt8.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let check_trailing_byte_error label = function
  | Error { Error.at = 1; field = []; kind = Trailing_bytes 1 } -> ()
  | Error e -> Alcotest.failf "%s: wrong error: %a" label Error.pp e
  | Ok _ -> Alcotest.failf "%s: accepted a trailing byte" label

let test_direct_consumption_modes () =
  let input = "\x2a\xff" in
  let check_value label = function
    | Ok v -> Alcotest.(check int) label 0x2a (UInt8.to_int v)
    | Error e -> Alcotest.failf "%s: %a" label Error.pp e
  in
  check_value "default prefix" (decode_typ uint8 input);
  check_value "explicit prefix" (decode_typ ~consume:`Prefix uint8 input);
  check_trailing_byte_error "string all" (decode_typ ~consume:`All uint8 input);
  check_trailing_byte_error "bytes all"
    (Codec.decode ~consume:`All (codec_of_typ uint8) (Bytes.of_string input)
       ~off:0);
  check_value "all consumed" (decode_typ ~consume:`All uint8 "\x2a");
  match decode_typ ~consume:`All zeroterm "ok\x00!" with
  | Error { Error.at = 3; field = []; kind = Trailing_bytes 1 } -> ()
  | Error e -> Alcotest.failf "variable all: wrong error: %a" Error.pp e
  | Ok _ -> Alcotest.fail "variable all: accepted a trailing byte"

let test_parse_uint16_le () =
  let input = "\x01\x02" in
  match decode_typ uint16 input with
  | Ok v -> Alcotest.(check int) "uint16 le value" 0x0201 (UInt16.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_uint16_be () =
  let input = "\x01\x02" in
  match decode_typ uint16be input with
  | Ok v -> Alcotest.(check int) "uint16 be value" 0x0102 (UInt16.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_uint32_le () =
  let input = "\x01\x02\x03\x04" in
  match decode_typ uint32 input with
  | Ok v -> Alcotest.(check int) "uint32 le value" 0x04030201 (UInt32.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_uint32_be () =
  let input = "\x01\x02\x03\x04" in
  match decode_typ uint32be input with
  | Ok v -> Alcotest.(check int) "uint32 be value" 0x01020304 (UInt32.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_uint64_le () =
  let input = "\x01\x02\x03\x04\x05\x06\x07\x08" in
  match decode_typ uint64 input with
  | Ok v ->
      Alcotest.(check int64)
        "uint64 le value" 0x0807060504030201L (UInt64.to_int64 v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_array () =
  let input = "\x01\x02\x03" in
  let t = array ~len:(int 3) uint8 in
  match decode_typ t input with
  | Ok v ->
      Alcotest.(check (list int))
        "array values" [ 1; 2; 3 ] (List.map UInt8.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_byte_array () =
  let input = "hello" in
  let t = byte_array ~size:(int 5) in
  match decode_typ t input with
  | Ok v -> Alcotest.(check string) "byte_array value" "hello" v
  | Error e -> Alcotest.failf "%a" Error.pp e

(* A zero-length byte_slice decodes to an empty slice. The slice constructor
   rejects a zero length, so the decoder used to raise [Invalid_argument]
   ("invalid slice") instead of yielding the empty slice. *)
let test_byte_slice_zero () =
  let t = byte_slice ~size:(int 0) in
  (match decode_typ t "" with
  | Ok s ->
      Alcotest.(check int)
        "decode_typ zero slice length" 0
        (Bytesrw.Bytes.Slice.length s)
  | Error e -> Alcotest.failf "decode_typ rejected zero slice: %a" Error.pp e);
  let c = Codec.v "BS0" (fun s -> s) Codec.[ (Field.v "s" t $ fun s -> s) ] in
  match Codec.decode c (Bytes.create 0) ~off:0 with
  | Ok s ->
      Alcotest.(check int)
        "codec zero slice length" 0
        (Bytesrw.Bytes.Slice.length s)
  | Error e -> Alcotest.failf "codec rejected zero slice: %a" Error.pp e

let overwrite_first slice =
  Bytes.set
    (Bytesrw.Bytes.Slice.bytes slice)
    (Bytesrw.Bytes.Slice.first slice)
    'X'

let test_byte_slice_input_ownership () =
  let large_source = Bytes.make (1024 * 1024) '\x2a' in
  let c = codec_of_typ uint8 in
  ignore (decode_ok (Codec.decode c large_source ~off:0) : UInt8.t);
  let before = Gc.allocated_bytes () in
  ignore (decode_ok (Codec.decode c large_source ~off:0) : UInt8.t);
  let allocated = Gc.allocated_bytes () -. before in
  Fmt.kstr
    (fun msg -> Alcotest.(check bool) msg true (allocated < 4096.))
    "scalar decode does not copy a 1 MiB buffer (allocated %.0f bytes)"
    allocated;
  let typ = byte_slice ~size:(int 3) in
  let source = Bytes.of_string "abc" in
  overwrite_first (decode_ok (Codec.decode (codec_of_typ typ) source ~off:0));
  Alcotest.(check bytes)
    "mutable byte input remains aliased" (Bytes.of_string "Xbc") source

let test_int8_negative () =
  let buf = Bytes.of_string "\xFE" in
  Alcotest.(check int)
    "-2" (-2)
    (SInt8.to_int (decode_ok (Codec.decode (codec_of_typ int8) buf ~off:0)))

let test_int8_full_range () =
  for i = -128 to 127 do
    let s = encode_typ int8 (SInt8.v i) in
    Alcotest.(check int)
      (Fmt.str "%d" i) i
      (SInt8.to_int (decode_ok (decode_typ int8 s)))
  done

let test_int16be_negative () =
  let buf = Bytes.of_string "\xFF\xFE" in
  Alcotest.(check int)
    "-2 BE" (-2)
    (SInt16.to_int (decode_ok (Codec.decode (codec_of_typ int16be) buf ~off:0)))

let test_int32be_negative () =
  let buf = Bytes.of_string "\xFF\xFF\xFF\xFE" in
  Alcotest.(check int32)
    "-2 BE" (-2l)
    (SInt32.to_int32
       (decode_ok (Codec.decode (codec_of_typ int32be) buf ~off:0)))

let test_int64le_roundtrip () =
  roundtrip "roundtrip" int64 Alcotest.int64 (-0x0102_0304_0506_0708L)

let test_float32be_roundtrip () =
  roundtrip "1.5" float32be Alcotest.(float 0.0) 1.5

let test_float64le_roundtrip () =
  List.iter
    (roundtrip "roundtrip" float64 Alcotest.(float 0.0))
    [ 0.0; -0.0; 3.14159; -1e300; Float.infinity; Float.neg_infinity ]

let test_float64_nan_roundtrip () =
  let s = encode_typ float64be Float.nan in
  let v = decode_ok (decode_typ float64be s) in
  Alcotest.(check bool) "nan preserved" true (Float.is_nan v)

(* A float32 encodes back to the bytes it was decoded from, a signalling NaN
   too, which [Int32.float_of_bits] reads quiet. A JS number keeps no NaN's
   payload. *)
let test_float32_bits_roundtrip () =
  let nan_kept =
    match Sys.backend_type with
    | Sys.Other "js_of_ocaml" -> false
    | Sys.Native | Sys.Bytecode | Sys.Other _ -> true
  in
  List.iter
    (fun (name, typ, set) ->
      List.iter
        (fun bits ->
          let b = Bytes.create 4 in
          set b 0 bits;
          let s = Bytes.to_string b in
          let v = decode_ok (decode_typ typ s) in
          if nan_kept || not (Float.is_nan v) then begin
            Alcotest.(check int32)
              (Fmt.str "%s %08lx: the value's bits" name bits)
              bits (Float32.to_bits v);
            Alcotest.(check string)
              (Fmt.str "%s %08lx: encoded back" name bits)
              s (encode_typ typ v)
          end)
        [
          0x7F9C_0019l;
          0xFF80_0001l;
          0x7FA0_0000l;
          0x7FC1_2345l;
          0x7F80_0000l;
          0x3FC0_0000l;
          0x0000_0001l;
          0x8000_0000l;
        ])
    [
      ("float32", float32, Bytes.set_int32_le);
      ("float32be", float32be, Bytes.set_int32_be);
    ]

let finite_field name typ =
  let template = Field.v name typ in
  Field.v name ~where:(fun _ -> is_finite template) typ

let finite_codec () =
  let f_v = finite_field "v" float64be in
  Codec.v "Tel" (fun v -> v) Codec.[ (f_v $ fun v -> v) ]

let test_finite_refuses_mapped () =
  let scaled =
    map ~decode:(fun x -> x *. 2.) ~encode:(fun x -> x /. 2.) float64
  in
  let f = Field.v "scaled" scaled in
  Alcotest.check_raises "is_finite"
    (Invalid_argument
       "Wire.is_finite: field \"scaled\" is not a float32 or a float64")
    (fun () -> ignore (is_finite f));
  Alcotest.check_raises "is_nan"
    (Invalid_argument
       "Wire.is_nan: field \"scaled\" is not a float32 or a float64") (fun () ->
      ignore (is_nan f))

let test_finite_rejects_nan () =
  let buf = Bytes.create 8 in
  Bytes.set_int64_be buf 0 0x7FF8_0000_0000_0001L;
  match Codec.decode (finite_codec ()) buf ~off:0 with
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Ok _ -> Alcotest.fail "is_finite should have rejected NaN"
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_finite_accepts () =
  let buf = Bytes.create 8 in
  Bytes.set_int64_be buf 0 (Int64.bits_of_float 3.14);
  match Codec.decode (finite_codec ()) buf ~off:0 with
  | Ok v -> Alcotest.(check (float 0.0)) "finite ok" 3.14 v
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_finite_rejects_inf () =
  let buf = Bytes.create 8 in
  Bytes.set_int64_be buf 0 (Int64.bits_of_float Float.infinity);
  match Codec.decode (finite_codec ()) buf ~off:0 with
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | _ -> Alcotest.fail "is_finite should have rejected +inf"

(* A float's constraint reads the bits of its own bytes, wherever the field
   lies in the record. *)
let test_float_constraint_offset () =
  let codec typ =
    Codec.v "At"
      (fun n f -> (n, f))
      Codec.
        [
          Field.v "n" uint8 $ fst;
          Field.v "f" typ ~where:(fun f -> Expr.(Field.ref f <> int 0)) $ snd;
        ]
  in
  let check name typ size =
    let buf = Bytes.make (1 + size) '\000' in
    Bytes.set_uint8 buf 0 1;
    (match View.check (codec typ) buf ~off:0 with
    | Error { Error.kind = Constraint_failed _; at = 1; _ } -> ()
    | Ok _ -> Alcotest.failf "%s: a zero float passes [f <> 0]" name
    | Error e -> Alcotest.failf "%s: wrong error: %a" name Error.pp e);
    Bytes.set_uint8 buf 0 0;
    Bytes.set_uint8 buf size 1;
    match View.check (codec typ) buf ~off:0 with
    | Ok _ -> ()
    | Error e -> Alcotest.failf "%s: %a" name Error.pp e
  in
  check "float32" float32 4;
  check "float32be" float32be 4;
  check "float64" float64 8;
  check "float64be" float64be 8

let test_rest_of_buffer_codec () =
  (* "Header then rest-of-buffer payload" idiom -- both formulations
     should work in a Codec field and round-trip OCaml decode/encode. *)
  let total = Param.input "total" int32be in
  let f_h = Field.v "Header" uint8 in
  let f_d = Field.v "Data" (rest_bytes total) in
  let codec =
    Codec.v "RestDemo" (fun h d -> (h, d)) Codec.[ f_h $ fst; f_d $ snd ]
  in
  let buf = Bytes.of_string "\x01HELLO" in
  let env =
    Codec.env codec |> Param.bind total (SInt32.of_int (Bytes.length buf))
  in
  match Codec.decode ~env codec buf ~off:0 with
  | Ok (h, d) ->
      Alcotest.(check int) "header" 1 (UInt8.to_int h);
      Alcotest.(check string) "data" "HELLO" d
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_all_bytes_in_codec () =
  (* [field "Rest" all_bytes] inside a Codec must just work -- the
     buffer length implicitly bounds the field. No length param needed. *)
  let f_h = Field.v "Header" uint8 in
  let f_d = Field.v "Data" all_bytes in
  let codec =
    Codec.v "Trailing" (fun h d -> (h, d)) Codec.[ f_h $ fst; f_d $ snd ]
  in
  let buf = Bytes.of_string "\x2AHello" in
  match Codec.decode codec buf ~off:0 with
  | Ok (h, d) ->
      Alcotest.(check int) "header" 0x2A (UInt8.to_int h);
      Alcotest.(check string) "data" "Hello" d
  | Error e -> Alcotest.failf "%a" Error.pp e

(* Encoding a codec-as-typ-field whose inner codec ends in [all_bytes] sizes the
   output from the value, not from a scratch buffer: a buffer-driven size_of
   returns "remaining buffer" for an all_bytes tail (e.g. 4096), which would ship
   uninitialised scratch. Cover payloads spanning < 4096, = 4096 and > 4096 to
   catch the scratch ceiling as well. *)
let test_codec_all_bytes_tail () =
  let f_h = Field.v "Header" uint8 in
  let f_d = Field.v "Data" all_bytes in
  let inner =
    Codec.v "Inner" (fun h d -> (h, d)) Codec.[ f_h $ fst; f_d $ snd ]
  in
  let f_payload = Field.v "Payload" (codec inner) in
  let outer = Codec.v "Outer" (fun p -> p) Codec.[ (f_payload $ fun p -> p) ] in
  let roundtrip label tail =
    let v = (UInt8.v 0x42, tail) in
    let sz = 1 + String.length tail in
    let buf = Bytes.create sz in
    Codec.encode outer v buf ~off:0;
    Alcotest.(check int) (label ^ ": buf length") sz (Bytes.length buf);
    match Codec.decode outer buf ~off:0 with
    | Ok (h, d) ->
        Alcotest.(check int) (label ^ ": header") 0x42 (UInt8.to_int h);
        Alcotest.(check string) (label ^ ": tail") tail d
    | Error e -> Alcotest.failf "%s decode: %a" label Error.pp e
  in
  roundtrip "small" "Hello";
  roundtrip "<4096" (String.make 1024 'A');
  roundtrip "=4095" (String.make 4095 'B');
  roundtrip ">4096" (String.make 8192 'C')

let test_all_zeros_in_codec () =
  let f_h = Field.v "Tag" uint8 in
  let f_p = Field.v "Pad" all_zeros in
  let codec =
    Codec.v "Padded" (fun h p -> (h, p)) Codec.[ f_h $ fst; f_p $ snd ]
  in
  let ok_buf = Bytes.of_string "\x55\x00\x00\x00" in
  (match Codec.decode codec ok_buf ~off:0 with
  | Ok (h, p) ->
      Alcotest.(check int) "tag" 0x55 (UInt8.to_int h);
      Alcotest.(check string) "padding" "\000\000\000" p
  | Error e -> Alcotest.failf "%a" Error.pp e);
  let bad_buf = Bytes.of_string "\x55\x00\x01\x00" in
  match
    try Ok (Codec.decode codec bad_buf ~off:0)
    with Invalid_argument _ -> Error `Bad
  with
  | Ok (Ok _) -> Alcotest.fail "all_zeros must reject non-zero pad byte"
  | _ -> ()

(* An embedded sub-codec ending in a greedy field has no boundary once another
   field follows it, so its tail would swallow the next field's bytes. The lib
   rejects this at construction the same way it rejects a bare greedy field that
   is not last. *)
let test_reject_greedy_embedded_not_last () =
  let inner =
    Codec.v "Inner"
      (fun f z -> (f, z))
      Codec.[ Field.v "f" float64be $ fst; Field.v "z" all_zeros $ snd ]
  in
  Alcotest.check_raises "greedy embedded sub-codec not last"
    (Invalid_argument
       "Codec.v Outer: a field that consumes the rest of the buffer (all_bytes \
        / all_zeros, or a sub-codec ending in one) must be the last field, but \
        n is followed by more fields") (fun () ->
      ignore
        (Codec.v "Outer"
           (fun n b -> (n, b))
           Codec.
             [ Field.v "n" (codec inner) $ fst; Field.v "b" (bit uint8) $ snd ]))

let printable_byte b = Expr.(b >= int 0x20 && b <= int 0x7e)

let test_bawhere_accepts () =
  let t = byte_array_where ~size:(int 5) ~per_byte:printable_byte in
  match decode_typ t "abc D" with
  | Ok v -> Alcotest.(check string) "printable" "abc D" v
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_bawhere_rejects () =
  let t = byte_array_where ~size:(int 4) ~per_byte:printable_byte in
  match decode_typ t "ab\x01c" with
  | Ok _ -> Alcotest.fail "expected per-byte refinement to reject"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "expected Constraint_failed, got %a" Error.pp e

let test_bawhere_enc_rejects () =
  let t = byte_array_where ~size:(int 3) ~per_byte:printable_byte in
  match encode_typ t "a\x01b" with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "expected encode to reject non-printable byte"

let test_parse_variants_valid () =
  let input = "\x01" in
  let t = variants "Test" [ ("A", `A); ("B", `B); ("C", `C) ] uint8 in
  match decode_typ t input with
  | Ok v -> Alcotest.(check bool) "variants value" true (v = `B)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_variants_invalid () =
  let input = "\xFF" in
  let t = variants "Test" [ ("A", `A); ("B", `B); ("C", `C) ] uint8 in
  match decode_typ t input with
  | Ok _ -> Alcotest.fail "expected error for invalid enum"
  | Error { Error.kind = Invalid_enum { value; _ }; _ } ->
      Alcotest.(check int) "invalid enum value" 255 value
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_parse_all_bytes () =
  let input = "hello world" in
  match decode_typ all_bytes input with
  | Ok v -> Alcotest.(check string) "all_bytes value" "hello world" v
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_all_zeros_valid () =
  let input = "\x00\x00\x00" in
  match decode_typ all_zeros input with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_all_zeros_invalid () =
  let input = "\x00\x01\x00" in
  match decode_typ all_zeros input with
  | Ok _ -> Alcotest.fail "expected error for non-zero byte"
  | Error { Error.kind = Non_zero_padding; at = offset; _ } ->
      Alcotest.(check int) "non-zero offset" 1 offset
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_parse_bitfield () =
  let input = "\xFF\xFF\xFF\xFF" in
  let t = bits ~width:6 U32 in
  match decode_typ t input with
  | Ok v -> Alcotest.(check int) "bitfield value (6 bits)" 63 v
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_eof () =
  let input = "\x01" in
  match decode_typ uint16 input with
  | Ok _ -> Alcotest.fail "expected EOF error"
  | Error { Error.kind = Unexpected_eof { expected; got }; _ } ->
      Alcotest.(check int) "expected bytes" 2 expected;
      Alcotest.(check int) "got bytes" 1 got
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_parse_struct () =
  let input = "\x01\x02\x03" in
  let s =
    struct_ "Test" [ field "a" uint8; field "b" uint8; field "c" uint8 ]
  in
  match validate_struct s input with
  | Ok () -> ()
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_struct_constraint () =
  (* Test struct with constraint that should pass *)
  let input = "\x0A" in
  let f_x = field "x" uint8 in
  let f_x = field "x" ~constraint_:Expr.(field_ref f_x <= int 100) uint8 in
  let s = struct_ "Constrained" [ f_x ] in
  match validate_struct s input with
  | Ok () -> ()
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_struct_constraint_fail () =
  (* Test struct with constraint that should fail *)
  let input = "\xFF" in
  let f_x = field "x" uint8 in
  let f_x = field "x" ~constraint_:Expr.(field_ref f_x <= int 100) uint8 in
  let s = struct_ "Constrained" [ f_x ] in
  match validate_struct s input with
  | Ok _ -> Alcotest.fail "expected constraint failure"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_parse_action_return_true () =
  let input = "\x0A" in
  let f_x = field "x" uint8 in
  let s =
    struct_ "ActionOk"
      [
        field "x"
          ~action:
            (Action.on_success
               [ Action.return_bool Expr.(field_ref f_x <= int 10) ])
          uint8;
      ]
  in
  match validate_struct s input with
  | Ok () -> ()
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_action_return_false () =
  let input = "\x0B" in
  let f_x = field "x" uint8 in
  let s =
    struct_ "ActionFail"
      [
        field "x"
          ~action:
            (Action.on_success
               [ Action.return_bool Expr.(field_ref f_x <= int 10) ])
          uint8;
      ]
  in
  match validate_struct s input with
  | Ok _ -> Alcotest.fail "expected action failure"
  | Error { Error.kind = Constraint_failed { which = Action; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_parse_struct_action_var () =
  let input = "\x04" in
  let f_x = field "x" uint8 in
  let f_twice = field "twice" uint8 in
  let s =
    struct_ "ActionVar"
      [
        field "x"
          ~action:
            (Action.on_success
               [
                 Action.var "twice" Expr.(field_ref f_x * int 2);
                 Action.return_bool Expr.(field_ref f_twice = int 8);
               ])
          uint8;
      ]
  in
  match validate_struct s input with
  | Ok () -> ()
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_parse_struct_action_abort () =
  let input = "\x01" in
  let s =
    struct_ "ActionAbort"
      [ field "x" ~action:(Action.on_success [ Action.abort ]) uint8 ]
  in
  match validate_struct s input with
  | Ok _ -> Alcotest.fail "expected abort"
  | Error { Error.kind = Constraint_failed { which = Action; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

type bounded_payload = { length : UInt16.t; data : string }

let test_parse_param_with_params () =
  let max_len = Param.input "max_len" uint16be in
  let out_len = Param.output "out_len" uint16be in
  let f_length_c = field "Length" uint16be in
  let f_length =
    Field.v "Length"
      ~where:(fun l -> Expr.(Field.ref l <= Param.expr max_len))
      ~action:
        (Action.on_success [ Action.assign out_len (field_ref f_length_c) ])
      uint16be
  in
  let c =
    Codec.v "BoundedPayload"
      (fun length data -> { length; data })
      Codec.
        [
          (f_length $ fun r -> r.length);
          ( Field.v "Data" (byte_array ~size:(Field.ref f_length)) $ fun r ->
            r.data );
        ]
  in
  let env = Codec.env c |> Param.bind max_len (UInt16.v 3) in
  let buf = Bytes.of_string "\x00\x03abc" in
  match Codec.decode ~env c buf ~off:0 with
  | Ok _ ->
      Alcotest.(check int) "out_len" 3 (UInt16.to_int (Param.get env out_len))
  | Error e -> Alcotest.failf "%a" Error.pp e

(* Encoding a parametric [byte_array ~size:(Param.expr p)] field must use
   the env-bound size, not the (zero) default. Same env shape that
   [decode ~env] accepts on the other side. *)
type param_payload = { payload : string }

let param_codec () =
  let p_len = Param.input "len" uint8 in
  let c =
    Codec.v "ParamPayload"
      (fun b -> { payload = b })
      Codec.
        [
          ( Field.v "Data" (byte_array ~size:(Param.expr p_len)) $ fun r ->
            r.payload );
        ]
  in
  (c, p_len)

let test_param_size_encode () =
  let c, p_len = param_codec () in
  List.iter
    (fun n ->
      let env = Codec.env c |> Param.bind p_len (UInt8.v n) in
      let payload = String.make n 'A' in
      let buf = Bytes.create 32 in
      Codec.encode ~env c { payload } buf ~off:0;
      let actual = Bytes.sub_string buf 0 n in
      Alcotest.(check string) (Fmt.str "encode len=%d" n) payload actual;
      match Codec.decode ~env c buf ~off:0 with
      | Ok { payload = decoded } ->
          Alcotest.(check string) (Fmt.str "roundtrip len=%d" n) payload decoded
      | Error e -> Alcotest.failf "decode after encode: %a" Error.pp e)
    [ 0; 1; 7; 32 ]

let test_param_encode_length_mismatch () =
  let c, p_len = param_codec () in
  let env = Codec.env c |> Param.bind p_len (UInt8.v 4) in
  let buf = Bytes.create 16 in
  match Codec.encode ~env c { payload = "ab" } buf ~off:0 with
  | () -> Alcotest.fail "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

let test_param_encode_no_env () =
  let c, _ = param_codec () in
  let buf = Bytes.create 16 in
  match Codec.encode c { payload = "" } buf ~off:0 with
  | () -> Alcotest.fail "expected Invalid_argument for missing env"
  | exception Invalid_argument _ -> ()

let test_param_encode_unbound () =
  let c, _ = param_codec () in
  let env =
    Codec.env c
    (* p_len never bound *)
  in
  let buf = Bytes.create 16 in
  match Codec.encode ~env c { payload = "" } buf ~off:0 with
  | () -> Alcotest.fail "expected Invalid_argument for unbound param"
  | exception Invalid_argument msg ->
      if not (String.length msg > 0) then Alcotest.fail "empty error message";
      (* Error must name the offending param so the user can fix it. *)
      let needle = "len" in
      let found = ref false in
      let limit = String.length msg - String.length needle in
      for i = 0 to limit do
        if String.sub msg i (String.length needle) = needle then found := true
      done;
      Alcotest.(check bool) "error names missing param" true !found

let test_parse_param_where_fail () =
  let max_len = Param.input "max_len" uint16be in
  let out_len = Param.output "out_len" uint16be in
  let f_length_c = field "Length" uint16be in
  let f_length =
    Field.v "Length"
      ~where:(fun l -> Expr.(Field.ref l <= Param.expr max_len))
      ~action:
        (Action.on_success [ Action.assign out_len (field_ref f_length_c) ])
      uint16be
  in
  let c =
    Codec.v "BoundedPayload"
      (fun length data -> { length; data })
      Codec.
        [
          (f_length $ fun r -> r.length);
          ( Field.v "Data" (byte_array ~size:(Field.ref f_length)) $ fun r ->
            r.data );
        ]
  in
  let env = Codec.env c |> Param.bind max_len (UInt16.v 2) in
  let buf = Bytes.of_string "\x00\x03abc" in
  match Codec.decode ~env c buf ~off:0 with
  | Ok _ -> Alcotest.fail "expected a constraint failure"
  | Error { Error.kind = Constraint_failed { which = Field; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

(* -- sizeof / sizeof_this / field_pos -- *)

let test_sizeof () =
  (* sizeof(uint32) = 4, use it in a constraint *)
  let f_x = field "x" uint8 in
  let s =
    struct_ "SizeofTest"
      [ field "x" ~constraint_:Expr.(field_ref f_x = sizeof uint32be) uint8 ]
  in
  (* x=4 => sizeof(uint32be) = 4, constraint passes *)
  (match validate_struct s "\x04" with
  | Ok () -> ()
  | Error e -> Alcotest.failf "sizeof pass: %a" Error.pp e);
  (* x=3 => sizeof(uint32be) = 4, constraint fails *)
  match validate_struct s "\x03" with
  | Ok _ -> Alcotest.fail "expected sizeof constraint failure"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_sizeof_this () =
  (* sizeof_this is the description's fixed prefix, one constant wherever it is
     read, not the bytes consumed up to the reading field: a (1) + b (2) + c (1)
     is 4 at every position. 3d.exe folds sizeof(this) to 4ul for this shape. *)
  let s =
    struct_ "SizeofThis"
      [
        field "a" uint8;
        field "b" uint16be;
        field "c" ~constraint_:Expr.(sizeof_this = int 4) uint8;
      ]
  in
  (* a=1, b=2, c=0, sizeof_this=4: constraint passes *)
  match validate_struct s "\x01\x00\x02\x00" with
  | Ok () -> ()
  | Error e -> Alcotest.failf "sizeof_this: %a" Error.pp e

let test_sizeof_this_fail () =
  (* sizeof_this is the whole fixed prefix, 2 here, not the offset of b *)
  let s =
    struct_ "SizeofThisFail"
      [
        field "a" uint8; field "b" ~constraint_:Expr.(sizeof_this = int 1) uint8;
      ]
  in
  (* sizeof_this=2, constraint says =1: fails *)
  match validate_struct s "\x01\x02" with
  | Ok _ -> Alcotest.fail "expected sizeof_this constraint failure"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_field_pos () =
  (* field_pos is 0 for the first field, 1 for the second, etc. *)
  let s =
    struct_ "FieldPos"
      [
        field "a" ~constraint_:Expr.(Wire.Private.Types.field_pos = int 0) uint8;
        field "b" ~constraint_:Expr.(Wire.Private.Types.field_pos = int 1) uint8;
        field "c" ~constraint_:Expr.(Wire.Private.Types.field_pos = int 2) uint8;
      ]
  in
  match validate_struct s "\x01\x02\x03" with
  | Ok () -> ()
  | Error e -> Alcotest.failf "field_pos: %a" Error.pp e

let test_field_pos_fail () =
  let s =
    struct_ "FieldPosFail"
      [
        field "a" uint8;
        field "b"
          ~constraint_:Expr.(Wire.Private.Types.field_pos = int 0)
            (* wrong: should be 1 *)
          uint8;
      ]
  in
  match validate_struct s "\x01\x02" with
  | Ok _ -> Alcotest.fail "expected field_pos constraint failure"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

type sizeof_action_record = { a : UInt8.t; b : UInt16.t; c : UInt8.t }

let test_sizeof_this_with_action () =
  (* sizeof_this visible to actions, as the description's fixed prefix (4) *)
  let out = Param.output "out" uint32be in
  let c =
    Codec.v "SizeofThisAction"
      (fun a b c -> { a; b; c })
      Codec.
        [
          (Field.v "a" uint8 $ fun r -> r.a);
          (Field.v "b" uint16be $ fun r -> r.b);
          ( Field.v "c"
              ~action:(Action.on_success [ Action.assign out sizeof_this ])
              uint8
          $ fun r -> r.c );
        ]
  in
  let env = Codec.env c in
  let buf = Bytes.of_string "\x01\x00\x02\x00" in
  match Codec.decode ~env c buf ~off:0 with
  | Ok _ ->
      Alcotest.(check int)
        "sizeof_this via action" 4
        (UInt32.to_int (Param.get env out))
  | Error e -> Alcotest.failf "sizeof_this action: %a" Error.pp e

(* -- Encoding tests -- *)

let test_encode_uint8 () =
  let encoded = encode_typ uint8 (UInt8.v 0x42) in
  Alcotest.(check string) "uint8 encoding" "\x42" encoded

let test_encode_uint16_le () =
  let encoded = encode_typ uint16 (UInt16.v 0x0201) in
  Alcotest.(check string) "uint16 le encoding" "\x01\x02" encoded

let test_encode_uint16_be () =
  let encoded = encode_typ uint16be (UInt16.v 0x0102) in
  Alcotest.(check string) "uint16 be encoding" "\x01\x02" encoded

let test_encode_uint32_le () =
  let encoded = encode_typ uint32 (UInt32.of_int 0x04030201) in
  Alcotest.(check string) "uint32 le encoding" "\x01\x02\x03\x04" encoded

let test_encode_uint32_be () =
  let encoded = encode_typ uint32be (UInt32.of_int 0x01020304) in
  Alcotest.(check string) "uint32 be encoding" "\x01\x02\x03\x04" encoded

let test_encode_array () =
  let t = array ~len:(int 3) uint8 in
  let encoded = encode_typ t (List.map UInt8.v [ 1; 2; 3 ]) in
  Alcotest.(check string) "array encoding" "\x01\x02\x03" encoded

let seq_array : ('a, 'a array) seq_map =
  Seq_map
    {
      empty = [];
      add = (fun acc value -> value :: acc);
      finish = (fun values -> Array.of_list (List.rev values));
      iter = Array.iter;
    }

let expect_direct_array_cardinality label typ value expected actual =
  match encode_typ typ value with
  | _ -> Alcotest.failf "%s: expected an array cardinality error" label
  | exception Invalid_argument msg ->
      Alcotest.(check bool)
        (label ^ ": expected count")
        true
        (contains ~sub:(Fmt.str "expected %d" expected) msg);
      Alcotest.(check bool)
        (label ^ ": actual count") true
        (contains ~sub:(Fmt.str "got %d" actual) msg)

let test_encode_array_cardinality () =
  let list = array ~len:(int 3) uint8 in
  expect_direct_array_cardinality "short list" list
    (List.map UInt8.v [ 1; 2 ])
    3 2;
  expect_direct_array_cardinality "long list" list
    (List.map UInt8.v [ 1; 2; 3; 4 ])
    3 4;
  let custom = array_seq seq_array ~len:(int 3) uint8 in
  expect_direct_array_cardinality "short custom sequence" custom
    (Array.map UInt8.v [| 1; 2 |])
    3 2;
  expect_direct_array_cardinality "long custom sequence" custom
    (Array.map UInt8.v [| 1; 2; 3; 4 |])
    3 4

let expect_direct_repeat_encode_error label typ value =
  match encode_typ typ value with
  | _ -> Alcotest.failf "%s: expected a repeat byte-budget error" label
  | exception Invalid_argument msg ->
      Alcotest.(check bool)
        (label ^ ": names repeat") true
        (contains ~sub:"repeat" msg)

let test_repeat_exact_budget_direct () =
  let fixed = Field.typ (Field.repeat "items" ~size:(int 2) uint16be) in
  expect_direct_repeat_encode_error "fixed underrun" fixed [];
  expect_direct_repeat_encode_error "fixed overshoot" fixed
    [ UInt16.v 1; UInt16.v 2 ];
  let fixed_remainder =
    Field.typ (Field.repeat "items" ~size:(int 1) uint16be)
  in
  (match decode_typ fixed_remainder "\x01" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "fixed-width repeat accepted a remainder");
  let variable = Field.typ (Field.repeat "items" ~size:(int 1) zeroterm) in
  match decode_typ variable "A\x00" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "variable-width repeat crossed its byte budget"

let test_nested_exact_region_direct () =
  let exact = nested ~size:(int 4) zeroterm in
  let at_most = nested_at_most ~size:(int 4) zeroterm in
  let expect_parse_error label = function
    | Error _ -> ()
    | Ok _ -> Alcotest.failf "%s: accepted an under-consumed exact region" label
  in
  expect_parse_error "exact decode" (decode_typ exact "A\x00\x00\x00");
  Alcotest.(check (result string reject))
    "at-most decode" (Ok "A")
    (decode_typ at_most "A\x00\x00\x00");
  Alcotest.(check (result string reject))
    "exact decode fully consumed" (Ok "ABC")
    (decode_typ exact "ABC\x00");
  Alcotest.check_raises "exact encode rejects padding"
    (Invalid_argument "Wire.nested: expected 4 bytes, got 2") (fun () ->
      ignore (encode_typ exact "A"));
  Alcotest.(check string)
    "at-most encode pads" "A\x00\x00\x00" (encode_typ at_most "A")

type invariant_encoding = Rejected | Encoded of string

let equal_invariant_encoding a b =
  match (a, b) with
  | Rejected, Rejected -> true
  | Encoded a, Encoded b -> String.equal a b
  | Rejected, Encoded _ | Encoded _, Rejected -> false

let direct_encoding typ value =
  try Encoded (encode_typ typ value) with Invalid_argument _ -> Rejected

let compiled_encoding codec value =
  try
    let buf = Bytes.create (Codec.size codec value) in
    Codec.encode codec value buf ~off:0;
    Encoded (Bytes.unsafe_to_string buf)
  with Invalid_argument _ -> Rejected

let check_invariant_encoding ~equal label typ codec value =
  let direct = direct_encoding typ value in
  let compiled = compiled_encoding codec value in
  Alcotest.(check bool)
    (label ^ ": direct and compiled acceptance")
    true
    (equal_invariant_encoding direct compiled);
  match direct with
  | Rejected ->
      Alcotest.(check bool)
        (label ^ ": sizing rejects too")
        true
        (match
           Wire.Private.Types.size_of_typ_value
             Wire.Private.Types.unbound_eval_ctx typ value
         with
        | _ -> false
        | exception Invalid_argument _ -> true)
  | Encoded bytes ->
      Alcotest.(check int)
        (label ^ ": direct sizing")
        (String.length bytes)
        (Wire.Private.Types.size_of_typ_value
           Wire.Private.Types.unbound_eval_ctx typ value);
      Alcotest.(check int)
        (label ^ ": compiled sizing")
        (String.length bytes) (Codec.size codec value);
      Alcotest.(check bool)
        (label ^ ": direct round-trip")
        true
        (match decode_typ typ bytes with
        | Ok decoded -> equal decoded value
        | Error _ -> false);
      Alcotest.(check bool)
        (label ^ ": compiled round-trip")
        true
        (match Codec.decode codec (Bytes.of_string bytes) ~off:0 with
        | Ok decoded -> equal decoded value
        | Error _ -> false)

let test_region_cardinality_contract () =
  let array_typ = array ~len:(int 3) uint8 in
  let array_codec =
    Codec.v "InvariantArray" Fun.id Codec.[ Field.v "items" array_typ $ Fun.id ]
  in
  for n = 0 to 5 do
    let values = List.init n UInt8.v in
    check_invariant_encoding ~equal:(List.equal UInt8.equal)
      (Fmt.str "array count %d" n)
      array_typ array_codec values
  done;
  let repeat_typ = Field.typ (Field.repeat "items" ~size:(int 4) uint16be) in
  let repeat_codec =
    Codec.v "InvariantRepeat" Fun.id
      Codec.[ Field.v "items" repeat_typ $ Fun.id ]
  in
  for n = 0 to 4 do
    let values = List.init n UInt16.v in
    check_invariant_encoding ~equal:(List.equal UInt16.equal)
      (Fmt.str "repeat count %d" n)
      repeat_typ repeat_codec values
  done;
  let nested_typ = nested ~size:(int 4) zeroterm in
  let nested_codec =
    Codec.v "InvariantNested" Fun.id
      Codec.[ Field.v "item" nested_typ $ Fun.id ]
  in
  List.iter
    (fun value ->
      check_invariant_encoding ~equal:String.equal
        (Fmt.str "nested value length %d" (String.length value))
        nested_typ nested_codec value)
    [ ""; "A"; "AB"; "ABC"; "ABCD" ]

let test_encode_byte_array () =
  let t = byte_array ~size:(int 5) in
  let encoded = encode_typ t "hello" in
  Alcotest.(check string) "byte_array encoding" "hello" encoded

let test_encode_variants () =
  let t = variants "Test" [ ("A", `A); ("B", `B); ("C", `C) ] uint8 in
  let encoded = encode_typ t `B in
  Alcotest.(check string) "variants encoding" "\x01" encoded

let test_encode_bitfield () =
  (* Default [bit_order] is [Msb_first]: a 6-bit field lives in the top
     6 bits of the base word. On a LE U32 base, writing 63 = 0x3F gives
     word = 0x3F lsl 26 = 0xFC000000, which serialises to [\x00\x00\x00\xFC]. *)
  let t = bits ~width:6 U32 in
  let encoded = encode_typ t 63 in
  Alcotest.(check string)
    "bitfield encoding (MSB-first)" "\x00\x00\x00\xFC" encoded

let test_encode_bitfield_lsb_first () =
  (* Explicit [~bit_order:Lsb_first] recovers the C bit-field packing: the
     value goes into the low 6 bits of the word. *)
  let t = bits ~bit_order:Lsb_first ~width:6 U32 in
  let encoded = encode_typ t 63 in
  Alcotest.(check string)
    "bitfield encoding (LSB-first)" "\x3F\x00\x00\x00" encoded

(* Adversarial bit-order tests: hardcoded byte positions anchor the new
   default [bit_order = Msb_first] so a regression in the shift logic
   surfaces as a noisy test failure, not a silent interop bug. *)

let test_bits_single_field_positions () =
  (* A 3-bit field holding value 0b101 = 5. *)
  let t_msb = bits ~width:3 U8 in
  let t_lsb = bits ~bit_order:Lsb_first ~width:3 U8 in
  let s_msb = encode_typ t_msb 5 in
  let s_lsb = encode_typ t_lsb 5 in
  (* Msb_first: value at bits 5..7 -> 0b1010_0000 = 0xA0. *)
  Alcotest.(check string) "msb-first single field" "\xA0" s_msb;
  (* Lsb_first: value at bits 0..2 -> 0b0000_0101 = 0x05. *)
  Alcotest.(check string) "lsb-first single field" "\x05" s_lsb

let test_bits_roundtrip_all_combos () =
  let check base width order expected =
    let t = bits ~bit_order:order ~width base in
    let s = encode_typ t expected in
    match decode_typ t s with
    | Ok got ->
        Alcotest.(check int) (Fmt.str "roundtrip width=%d" width) expected got
    | Error e -> Alcotest.failf "decode failed: %a" Error.pp e
  in
  let bases = [ (U8, 4); (U16, 5); (U16be, 6); (U32, 7); (U32be, 3) ] in
  let orders = [ Msb_first; Lsb_first ] in
  List.iter
    (fun (base, width) ->
      let max_val = (1 lsl width) - 1 in
      let values = [ 0; 1; max_val; max_val / 2 ] in
      List.iter (fun order -> List.iter (check base width order) values) orders)
    bases

(* -- Roundtrip tests -- *)

let test_roundtrip_uint8 () =
  roundtrip "roundtrip uint8" uint8 uint8_testable (UInt8.v 0x42)

let test_roundtrip_uint16 () =
  roundtrip "roundtrip uint16" uint16 uint16_testable (UInt16.v 0x1234)

let test_roundtrip_uint32 () =
  roundtrip "roundtrip uint32" uint32
    (Alcotest.testable UInt32.pp UInt32.equal)
    (UInt32.of_int 0x12345678)

let test_roundtrip_array () =
  roundtrip "roundtrip array"
    (array ~len:(int 5) uint8)
    (Alcotest.list uint8_testable)
    (List.map UInt8.v [ 1; 2; 3; 4; 5 ])

let test_roundtrip_byte_array () =
  roundtrip "roundtrip byte_array"
    (byte_array ~size:(int 5))
    Alcotest.string "hello"

(* The encoders must refuse a value [decode_typ] rejects: emitting bytes this library cannot read
   back is the divergence the EverParse-generated validator would also flag.
   Each case pins the accepted bytes as well as the rejection. *)
let expect_typ_encode_rejects label ~names f =
  match f () with
  | (_ : string) ->
      Alcotest.failf "%s: encode accepted a value decode rejects" label
  | exception Invalid_argument msg ->
      List.iter
        (fun sub ->
          Alcotest.(check bool)
            (Fmt.str "%s: message names %S" label sub)
            true (contains ~sub msg))
        names

let expect_typ_decode_rejects label typ s =
  match decode_typ typ s with
  | Error _ -> ()
  | Ok _ -> Alcotest.failf "%s: decode accepted %S" label s

let test_encode_rejects_unlisted_enum () =
  let closed = enum "Code" [ ("A", 1); ("B", 2) ] uint8 in
  let open_ = enum_open "Code" [ ("A", 1); ("B", 2) ] uint8 in
  expect_typ_encode_rejects "closed enum" ~names:[ "Code"; "got 99" ] (fun () ->
      encode_typ closed (UInt8.v 99));
  expect_typ_decode_rejects "closed enum" closed "\099";
  Alcotest.(check string) "listed value" "\002" (encode_typ closed (UInt8.v 2));
  (* An open enum names known codes without restricting them. *)
  Alcotest.(check string) "open enum" "\099" (encode_typ open_ (UInt8.v 99))

let test_encode_rejects_non_zero_padding () =
  expect_typ_encode_rejects "all_zeros" ~names:[ "all_zeros"; "0x61" ]
    (fun () -> encode_typ all_zeros "abc");
  expect_typ_decode_rejects "all_zeros" all_zeros "abc";
  Alcotest.(check string)
    "zero padding" "\000\000"
    (encode_typ all_zeros "\000\000")

let test_encode_rejects_where_violation () =
  let c cond =
    Codec.v "Where" Fun.id
      Codec.[ Field.v "x" uint8 ~where:(fun _ -> cond) $ Fun.id ]
  in
  let refused = c Expr.(int 3 = int 7) in
  expect_typ_encode_rejects "where" ~names:[ "constraint" ] (fun () ->
      Codec.to_string refused (UInt8.v 3));
  (match Codec.decode refused (Bytes.of_string "\003") ~off:0 with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "where: decode accepted \"\\003\"");
  Alcotest.(check string)
    "satisfied cond" "\003"
    (Codec.to_string (c Expr.(int 7 = int 7)) (UInt8.v 3))

(* An open enum accepts any value, named or not. The typ-level [decode_typ] path
   must agree with [Codec.decode] on an unlisted code; it used to keep the closed
   enum's membership check and reject what the codec accepted. *)
let test_enum_open_of_string_accepts_unlisted () =
  let typ = enum_open "Code" [ ("A", 1); ("B", 2); ("C", 3) ] uint8 in
  let c = Codec.v "EO" (fun v -> v) Codec.[ (Field.v "v" typ $ fun v -> v) ] in
  let unlisted =
    "\x32"
    (* 50, not a named code *)
  in
  (match Codec.decode c (Bytes.of_string unlisted) ~off:0 with
  | Ok v ->
      Alcotest.(check int) "codec decode accepts unlisted" 50 (UInt8.to_int v)
  | Error e -> Alcotest.failf "codec rejected unlisted: %a" Error.pp e);
  match decode_typ typ unlisted with
  | Ok v ->
      Alcotest.(check int) "decode_typ accepts unlisted" 50 (UInt8.to_int v)
  | Error e -> Alcotest.failf "decode_typ rejected unlisted: %a" Error.pp e

(* [bit], [lookup], [enum], [enum_open] and [variants] all refine the integer a
   field decodes to. That integer is the whole of what they need from their
   base, so which OCaml type carries it is theirs to convert, not a restriction
   to put on the caller. [uint32] and [int32] carry theirs in a type of their
   own and are the proof: each combinator decodes, rejects and encodes over
   them exactly as it does over [uint8]. *)
let test_bit_over_carrier_base () =
  let t = bit uint32be in
  (match decode_typ t "\x00\x00\x00\x01" with
  | Ok v -> Alcotest.(check bool) "non-zero decodes true" true v
  | Error e -> Alcotest.failf "%a" Error.pp e);
  (match decode_typ t "\x00\x00\x00\x00" with
  | Ok v -> Alcotest.(check bool) "zero decodes false" false v
  | Error e -> Alcotest.failf "%a" Error.pp e);
  Alcotest.(check string) "encode true" "\x00\x00\x00\x01" (encode_typ t true);
  Alcotest.(check string) "encode false" "\x00\x00\x00\x00" (encode_typ t false)

(* A [bit] over a 64-bit base whose value no native int holds is set: decode
   answers [true], as [View.check] accepts it and 3D, which reads a plain
   [UINT64], does. *)
let test_bit_over_wide_base () =
  let t = bit uint64be in
  match decode_typ t "\x80\x00\x00\x00\x00\x00\x00\x00" with
  | Ok v -> Alcotest.(check bool) "top bit decodes true" true v
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_lookup_over_carrier_base () =
  let t = lookup [ "a"; "b"; "c" ] uint32be in
  (match decode_typ t "\x00\x00\x00\x02" with
  | Ok v -> Alcotest.(check string) "index selects entry" "c" v
  | Error e -> Alcotest.failf "%a" Error.pp e);
  Alcotest.(check string) "encode" "\x00\x00\x00\x01" (encode_typ t "b");
  expect_typ_decode_rejects "index past the table" t "\x00\x00\x00\x07";
  expect_typ_encode_rejects "value not in the table" ~names:[ "lookup" ]
    (fun () -> encode_typ t "z")

let test_enum_over_carrier_base () =
  let closed = enum "Code32" [ ("A", 1); ("B", 2) ] uint32be in
  (match decode_typ closed "\x00\x00\x00\x02" with
  | Ok v -> Alcotest.(check int) "listed code" 2 (UInt32.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e);
  expect_typ_decode_rejects "unlisted code" closed "\x00\x00\x00\x63";
  expect_typ_encode_rejects "unlisted code" ~names:[ "Code32"; "got 99" ]
    (fun () -> encode_typ closed (UInt32.of_int 99));
  Alcotest.(check string)
    "encode listed code" "\x00\x00\x00\x01"
    (encode_typ closed (UInt32.of_int 1));
  let open_ = enum_open "Code32" [ ("A", 1); ("B", 2) ] uint32be in
  match decode_typ open_ "\x00\x00\x00\x63" with
  | Ok v ->
      Alcotest.(check int) "open enum accepts unlisted" 99 (UInt32.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_variants_over_carrier_base () =
  let t =
    variants "Sign" [ ("Neg", `Neg); ("Zero", `Zero); ("Pos", `Pos) ] int32be
  in
  (match decode_typ t "\x00\x00\x00\x01" with
  | Ok v -> Alcotest.(check bool) "variant value" true (v = `Zero)
  | Error e -> Alcotest.failf "%a" Error.pp e);
  Alcotest.(check string) "encode" "\x00\x00\x00\x02" (encode_typ t `Pos);
  expect_typ_decode_rejects "index past the variant list" t "\x00\x00\x00\x07"

(* A variable-size codec computes its span by reading length fields; on a
   truncated buffer that read runs off the end. [decode_typ] must return a clean
   [Error] (eof), not raise [Invalid_argument], the same way [Codec.decode]
   already rejects truncated input. *)
let test_of_string_truncated_variable_codec () =
  let len = Field.v "len" uint8 in
  let data = Field.v "data" (byte_array ~size:(Field.ref len)) in
  let c = Codec.v "Sized" (fun l d -> (l, d)) Codec.[ len $ fst; data $ snd ] in
  let typ = codec c in
  List.iter
    (fun s ->
      match decode_typ typ s with
      | Ok _ | Error _ -> ()
      | exception Invalid_argument m ->
          Alcotest.failf
            "decode_typ raised Invalid_argument %S on a %d-byte input" m
            (String.length s))
    [ ""; "\x05"; "\xff\x00" ]

(* [View.check] on a buffer too short to hold the fields a check reads must
   fail cleanly, not crash. A check (here a [~where]) reads a field at an
   offset that depends on a length; [decode] bounds-checks before validating,
   but [View.check] runs the check kernel directly. *)
let test_validate_short_buffer_no_crash () =
  let len = Field.v "Len" ~where:(fun _ -> Expr.bool true) uint8 in
  let data = Field.v "Data" (byte_array ~size:(Field.ref len)) in
  let c =
    Codec.v "VShort" (fun l d -> (l, d)) Codec.[ len $ fst; data $ snd ]
  in
  match View.check c (Bytes.create 0) ~off:0 with
  | Ok _ -> Alcotest.fail "validate accepted an empty buffer"
  | Error _ -> ()
  | exception Invalid_argument m ->
      Alcotest.failf "validate crashed on a short buffer: %s" m

let test_validate_rejects_all_zeros_failure () =
  let pad = Field.v "Pad" all_zeros in
  let c = Codec.v "Zeros" Fun.id Codec.[ pad $ Fun.id ] in
  let bad = Bytes.of_string "\x00\x01\x00" in
  (match Codec.decode c bad ~off:0 with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "decode accepted a non-zero all_zeros byte"
  | exception Invalid_argument m ->
      Alcotest.failf "decode crashed on non-zero all_zeros: %s" m);
  match View.check c bad ~off:0 with
  | Ok _ -> Alcotest.fail "validate accepted a non-zero all_zeros byte"
  | Error _ -> ()
  | exception Invalid_argument m ->
      Alcotest.failf "validate crashed on non-zero all_zeros: %s" m

(* 3D reads a signed size as its unsigned bit pattern ([-1] is 255), so a
   span sized by an [int8] is refused when the codec is built. *)
let test_validate_rejects_negative_byte_slice () =
  let len = Field.v "Len" int8 in
  let data = Field.v "Data" (byte_slice ~size:(Field.ref len)) in
  match
    Codec.v "SignedSlice" (fun l d -> (l, d)) Codec.[ len $ fst; data $ snd ]
  with
  | _ -> Alcotest.fail "a span sized by an int8 was accepted"
  | exception Invalid_argument _ -> ()

let check_decode_and_validate_reject label c bad =
  (match Codec.decode c bad ~off:0 with
  | Error _ -> ()
  | Ok _ -> Alcotest.failf "decode accepted %s" label
  | exception Invalid_argument m ->
      Alcotest.failf "decode crashed on %s: %s" label m);
  match View.check c bad ~off:0 with
  | Ok _ -> Alcotest.failf "validate accepted %s" label
  | Error _ -> ()
  | exception Invalid_argument m ->
      Alcotest.failf "validate crashed on %s: %s" label m

let test_validate_rejects_short_byte_array () =
  let data = Field.v "Data" (byte_array ~size:(int 5)) in
  let c = Codec.v "FixedBytes" Fun.id Codec.[ data $ Fun.id ] in
  check_decode_and_validate_reject "short byte_array" c (Bytes.of_string "abcd")

let test_validate_rejects_short_byte_slice () =
  let data = Field.v "Data" (byte_slice ~size:(int 3)) in
  let c = Codec.v "FixedSlice" Fun.id Codec.[ data $ Fun.id ] in
  check_decode_and_validate_reject "short byte_slice" c (Bytes.of_string "ab")

let test_validate_rejects_unknown_enum () =
  let code = Field.v "Code" (enum "Code" [ ("A", 1); ("B", 2) ] uint8) in
  let c = Codec.v "EnumCode" Fun.id Codec.[ code $ Fun.id ] in
  check_decode_and_validate_reject "unknown enum" c (Bytes.of_string "\xee")

let test_validate_rejects_unknown_variant () =
  let flag = Field.v "Flag" (variants "Flag" [ ("A", `A); ("B", `B) ] uint8) in
  let c = Codec.v "VariantCode" Fun.id Codec.[ flag $ Fun.id ] in
  check_decode_and_validate_reject "unknown variant" c (Bytes.of_string "\xee")

(* -- Suite -- *)

let suite =
  ( "wire",
    [
      Alcotest.test_case "validate: short buffer does not crash" `Quick
        test_validate_short_buffer_no_crash;
      Alcotest.test_case "validate: rejects all_zeros failure" `Quick
        test_validate_rejects_all_zeros_failure;
      Alcotest.test_case "validate: rejects negative byte_slice" `Quick
        test_validate_rejects_negative_byte_slice;
      Alcotest.test_case "validate: rejects short byte_array" `Quick
        test_validate_rejects_short_byte_array;
      Alcotest.test_case "validate: rejects short byte_slice" `Quick
        test_validate_rejects_short_byte_slice;
      Alcotest.test_case "validate: rejects unknown enum" `Quick
        test_validate_rejects_unknown_enum;
      Alcotest.test_case "validate: rejects unknown variant" `Quick
        test_validate_rejects_unknown_variant;
      Alcotest.test_case "enum_open: decode_typ accepts unlisted" `Quick
        test_enum_open_of_string_accepts_unlisted;
      Alcotest.test_case "bit: over a non-int carrier base" `Quick
        test_bit_over_carrier_base;
      Alcotest.test_case "bit over a wide base" `Quick test_bit_over_wide_base;
      Alcotest.test_case "lookup: over a non-int carrier base" `Quick
        test_lookup_over_carrier_base;
      Alcotest.test_case "enum: over a non-int carrier base" `Quick
        test_enum_over_carrier_base;
      Alcotest.test_case "variants: over a non-int carrier base" `Quick
        test_variants_over_carrier_base;
      Alcotest.test_case "decode_typ: truncated variable codec rejects" `Quick
        test_of_string_truncated_variable_codec;
      Alcotest.test_case "expr: equality operators" `Quick
        test_expr_equality_operators;
      (* parsing *)
      Alcotest.test_case "parse: uint8" `Quick test_parse_uint8;
      Alcotest.test_case "parse: prefix and all consumption" `Quick
        test_direct_consumption_modes;
      Alcotest.test_case "parse: uint16 le" `Quick test_parse_uint16_le;
      Alcotest.test_case "parse: uint16 be" `Quick test_parse_uint16_be;
      Alcotest.test_case "parse: uint32 le" `Quick test_parse_uint32_le;
      Alcotest.test_case "parse: uint32 be" `Quick test_parse_uint32_be;
      Alcotest.test_case "parse: uint64 le" `Quick test_parse_uint64_le;
      Alcotest.test_case "parse: array" `Quick test_parse_array;
      Alcotest.test_case "parse: byte_array" `Quick test_parse_byte_array;
      Alcotest.test_case "parse: byte_slice size 0" `Quick test_byte_slice_zero;
      Alcotest.test_case "parse: byte_slice input ownership" `Quick
        test_byte_slice_input_ownership;
      Alcotest.test_case "parse: int8 negative" `Quick test_int8_negative;
      Alcotest.test_case "parse: int8 full range" `Quick test_int8_full_range;
      Alcotest.test_case "parse: int16be negative" `Quick test_int16be_negative;
      Alcotest.test_case "parse: int32be negative" `Quick test_int32be_negative;
      Alcotest.test_case "parse: int64le roundtrip" `Quick
        test_int64le_roundtrip;
      Alcotest.test_case "parse: float32be roundtrip" `Quick
        test_float32be_roundtrip;
      Alcotest.test_case "parse: float64le roundtrip" `Quick
        test_float64le_roundtrip;
      Alcotest.test_case "parse: float64 nan" `Quick test_float64_nan_roundtrip;
      Alcotest.test_case "parse: float32 keeps its bits" `Quick
        test_float32_bits_roundtrip;
      Alcotest.test_case "is_finite: rejects nan" `Quick test_finite_rejects_nan;
      Alcotest.test_case "is_finite: accepts finite" `Quick test_finite_accepts;
      Alcotest.test_case "is_finite: rejects inf" `Quick test_finite_rejects_inf;
      Alcotest.test_case "is_finite: refuses a mapped float" `Quick
        test_finite_refuses_mapped;
      Alcotest.test_case "float: a constraint reads its own bytes" `Quick
        test_float_constraint_offset;
      Alcotest.test_case "codec: rest-of-buffer payload" `Quick
        test_rest_of_buffer_codec;
      Alcotest.test_case "codec: all_bytes as field" `Quick
        test_all_bytes_in_codec;
      Alcotest.test_case "encode: codec-with-all_bytes tail roundtrip" `Quick
        test_codec_all_bytes_tail;
      Alcotest.test_case "codec: all_zeros as field" `Quick
        test_all_zeros_in_codec;
      Alcotest.test_case "codec: reject greedy embedded sub-codec not last"
        `Quick test_reject_greedy_embedded_not_last;
      Alcotest.test_case "parse: byte_array_where accepts" `Quick
        test_bawhere_accepts;
      Alcotest.test_case "parse: byte_array_where rejects" `Quick
        test_bawhere_rejects;
      Alcotest.test_case "encode: byte_array_where rejects" `Quick
        test_bawhere_enc_rejects;
      Alcotest.test_case "parse: variants valid" `Quick
        test_parse_variants_valid;
      Alcotest.test_case "parse: variants invalid" `Quick
        test_parse_variants_invalid;
      Alcotest.test_case "parse: all_bytes" `Quick test_parse_all_bytes;
      Alcotest.test_case "parse: all_zeros valid" `Quick
        test_parse_all_zeros_valid;
      Alcotest.test_case "parse: all_zeros invalid" `Quick
        test_parse_all_zeros_invalid;
      Alcotest.test_case "parse: bitfield" `Quick test_parse_bitfield;
      Alcotest.test_case "parse: eof error" `Quick test_parse_eof;
      Alcotest.test_case "parse: struct" `Quick test_parse_struct;
      Alcotest.test_case "parse: struct constraint" `Quick
        test_parse_struct_constraint;
      Alcotest.test_case "parse: struct constraint fail" `Quick
        test_parse_struct_constraint_fail;
      Alcotest.test_case "parse: struct action return true" `Quick
        test_parse_action_return_true;
      Alcotest.test_case "parse: struct action return false" `Quick
        test_parse_action_return_false;
      Alcotest.test_case "parse: struct action var" `Quick
        test_parse_struct_action_var;
      Alcotest.test_case "parse: struct action abort" `Quick
        test_parse_struct_action_abort;
      Alcotest.test_case "parse: param struct with params" `Quick
        test_parse_param_with_params;
      Alcotest.test_case "parse: param struct where fail" `Quick
        test_parse_param_where_fail;
      Alcotest.test_case "encode: param size threads env" `Quick
        test_param_size_encode;
      Alcotest.test_case "encode: param size length mismatch" `Quick
        test_param_encode_length_mismatch;
      Alcotest.test_case "encode: param codec without env rejected" `Quick
        test_param_encode_no_env;
      Alcotest.test_case "encode: env with unbound param rejected" `Quick
        test_param_encode_unbound;
      (* sizeof / sizeof_this / field_pos *)
      Alcotest.test_case "sizeof" `Quick test_sizeof;
      Alcotest.test_case "sizeof_this" `Quick test_sizeof_this;
      Alcotest.test_case "sizeof_this fail" `Quick test_sizeof_this_fail;
      Alcotest.test_case "field_pos" `Quick test_field_pos;
      Alcotest.test_case "field_pos fail" `Quick test_field_pos_fail;
      Alcotest.test_case "sizeof_this with action" `Quick
        test_sizeof_this_with_action;
      (* encoding *)
      Alcotest.test_case "encode: uint8" `Quick test_encode_uint8;
      Alcotest.test_case "encode: uint16 le" `Quick test_encode_uint16_le;
      Alcotest.test_case "encode: uint16 be" `Quick test_encode_uint16_be;
      Alcotest.test_case "encode: uint32 le" `Quick test_encode_uint32_le;
      Alcotest.test_case "encode: uint32 be" `Quick test_encode_uint32_be;
      Alcotest.test_case "encode: array" `Quick test_encode_array;
      Alcotest.test_case "encode: array cardinality" `Quick
        test_encode_array_cardinality;
      Alcotest.test_case "repeat: exact byte budget" `Quick
        test_repeat_exact_budget_direct;
      Alcotest.test_case "nested: exact region" `Quick
        test_nested_exact_region_direct;
      Alcotest.test_case "region/cardinality interpreter contract" `Quick
        test_region_cardinality_contract;
      Alcotest.test_case "encode: byte_array" `Quick test_encode_byte_array;
      Alcotest.test_case "encode: variants" `Quick test_encode_variants;
      Alcotest.test_case "encode: bitfield" `Quick test_encode_bitfield;
      Alcotest.test_case "encode: bitfield LSB-first" `Quick
        test_encode_bitfield_lsb_first;
      Alcotest.test_case "bits: single-field positions" `Quick
        test_bits_single_field_positions;
      Alcotest.test_case "bits: roundtrip all (base, bit_order)" `Quick
        test_bits_roundtrip_all_combos;
      (* roundtrip *)
      Alcotest.test_case "roundtrip: uint8" `Quick test_roundtrip_uint8;
      Alcotest.test_case "roundtrip: uint16" `Quick test_roundtrip_uint16;
      Alcotest.test_case "roundtrip: uint32" `Quick test_roundtrip_uint32;
      Alcotest.test_case "roundtrip: array" `Quick test_roundtrip_array;
      Alcotest.test_case "roundtrip: byte_array" `Quick
        test_roundtrip_byte_array;
      Alcotest.test_case "encode rejects: unlisted enum value" `Quick
        test_encode_rejects_unlisted_enum;
      Alcotest.test_case "encode rejects: non-zero all_zeros" `Quick
        test_encode_rejects_non_zero_padding;
      Alcotest.test_case "encode rejects: where violation" `Quick
        test_encode_rejects_where_violation;
    ] )
