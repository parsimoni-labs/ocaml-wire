open Wire
open Test_helpers

let set = setter

(* Zero-copy view tests *)

let test_view_get_uint () =
  let codec, cf_x, cf_y =
    let f_x = Field.make "x" uint16be in
    let f_y = Field.make "y" uint16be in
    let cf_x = Codec.(f_x $ fun (r : multi_record) -> r.x) in
    let cf_y = Codec.(f_y $ fun (r : multi_record) -> r.y) in
    let codec =
      Codec.make "ViewUint" (fun a b -> { x = a; y = b }) [ cf_x; cf_y ]
    in
    (codec, cf_x, cf_y)
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0x1234;
  Bytes.set_uint16_be buf 2 0x5678;
  Alcotest.(check int)
    "get x" 0x1234
    (UInt16.to_int ((reader codec cf_x) buf 0));
  Alcotest.(check int)
    "get y" 0x5678
    (UInt16.to_int ((reader codec cf_y) buf 0))

let test_view_get_bool () =
  (* With the default [Msb_first], the flag declared first is bit 7. *)
  let codec, cf_flag =
    let f_flag = Field.make "flag" (bit (bits ~width:1 U8)) in
    let cf_flag = Codec.(f_flag $ fst) in
    let codec =
      let open Codec in
      make "ViewBool"
        (fun flag code -> (flag, code))
        [ cf_flag; Field.make "code" (bits ~width:7 U8) $ snd ]
    in
    (codec, cf_flag)
  in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0x80;
  Alcotest.(check bool) "get flag=true" true ((reader codec cf_flag) buf 0);
  Bytes.set_uint8 buf 0 0x00;
  Alcotest.(check bool) "get flag=false" false ((reader codec cf_flag) buf 0)

let test_view_set_uint () =
  let codec, cf_x, cf_y =
    let f_x = Field.make "x" uint16be in
    let f_y = Field.make "y" uint16be in
    let cf_x = Codec.(f_x $ fun (r : multi_record) -> r.x) in
    let cf_y = Codec.(f_y $ fun (r : multi_record) -> r.y) in
    let codec = Codec.make "ViewSetUint" (fun x y -> { x; y }) [ cf_x; cf_y ] in
    (codec, cf_x, cf_y)
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0x1234;
  Bytes.set_uint16_be buf 2 0x5678;
  set codec cf_x buf 0 (UInt16.of_int 0xAAAA);
  Alcotest.(check int)
    "get x after set" 0xAAAA
    (UInt16.to_int ((reader codec cf_x) buf 0));
  Alcotest.(check int)
    "y unchanged" 0x5678
    (UInt16.to_int ((reader codec cf_y) buf 0))

let test_view_bounds_check () =
  let codec =
    let open Codec in
    make "ViewBounds" (fun a -> a) [ (Field.make "a" uint32be $ fun a -> a) ]
  in
  let buf = Bytes.create 2 in
  match Codec.decode codec buf ~off:0 with
  | Error { Error.kind = Unexpected_eof _; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e
  | Ok _ -> Alcotest.fail "expected decode failure"

let test_view_with_offset () =
  let codec, cf_a =
    let f_a = Field.make "a" uint16be in
    let cf_a = Codec.(f_a $ fun a -> a) in
    let codec = Codec.make "ViewOff" (fun a -> a) [ cf_a ] in
    (codec, cf_a)
  in
  let buf = Bytes.create 6 in
  Bytes.set_uint16_be buf 0 0x1111;
  Bytes.set_uint16_be buf 2 0x2222;
  Bytes.set_uint16_be buf 4 0x3333;
  Alcotest.(check int)
    "get at offset 2" 0x2222
    (UInt16.to_int ((reader codec cf_a) buf 2))

let test_view_set_bool () =
  (* With the default [Msb_first], the flag declared first is bit 7. *)
  let codec, cf_flag =
    let f_flag = Field.make "flag" (bit (bits ~width:1 U8)) in
    let cf_flag = Codec.(f_flag $ fst) in
    let codec =
      let open Codec in
      make "ViewSetBool"
        (fun flag code -> (flag, code))
        [ cf_flag; Field.make "code" (bits ~width:7 U8) $ snd ]
    in
    (codec, cf_flag)
  in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0x00;
  set codec cf_flag buf 0 true;
  Alcotest.(check bool)
    "get flag after set true" true
    ((reader codec cf_flag) buf 0);
  Alcotest.(check int) "byte value (MSB-first)" 0x80 (Bytes.get_uint8 buf 0);
  set codec cf_flag buf 0 false;
  Alcotest.(check bool)
    "get flag after set false" false
    ((reader codec cf_flag) buf 0);
  Alcotest.(check int) "byte cleared" 0x00 (Bytes.get_uint8 buf 0)

(* One field name in two codecs *)

let test_view_shared_field_spec () =
  (* [x] is at offset 0 in [codec1] and at offset 2 in [codec2]. *)
  let f1_x = Field.make "x" uint16be in
  let cf1_x = Codec.(f1_x $ fun (x, _) -> x) in
  let codec1 =
    let open Codec in
    make "Share1"
      (fun x y -> (x, y))
      [ cf1_x; (Field.make "y" uint16be $ fun (_, y) -> y) ]
  in
  let f2_x = Field.make "x" uint16be in
  let cf2_x = Codec.(f2_x $ fun (x, _) -> x) in
  let codec2 =
    let open Codec in
    make "Share2"
      (fun _pad x -> (x, UInt16.zero))
      [ (Field.make "pad" uint16be $ fun _ -> UInt16.zero); cf2_x ]
  in
  let buf1 = Bytes.create 4 in
  Bytes.set_uint16_be buf1 0 0xAAAA;
  Bytes.set_uint16_be buf1 2 0xBBBB;
  let buf2 = Bytes.create 4 in
  Bytes.set_uint16_be buf2 0 0x0000;
  Bytes.set_uint16_be buf2 2 0xCCCC;
  Alcotest.(check int)
    "codec1 get x" 0xAAAA
    (UInt16.to_int ((reader codec1 cf1_x) buf1 0));
  Alcotest.(check int)
    "codec2 get x" 0xCCCC
    (UInt16.to_int ((reader codec2 cf2_x) buf2 0))

let test_view_shared_bitfield_spec () =
  (* [a] is the top 3 bits of [codec1] and the bottom 3 bits of [codec2]. *)
  let f1_a = Field.make "a" (bits ~width:3 U8) in
  let cf1_a = Codec.(f1_a $ fun (a, _) -> a) in
  let codec1 =
    let open Codec in
    make "ShareBf1"
      (fun a b -> (a, b))
      [ cf1_a; (Field.make "b" (bits ~width:5 U8) $ fun (_, b) -> b) ]
  in
  let f2_a = Field.make "a" (bits ~width:3 U8) in
  let cf2_a = Codec.(f2_a $ fun (a, _) -> a) in
  let codec2 =
    let open Codec in
    make "ShareBf2"
      (fun _pad a -> (a, 0))
      [ (Field.make "pad" (bits ~width:5 U8) $ fun _ -> 0); cf2_a ]
  in
  (* 0xE3 is 0b1110_0011. *)
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0xE3;
  Alcotest.(check int) "codec1 get a (top 3)" 7 ((reader codec1 cf1_a) buf 0);
  Alcotest.(check int) "codec2 get a (bot 3)" 3 ((reader codec2 cf2_a) buf 0)

let test_view_shared_set_independent () =
  (* A set through one codec's field leaves the other codec's field alone. *)
  let f1 = Field.make "v" (bits ~width:4 U8) in
  let cf1 = Codec.(f1 $ fun (v, _) -> v) in
  let codec1 =
    let open Codec in
    make "SetShare1"
      (fun v pad -> (v, pad))
      [ cf1; (Field.make "pad" (bits ~width:4 U8) $ fun (_, p) -> p) ]
  in
  let f2 = Field.make "v" (bits ~width:4 U8) in
  let cf2 = Codec.(f2 $ fun (v, _) -> v) in
  let codec2 =
    let open Codec in
    make "SetShare2"
      (fun pad v -> (v, pad))
      [ (Field.make "pad" (bits ~width:4 U8) $ fun (_, p) -> p); cf2 ]
  in
  let buf = Bytes.create 1 in
  set codec1 cf1 buf 0 0xA;
  Alcotest.(check int) "byte after set1" 0xA0 (Bytes.get_uint8 buf 0);
  Alcotest.(check int) "codec2 get after set1" 0 ((reader codec2 cf2) buf 0);
  set codec2 cf2 buf 0 0x5;
  Alcotest.(check int) "byte after set2" 0xA5 (Bytes.get_uint8 buf 0);
  Alcotest.(check int) "codec1 get after set2" 0xA ((reader codec1 cf1) buf 0)

(* byte_slice tests *)

let test_view_byte_slice_get () =
  let f_payload = Field.make "payload" (byte_slice ~size:(int 4)) in
  let cf_payload = Codec.(f_payload $ fun (_, p) -> p) in
  let codec =
    let open Codec in
    make "SliceRec"
      (fun hdr payload -> (hdr, payload))
      [ (Field.make "hdr" uint16be $ fun (h, _) -> h); cf_payload ]
  in
  let buf = Bytes.create 6 in
  Bytes.set_uint16_be buf 0 0xABCD;
  Bytes.set_uint8 buf 2 0x10;
  Bytes.set_uint8 buf 3 0x20;
  Bytes.set_uint8 buf 4 0x30;
  Bytes.set_uint8 buf 5 0x40;
  let payload = (reader codec cf_payload) buf 0 in
  Alcotest.(check int) "payload first" 2 (Bs.first payload);
  Alcotest.(check int) "payload length" 4 (Bs.length payload);
  Alcotest.(check bool) "same buffer" true (Bs.bytes payload == buf);
  Alcotest.(check int)
    "payload[0]" 0x10
    (Bytes.get_uint8 (Bs.bytes payload) (Bs.first payload));
  Alcotest.(check int)
    "payload[3]" 0x40
    (Bytes.get_uint8 (Bs.bytes payload) (Bs.first payload + 3))

let test_view_byte_slice_decode () =
  let codec =
    let open Codec in
    make "SliceDec"
      (fun tag payload -> (tag, payload))
      [
        (Field.make "tag" uint8 $ fun (t, _) -> t);
        (Field.make "data" (byte_slice ~size:(int 3)) $ fun (_, p) -> p);
      ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint8 buf 0 0xFF;
  Bytes.set_uint8 buf 1 0xAA;
  Bytes.set_uint8 buf 2 0xBB;
  Bytes.set_uint8 buf 3 0xCC;
  let tag, payload = decode_ok (Codec.decode codec buf ~off:0) in
  Alcotest.(check int) "tag" 0xFF (UInt8.to_int tag);
  Alcotest.(check int) "payload first" 1 (Bs.first payload);
  Alcotest.(check int) "payload length" 3 (Bs.length payload);
  Alcotest.(check int)
    "payload[0]" 0xAA
    (Bytes.get_uint8 (Bs.bytes payload) (Bs.first payload))

let test_view_byte_slice_nested () =
  let f_val = Field.make "val" uint16be in
  let cf_val = Codec.(f_val $ fun v -> v) in
  let inner_codec = Codec.make "Inner" (fun v -> v) [ cf_val ] in
  let f_payload = Field.make "payload" (byte_slice ~size:(int 2)) in
  let cf_payload = Codec.(f_payload $ fun (_, p) -> p) in
  let outer_codec =
    let open Codec in
    make "Outer"
      (fun hdr payload -> (hdr, payload))
      [ (Field.make "hdr" uint16be $ fun (h, _) -> h); cf_payload ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0x0001;
  Bytes.set_uint16_be buf 2 0x1234;
  let payload_off = Bs.first ((reader outer_codec cf_payload) buf 0) in
  let inner_val = (reader inner_codec cf_val) buf payload_off in
  Alcotest.(check int)
    "inner val via zero-copy" 0x1234 (UInt16.to_int inner_val)

(* Reads and writes at an offset, through layers of slices *)

let test_raw_get_uint () =
  let f_a = Field.make "a" uint16be in
  let f_b = Field.make "b" uint8 in
  let cf_a = Codec.(f_a $ fun (a, _) -> a) in
  let cf_b = Codec.(f_b $ fun (_, b) -> b) in
  let codec = Codec.make "RawU" (fun a b -> (a, b)) [ cf_a; cf_b ] in
  let buf = Bytes.create 3 in
  Bytes.set_uint16_be buf 0 0x1234;
  Bytes.set_uint8 buf 2 0xFF;
  Alcotest.(check int)
    "get a" 0x1234
    (UInt16.to_int ((reader codec cf_a) buf 0));
  Alcotest.(check int) "get b" 0xFF (UInt8.to_int ((reader codec cf_b) buf 0))

let test_raw_get_bitfield () =
  (* With the default [Msb_first], [hi], declared first, is the top nibble. *)
  let f_hi = Field.make "hi" (bits ~width:4 U8) in
  let f_lo = Field.make "lo" (bits ~width:4 U8) in
  let cf_hi = Codec.(f_hi $ fun (h, _) -> h) in
  let cf_lo = Codec.(f_lo $ fun (_, l) -> l) in
  let codec = Codec.make "RawBF" (fun hi lo -> (hi, lo)) [ cf_hi; cf_lo ] in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0xA7;
  Alcotest.(check int) "get hi" 0xA ((reader codec cf_hi) buf 0);
  Alcotest.(check int) "get lo" 0x7 ((reader codec cf_lo) buf 0)

let test_raw_set_uint () =
  let f_a = Field.make "a" uint16be in
  let f_b = Field.make "b" uint8 in
  let cf_a = Codec.(f_a $ fun (a, _) -> a) in
  let cf_b = Codec.(f_b $ fun (_, b) -> b) in
  let codec = Codec.make "RawSU" (fun a b -> (a, b)) [ cf_a; cf_b ] in
  let buf = Bytes.create 3 in
  Bytes.fill buf 0 3 '\x00';
  set codec cf_a buf 0 (UInt16.of_int 0xABCD);
  set codec cf_b buf 0 (UInt8.of_int 0x42);
  Alcotest.(check int) "set a" 0xABCD (Bytes.get_uint16_be buf 0);
  Alcotest.(check int) "set b" 0x42 (Bytes.get_uint8 buf 2)

let test_raw_set_bitfield () =
  let f_hi = Field.make "hi" (bits ~width:4 U8) in
  let f_lo = Field.make "lo" (bits ~width:4 U8) in
  let cf_hi = Codec.(f_hi $ fun (h, _) -> h) in
  let cf_lo = Codec.(f_lo $ fun (_, l) -> l) in
  let codec = Codec.make "RawSBF" (fun hi lo -> (hi, lo)) [ cf_hi; cf_lo ] in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0x00;
  set codec cf_hi buf 0 0xC;
  set codec cf_lo buf 0 0x3;
  Alcotest.(check int) "set bf byte" 0xC3 (Bytes.get_uint8 buf 0)

let test_raw_sub_nested () =
  let f_val = Field.make "val" uint16be in
  let cf_val = Codec.(f_val $ fun v -> v) in
  let inner_codec = Codec.make "Inner" (fun v -> v) [ cf_val ] in
  let f_payload = Field.make "payload" (byte_slice ~size:(int 2)) in
  let cf_payload = Codec.(f_payload $ fun (_, p) -> p) in
  let outer_codec =
    let open Codec in
    make "Outer"
      (fun hdr payload -> (hdr, payload))
      [ (Field.make "hdr" uint16be $ fun (h, _) -> h); cf_payload ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0x0001;
  Bytes.set_uint16_be buf 2 0x5678;
  let inner_off = Bs.first ((reader outer_codec cf_payload) buf 0) in
  Alcotest.(check int) "sub offset" 2 inner_off;
  let inner_val = (reader inner_codec cf_val) buf inner_off in
  Alcotest.(check int) "inner val via sub+get" 0x5678 (UInt16.to_int inner_val)

let test_raw_sub_three_layers () =
  let f_x = Field.make "x" uint8 in
  let cf_x = Codec.(f_x $ fun x -> x) in
  let inner = Codec.make "L3" (fun x -> x) [ cf_x ] in
  let f_mid_payload = Field.make "data" (byte_slice ~size:(int 1)) in
  let cf_mid_payload = Codec.(f_mid_payload $ fun (_, p) -> p) in
  let mid =
    let open Codec in
    make "L2"
      (fun tag payload -> (tag, payload))
      [ (Field.make "tag" uint8 $ fun (t, _) -> t); cf_mid_payload ]
  in
  let f_body = Field.make "body" (byte_slice ~size:(int 2)) in
  let cf_body = Codec.(f_body $ fun (_, b) -> b) in
  let outer =
    let open Codec in
    make "L1"
      (fun hdr body -> (hdr, body))
      [ (Field.make "hdr" uint16be $ fun (h, _) -> h); cf_body ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0xAAAA;
  Bytes.set_uint8 buf 2 0xBB;
  Bytes.set_uint8 buf 3 0xCC;
  let mid_off = Bs.first ((reader outer cf_body) buf 0) in
  Alcotest.(check int) "mid offset" 2 mid_off;
  let inner_off = Bs.first ((reader mid cf_mid_payload) buf mid_off) in
  Alcotest.(check int) "inner offset" 3 inner_off;
  let x = (reader inner cf_x) buf inner_off in
  Alcotest.(check int) "3-layer get" 0xCC (UInt8.to_int x)

let test_raw_with_offset () =
  let f_v = Field.make "v" uint32be in
  let cf_v = Codec.(f_v $ fun v -> v) in
  let codec = Codec.make "RawOff" (fun v -> v) [ cf_v ] in
  let buf = Bytes.create 20 in
  Bytes.fill buf 0 20 '\x00';
  set codec cf_v buf 10 (Wire.Private.UInt32.of_int32 0xDEADBEEFl);
  Alcotest.(check int32)
    "get at offset 10" 0xDEADBEEFl
    (UInt32.to_int32 ((reader codec cf_v) buf 10))

(* Checks *)

type hdr = { kind : int; len : UInt16.t }

let f_kind =
  Field.make "kind" ~where:(fun k -> Expr.(Field.ref k <= int 3)) uint8

let hdr_kind = Codec.(f_kind $ fun h -> UInt8.of_int h.kind)
let f_len = Field.make "len" uint16be
let hdr_len = Codec.(f_len $ fun h -> h.len)

let hdr =
  Codec.make "Hdr"
    (fun kind len -> { kind = UInt8.to_int kind; len })
    Codec.[ hdr_kind; hdr_len ]

let lookalike_len = Codec.(Field.make "len" uint16be $ fun h -> h.len)
let check_at ?len c buf off = Result.is_ok (View.check ?len c buf ~off)
let validates c buf off = check_at c buf off

(* The check answers the error [Codec.decode] answers for the same bytes, and
   an offset outside the buffer is an [Unexpected_eof] at that offset. *)
let test_check_agrees () =
  let buf = Bytes.of_string "\x01\x00\x0c\x07\x00\x01\x02" in
  let n = Bytes.length buf in
  for off = -2 to n + 1 do
    let name = Fmt.str "off %d" off in
    match View.check hdr buf ~off with
    | exception Invalid_argument msg -> Alcotest.failf "%s: raised %s" name msg
    | r when off < 0 || off > n -> (
        match r with
        | Error { Error.kind = Unexpected_eof _; at; _ } ->
            Alcotest.(check int) name off at
        | Error e -> Alcotest.failf "%s: %a" name Error.pp e
        | Ok _ -> Alcotest.failf "%s: a record outside the buffer" name)
    | Ok _ -> (
        match Codec.decode hdr buf ~off with
        | Ok _ -> ()
        | Error e -> Alcotest.failf "%s: decode refuses: %a" name Error.pp e)
    | Error e -> (
        match Codec.decode hdr buf ~off with
        | Ok _ -> Alcotest.failf "%s: decode accepts" name
        | Error e' ->
            Alcotest.(check string)
              name (Fmt.str "%a" Error.pp e') (Fmt.str "%a" Error.pp e))
  done

let test_check_window () =
  let buf = Bytes.of_string "\x01\x00\x0c\x02\x00\x0d" in
  Alcotest.(check bool) "whole window" true (check_at ~len:3 hdr buf 0);
  Alcotest.(check bool) "short window" false (check_at ~len:2 hdr buf 0);
  Alcotest.(check bool) "window past the end" false (check_at ~len:4 hdr buf 3);
  Alcotest.(check bool) "negative window" false (check_at ~len:(-1) hdr buf 0);
  Alcotest.(check bool) "negative offset" false (check_at ~len:3 hdr buf (-1));
  Alcotest.(check bool) "second record" true (check_at ~len:3 hdr buf 3)

(* A record of variable size checked in a window is checked in its bytes
   alone, as [View.check] checks a copy of the window. *)
type tlv = { tag : UInt8.t; size : UInt8.t; body : string }

let f_tlv_size = Field.make "size" uint8

let tlv =
  Codec.make "Tlv"
    (fun tag size body -> { tag; size; body })
    Codec.
      [
        (Field.make "tag" uint8 $ fun t -> t.tag);
        (f_tlv_size $ fun t -> t.size);
        ( Field.make "body" (byte_array ~size:(Field.ref f_tlv_size)) $ fun t ->
          t.body );
      ]

let test_check_window_variable () =
  let buf = Bytes.of_string "\x07\x03abc\x08\x01z" in
  let n = Bytes.length buf in
  for off = 0 to n do
    for len = 0 to n - off do
      let window = Bytes.sub buf off len in
      Alcotest.(check bool)
        (Fmt.str "window %d+%d" off len)
        (validates tlv window 0)
        (check_at ~len tlv buf off)
    done
  done

(* A refused record has no view: the check answers the error of the field
   whose constraint fails. *)
let test_check_refused () =
  match View.check hdr (Bytes.of_string "\x09\x00\x00") ~off:0 with
  | Error { Error.kind = Constraint_failed { which = Field; _ }; at = 0; _ } ->
      ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e
  | Ok _ -> Alcotest.fail "a view of a refused record"

(* The check never raises on its window. *)
let test_check_bad_window () =
  let buf = Bytes.of_string "\x01\x00\x0c" in
  List.iter
    (fun (off, len) ->
      match View.check ?len hdr buf ~off with
      | Error { Error.kind = Unexpected_eof _; at; _ } ->
          Alcotest.(check int) "at" off at
      | Error e -> Alcotest.failf "wrong error: %a" Error.pp e
      | Ok _ -> Alcotest.fail "a record outside its window"
      | exception Invalid_argument msg -> Alcotest.failf "raised %s" msg)
    [
      (-1, None);
      (min_int, None);
      (4, None);
      (max_int, None);
      (0, Some (-1));
      (0, Some 4);
      (2, Some max_int);
      (-1, Some 3);
    ]

(* Fields *)

let hdr_view s = decode_ok (View.check hdr (Bytes.of_string s) ~off:0)

let test_field_of_another_codec () =
  let v = hdr_view "\x01\x00\x0c" in
  (match View.get v lookalike_len with
  | _ -> Alcotest.fail "a read of a field of another codec"
  | exception Invalid_argument _ -> ());
  match View.set v lookalike_len (UInt16.of_int 1) with
  | _ -> Alcotest.fail "a write of a field of another codec"
  | exception Invalid_argument _ -> ()

(* A field bound in another codec of the same record type reads and writes
   the place its [Field.t] has in the codec of the view. *)
let test_field_same_record_type () =
  let far_len = Codec.(f_len $ fun h -> h.len) in
  let far =
    Codec.make "Far"
      (fun _ len -> { kind = 0; len })
      Codec.
        [
          ( Field.make "pad" (byte_array ~size:(int 8)) $ fun _ ->
            String.make 8 '\000' );
          far_len;
        ]
  in
  ignore far;
  let buf = Bytes.of_string "\x01\x00\x0c" in
  let v = decode_ok (View.check hdr buf ~off:0) in
  Alcotest.(check int) "read" 0x0c (UInt16.to_int (View.get v far_len));
  decode_ok (View.set v far_len (UInt16.of_int 0x1234));
  Alcotest.(check string) "written" "\x01\x12\x34" (Bytes.to_string buf)

let test_set_refuses () =
  let buf = Bytes.of_string "\x12" in
  let nibble = Codec.(Field.make "n" (bits ~width:4 U8) $ fst) in
  let c =
    Codec.make "Nibbles"
      (fun n m -> (n, m))
      Codec.[ nibble; Field.make "m" (bits ~width:4 U8) $ snd ]
  in
  let v = decode_ok (View.check c buf ~off:0) in
  (match View.set v nibble 0x1F with
  | _ -> Alcotest.fail "a value wider than its field"
  | exception Invalid_argument _ -> ());
  Alcotest.(check string) "unchanged" "\x12" (Bytes.to_string buf)

(* A field after one of variable size reads and writes where the record
   places it. *)
let test_read_after_variable () =
  let trailer = Codec.(Field.make "trailer" uint8 $ snd) in
  let c =
    Codec.make "AfterVar"
      (fun t trailer -> (t, trailer))
      Codec.[ Field.make "tlv" (codec tlv) $ fst; trailer ]
  in
  let buf = Bytes.of_string "\x07\x03abc\x2a" in
  let v = decode_ok (View.check c buf ~off:0) in
  Alcotest.(check int) "trailer" 0x2a (UInt8.to_int (View.get v trailer));
  decode_ok (View.set v trailer (UInt8.of_int 1));
  Alcotest.(check string) "written" "\x07\x03abc\x01" (Bytes.to_string buf)

let test_read_map () =
  let colour =
    Codec.(
      Field.make "colour"
        (variants "Colour" [ ("red", `Red); ("blue", `Blue) ] uint8)
      $ fst)
  in
  let c =
    Codec.make "Colours"
      (fun c n -> (c, n))
      Codec.[ colour; Field.make "n" uint8 $ snd ]
  in
  let v = decode_ok (View.check c (Bytes.of_string "\x01\x05") ~off:0) in
  Alcotest.(check bool) "blue" true (View.get v colour = `Blue)

(* Layers *)

type gated = { gate : UInt8.t; inner : inner option; after : UInt8.t }

let f_gate = Field.make "gate" uint8

let gated_inner =
  Codec.(
    Field.optional "inner"
      ~present:Expr.(Field.ref f_gate <> int 0)
      (codec inner_codec)
    $ fun g -> g.inner)

let gated =
  Codec.make "Gated"
    (fun gate inner after -> { gate; inner; after })
    Codec.
      [
        (f_gate $ fun g -> g.gate);
        gated_inner;
        (Field.make "after" uint8 $ fun g -> g.after);
      ]

let inner_value = Codec.(f_inner_value $ fun (i : inner) -> i.value)
let present = "\x01\x07\x12\x34\x09"
let absent = "\x00\x09"

let test_layer_sub () =
  let l = Codec.opt_layer gated_inner in
  let sub s =
    View.sub (decode_ok (View.check gated (Bytes.of_string s) ~off:0)) l
  in
  (match sub present with
  | Some v ->
      Alcotest.(check int)
        "inner value" 0x1234
        (UInt16.to_int (View.get v inner_value))
  | None -> Alcotest.fail "present layer is None");
  Alcotest.(check bool) "absent" true (Option.is_none (sub absent))

let test_layer_refused () =
  match Codec.layer Codec.(Field.make "n" uint8 $ Fun.id) with
  | _ -> Alcotest.fail "a layer of a byte"
  | exception Invalid_argument _ -> ()

let test_field_path () =
  let path = Codec.(opt_layer gated_inner / inner_value) in
  let read s =
    View.get (decode_ok (View.check gated (Bytes.of_string s) ~off:0)) path
    |> Option.map UInt16.to_int
  in
  Alcotest.(check (option int)) "present" (Some 0x1234) (read present);
  Alcotest.(check (option int)) "absent" None (read absent)

(* Folds *)

let lens buf =
  View.fold hdr
    Codec.[ hdr_len ]
    buf ~init:[]
    ~f:(fun acc len -> UInt16.to_int len :: acc)

let test_fold_back_to_back () =
  (match lens (Bytes.of_string "\x01\x00\x0c\x02\x00\x0d") with
  | Ok l -> Alcotest.(check (list int)) "lens" [ 13; 12 ] l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e);
  (match lens Bytes.empty with
  | Ok l -> Alcotest.(check (list int)) "empty" [] l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e);
  match lens (Bytes.of_string "\x01\x00\x0c\x09\x00\x0d") with
  | Ok _ -> Alcotest.fail "a refused record folded"
  | Error (e, acc) ->
      Alcotest.(check int) "at" 3 e.at;
      Alcotest.(check (list int)) "acc" [ 12 ] acc

(* Bits and a map over the bitfields of a 32-bit word, folded over records
   back to back, read as [decode] decodes them, the last record's too, whose
   8-byte word runs past the buffer. *)
let flags_b =
  Codec.(Field.make "b" (bit (bits ~width:1 U32be)) $ fun (_, b, _) -> b)

let flags_c =
  Codec.(
    Field.make "c"
      (map
         ~decode:(fun x -> x * 2)
         ~encode:(fun x -> x lsr 1)
         (bits ~width:27 U32be))
    $ fun (_, _, c) -> c)

let flags =
  Codec.make "Flags"
    (fun a b c -> (a, b, c))
    Codec.
      [
        (Field.make "a" (bits ~width:4 U32be) $ fun (a, _, _) -> a);
        flags_b;
        flags_c;
      ]

let test_fold_bits () =
  let records = [ (1, true, 0x2468); (15, false, 0); (0, true, 0xFFFFFFE) ] in
  let buf = Bytes.create (4 * List.length records) in
  List.iteri (fun i r -> Codec.encode flags r buf ~off:(4 * i)) records;
  let folded =
    View.fold flags
      Codec.[ flags_b; flags_c ]
      buf ~init:[]
      ~f:(fun acc b c -> (b, c) :: acc)
  in
  match folded with
  | Ok l ->
      Alcotest.(check (list (pair bool int)))
        "fields"
        (List.map (fun (_, b, c) -> (b, c)) records)
        (List.rev l)
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e

let test_fold_stride () =
  let buf =
    Bytes.of_string "\x01\x00\x0c\xff\x09\x00\x0d\xff\x02\x00\x0e\xff\x00"
  in
  let fold ?invalid () =
    View.fold ~stride:4 ?invalid hdr
      Codec.[ hdr_len ]
      buf ~init:[]
      ~f:(fun acc len -> UInt16.to_int len :: acc)
  in
  (match fold ~invalid:(fun acc -> -1 :: acc) () with
  | Ok l -> Alcotest.(check (list int)) "slots" [ 14; -1; 12 ] l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e);
  match fold () with
  | Ok _ -> Alcotest.fail "a refused slot folded"
  | Error (e, acc) ->
      Alcotest.(check int) "at" 4 e.at;
      Alcotest.(check (list int)) "acc" [ 12 ] acc

let test_fold_index () =
  let buf = Bytes.of_string "\x01\x00\x0c\x02\x00\x0d" in
  let offs = [| 3; 0; 5 |] and lens = [| 3; 3; 3 |] in
  match
    View.fold ~offs ~lens
      ~invalid:(fun acc -> -1 :: acc)
      hdr
      Codec.[ hdr_len ]
      buf ~init:[]
      ~f:(fun acc len -> UInt16.to_int len :: acc)
  with
  | Ok l -> Alcotest.(check (list int)) "frames" [ -1; 12; 13 ] l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e

let test_fold_misuse () =
  let buf = Bytes.empty in
  let raises name f = Alcotest.(check bool) name true (raises_invalid f) in
  let f acc _ = acc in
  raises "stride 0" (fun () ->
      View.fold ~stride:0 hdr Codec.[ hdr_len ] buf ~init:() ~f);
  raises "offs alone" (fun () ->
      View.fold ~offs:[||] hdr Codec.[ hdr_len ] buf ~init:() ~f);
  raises "offs and lens" (fun () ->
      View.fold ~offs:[| 0 |] ~lens:[||] hdr Codec.[ hdr_len ] buf ~init:() ~f);
  raises "stride and offs" (fun () ->
      View.fold ~stride:1 ~offs:[||] ~lens:[||] hdr
        Codec.[ hdr_len ]
        buf ~init:() ~f);
  raises "invalid back to back" (fun () ->
      View.fold ~invalid:Fun.id hdr Codec.[ hdr_len ] buf ~init:() ~f);
  raises "a field of another codec" (fun () ->
      View.fold hdr Codec.[ lookalike_len ] buf ~init:() ~f)

let test_fold_fields_in_order () =
  match
    View.fold hdr
      Codec.[ hdr_len; hdr_kind; hdr_len ]
      (Bytes.of_string "\x01\x00\x0c\x02\x00\x0d")
      ~init:[]
      ~f:(fun acc len kind len' ->
        (UInt16.to_int len, UInt8.to_int kind, UInt16.to_int len') :: acc)
  with
  | Ok l ->
      Alcotest.(check (list (triple int int int)))
        "fields"
        [ (13, 2, 13); (12, 1, 12) ]
        l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e

(* More fields than the saturated calls take. *)
let test_fold_many_fields () =
  match
    View.fold hdr
      Codec.[ hdr_kind; hdr_len; hdr_kind; hdr_len; hdr_kind ]
      (Bytes.of_string "\x01\x00\x0c")
      ~init:0
      ~f:(fun acc a b c d e ->
        acc + UInt8.to_int a + UInt16.to_int b + UInt8.to_int c
        + UInt16.to_int d + UInt8.to_int e)
  with
  | Ok n -> Alcotest.(check int) "sum" 27 n
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e

(* A path reads [None] where its layer is absent. *)
let test_fold_path () =
  let path = Codec.(opt_layer gated_inner / inner_value) in
  match
    View.fold gated
      Codec.[ path ]
      (Bytes.of_string (present ^ absent))
      ~init:[]
      ~f:(fun acc v -> Option.map UInt16.to_int v :: acc)
  with
  | Ok l ->
      Alcotest.(check (list (option int))) "values" [ None; Some 0x1234 ] l
  | Error (e, _) -> Alcotest.failf "%a" Error.pp e

(* Iters *)

(* The lengths [View.iter] hands [f], collected in a reference, with its
   result. *)
let iter_lens ?stride ?offs ?lens ?invalid buf =
  let seen = ref [] in
  let r =
    View.iter ?stride ?offs ?lens ?invalid hdr
      Codec.[ hdr_len ]
      buf
      ~f:(fun len -> seen := UInt16.to_int len :: !seen)
  in
  (r, List.rev !seen)

let check_iter what (want, want_seen) (got, got_seen) =
  Alcotest.(check (list int)) (what ^ ": records") want_seen got_seen;
  match (want, got) with
  | Ok (), Ok () -> ()
  | Error (e : Error.t), Error (e' : Error.t) ->
      Alcotest.(check bool)
        (Fmt.str "%s: %a, %a" what Error.pp e Error.pp e')
        true (Error.equal e e')
  | _ -> Alcotest.failf "%s: not the expected result" what

let test_iter_back_to_back () =
  check_iter "two records"
    (Ok (), [ 12; 13 ])
    (iter_lens (Bytes.of_string "\x01\x00\x0c\x02\x00\x0d"));
  check_iter "empty" (Ok (), []) (iter_lens Bytes.empty);
  (* A refused record stops the iter with the error of the fold, after the
     records before it. *)
  let refused = Bytes.of_string "\x01\x00\x0c\x09\x00\x0d" in
  let error =
    match lens refused with
    | Error (e, _) -> e
    | Ok _ -> Alcotest.fail "the fold accepts a refused record"
  in
  Alcotest.(check int) "at" 3 error.at;
  check_iter "refused" (Error error, [ 12 ]) (iter_lens refused);
  (* The bytes after the last whole record are refused last. *)
  let tail = Bytes.of_string "\x01\x00\x0c\x02\x00" in
  let error =
    match lens tail with
    | Error (e, _) -> e
    | Ok _ -> Alcotest.fail "the fold accepts a short record"
  in
  check_iter "a short record last" (Error error, [ 12 ]) (iter_lens tail)

let test_iter_stride () =
  let buf =
    Bytes.of_string "\x01\x00\x0c\xff\x09\x00\x0d\xff\x02\x00\x0e\xff\x00"
  in
  let refused = ref 0 in
  check_iter "slots"
    (Ok (), [ 12; 14 ])
    (iter_lens ~stride:4 ~invalid:(fun () -> incr refused) buf);
  Alcotest.(check int) "invalid calls" 1 !refused;
  match iter_lens ~stride:4 buf with
  | Error e, seen ->
      Alcotest.(check int) "at" 4 e.at;
      Alcotest.(check (list int)) "records" [ 12 ] seen
  | Ok (), _ -> Alcotest.fail "a refused slot iterated"

let test_iter_index () =
  let buf = Bytes.of_string "\x01\x00\x0c\x02\x00\x0d" in
  let refused = ref 0 in
  check_iter "frames"
    (Ok (), [ 13; 12 ])
    (iter_lens ~offs:[| 3; 0; 5 |] ~lens:[| 3; 3; 3 |]
       ~invalid:(fun () -> incr refused)
       buf);
  Alcotest.(check int) "invalid calls" 1 !refused

(* Many fields, in order, and no field: [f] is then the unit it would
   return. *)
let test_iter_fields () =
  let seen = ref [] in
  (match
     View.iter hdr
       Codec.[ hdr_kind; hdr_len; hdr_kind; hdr_len; hdr_kind ]
       (Bytes.of_string "\x01\x00\x0c\x02\x00\x0d")
       ~f:(fun a b c d e ->
         seen :=
           UInt8.to_int a + UInt16.to_int b + UInt8.to_int c + UInt16.to_int d
           + UInt8.to_int e
           :: !seen)
   with
  | Ok () -> Alcotest.(check (list int)) "sums" [ 32; 27 ] !seen
  | Error e -> Alcotest.failf "%a" Error.pp e);
  match View.iter hdr Codec.[] (Bytes.of_string "\x01\x00\x0c\x09") ~f:() with
  | Error e -> Alcotest.(check int) "no field: at" 3 e.at
  | Ok () -> Alcotest.fail "no field: a short record accepted"

let test_iter_misuse () =
  let raises name f = Alcotest.(check bool) name true (raises_invalid f) in
  let buf = Bytes.empty and f _ = () in
  raises "stride 0" (fun () -> View.iter ~stride:0 hdr Codec.[ hdr_len ] buf ~f);
  raises "offs alone" (fun () ->
      View.iter ~offs:[||] hdr Codec.[ hdr_len ] buf ~f);
  raises "invalid back to back" (fun () ->
      View.iter ~invalid:ignore hdr Codec.[ hdr_len ] buf ~f);
  raises "a field of another codec" (fun () ->
      View.iter hdr Codec.[ lookalike_len ] buf ~f)

(* A 32-bit field reads its carrier's value, the top bit included. *)
let test_read_32 () =
  let fields =
    Codec.
      [
        (Field.make "a" uint32be $ fun (a, _, _, _) -> a);
        (Field.make "b" uint32 $ fun (_, b, _, _) -> b);
        (Field.make "c" int32be $ fun (_, _, c, _) -> c);
        (Field.make "d" int32 $ fun (_, _, _, d) -> d);
      ]
  in
  let c = Codec.make "Thirty2" (fun a b c d -> (a, b, c, d)) fields in
  let a, b, cc, d = match fields with [ a; b; c; d ] -> (a, b, c, d) in
  let buf =
    Bytes.of_string
      "\xfe\xdc\xba\x98\x98\xba\xdc\xfe\xff\xff\xff\xfe\xfe\xff\xff\xff"
  in
  let v = decode_ok (View.check c buf ~off:0) in
  let read f = View.get v f in
  Alcotest.(check int32) "uint32be" 0xfedcba98l (UInt32.to_int32 (read a));
  Alcotest.(check int32) "uint32" 0xfedcba98l (UInt32.to_int32 (read b));
  Alcotest.(check int) "int32be" (-2) (SInt32.to_int (read cc));
  Alcotest.(check int) "int32" (-2) (SInt32.to_int (read d))

(* A field of a record of 4 to 7 bytes reads from the 8 bytes at the record's
   offset, and from a 4-byte word where those run past the buffer: both answer
   what decode answers, the record at the end of the buffer included. *)
let test_read_small_frame () =
  let open Codec in
  let a = Field.make "a" (bits ~width:3 U32be) $ fun (a, _, _) -> a in
  let b = Field.make "b" (bits ~width:29 U32be) $ fun (_, b, _) -> b in
  let c = Field.make "c" uint16be $ fun (_, _, c) -> c in
  let codec = make "Small" (fun a b c -> (a, b, c)) [ a; b; c ] in
  let n = 3 in
  let buf = Bytes.make (6 * n) '\x00' in
  let value i = (i + 5, 0x1234567 + i, UInt16.of_int (0xFEDC - i)) in
  for i = 0 to n - 1 do
    Codec.encode codec (value i) buf ~off:(6 * i)
  done;
  for i = 0 to n - 1 do
    let v = decode_ok (View.check codec buf ~off:(6 * i)) in
    let va, vb, vc = value i in
    Alcotest.(check int) (Fmt.str "a of record %d" i) va (View.get v a);
    Alcotest.(check int) (Fmt.str "b of record %d" i) vb (View.get v b);
    Alcotest.(check int)
      (Fmt.str "c of record %d" i)
      (UInt16.to_int vc)
      (UInt16.to_int (View.get v c))
  done

let suite =
  ( "codec_view",
    [
      Alcotest.test_case "fold: bits and maps of a word" `Quick test_fold_bits;
      Alcotest.test_case "view: get uint" `Quick test_view_get_uint;
      Alcotest.test_case "view: get bool" `Quick test_view_get_bool;
      Alcotest.test_case "view: set uint" `Quick test_view_set_uint;
      Alcotest.test_case "view: set bool" `Quick test_view_set_bool;
      Alcotest.test_case "view: bounds check" `Quick test_view_bounds_check;
      Alcotest.test_case "view: with offset" `Quick test_view_with_offset;
      Alcotest.test_case "view: shared field spec" `Quick
        test_view_shared_field_spec;
      Alcotest.test_case "view: shared bitfield spec" `Quick
        test_view_shared_bitfield_spec;
      Alcotest.test_case "view: shared set independent" `Quick
        test_view_shared_set_independent;
      Alcotest.test_case "view: byte_slice get" `Quick test_view_byte_slice_get;
      Alcotest.test_case "view: byte_slice decode" `Quick
        test_view_byte_slice_decode;
      Alcotest.test_case "view: byte_slice nested" `Quick
        test_view_byte_slice_nested;
      Alcotest.test_case "raw: get uint" `Quick test_raw_get_uint;
      Alcotest.test_case "raw: get bitfield" `Quick test_raw_get_bitfield;
      Alcotest.test_case "raw: set uint" `Quick test_raw_set_uint;
      Alcotest.test_case "raw: set bitfield" `Quick test_raw_set_bitfield;
      Alcotest.test_case "raw: sub nested" `Quick test_raw_sub_nested;
      Alcotest.test_case "raw: sub 3 layers" `Quick test_raw_sub_three_layers;
      Alcotest.test_case "raw: with offset" `Quick test_raw_with_offset;
      Alcotest.test_case "check: agrees with decode" `Quick test_check_agrees;
      Alcotest.test_case "check: bad window" `Quick test_check_bad_window;
      Alcotest.test_case "check: window" `Quick test_check_window;
      Alcotest.test_case "check: window of a variable record" `Quick
        test_check_window_variable;
      Alcotest.test_case "check: refused" `Quick test_check_refused;
      Alcotest.test_case "field: of another codec" `Quick
        test_field_of_another_codec;
      Alcotest.test_case "field: same record type" `Quick
        test_field_same_record_type;
      Alcotest.test_case "set: refuses" `Quick test_set_refuses;
      Alcotest.test_case "read: after a variable field" `Quick
        test_read_after_variable;
      Alcotest.test_case "read: map" `Quick test_read_map;
      Alcotest.test_case "read: 32-bit scalars" `Quick test_read_32;
      Alcotest.test_case "read: a small record near the end of the buffer"
        `Quick test_read_small_frame;
      Alcotest.test_case "field: path" `Quick test_field_path;
      Alcotest.test_case "layer: sub" `Quick test_layer_sub;
      Alcotest.test_case "layer: refused" `Quick test_layer_refused;
      Alcotest.test_case "fold: back to back" `Quick test_fold_back_to_back;
      Alcotest.test_case "fold: stride" `Quick test_fold_stride;
      Alcotest.test_case "fold: index" `Quick test_fold_index;
      Alcotest.test_case "fold: misuse" `Quick test_fold_misuse;
      Alcotest.test_case "fold: fields in order" `Quick
        test_fold_fields_in_order;
      Alcotest.test_case "fold: many fields" `Quick test_fold_many_fields;
      Alcotest.test_case "fold: path" `Quick test_fold_path;
      Alcotest.test_case "iter: back to back" `Quick test_iter_back_to_back;
      Alcotest.test_case "iter: stride" `Quick test_iter_stride;
      Alcotest.test_case "iter: index" `Quick test_iter_index;
      Alcotest.test_case "iter: fields" `Quick test_iter_fields;
      Alcotest.test_case "iter: misuse" `Quick test_iter_misuse;
    ] )
