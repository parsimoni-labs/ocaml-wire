(* Tests for codec.ml: allocation of decode, encode, get, set and validate. *)

open Wire
open Test_helpers

(* A decode of a record of up to 32 fields applies its constructor in one
   saturated call, so it allocates the record and no [caml_curry] closure. *)
type alloc_r8 = {
  a1 : UInt8.t;
  a2 : UInt8.t;
  a3 : UInt8.t;
  a4 : UInt8.t;
  a5 : UInt8.t;
  a6 : UInt8.t;
  a7 : UInt8.t;
  a8 : UInt8.t;
}

type alloc_r16 = {
  b1 : UInt8.t;
  b2 : UInt8.t;
  b3 : UInt8.t;
  b4 : UInt8.t;
  b5 : UInt8.t;
  b6 : UInt8.t;
  b7 : UInt8.t;
  b8 : UInt8.t;
  b9 : UInt8.t;
  b10 : UInt8.t;
  b11 : UInt8.t;
  b12 : UInt8.t;
  b13 : UInt8.t;
  b14 : UInt8.t;
  b15 : UInt8.t;
  b16 : UInt8.t;
}

type alloc_r17 = {
  c1 : UInt8.t;
  c2 : UInt8.t;
  c3 : UInt8.t;
  c4 : UInt8.t;
  c5 : UInt8.t;
  c6 : UInt8.t;
  c7 : UInt8.t;
  c8 : UInt8.t;
  c9 : UInt8.t;
  c10 : UInt8.t;
  c11 : UInt8.t;
  c12 : UInt8.t;
  c13 : UInt8.t;
  c14 : UInt8.t;
  c15 : UInt8.t;
  c16 : UInt8.t;
  c17 : UInt8.t;
}

let alloc_codec8 =
  Codec.make "Alloc8"
    (fun a1 a2 a3 a4 a5 a6 a7 a8 ->
      ({ a1; a2; a3; a4; a5; a6; a7; a8 } : alloc_r8))
    Codec.
      [
        (Field.make "a1" uint8 $ fun (r : alloc_r8) -> r.a1);
        (Field.make "a2" uint8 $ fun (r : alloc_r8) -> r.a2);
        (Field.make "a3" uint8 $ fun (r : alloc_r8) -> r.a3);
        (Field.make "a4" uint8 $ fun (r : alloc_r8) -> r.a4);
        (Field.make "a5" uint8 $ fun (r : alloc_r8) -> r.a5);
        (Field.make "a6" uint8 $ fun (r : alloc_r8) -> r.a6);
        (Field.make "a7" uint8 $ fun (r : alloc_r8) -> r.a7);
        (Field.make "a8" uint8 $ fun (r : alloc_r8) -> r.a8);
      ]

let alloc_codec16 =
  Codec.make "Alloc16"
    (fun b1 b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12 b13 b14 b15 b16 ->
      ({ b1; b2; b3; b4; b5; b6; b7; b8; b9; b10; b11; b12; b13; b14; b15; b16 }
        : alloc_r16))
    Codec.
      [
        (Field.make "b1" uint8 $ fun (r : alloc_r16) -> r.b1);
        (Field.make "b2" uint8 $ fun (r : alloc_r16) -> r.b2);
        (Field.make "b3" uint8 $ fun (r : alloc_r16) -> r.b3);
        (Field.make "b4" uint8 $ fun (r : alloc_r16) -> r.b4);
        (Field.make "b5" uint8 $ fun (r : alloc_r16) -> r.b5);
        (Field.make "b6" uint8 $ fun (r : alloc_r16) -> r.b6);
        (Field.make "b7" uint8 $ fun (r : alloc_r16) -> r.b7);
        (Field.make "b8" uint8 $ fun (r : alloc_r16) -> r.b8);
        (Field.make "b9" uint8 $ fun (r : alloc_r16) -> r.b9);
        (Field.make "b10" uint8 $ fun (r : alloc_r16) -> r.b10);
        (Field.make "b11" uint8 $ fun (r : alloc_r16) -> r.b11);
        (Field.make "b12" uint8 $ fun (r : alloc_r16) -> r.b12);
        (Field.make "b13" uint8 $ fun (r : alloc_r16) -> r.b13);
        (Field.make "b14" uint8 $ fun (r : alloc_r16) -> r.b14);
        (Field.make "b15" uint8 $ fun (r : alloc_r16) -> r.b15);
        (Field.make "b16" uint8 $ fun (r : alloc_r16) -> r.b16);
      ]

let alloc_codec17 =
  Codec.make "Alloc17"
    (fun c1 c2 c3 c4 c5 c6 c7 c8 c9 c10 c11 c12 c13 c14 c15 c16 c17 ->
      ({
         c1;
         c2;
         c3;
         c4;
         c5;
         c6;
         c7;
         c8;
         c9;
         c10;
         c11;
         c12;
         c13;
         c14;
         c15;
         c16;
         c17;
       }
        : alloc_r17))
    Codec.
      [
        (Field.make "c1" uint8 $ fun (r : alloc_r17) -> r.c1);
        (Field.make "c2" uint8 $ fun (r : alloc_r17) -> r.c2);
        (Field.make "c3" uint8 $ fun (r : alloc_r17) -> r.c3);
        (Field.make "c4" uint8 $ fun (r : alloc_r17) -> r.c4);
        (Field.make "c5" uint8 $ fun (r : alloc_r17) -> r.c5);
        (Field.make "c6" uint8 $ fun (r : alloc_r17) -> r.c6);
        (Field.make "c7" uint8 $ fun (r : alloc_r17) -> r.c7);
        (Field.make "c8" uint8 $ fun (r : alloc_r17) -> r.c8);
        (Field.make "c9" uint8 $ fun (r : alloc_r17) -> r.c9);
        (Field.make "c10" uint8 $ fun (r : alloc_r17) -> r.c10);
        (Field.make "c11" uint8 $ fun (r : alloc_r17) -> r.c11);
        (Field.make "c12" uint8 $ fun (r : alloc_r17) -> r.c12);
        (Field.make "c13" uint8 $ fun (r : alloc_r17) -> r.c13);
        (Field.make "c14" uint8 $ fun (r : alloc_r17) -> r.c14);
        (Field.make "c15" uint8 $ fun (r : alloc_r17) -> r.c15);
        (Field.make "c16" uint8 $ fun (r : alloc_r17) -> r.c16);
        (Field.make "c17" uint8 $ fun (r : alloc_r17) -> r.c17);
      ]

(* 32 fields is the widest saturated call; 33 fields takes the recursive arm
   of [apply_fwd]. *)
type alloc_r32 = {
  d1 : UInt8.t;
  d2 : UInt8.t;
  d3 : UInt8.t;
  d4 : UInt8.t;
  d5 : UInt8.t;
  d6 : UInt8.t;
  d7 : UInt8.t;
  d8 : UInt8.t;
  d9 : UInt8.t;
  d10 : UInt8.t;
  d11 : UInt8.t;
  d12 : UInt8.t;
  d13 : UInt8.t;
  d14 : UInt8.t;
  d15 : UInt8.t;
  d16 : UInt8.t;
  d17 : UInt8.t;
  d18 : UInt8.t;
  d19 : UInt8.t;
  d20 : UInt8.t;
  d21 : UInt8.t;
  d22 : UInt8.t;
  d23 : UInt8.t;
  d24 : UInt8.t;
  d25 : UInt8.t;
  d26 : UInt8.t;
  d27 : UInt8.t;
  d28 : UInt8.t;
  d29 : UInt8.t;
  d30 : UInt8.t;
  d31 : UInt8.t;
  d32 : UInt8.t;
}

type alloc_r33 = {
  e1 : UInt8.t;
  e2 : UInt8.t;
  e3 : UInt8.t;
  e4 : UInt8.t;
  e5 : UInt8.t;
  e6 : UInt8.t;
  e7 : UInt8.t;
  e8 : UInt8.t;
  e9 : UInt8.t;
  e10 : UInt8.t;
  e11 : UInt8.t;
  e12 : UInt8.t;
  e13 : UInt8.t;
  e14 : UInt8.t;
  e15 : UInt8.t;
  e16 : UInt8.t;
  e17 : UInt8.t;
  e18 : UInt8.t;
  e19 : UInt8.t;
  e20 : UInt8.t;
  e21 : UInt8.t;
  e22 : UInt8.t;
  e23 : UInt8.t;
  e24 : UInt8.t;
  e25 : UInt8.t;
  e26 : UInt8.t;
  e27 : UInt8.t;
  e28 : UInt8.t;
  e29 : UInt8.t;
  e30 : UInt8.t;
  e31 : UInt8.t;
  e32 : UInt8.t;
  e33 : UInt8.t;
}

let alloc_codec32 =
  Codec.make "Alloc32"
    (fun d1 d2 d3 d4 d5 d6 d7 d8 d9 d10 d11 d12 d13 d14 d15 d16 d17 d18 d19 d20
         d21 d22 d23 d24 d25 d26 d27 d28 d29 d30 d31 d32 ->
      ({
         d1;
         d2;
         d3;
         d4;
         d5;
         d6;
         d7;
         d8;
         d9;
         d10;
         d11;
         d12;
         d13;
         d14;
         d15;
         d16;
         d17;
         d18;
         d19;
         d20;
         d21;
         d22;
         d23;
         d24;
         d25;
         d26;
         d27;
         d28;
         d29;
         d30;
         d31;
         d32;
       }
        : alloc_r32))
    Codec.
      [
        (Field.make "d1" uint8 $ fun (r : alloc_r32) -> r.d1);
        (Field.make "d2" uint8 $ fun (r : alloc_r32) -> r.d2);
        (Field.make "d3" uint8 $ fun (r : alloc_r32) -> r.d3);
        (Field.make "d4" uint8 $ fun (r : alloc_r32) -> r.d4);
        (Field.make "d5" uint8 $ fun (r : alloc_r32) -> r.d5);
        (Field.make "d6" uint8 $ fun (r : alloc_r32) -> r.d6);
        (Field.make "d7" uint8 $ fun (r : alloc_r32) -> r.d7);
        (Field.make "d8" uint8 $ fun (r : alloc_r32) -> r.d8);
        (Field.make "d9" uint8 $ fun (r : alloc_r32) -> r.d9);
        (Field.make "d10" uint8 $ fun (r : alloc_r32) -> r.d10);
        (Field.make "d11" uint8 $ fun (r : alloc_r32) -> r.d11);
        (Field.make "d12" uint8 $ fun (r : alloc_r32) -> r.d12);
        (Field.make "d13" uint8 $ fun (r : alloc_r32) -> r.d13);
        (Field.make "d14" uint8 $ fun (r : alloc_r32) -> r.d14);
        (Field.make "d15" uint8 $ fun (r : alloc_r32) -> r.d15);
        (Field.make "d16" uint8 $ fun (r : alloc_r32) -> r.d16);
        (Field.make "d17" uint8 $ fun (r : alloc_r32) -> r.d17);
        (Field.make "d18" uint8 $ fun (r : alloc_r32) -> r.d18);
        (Field.make "d19" uint8 $ fun (r : alloc_r32) -> r.d19);
        (Field.make "d20" uint8 $ fun (r : alloc_r32) -> r.d20);
        (Field.make "d21" uint8 $ fun (r : alloc_r32) -> r.d21);
        (Field.make "d22" uint8 $ fun (r : alloc_r32) -> r.d22);
        (Field.make "d23" uint8 $ fun (r : alloc_r32) -> r.d23);
        (Field.make "d24" uint8 $ fun (r : alloc_r32) -> r.d24);
        (Field.make "d25" uint8 $ fun (r : alloc_r32) -> r.d25);
        (Field.make "d26" uint8 $ fun (r : alloc_r32) -> r.d26);
        (Field.make "d27" uint8 $ fun (r : alloc_r32) -> r.d27);
        (Field.make "d28" uint8 $ fun (r : alloc_r32) -> r.d28);
        (Field.make "d29" uint8 $ fun (r : alloc_r32) -> r.d29);
        (Field.make "d30" uint8 $ fun (r : alloc_r32) -> r.d30);
        (Field.make "d31" uint8 $ fun (r : alloc_r32) -> r.d31);
        (Field.make "d32" uint8 $ fun (r : alloc_r32) -> r.d32);
      ]

let alloc_codec33 =
  Codec.make "Alloc33"
    (fun e1 e2 e3 e4 e5 e6 e7 e8 e9 e10 e11 e12 e13 e14 e15 e16 e17 e18 e19 e20
         e21 e22 e23 e24 e25 e26 e27 e28 e29 e30 e31 e32 e33 ->
      ({
         e1;
         e2;
         e3;
         e4;
         e5;
         e6;
         e7;
         e8;
         e9;
         e10;
         e11;
         e12;
         e13;
         e14;
         e15;
         e16;
         e17;
         e18;
         e19;
         e20;
         e21;
         e22;
         e23;
         e24;
         e25;
         e26;
         e27;
         e28;
         e29;
         e30;
         e31;
         e32;
         e33;
       }
        : alloc_r33))
    Codec.
      [
        (Field.make "e1" uint8 $ fun (r : alloc_r33) -> r.e1);
        (Field.make "e2" uint8 $ fun (r : alloc_r33) -> r.e2);
        (Field.make "e3" uint8 $ fun (r : alloc_r33) -> r.e3);
        (Field.make "e4" uint8 $ fun (r : alloc_r33) -> r.e4);
        (Field.make "e5" uint8 $ fun (r : alloc_r33) -> r.e5);
        (Field.make "e6" uint8 $ fun (r : alloc_r33) -> r.e6);
        (Field.make "e7" uint8 $ fun (r : alloc_r33) -> r.e7);
        (Field.make "e8" uint8 $ fun (r : alloc_r33) -> r.e8);
        (Field.make "e9" uint8 $ fun (r : alloc_r33) -> r.e9);
        (Field.make "e10" uint8 $ fun (r : alloc_r33) -> r.e10);
        (Field.make "e11" uint8 $ fun (r : alloc_r33) -> r.e11);
        (Field.make "e12" uint8 $ fun (r : alloc_r33) -> r.e12);
        (Field.make "e13" uint8 $ fun (r : alloc_r33) -> r.e13);
        (Field.make "e14" uint8 $ fun (r : alloc_r33) -> r.e14);
        (Field.make "e15" uint8 $ fun (r : alloc_r33) -> r.e15);
        (Field.make "e16" uint8 $ fun (r : alloc_r33) -> r.e16);
        (Field.make "e17" uint8 $ fun (r : alloc_r33) -> r.e17);
        (Field.make "e18" uint8 $ fun (r : alloc_r33) -> r.e18);
        (Field.make "e19" uint8 $ fun (r : alloc_r33) -> r.e19);
        (Field.make "e20" uint8 $ fun (r : alloc_r33) -> r.e20);
        (Field.make "e21" uint8 $ fun (r : alloc_r33) -> r.e21);
        (Field.make "e22" uint8 $ fun (r : alloc_r33) -> r.e22);
        (Field.make "e23" uint8 $ fun (r : alloc_r33) -> r.e23);
        (Field.make "e24" uint8 $ fun (r : alloc_r33) -> r.e24);
        (Field.make "e25" uint8 $ fun (r : alloc_r33) -> r.e25);
        (Field.make "e26" uint8 $ fun (r : alloc_r33) -> r.e26);
        (Field.make "e27" uint8 $ fun (r : alloc_r33) -> r.e27);
        (Field.make "e28" uint8 $ fun (r : alloc_r33) -> r.e28);
        (Field.make "e29" uint8 $ fun (r : alloc_r33) -> r.e29);
        (Field.make "e30" uint8 $ fun (r : alloc_r33) -> r.e30);
        (Field.make "e31" uint8 $ fun (r : alloc_r33) -> r.e31);
        (Field.make "e32" uint8 $ fun (r : alloc_r33) -> r.e32);
        (Field.make "e33" uint8 $ fun (r : alloc_r33) -> r.e33);
      ]

let per_decode_words codec nfields =
  let buf = Bytes.make nfields '\042' in
  ignore (Sys.opaque_identity (decode_ok (Codec.decode codec buf ~off:0)));
  let iters = 200_000 in
  Gc.full_major ();
  let before = Gc.minor_words () in
  for _ = 1 to iters do
    ignore (Sys.opaque_identity (decode_ok (Codec.decode codec buf ~off:0)))
  done;
  let after = Gc.minor_words () in
  (after -. before) /. float_of_int iters

let test_decode_no_partial_closure () =
  skip_unless_gc_counters ();
  let w8 = per_decode_words alloc_codec8 8 in
  let w16 = per_decode_words alloc_codec16 16 in
  let w32 = per_decode_words alloc_codec32 32 in
  (* Each record field is one word, so a decode without a closure grows by
     exactly the added fields. *)
  let growth_16_8 = int_of_float (Float.round (w16 -. w8)) in
  Alcotest.(check int)
    "16-vs-8-field decode grows by 8 record slots only (no closure)" 8
    growth_16_8;
  let growth_32_16 = int_of_float (Float.round (w32 -. w16)) in
  Alcotest.(check int)
    "32-vs-16-field decode grows by 16 record slots only (no closure)" 16
    growth_32_16

let test_decode_high_arity_roundtrip () =
  let buf16 = Bytes.init 16 (fun i -> Char.chr (i + 1)) in
  let v16 = decode_ok (Codec.decode alloc_codec16 buf16 ~off:0) in
  Alcotest.(check int) "b1" 1 (UInt8.to_int v16.b1);
  Alcotest.(check int) "b16" 16 (UInt8.to_int v16.b16);
  let buf17 = Bytes.init 17 (fun i -> Char.chr (i + 1)) in
  let v17 = decode_ok (Codec.decode alloc_codec17 buf17 ~off:0) in
  Alcotest.(check int) "c1" 1 (UInt8.to_int v17.c1);
  Alcotest.(check int) "c16" 16 (UInt8.to_int v17.c16);
  Alcotest.(check int) "c17" 17 (UInt8.to_int v17.c17);
  let out = Bytes.create 17 in
  Codec.encode alloc_codec17 v17 out ~off:0;
  Alcotest.(check bytes) "17-field roundtrip" buf17 out;
  let buf32 = Bytes.init 32 (fun i -> Char.chr (i + 1)) in
  let v32 = decode_ok (Codec.decode alloc_codec32 buf32 ~off:0) in
  Alcotest.(check int) "d1" 1 (UInt8.to_int v32.d1);
  Alcotest.(check int) "d32" 32 (UInt8.to_int v32.d32);
  let out32 = Bytes.create 32 in
  Codec.encode alloc_codec32 v32 out32 ~off:0;
  Alcotest.(check bytes) "32-field roundtrip" buf32 out32;
  let buf33 = Bytes.init 33 (fun i -> Char.chr (i + 1)) in
  let v33 = decode_ok (Codec.decode alloc_codec33 buf33 ~off:0) in
  Alcotest.(check int) "e1" 1 (UInt8.to_int v33.e1);
  Alcotest.(check int) "e32" 32 (UInt8.to_int v33.e32);
  Alcotest.(check int) "e33" 33 (UInt8.to_int v33.e33);
  let out33 = Bytes.create 33 in
  Codec.encode alloc_codec33 v33 out33 ~off:0;
  Alcotest.(check bytes) "33-field roundtrip" buf33 out33

(* Encoding a var-bytes field allocates nothing. *)
type alloc_vb = { a : string; b : string }

let alloc_vb_alen = Field.make "ALen" uint16be
let alloc_vb_blen = Field.make "BLen" uint16be

let alloc_vb_codec =
  Codec.make "AllocVb"
    (fun _alen a _blen b -> { a; b })
    Codec.
      [
        (alloc_vb_alen $ fun r -> UInt16.of_int (String.length r.a));
        ( Field.make "A" (byte_array ~size:(Field.ref alloc_vb_alen)) $ fun r ->
          r.a );
        (alloc_vb_blen $ fun r -> UInt16.of_int (String.length r.b));
        ( Field.make "B" (byte_array ~size:(Field.ref alloc_vb_blen)) $ fun r ->
          r.b );
      ]

let alloc_zt_codec =
  Codec.make "AllocZt" Fun.id Codec.[ Field.make "Z" zeroterm $ Fun.id ]

let test_encode_var_bytes_no_closure () =
  skip_unless_gc_counters ();
  let v = { a = String.make 32 'x'; b = String.make 16 'y' } in
  let buf = Bytes.create (2 + 32 + 2 + 16) in
  let zbuf = Bytes.create 3 in
  Codec.encode alloc_vb_codec v buf ~off:0;
  Codec.encode alloc_zt_codec "hi" zbuf ~off:0;
  let iters = 200_000 in
  Gc.full_major ();
  let before = Gc.minor_words () in
  for _ = 1 to iters do
    Codec.encode alloc_vb_codec v buf ~off:0;
    Codec.encode alloc_zt_codec "hi" zbuf ~off:0
  done;
  let after = Gc.minor_words () in
  let words =
    int_of_float (Float.round ((after -. before) /. float_of_int iters))
  in
  Alcotest.(check int) "var-bytes encode allocates nothing" 0 words

(* A check allocates its view only, and a read or a write of a field
   nothing. *)
type alloc_priority = Low | High

type alloc_accessor = {
  hi : int;
  lo : int;
  u8 : UInt8.t;
  u16 : UInt16.t;
  i32 : SInt32.t;
  priority : alloc_priority;
}

let alloc_hi = Field.make "Hi" (bits ~width:4 U8)
let alloc_lo = Field.make "Lo" (bits ~width:4 U8)
let alloc_u8 = Field.make "U8" uint8
let alloc_u16 = Field.make "U16" uint16be
let alloc_i32 = Field.make "I32" int32be

let alloc_priority =
  Field.make "Priority"
    (map
       ~decode:(fun v -> if UInt8.equal v UInt8.zero then Low else High)
       ~encode:(function Low -> UInt8.zero | High -> UInt8.of_int 1)
       uint8)

let alloc_bf_hi = Codec.(alloc_hi $ fun r -> r.hi)
let alloc_bf_lo = Codec.(alloc_lo $ fun r -> r.lo)
let alloc_bf_u8 = Codec.(alloc_u8 $ fun r -> r.u8)
let alloc_bf_u16 = Codec.(alloc_u16 $ fun r -> r.u16)
let alloc_bf_i32 = Codec.(alloc_i32 $ fun r -> r.i32)
let alloc_bf_priority = Codec.(alloc_priority $ fun r -> r.priority)

let alloc_accessor_codec =
  Codec.make "AllocAccessor"
    (fun hi lo u8 u16 i32 priority -> { hi; lo; u8; u16; i32; priority })
    Codec.
      [
        alloc_bf_hi;
        alloc_bf_lo;
        alloc_bf_u8;
        alloc_bf_u16;
        alloc_bf_i32;
        alloc_bf_priority;
      ]

let per_call_words f =
  ignore (Sys.opaque_identity (f ()));
  let iters = 200_000 in
  Gc.full_major ();
  let before = Gc.minor_words () in
  for _ = 1 to iters do
    ignore (Sys.opaque_identity (f ()))
  done;
  let after = Gc.minor_words () in
  int_of_float (Float.round ((after -. before) /. float_of_int iters))

let check_no_per_call_allocation name f =
  Alcotest.(check int)
    (Fmt.str "%s allocates nothing" name)
    0 (per_call_words f)

(* [View.check] answers a view, a value of the same size for every codec: the
   words of the check of a one-byte record. *)
let view_codec =
  Codec.make "ViewOnly" Fun.id Codec.[ Field.make "x" uint8 $ Fun.id ]

let view_buf = Bytes.make 1 '\001'

let check_view_allocation_only name f =
  Alcotest.(check int)
    (Fmt.str "%s allocates its view only" name)
    (per_call_words (fun () -> View.check view_codec view_buf ~off:0))
    (per_call_words f)

(* A frame shorter than 4 bytes reads each field with one load of its own,
   with no word in between. *)
let short_hi = Codec.(alloc_hi $ fun (hi, _, _, _) -> hi)
let short_lo = Codec.(alloc_lo $ fun (_, lo, _, _) -> lo)
let short_u8 = Codec.(alloc_u8 $ fun (_, _, u8, _) -> u8)
let short_priority = Codec.(alloc_priority $ fun (_, _, _, p) -> p)

let alloc_short_codec =
  Codec.make "AllocShort"
    (fun hi lo u8 priority -> (hi, lo, u8, priority))
    Codec.[ short_hi; short_lo; short_u8; short_priority ]

let test_view_no_allocation () =
  skip_unless_gc_counters ();
  let c = alloc_accessor_codec in
  let buf = Bytes.make (Codec.min_size c) '\007' in
  check_view_allocation_only "check" (fun () -> View.check c buf ~off:0);
  (* A frame of 8 bytes or more reads an unsigned field from one word. *)
  let v = decode_ok (View.check c buf ~off:0) in
  let read name f =
    check_no_per_call_allocation ("read " ^ name) (fun () -> View.get v f)
  in
  read "word bits" alloc_bf_hi;
  read "word uint8" alloc_bf_u8;
  read "word uint16be" alloc_bf_u16;
  read "int32be" alloc_bf_i32;
  let c = alloc_short_codec in
  let buf = Bytes.make (Codec.min_size c) '\007' in
  let v = decode_ok (View.check c buf ~off:0) in
  let read name f =
    check_no_per_call_allocation ("read " ^ name) (fun () -> View.get v f)
  in
  read "bits" short_hi;
  read "uint8" short_u8;
  read "map" short_priority

let test_set_no_allocation () =
  skip_unless_gc_counters ();
  let c = alloc_accessor_codec in
  let buf = Bytes.make (Codec.min_size c) '\007' in
  let v = decode_ok (View.check c buf ~off:0) in
  let set name f x =
    check_no_per_call_allocation ("set " ^ name) (fun () -> View.set v f x)
  in
  (* Built once, so the count is the setter's alone. *)
  let i32_v = SInt32.of_int 70_000 in
  let u16_v = UInt16.of_int 513 in
  set "bits" alloc_bf_hi 3;
  set "uint8" alloc_bf_u8 (UInt8.of_int 7);
  set "uint16be" alloc_bf_u16 u16_v;
  set "int32be" alloc_bf_i32 i32_v;
  set "map" alloc_bf_priority High

(* {2 Resource bounds}

   What a read path allocates must not grow with a length the sender picked.
   [Gc.allocated_bytes] counts the blocks over [Max_young_wosize] that
   [Gc.minor_words] misses. *)
let words_per_call ~iters f =
  ignore (Sys.opaque_identity (f ()));
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  for _ = 1 to iters do
    ignore (Sys.opaque_identity (f ()))
  done;
  let after = Gc.allocated_bytes () in
  int_of_float (Float.round ((after -. before) /. float_of_int iters /. 8.))

(* Span types of [n] bytes, each with a payload it accepts. These two are the
   ones a presence gate can hold: 3D cannot bound a terminator search or a
   greedy span inside a gate. *)
let gateable_span_typs =
  [
    ( "byte_array",
      (fun n -> byte_array ~size:(int n)),
      fun n -> Bytes.make n 'a' );
    ( "byte_array_where",
      (fun n -> byte_array_where ~size:(int n) ~per_byte:printable_byte),
      fun n -> Bytes.make n 'a' );
  ]

let span_typs =
  gateable_span_typs
  @ [
      ( "zeroterm_at_most",
        (fun n -> zeroterm_at_most ~size:(int n)),
        fun n ->
          let b = Bytes.make n 'a' in
          Bytes.set b (n - 1) '\000';
          b );
      ("all_bytes", (fun _ -> all_bytes), fun n -> Bytes.make n 'a');
      ("all_zeros", (fun _ -> all_zeros), fun n -> Bytes.make n '\000');
    ]

let span_family name typ =
  Codec.make name Fun.id Codec.[ Field.make "d" typ $ Fun.id ]

let span_families =
  List.map
    (fun (name, typ, payload) ->
      (name, (fun n -> span_family ("Span" ^ name) (typ n)), payload))
    span_typs

(* The same spans behind a presence gate, for [optional] and [optional_or]
   with a constant gate and with a gate the frame carries. A leading gate byte
   puts the span at offset 1. *)
let f_span_gate = Field.make "gate" uint8
let gate_is_set = Expr.(Field.ref f_span_gate = int 1)

let gated_payload payload n =
  let src = payload n in
  let b = Bytes.make (Bytes.length src + 1) '\001' in
  Bytes.blit src 0 b 1 (Bytes.length src);
  b

let optional_family name ~present typ =
  Codec.make name
    (fun _ d -> d)
    Codec.
      [
        (f_span_gate $ fun _ -> UInt8.of_int 1);
        Field.optional "d" ~present typ $ Fun.id;
      ]

let optional_or_family name ~present typ =
  Codec.make name
    (fun _ d -> d)
    Codec.
      [
        (f_span_gate $ fun _ -> UInt8.of_int 1);
        Field.optional_or "d" ~present ~default:"" typ $ Fun.id;
      ]

(* A [name, validate this size] pair, so gates whose codecs have different
   record types measure through one fold. *)
let validate_case name mk payload n =
  let c = mk n and buf = gated_payload payload n in
  (name, fun () -> ignore (decode_ok (View.check c buf ~off:0)))

let gated_span_cases n =
  List.concat_map
    (fun (name, typ, payload) ->
      [
        validate_case ("optional(true)/" ^ name)
          (fun n -> optional_family "OptT" ~present:(Expr.bool true) (typ n))
          payload n;
        validate_case ("optional(gate)/" ^ name)
          (fun n -> optional_family "OptG" ~present:gate_is_set (typ n))
          payload n;
        validate_case
          ("optional_or(true)/" ^ name)
          (fun n ->
            optional_or_family "OptOrT" ~present:(Expr.bool true) (typ n))
          payload n;
        validate_case
          ("optional_or(gate)/" ^ name)
          (fun n -> optional_or_family "OptOrG" ~present:gate_is_set (typ n))
          payload n;
      ])
    gateable_span_typs

let report_span_failures what failures =
  if failures <> [] then
    Alcotest.failf "%s: %s" what (String.concat "; " (List.rev failures))

(* [View.check] returns a view and no field, so what it allocates does not
   grow with the frame length the sender chose. *)
let test_validate_allocation_is_bounded () =
  skip_unless_gc_counters ();
  let small = 512 and large = 4096 in
  let cases n =
    List.map
      (fun (name, mk, mkbuf) ->
        let c = mk n and buf = mkbuf n in
        (name, fun () -> ignore (decode_ok (View.check c buf ~off:0))))
      span_families
    @ gated_span_cases n
  in
  let failures =
    List.fold_left2
      (fun acc (name, at_small) (_, at_large) ->
        let at_small = words_per_call ~iters:2000 at_small in
        let at_large = words_per_call ~iters:2000 at_large in
        if at_large - at_small > 32 then
          Fmt.str
            "%s grows %d words between a %d-byte and a %d-byte frame (%d then \
             %d)"
            name (at_large - at_small) small large at_small at_large
          :: acc
        else acc)
      [] (cases small) (cases large)
  in
  report_span_failures "validate allocation scales with the frame length"
    failures

(* A [repeat]'s element count comes from a length field the sender sets.
   [View.check] checks the elements without building the list, a boxed wide
   scalar, a copied span or a sub-codec record, so what it allocates does not
   grow with the budget. *)
let f_repeat_len = Field.make "len" uint16be

let repeat_budget_codec elem =
  Codec.make "RepeatBudget"
    (fun _ xs -> xs)
    Codec.
      [
        (f_repeat_len $ fun xs -> UInt16.of_int (List.length xs));
        Field.repeat "xs" ~size:(Field.ref f_repeat_len) elem $ Fun.id;
      ]

let repeat_budget_buf n =
  let b = Bytes.make (2 + n) '\001' in
  Bytes.set_uint16_be b 0 n;
  b

(* A NUL every fourth byte, so a repeat of NUL-terminated elements splits any
   multiple-of-four budget into four-byte elements. *)
let repeat_zeroterm_buf n =
  let b = Bytes.make (2 + n) 'a' in
  Bytes.set_uint16_be b 0 n;
  for i = 0 to n - 1 do
    if i mod 4 = 3 then Bytes.set b (2 + i) '\000'
  done;
  b

(* A [name, validate this budget] pair, so elements of different value types
   measure through one fold. *)
let repeat_budget_case ?(buf = repeat_budget_buf) name elem =
  let c = repeat_budget_codec elem in
  ( name,
    fun n ->
      let buf = buf n in
      fun () -> ignore (decode_ok (View.check c buf ~off:0)) )

(* Four bytes wide, so a 512- and a 4096-byte budget both divide into whole
   elements, and constrained, so the element has something to check. *)
let repeat_elem_codec =
  Codec.make "RepeatElem"
    (fun a b c d -> (a, b, c, d))
    Codec.
      [
        ( Field.make "a" uint8 ~where:(fun r -> Expr.(Field.ref r <> int 0))
        $ fun (a, _, _, _) -> a );
        (Field.make "b" uint8 $ fun (_, b, _, _) -> b);
        (Field.make "c" uint8 $ fun (_, _, c, _) -> c);
        (Field.make "d" uint8 $ fun (_, _, _, d) -> d);
      ]

let test_repeat_validate_allocation_is_bounded () =
  skip_unless_gc_counters ();
  let small = 512 and large = 4096 in
  let failures =
    List.fold_left
      (fun acc (name, at) ->
        let words n = words_per_call ~iters:500 (at n) in
        let at_small = words small and at_large = words large in
        if at_large <> at_small then
          Fmt.str
            "%s grows %d words between a %d-byte and a %d-byte budget (%d then \
             %d)"
            name (at_large - at_small) small large at_small at_large
          :: acc
        else acc)
      []
      [
        repeat_budget_case "uint8" uint8;
        repeat_budget_case "uint16be" uint16be;
        repeat_budget_case "uint32be" uint32be;
        repeat_budget_case "int8" int8;
        repeat_budget_case "int16be" int16be;
        repeat_budget_case "uint64be" uint64be;
        repeat_budget_case "int64be" int64be;
        repeat_budget_case "float32be" float32be;
        repeat_budget_case "float64be" float64be;
        repeat_budget_case "byte_array" (byte_array ~size:(int 4));
        repeat_budget_case "byte_slice" (byte_slice ~size:(int 4));
        repeat_budget_case ~buf:repeat_zeroterm_buf "zeroterm" zeroterm;
        repeat_budget_case "codec" (codec repeat_elem_codec);
      ]
  in
  report_span_failures "validate allocation scales with a repeat's budget"
    failures

(* [View.check] of a sub-codec reached through an [array], a [nested] region
   or a casetype case body allocates what it allocates for the same sub-codec
   as a plain field: the container builds nothing. *)
let container_elem_codec =
  Codec.make "ContainerElem"
    (fun a b -> (a, b))
    Codec.
      [
        ( Field.make "a" uint8 ~where:(fun r -> Expr.(Field.ref r <> int 0))
        $ fun (a, _) -> a );
        (Field.make "b" uint8 $ fun (_, b) -> b);
      ]

(* Tag 1 selects the sub-codec body; the second case makes the tag a real
   dispatch. Neither [inject] allocates. *)
let container_case_typ =
  casetype "ContainerCase" uint8
    [
      case ~index:(UInt8.of_int 1) (codec container_elem_codec) ~inject:Fun.id
        ~project:(fun v -> Some v);
      case ~index:(UInt8.of_int 2) uint16be
        ~inject:(fun v ->
          let v = UInt16.to_int v in
          (UInt8.of_int (v lsr 8), UInt8.of_int (v land 0xff)))
        ~project:(fun (a, b) ->
          Some (UInt16.of_int ((UInt8.to_int a lsl 8) lor UInt8.to_int b)));
    ]

let container_words name typ buf =
  let c = Codec.make name Fun.id Codec.[ Field.make "x" typ $ Fun.id ] in
  words_per_call ~iters:5000 (fun () ->
      ignore (decode_ok (View.check c buf ~off:0)))

let test_container_subcodec_validate_no_alloc () =
  skip_unless_gc_counters ();
  let ones n = Bytes.make n '\001' in
  let direct = container_words "Direct" (codec container_elem_codec) (ones 2) in
  let failures =
    List.fold_left
      (fun acc (name, words) ->
        if words <> direct then
          Fmt.str
            "a sub-codec through %s costs %d words a validate where the same \
             sub-codec as a field costs %d"
            name words direct
          :: acc
        else acc)
      []
      [
        ( "an array of 4",
          container_words "ArrayOf4"
            (array ~len:(int 4) (codec container_elem_codec))
            (ones 8) );
        ( "an array of 32",
          container_words "ArrayOf32"
            (array ~len:(int 32) (codec container_elem_codec))
            (ones 64) );
        ( "a nested region",
          container_words "NestedOne"
            (nested ~size:(int 2) (codec container_elem_codec))
            (ones 2) );
        ( "a casetype case body",
          container_words "CaseBody" container_case_typ (ones 3) );
      ]
  in
  report_span_failures "a container decodes a sub-codec validate only checks"
    failures

(* [View.check] of a repeat of closed [enum] elements allocates the same
   whatever the budget and whatever the number of codes. *)
let enum_of_case_count n =
  enum "Codes" (List.init n (fun i -> (Fmt.str "C%d" i, i))) uint8

let enum_budget_words ~cases ~budget =
  let c = repeat_budget_codec (enum_of_case_count cases) in
  let buf = repeat_budget_buf budget in
  words_per_call ~iters:500 (fun () ->
      ignore (decode_ok (View.check c buf ~off:0)))

let test_enum_element_validate_allocation_is_bounded () =
  skip_unless_gc_counters ();
  let small = 512 and large = 4096 in
  let failures =
    List.fold_left
      (fun acc cases ->
        let at_small = enum_budget_words ~cases ~budget:small in
        let at_large = enum_budget_words ~cases ~budget:large in
        if at_large <> at_small then
          Fmt.str
            "a %d-case enum grows %d words between a %d-byte and a %d-byte \
             budget (%d then %d)"
            cases (at_large - at_small) small large at_small at_large
          :: acc
        else acc)
      [] [ 2; 128 ]
  in
  let few = enum_budget_words ~cases:2 ~budget:large in
  let many = enum_budget_words ~cases:128 ~budget:large in
  let failures =
    if many <> few then
      Fmt.str "a 128-case enum costs %d words where a 2-case one costs %d" many
        few
      :: failures
    else failures
  in
  report_span_failures "validate allocation scales with a closed enum" failures

(* A parameter-free codec with a constraint runs the validator pass with no
   evaluation context to build, so its [View.check] allocates what a
   check-free codec's does. *)
let checked_no_param_codecs =
  let f_a = Field.make "a" uint8 in
  let f_bounded =
    Field.make "b" ~where:(fun self -> Expr.(Field.ref self < int 200)) uint8
  in
  [
    ( "field constraint",
      Codec.make "Constrained"
        (fun a b -> (a, b))
        Codec.[ (f_a $ fun (a, _) -> a); (f_bounded $ fun (_, b) -> b) ] );
    ( "constraint on the first field",
      Codec.make "Whered"
        (fun a b -> (a, b))
        Codec.
          [
            ( Field.make "a" ~where:(fun a -> Expr.(Field.ref a < int 200)) uint8
            $ fun (a, _) -> a );
            (Field.make "b" uint8 $ fun (_, b) -> b);
          ] );
  ]

let test_validate_checked_no_param_no_alloc () =
  skip_unless_gc_counters ();
  let buf = Bytes.make 8 '\001' in
  let view =
    words_per_call ~iters:5000 (fun () -> View.check view_codec view_buf ~off:0)
  in
  let failures =
    List.fold_left
      (fun acc (name, c) ->
        let words =
          words_per_call ~iters:5000 (fun () ->
              ignore (decode_ok (View.check c buf ~off:0)))
        in
        if words <> view then
          Fmt.str "a codec with a %s costs %d words a validate, its view %d"
            name words view
          :: acc
        else acc)
      [] checked_no_param_codecs
  in
  report_span_failures "a parameter-free validate allocates" failures

(* [Codec.decode] of a span allocates one copy of it, the value it returns,
   and no second one. *)
let test_decode_allocates_one_copy () =
  skip_unless_gc_counters ();
  let n = 4096 in
  let payload = n / 8 in
  let failures =
    List.fold_left
      (fun acc (name, mk, mkbuf) ->
        let c = mk n and buf = mkbuf n in
        let words =
          words_per_call ~iters:2000 (fun () -> Codec.decode c buf ~off:0)
        in
        if words > payload + 32 then
          Fmt.str "%s allocates %d words for a %d-word payload" name words
            payload
          :: acc
        else acc)
      [] span_families
  in
  report_span_failures "decode allocates more than the value it returns"
    failures

(* A decode checks the whole record once, sub-codecs included, then builds it
   without checking again. The check of an optional sub-codec allocates, so a
   re-check per enclosing level would make one more level cost more at depth:
   it costs the same at any depth. *)
type chain = {
  more : UInt8.t;
  room : UInt8.t;
  tag : (UInt8.t * UInt8.t) option;
  child : chain option;
}

let chain_tag =
  Codec.make "ChainTag"
    (fun a b -> (a, b))
    Codec.
      [
        Field.make "a" uint8 ~where:(fun x -> Expr.(Field.ref x <= int 9)) $ fst;
        Field.make "b" uint8 $ snd;
      ]

(* Each level is a 4-byte header, then a region of [room] bytes holding the
   next level, present while [more] is 1. *)
let rec chain_codec depth =
  let more = Field.make "more" uint8 and room = Field.make "room" uint8 in
  let tag =
    Field.optional "tag"
      ~present:Expr.(Field.ref more <= int 1)
      (codec chain_tag)
  in
  let name = Fmt.str "Chain%d" depth in
  if depth = 0 then
    Codec.make name
      (fun more room tag -> { more; room; tag; child = None })
      Codec.
        [
          (more $ fun r -> r.more);
          (room $ fun r -> r.room);
          (tag $ fun r -> r.tag);
        ]
  else
    Codec.make name
      (fun more room tag child -> { more; room; tag; child })
      Codec.
        [
          (more $ fun r -> r.more);
          (room $ fun r -> r.room);
          (tag $ fun r -> r.tag);
          ( Field.optional "child"
              ~present:Expr.(Field.ref more = int 1)
              (nested_at_most ~size:(Field.ref room)
                 (codec (chain_codec (depth - 1))))
          $ fun r -> r.child );
        ]

let chain_buf depth =
  let n = 4 * (depth + 1) in
  let buf = Bytes.make n '\001' in
  for i = 0 to depth do
    Bytes.set_uint8 buf (4 * i) (if i = depth then 0 else 1);
    Bytes.set_uint8 buf ((4 * i) + 1) (n - (4 * i) - 4)
  done;
  buf

let rec chain_depth r =
  match r.child with None -> 0 | Some c -> 1 + chain_depth c

let chain_words depth =
  let c = chain_codec depth and buf = chain_buf depth in
  match Codec.decode c buf ~off:0 with
  | Error e -> Alcotest.failf "depth %d: %a" depth Error.pp e
  | Ok r when chain_depth r <> depth ->
      Alcotest.failf "depth %d decoded %d levels" depth (chain_depth r)
  | Ok _ -> words_per_call ~iters:200 (fun () -> Codec.decode c buf ~off:0)

let test_decode_nested_cost_is_linear () =
  skip_unless_gc_counters ();
  let shallow = chain_words 2 - chain_words 1 in
  let deep = chain_words 17 - chain_words 16 in
  if deep <> shallow then
    Alcotest.failf
      "one more level costs %d words at depth 2 but %d at depth 17: the read \
       checks sub-codecs the check pass has checked"
      shallow deep

let suite =
  ( "codec_alloc",
    [
      Alcotest.test_case "decode: >8 fields allocate no partial closure" `Quick
        test_decode_no_partial_closure;
      Alcotest.test_case "decode: high-arity roundtrip" `Quick
        test_decode_high_arity_roundtrip;
      Alcotest.test_case "encode: var-bytes fields allocate nothing" `Quick
        test_encode_var_bytes_no_closure;
      Alcotest.test_case "view: check, get and read allocate nothing" `Quick
        test_view_no_allocation;
      Alcotest.test_case "view: set allocates nothing" `Quick
        test_set_no_allocation;
      Alcotest.test_case "validate: allocation does not scale with the frame"
        `Quick test_validate_allocation_is_bounded;
      Alcotest.test_case
        "validate: allocation does not scale with a repeat's budget" `Quick
        test_repeat_validate_allocation_is_bounded;
      Alcotest.test_case
        "validate: allocation does not scale with an enum's cases" `Quick
        test_enum_element_validate_allocation_is_bounded;
      Alcotest.test_case
        "validate: a sub-codec in a container costs what it costs as a field"
        `Quick test_container_subcodec_validate_no_alloc;
      Alcotest.test_case
        "validate: a checked param-free codec allocates nothing" `Quick
        test_validate_checked_no_param_no_alloc;
      Alcotest.test_case "decode: allocates at most one copy of the span" `Quick
        test_decode_allocates_one_copy;
      Alcotest.test_case "decode: a nesting level costs the same at any depth"
        `Quick test_decode_nested_cost_is_linear;
    ] )
