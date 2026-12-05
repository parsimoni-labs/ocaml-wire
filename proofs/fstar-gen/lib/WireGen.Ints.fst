module WireGen.Ints

friend LowParse.Spec.BoundedInt

open WireGen.Lib
module LP = LowParse.Spec.Base
module BI = LowParse.Spec.BoundedInt
module U8 = FStar.UInt8
module U16 = FStar.UInt16
module U32 = FStar.UInt32
module U64 = FStar.UInt64
module LPI = LowParse.Spec.Int
module LPC = LowParse.Spec.Combinators
module E = FStar.Endianness
module Seq = FStar.Seq

let rec le_to_n_is_le (s:bytes) (o:nat) (w:nat)
  : Lemma (requires o + w <= Seq.length s)
          (ensures E.le_to_n (Seq.slice s o (o + w)) == le s o w)
          (decreases w)
  = E.reveal_le_to_n (Seq.slice s o (o + w));
    if w = 0 then ()
    else begin
      le_to_n_is_le s (o + 1) (w - 1);
      assert (Seq.equal (Seq.tail (Seq.slice s o (o + w))) (Seq.slice s (o + 1) (o + w)));
      assert_norm (pow2 8 == 256)
    end

let u16_le_eq s =
  BI.parse_bounded_integer_le_eq 2 s;
  LPC.parse_synth_eq (BI.parse_bounded_integer_le 2) BI.synth_u16_le s;
  assert (LP.parse BI.parse_u16_le s == (BI.parse_u16_le <: LP.bare_parser U16.t) s);
  if Seq.length s >= 2 then begin
    le_to_n_is_le s 0 2;
    assert_norm (pow2 16 == 65536)
  end

let u32_le_eq s =
  BI.parse_bounded_integer_le_eq 4 s;
  LPC.parse_synth_eq (BI.parse_bounded_integer_le 4) BI.synth_u32_le s;
  assert (LP.parse BI.parse_u32_le s == (BI.parse_u32_le <: LP.bare_parser U32.t) s);
  if Seq.length s >= 4 then begin
    le_to_n_is_le s 0 4;
    assert_norm (pow2 32 == 4294967296)
  end

let u64_eq s =
  LP.parser_kind_prop_equiv LPI.parse_u64_kind LPI.parse_u64;
  assert (LP.parse LPI.parse_u64 s == (LPI.parse_u64 <: LP.bare_parser U64.t) s);
  if Seq.length s >= 8 then begin
    LPI.parse_u64_spec s;
    be_to_n_is_be s 0 8;
    assert_norm (pow2 64 == 18446744073709551616)
  end

let u64_le_eq s =
  LP.parser_kind_prop_equiv LPI.parse_u64_kind LPI.parse_u64_le;
  assert (LP.parse LPI.parse_u64_le s == (LPI.parse_u64_le <: LP.bare_parser U64.t) s);
  if Seq.length s >= 8 then begin
    LPI.parse_u64_le_spec s;
    le_to_n_is_le s 0 8;
    assert_norm (pow2 64 == 18446744073709551616)
  end

let rec le_slice_gen (s:bytes) (a:nat) (o:nat) (w:nat)
  : Lemma (requires a <= Seq.length s)
          (ensures le (Seq.slice s a (Seq.length s)) o w == le s (a + o) w)
          (decreases w)
  = if w = 0 then () else le_slice_gen s a (o + 1) (w - 1)

let le_slice s a o w = le_slice_gen s a o w

let rec le_window_gen (s:bytes) (off:nat) (len:nat) (o:nat) (w:nat)
  : Lemma (requires off + len <= Seq.length s /\ o + w <= len)
          (ensures le (Seq.slice s off (off + len)) o w == le s (off + o) w)
          (decreases w)
  = if w = 0 then () else le_window_gen s off len (o + 1) (w - 1)

let le_window s off len o w = le_window_gen s off len o w

let rec list_u8_value (s:bytes)
  : Lemma (ensures (match LP.parse (LowParse.Spec.List.parse_list LPI.parse_u8) s with
                    | Some (l, _) -> Seq.seq_of_list l == s
                    | None -> True))
          (decreases (Seq.length s))
  = LowParse.Spec.List.parse_list_eq LPI.parse_u8 s;
    if Seq.length s = 0 then assert (Seq.equal (Seq.seq_of_list #U8.t []) s)
    else begin
      u8_parse s;
      let s' = Seq.slice s 1 (Seq.length s) in
      list_u8_value s';
      match LP.parse (LowParse.Spec.List.parse_list LPI.parse_u8) s' with
      | Some (l, _) ->
        Seq.lemma_seq_of_list_cons (U8.uint_to_t (be s 0 1)) l;
        be_to_n_is_be s 0 1;
        FStar.Endianness.reveal_be_to_n (Seq.slice s 0 1);
        FStar.Endianness.reveal_be_to_n (Seq.slice (Seq.slice s 0 1) 0 0);
        assert (Seq.equal (Seq.create 1 (U8.uint_to_t (be s 0 1)) `Seq.append` s') s)
      | None -> ()
    end

let fldata_u8_value n s =
  if Seq.length s >= n then begin
    list_u8_value (Seq.slice s 0 n);
    be_window s 0 n 0 n;
    le_window_gen s 0 n 0 n
  end

let be_join b o p n m = Plan.Word.be_split (byte b) o n m
let le_join b o p n m = Plan.Word.le_split (byte b) o n m
let le_one b o = ()
