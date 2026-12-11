module WireGen.Ints

(* Written once for every codec with a little-endian or a 64-bit field:
   the parsers of 3D's UINT16 and UINT32, which LowParse states only in its
   implementation, and of its UINT64 and UINT64BE, as rewrite rules Z3
   applies (SMTPat), the value the reading of the bytes in their order
   ([le], [be]); and the little-endian reading in a window, as WireGen.Lib
   states the big-endian one. A reading loads this module only where it
   reads such a field. An integer of a computed width 3D reads as a byte
   array, the list of its bytes. *)

open WireGen.Lib
module LP = LowParse.Spec.Base
module BI = LowParse.Spec.BoundedInt
module U16 = FStar.UInt16
module U32 = FStar.UInt32
module U64 = FStar.UInt64
module LPI = LowParse.Spec.Int

val u16_le_eq (s:bytes)
  : Lemma ((BI.parse_u16_le <: LP.bare_parser U16.t) s ==
           (if Seq.length s >= 2 then Some (U16.uint_to_t (le s 0 2), 2) else None))
          [SMTPat ((BI.parse_u16_le <: LP.bare_parser U16.t) s)]

val u32_le_eq (s:bytes)
  : Lemma ((BI.parse_u32_le <: LP.bare_parser U32.t) s ==
           (if Seq.length s >= 4 then Some (U32.uint_to_t (le s 0 4), 4) else None))
          [SMTPat ((BI.parse_u32_le <: LP.bare_parser U32.t) s)]

val u64_eq (s:bytes)
  : Lemma ((LPI.parse_u64 <: LP.bare_parser U64.t) s ==
           (if Seq.length s >= 8 then Some (U64.uint_to_t (be s 0 8), 8) else None))
          [SMTPat ((LPI.parse_u64 <: LP.bare_parser U64.t) s)]

val u64_le_eq (s:bytes)
  : Lemma ((LPI.parse_u64_le <: LP.bare_parser U64.t) s ==
           (if Seq.length s >= 8 then Some (U64.uint_to_t (le s 0 8), 8) else None))
          [SMTPat ((LPI.parse_u64_le <: LP.bare_parser U64.t) s)]

val le_slice (s:bytes) (a:nat) (o:nat) (w:nat)
  : Lemma (requires a <= Seq.length s)
          (ensures le (Seq.slice s a (Seq.length s)) o w == le s (a + o) w)
          [SMTPat (le (Seq.slice s a (Seq.length s)) o w)]

(* A window [off, off + len) of a buffer reads the buffer's bytes. *)
val le_window (s:bytes) (off:nat) (len:nat) (o:nat) (w:nat)
  : Lemma (requires off + len <= Seq.length s /\ o + w <= len)
          (ensures le (Seq.slice s off (off + len)) o w == le s (off + o) w)
          [SMTPat (le (Seq.slice s off (off + len)) o w)]

(* A byte array of [n] bytes, as 3d.exe denotes it: the list of those
   bytes, which read as an integer are the bytes read in place. *)
val fldata_u8_value (n:nat) (s:bytes)
  : Lemma (match LP.parse (LowParse.Spec.FLData.parse_fldata (LowParse.Spec.List.parse_list LPI.parse_u8) n) s with
           | Some (l, _) -> be (Seq.seq_of_list l) 0 n == be s 0 n /\
                            le (Seq.seq_of_list l) 0 n == le s 0 n
           | None -> True)

(* The bytes of a word, read in two parts: the reading of an integer of a
   computed width against the loads a walk assembles it from. *)
val be_join (b:bytes) (o p:nat) (n m:nat)
  : Lemma (requires p == o + n)
          (ensures be b o (n + m) == be b o n * pow2 (8 * m) + be b p m)
          [SMTPat (be b o n); SMTPat (be b p m)]

val le_join (b:bytes) (o p:nat) (n m:nat)
  : Lemma (requires p == o + n)
          (ensures le b o (n + m) == le b o n + pow2 (8 * n) * le b p m)
          [SMTPat (le b o n); SMTPat (le b p m)]

(* A byte reads the same in either order. *)
val le_one (b:bytes) (o:nat)
  : Lemma (le b o 1 == be b o 1)
          [SMTPatOr [[SMTPat (le b o 1)]; [SMTPat (be b o 1)]]]
