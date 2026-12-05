module WireGen.Defs

(* The meaning of each primitive WireGen.OCaml keeps opaque to Z3, as a
   rewrite rule on its application. A proof that a scanner is the 3D parser
   loads this module; the check of the scanner itself does not, and so
   keeps to the primitives' types. *)

open WireGen.Lib
module P = WireGen.OCaml
module U = FStar.UInt

let land_eq (a b:P.int)
  : Lemma (P.land a b == P.of_pattern (U.logand #63 (P.pattern a) (P.pattern b)))
          [SMTPat (P.land a b)]
  = P.land_def a b

let lsr_eq (a:P.int) (k:nat{k < 63})
  : Lemma (P.lsr a k == P.of_pattern (P.pattern a / pow2 k)) [SMTPat (P.lsr a k)]
  = P.lsr_def a k

let u8_eq (b:P.buf) (o:P.int{0 <= o /\ o + 1 <= P.length b})
  : Lemma (P.u8 b o == be b o 1) [SMTPat (P.u8 b o)]
  = P.u8_def b o

let u16be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b})
  : Lemma (P.u16be b o == be b o 2) [SMTPat (P.u16be b o)]
  = P.u16be_def b o

let i32be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b})
  : Lemma (P.i32be b o == be b o 4) [SMTPat (P.i32be b o)]
  = P.i32be_def b o

let int32_to_int_eq (x:P.int32)
  : Lemma (P.int32_to_int x == (if x >= pow2 31 then x - pow2 32 else x))
          [SMTPat (P.int32_to_int x)]
  = P.int32_to_int_def x

let i64be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b})
  : Lemma (P.i64be b o == be b o 8) [SMTPat (P.i64be b o)]
  = P.i64be_def b o

let shift_right_logical_eq (w:P.int64) (k:nat{k < 64})
  : Lemma (P.shift_right_logical w k == w / pow2 k) [SMTPat (P.shift_right_logical w k)]
  = P.shift_right_logical_def w k

let to_int_eq (w:P.int64)
  : Lemma (P.to_int w == P.of_pattern (w % pow2 63)) [SMTPat (P.to_int w)]
  = P.to_int_def w

let int64_mul_eq (a b:P.int64)
  : Lemma (P.int64_mul a b == (a * b) % pow2 64) [SMTPat (P.int64_mul a b)]
  = P.int64_mul_def a b

let int64_logand_eq (a b:P.int64)
  : Lemma (P.int64_logand a b == U.logand #64 a b) [SMTPat (P.int64_logand a b)]
  = P.int64_logand_def a b

(* The [int64] primitives are those of Plan.Values, which the plan model's
   proofs of the step and OxCaml walks use: what is assumed of OCaml's
   [Int64] is stated once. *)
module V = Plan.Values

let signed64_is_plan (x:P.int64) : Lemma (P.signed64 x == V.signed x)
  = P.pow2_64 ()

let int64_of_int_is_plan (x:P.int) : Lemma (P.int64_of_int x == V.of_int x)
  = P.pow2_64 ();
    if x >= 0 then FStar.Math.Lemmas.small_mod x (pow2 64)
    else begin
      FStar.Math.Lemmas.lemma_mod_plus x 1 (pow2 64);
      FStar.Math.Lemmas.small_mod (x + pow2 64) (pow2 64)
    end

let int64_add_is_plan (a b:P.int64) : Lemma (P.int64_add a b == V.add64 a b)
  = P.pow2_64 ();
    if a + b >= pow2 64 then begin
      FStar.Math.Lemmas.lemma_mod_plus (a + b - pow2 64) 1 (pow2 64);
      FStar.Math.Lemmas.small_mod (a + b - pow2 64) (pow2 64)
    end
    else FStar.Math.Lemmas.small_mod (a + b) (pow2 64)

let int64_sub_is_plan (a b:P.int64) : Lemma (P.int64_sub a b == V.sub64 a b)
  = P.pow2_64 ();
    if a - b < 0 then begin
      FStar.Math.Lemmas.lemma_mod_plus (a - b) 1 (pow2 64);
      FStar.Math.Lemmas.small_mod (a - b + pow2 64) (pow2 64)
    end
    else FStar.Math.Lemmas.small_mod (a - b) (pow2 64)

let int64_mul_is_plan (a b:P.int64) : Lemma (P.int64_mul a b == V.mul64 a b)
  = P.int64_mul_def a b

(* A value of the 63-bit int held as an [int64] is itself
   (Plan.Values.signed_of_int). *)
let signed64_of_int (x:P.int)
  : Lemma (P.signed64 (P.int64_of_int x) == x) [SMTPat (P.signed64 (P.int64_of_int x))]
  = P.int_range ();
    Plan.Expr.wrap_id x;
    int64_of_int_is_plan x;
    signed64_is_plan (P.int64_of_int x);
    V.signed_of_int x

(* An int held as an [int64] and handed out by [Int64.to_int] is itself,
   a negative one included. *)
let to_int_of_int (x:P.int)
  : Lemma (P.to_int (P.int64_of_int x) == x) [SMTPat (P.to_int (P.int64_of_int x))]
  = P.to_int_def (P.int64_of_int x);
    P.pow2_64 ();
    P.int_range ();
    assert_norm (pow2 62 == 4611686018427387904);
    if x >= 0 then FStar.Math.Lemmas.small_mod x (pow2 63)
    else begin
      FStar.Math.Lemmas.lemma_mod_plus (x + pow2 63) 1 (pow2 63);
      FStar.Math.Lemmas.small_mod (x + pow2 63) (pow2 63)
    end

let shift_left_eq (w:P.int64) (k:nat{k < 64})
  : Lemma (P.shift_left w k == (w * pow2 k) % pow2 64) [SMTPat (P.shift_left w k)]
  = P.shift_left_def w k

let shift_left_is_plan (w:P.int64) (k:nat{k < 64}) : Lemma (P.shift_left w k == V.shift_left64 w k)
  = P.shift_left_def w k

let int64_logor_eq (a b:P.int64)
  : Lemma (P.int64_logor a b == U.logor #64 a b) [SMTPat (P.int64_logor a b)]
  = P.int64_logor_def a b

let u16le_at_eq (b:P.buf) (o:P.int64{o + 2 <= P.length b})
  : Lemma (P.u16le_at b o == le b o 2) [SMTPat (P.u16le_at b o)]
  = P.u16le_at_def b o

let i32le_at_eq (b:P.buf) (o:P.int64{o + 4 <= P.length b})
  : Lemma (P.i32le_at b o == le b o 4) [SMTPat (P.i32le_at b o)]
  = P.i32le_at_def b o

(* The low [k] bytes of a word of [n] and its high ones, in either order:
   what a mask or a shift of a load keeps of its bytes. A fact of a walk
   names the one each of its steps takes. *)
let be_low (s:bytes) (o:nat) (n:nat) (k:nat{k <= n})
  : Lemma (be s o n % pow2 (8 * k) == be s (o + n - k) k)
  = Plan.Word.be_split (byte s) o (n - k) k;
    FStar.Math.Lemmas.lemma_mod_plus (be s (o + n - k) k) (be s o (n - k)) (pow2 (8 * k));
    FStar.Math.Lemmas.small_mod (be s (o + n - k) k) (pow2 (8 * k))

let be_high (s:bytes) (o:nat) (n:nat) (k:nat{k <= n})
  : Lemma (be s o n / pow2 (8 * k) == be s o (n - k))
  = Plan.Word.be_split (byte s) o (n - k) k;
    FStar.Math.Lemmas.lemma_div_plus (be s (o + n - k) k) (be s o (n - k)) (pow2 (8 * k));
    FStar.Math.Lemmas.small_div (be s (o + n - k) k) (pow2 (8 * k))

let le_low (s:bytes) (o:nat) (n:nat) (k:nat{k <= n})
  : Lemma (le s o n % pow2 (8 * k) == le s o k)
  = Plan.Word.le_split (byte s) o k (n - k);
    FStar.Math.Lemmas.lemma_mod_plus (le s o k) (le s (o + k) (n - k)) (pow2 (8 * k));
    FStar.Math.Lemmas.small_mod (le s o k) (pow2 (8 * k))

let le_high (s:bytes) (o:nat) (n:nat) (k:nat{k <= n})
  : Lemma (le s o n / pow2 (8 * k) == le s (o + k) (n - k))
  = Plan.Word.le_split (byte s) o k (n - k);
    FStar.Math.Lemmas.lemma_div_plus (le s o k) (le s (o + k) (n - k)) (pow2 (8 * k));
    FStar.Math.Lemmas.small_div (le s o k) (pow2 (8 * k))

(* Two bytes read in both orders, as a walk tests a little-endian load
   against the byte-swapped cases of a big-endian field: each is the sum
   of the same two bytes. *)
let le_be_2 (s:P.buf) (o:nat)
  : Lemma (le s o 2 == be s o 1 + 256 * be s (o + 1) 1 /\
           be s o 2 == 256 * be s o 1 + be s (o + 1) 1)
          [SMTPat (le s o 2); SMTPat (be s o 2)]
  = P.le2 s o;
    Plan.Word.be_split (byte s) o 1 1;
    assert_norm (pow2 8 == 256)
