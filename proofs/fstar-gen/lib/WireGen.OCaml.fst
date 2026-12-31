module WireGen.OCaml

(* The OCaml primitives the generated scanner calls, with OCaml's meaning on
   a 64-bit host (the manual: an int is 63-bit two's complement, an int64 a
   64-bit pattern, Int64.to_int keeps the low 63 bits). The F* rendering
   calls these where the OCaml calls the operator or the runtime function;
   the printer's token table maps one to the other.

   Plain [+], [-] and [lsl] wrap in OCaml; the emitter writes them plain
   only where the planner proved the result fits, so here they require it:
   that the rendering is typable is the proof that none wraps. The
   unchecked loads require the bytes to be in the buffer: that the rendering
   is typable is the proof that no read leaves it.

   A primitive whose meaning is more than linear arithmetic is opaque to
   Z3: a scanner is checked with its type alone, which states all its
   checks need, and its meaning is in WireGen.Defs, which a proof loads.
   Unfolded in the context of a long walk, the definitions of its masks,
   shifts and loads make Z3 time out on bounds it proves alone at once. *)

open WireGen.Lib
module U = FStar.UInt
module M = FStar.Math.Lemmas

let min_int : Prims.int = -4611686018427387904
let max_int : Prims.int = 4611686018427387903

let int_range () : Lemma (min_int == - pow2 62 /\ max_int == pow2 62 - 1 /\
                          144115188075855863 == pow2 57 - 9)
  = assert_norm (min_int == - pow2 62 /\ max_int == pow2 62 - 1 /\
                 144115188075855863 == pow2 57 - 9)
let fits (x:Prims.int) : bool = min_int <= x && x <= max_int

(* OCaml's int. *)
type int = x:Prims.int{fits x}

(* Sys.max_string_length on a 64-bit host. *)
let max_string_length : Prims.int = 144115188075855863

(* A Bytes.t: no longer than Sys.max_string_length. *)
type buf = s:bytes{Seq.length s <= max_string_length}

let length (b:buf) : int = Seq.length b

(* An [int array]: no longer than Sys.max_array_length, which is less than
   Sys.max_string_length on every host. *)
type array = s:Seq.seq int{Seq.length s <= max_string_length}

let array_length (a:array) : int = Seq.length a

(* Array.unsafe_get, of an index the array holds. *)
let unsafe_get (a:array) (i:int{0 <= i /\ i < array_length a}) : int = Seq.index a i

let add (a b:int) : Pure int (requires fits (a + b)) (ensures fun r -> r == a + b) = a + b
let sub (a b:int) : Pure int (requires fits (a - b)) (ensures fun r -> r == a - b) = a - b
let mul (a b:int) : Pure int (requires fits (a * b)) (ensures fun r -> r == a * b) = a * b

let lt (a b:int) : bool = a < b
let le (a b:int) : bool = a <= b
let gt (a b:int) : bool = a > b
let ge (a b:int) : bool = a >= b
let eq (a b:int) : bool = a = b
let ne (a b:int) : bool = a <> b

(* The 63-bit pattern of an int, and back. *)
let pattern (a:int) : r:nat{r < pow2 63} = a % pow2 63
let of_pattern (r:nat{r < pow2 63}) : int = if r >= pow2 62 then r - pow2 63 else r

(* A mask that is not negative keeps a value between 0 and itself: the
   type says so, so that a walk's bounds need no lemma. *)
[@@"opaque_to_smt"]
let land (a b:int) : r:int{b >= 0 ==> 0 <= r /\ r <= b} =
  if b >= 0 then begin
    M.pow2_lt_compat 63 62;
    M.small_mod b (pow2 63);
    U.logand_le #63 (pattern a) (pattern b)
  end;
  of_pattern (U.logand #63 (pattern a) (pattern b))
(* A shift right of a value that is not negative keeps it between 0 and
   itself. *)
[@@"opaque_to_smt"]
let lsr (a:int) (k:nat{k < 63}) : r:int{a >= 0 ==> 0 <= r /\ r <= a} =
  if a >= 0 then begin
    M.pow2_lt_compat 63 62;
    M.small_mod a (pow2 63);
    M.lemma_div_le a (pow2 62) (pow2 k);
    M.lemma_div_le a a (pow2 k);
    M.pow2_le_compat 62 0;
    M.lemma_div_lt_nat a 63 k
  end;
  of_pattern (pattern a / pow2 k)
let lsl (a:int) (k:nat{k < 63})
  : Pure int (requires fits (a * pow2 k)) (ensures fun r -> r == a * pow2 k) = a * pow2 k

(* Wire_runtime.Unchecked: no bounds check of their own. A load's type
   states the range of the value it reads. *)
[@@"opaque_to_smt"]
let u8 (b:buf) (o:int{0 <= o /\ o + 1 <= length b}) : r:int{0 <= r /\ r <= 0xff} =
  assert_norm (pow2 8 == 0x100); M.pow2_lt_compat 62 8; be b o 1
[@@"opaque_to_smt"]
let u16be (b:buf) (o:int{0 <= o /\ o + 2 <= length b}) : r:int{0 <= r /\ r <= 0xffff} =
  assert_norm (pow2 16 == 0x10000); M.pow2_lt_compat 62 16; be b o 2

(* Int32: a 32-bit pattern, which Int32.to_int sign-extends: its type
   states the range of a signed 32-bit value. *)
type int32 = w:nat{w < pow2 32}

[@@"opaque_to_smt"]
let i32be (b:buf) (o:int{0 <= o /\ o + 4 <= length b}) : int32 = be b o 4
[@@"opaque_to_smt"]
let int32_to_int (x:int32) : r:int{-2147483648 <= r /\ r <= 2147483647} =
  M.pow2_lt_compat 62 32;
  assert_norm (pow2 31 == 2147483648 /\ pow2 32 == 4294967296);
  if x >= pow2 31 then x - pow2 32 else x

(* Int64: a 64-bit pattern. *)
type int64 = w:nat{w < pow2 64}

[@@"opaque_to_smt"]
let i64be (b:buf) (o:int{0 <= o /\ o + 8 <= length b}) : int64 = be b o 8
[@@"opaque_to_smt"]
let shift_right_logical (w:int64) (k:nat{k < 64}) : int64 = w / pow2 k
[@@"opaque_to_smt"]
let to_int (w:int64) : int = of_pattern (w % pow2 63)

(* {1 Int64 values} as the step functions hold them: the [Int64] operations
   on 64-bit patterns, with their constants written out (2^63
   9223372036854775808, 2^64 18446744073709551616), so that a walk is
   checked without unfolding [pow2]. Each is Plan.Values' operation of the
   same name (WireGen.Defs proves it). Those that are linear, a conversion,
   an addition, a subtraction and a signed comparison, Z3 reads as they are;
   [Int64.mul] and [Int64.logand] are opaque. *)

let pow2_64 () : Lemma (pow2 63 == 9223372036854775808 /\ pow2 64 == 18446744073709551616)
  = assert_norm (pow2 63 == 9223372036854775808 /\ pow2 64 == 18446744073709551616)

(* The integer an [int64] stands for. *)
let signed64 (x:int64) : Prims.int =
  pow2_64 (); if x >= 9223372036854775808 then x - 18446744073709551616 else x

(* [Int64.of_int] sign-extends, [Int64.of_int32] too. *)
let int64_of_int (x:int) : int64 =
  pow2_64 (); int_range (); if x >= 0 then x else x + 18446744073709551616
let int64_of_int32 (x:int32) : int64 =
  pow2_64 (); if x >= 2147483648 then x + 18446744069414584320 else x

(* [Int64.add] and [Int64.sub] are modulo 2^64. *)
let int64_add (a b:int64) : int64 =
  pow2_64 ();
  if a + b >= 18446744073709551616 then a + b - 18446744073709551616 else a + b
let int64_sub (a b:int64) : int64 =
  pow2_64 (); if a - b < 0 then a - b + 18446744073709551616 else a - b

(* [Int64.mul] is modulo 2^64 too. A product below 2^64 is the product
   itself: the type says so, as [land]'s does, so that a walk's bounds need
   no lemma. *)
[@@"opaque_to_smt"]
let int64_mul (a b:int64) : r:int64{a * b < 18446744073709551616 ==> r == a * b} =
  pow2_64 ();
  if a * b < 18446744073709551616 then M.small_mod (a * b) (pow2 64);
  (a * b) % pow2 64

(* [Int64.shift_left] multiplies the pattern modulo 2^64. *)
[@@"opaque_to_smt"]
let shift_left (w:int64) (k:nat{k < 64}) : int64 = (w * pow2 k) % pow2 64

(* A mask that lies in the signed range keeps a pattern between 0 and
   itself. *)
[@@"opaque_to_smt"]
let int64_logand (a b:int64) : r:int64{b < 9223372036854775808 ==> r <= b} =
  U.logand_le #64 a b; U.logand #64 a b

(* The comparisons are signed. *)
let int64_lt (a b:int64) : bool = signed64 a < signed64 b
let int64_le (a b:int64) : bool = signed64 a <= signed64 b
let int64_gt (a b:int64) : bool = signed64 a > signed64 b
let int64_ge (a b:int64) : bool = signed64 a >= signed64 b
let int64_eq (a b:int64) : bool = a = b
let int64_ne (a b:int64) : bool = a <> b

(* {1 Floats} A float field goes from the wire to the visitor and back
   through [Float32.of_bits] and [Int64.float_of_bits] and their inverses,
   which keep every bit ([Wire_runtime.Float32] keeps those of a NaN, which
   the hardware conversion would quiet): F* holds a float as its bit
   pattern, with no arithmetic on it. *)

type float32 = | Float32 : bits:int32 -> float32
type float64 = | Float64 : bits:int64 -> float64

let float32_of_bits (b:int32) : float32 = Float32 b
let float32_bits (x:float32) : int32 = Float32?.bits x
let float64_of_bits (b:int64) : float64 = Float64 b
let float64_bits (x:float64) : int64 = Float64?.bits x

(* A float written and read back is itself. *)
let float32_of_bits_bits (x:float32)
  : Lemma (float32_of_bits (float32_bits x) == x)
          [SMTPat (float32_of_bits (float32_bits x))]
  = ()
let float64_of_bits_bits (x:float64)
  : Lemma (float64_of_bits (float64_bits x) == x)
          [SMTPat (float64_of_bits (float64_bits x))]
  = ()

(* {1 OxCaml} The OxCaml scanner holds values and positions as [int64_u],
   whose operations are those of [Int64] on the same 64-bit pattern: F*
   holds an [int64_u] as that pattern, an [int64], and reads [U.add] as
   [int64_add] and so on. What OxCaml adds is below: [Int64_u.to_int64],
   [Target.offset] (an [int64_u] position as an [int]), the loads at an
   [int64_u] position of [Target.Local], [Target.unsigned_compare], and
   [Int64_u.logor], whose sign is that of either operand, as the type
   says. *)

let to_int64 (x:int64) : int64 = x

let offset (x:int64)
  : r:int{(x < 4611686018427387904 ==> r == x) /\
          (x >= 13835058055282163712 ==> r == x - 18446744073709551616)} =
  assert_norm (pow2 62 == 4611686018427387904);
  assert_norm (pow2 63 == 9223372036854775808);
  reveal_opaque (`%to_int) (to_int x);
  if x < pow2 62 then begin M.pow2_lt_compat 63 62; M.small_mod x (pow2 63) end;
  if x >= 13835058055282163712 then begin
    pow2_64 (); M.lemma_mod_plus x (-1) (pow2 63)
  end;
  to_int x

let int64_unsigned_gt (a b:int64) : bool = a > b

[@@"opaque_to_smt"]
let int64_logor (a b:int64)
  : r:int64{r >= 9223372036854775808 <==> (a >= 9223372036854775808 \/ b >= 9223372036854775808)} =
  pow2_64 ();
  U.lemma_msb_pow2 #64 a;
  U.lemma_msb_pow2 #64 b;
  U.lemma_msb_pow2 #64 (U.logor #64 a b);
  U.logor_definition #64 a b 0;
  U.logor #64 a b

[@@"opaque_to_smt"]
let u16le_at (b:buf) (o:int64{o + 2 <= length b}) : r:int{0 <= r /\ r <= 0xffff} =
  assert_norm (pow2 16 == 0x10000); M.pow2_lt_compat 62 16; le b o 2
[@@"opaque_to_smt"]
let u16be_at (b:buf) (o:int64{o + 2 <= length b}) : r:int{0 <= r /\ r <= 0xffff} =
  assert_norm (pow2 16 == 0x10000); M.pow2_lt_compat 62 16; be b o 2
[@@"opaque_to_smt"]
let i32be_at (b:buf) (o:int64{o + 4 <= length b}) : int32 = be b o 4
[@@"opaque_to_smt"]
let i32le_at (b:buf) (o:int64{o + 4 <= length b}) : int32 = le b o 4
[@@"opaque_to_smt"]
let i64be_at (b:buf) (o:int64{o + 8 <= length b}) : int64 = be b o 8

(* {1 The meaning of the opaque primitives} which WireGen.Defs states as
   rewrite rules. *)

let land_def (a b:int) : Lemma (land a b == of_pattern (U.logand #63 (pattern a) (pattern b)))
  = reveal_opaque (`%land) (land a b)
let lsr_def (a:int) (k:nat{k < 63}) : Lemma (lsr a k == of_pattern (pattern a / pow2 k))
  = reveal_opaque (`%lsr) (lsr a k)
let u8_def (b:buf) (o:int{0 <= o /\ o + 1 <= length b}) : Lemma (u8 b o == be b o 1)
  = reveal_opaque (`%u8) (u8 b o)
let u16be_def (b:buf) (o:int{0 <= o /\ o + 2 <= length b}) : Lemma (u16be b o == be b o 2)
  = reveal_opaque (`%u16be) (u16be b o)
let i32be_def (b:buf) (o:int{0 <= o /\ o + 4 <= length b}) : Lemma (i32be b o == be b o 4)
  = reveal_opaque (`%i32be) (i32be b o)
let int32_to_int_def (x:int32)
  : Lemma (int32_to_int x == (if x >= pow2 31 then x - pow2 32 else x))
  = reveal_opaque (`%int32_to_int) (int32_to_int x)
let i64be_def (b:buf) (o:int{0 <= o /\ o + 8 <= length b}) : Lemma (i64be b o == be b o 8)
  = reveal_opaque (`%i64be) (i64be b o)
let shift_right_logical_def (w:int64) (k:nat{k < 64})
  : Lemma (shift_right_logical w k == w / pow2 k)
  = reveal_opaque (`%shift_right_logical) (shift_right_logical w k)
let to_int_def (w:int64) : Lemma (to_int w == of_pattern (w % pow2 63))
  = reveal_opaque (`%to_int) (to_int w)
let int64_mul_def (a b:int64) : Lemma (int64_mul a b == (a * b) % pow2 64)
  = reveal_opaque (`%int64_mul) (int64_mul a b)
let int64_logand_def (a b:int64) : Lemma (int64_logand a b == U.logand #64 a b)
  = reveal_opaque (`%int64_logand) (int64_logand a b)
let shift_left_def (w:int64) (k:nat{k < 64}) : Lemma (shift_left w k == (w * pow2 k) % pow2 64)
  = reveal_opaque (`%shift_left) (shift_left w k)
let int64_logor_def (a b:int64) : Lemma (int64_logor a b == U.logor #64 a b)
  = reveal_opaque (`%int64_logor) (int64_logor a b)
let u16le_at_def (b:buf) (o:int64{o + 2 <= length b}) : Lemma (u16le_at b o == le b o 2)
  = reveal_opaque (`%u16le_at) (u16le_at b o)
let i32le_at_def (b:buf) (o:int64{o + 4 <= length b}) : Lemma (i32le_at b o == le b o 4)
  = reveal_opaque (`%i32le_at) (i32le_at b o)

(* {1 What the walk reads these as} once proved, as rewrite rules. *)

let pow2_small (k:nat)
  : Lemma (requires k <= 62)
          (ensures 1 <= pow2 k /\ pow2 k <= pow2 62 /\ pow2 k - 1 <= max_int /\ pow2 62 == max_int + 1)
          [SMTPat (pow2 k)]
  = M.pow2_le_compat 62 k; int_range ()

let of_pattern_small (r:nat{r < pow2 63})
  : Lemma (requires r < pow2 62) (ensures of_pattern r == r) [SMTPat (of_pattern r)]
  = ()

let pattern_nonneg (a:int)
  : Lemma (requires a >= 0) (ensures pattern a == a) [SMTPat (pattern a)]
  = M.pow2_lt_compat 63 62; M.small_mod a (pow2 63)

let lsr_nonneg (a:int) (k:nat{k < 63})
  : Lemma (requires a >= 0 /\ k >= 1) (ensures lsr a k == a / pow2 k) [SMTPat (lsr a k)]
  = lsr_def a k;
    M.pow2_lt_compat 63 62; M.small_mod a (pow2 63);
    M.lemma_div_le a (pow2 62) (pow2 k);
    M.pow2_minus 62 k;
    M.pow2_le_compat 62 (62 - k)

let land_mask (a:int) (k:nat)
  : Lemma (requires a >= 0 /\ 1 <= k /\ k <= 62)
          (ensures land a (pow2 k - 1) == a % pow2 k)
          [SMTPat (land a (pow2 k - 1))]
  = land_def a (pow2 k - 1);
    M.pow2_le_compat 62 k;
    M.pow2_lt_compat 63 62; M.small_mod a (pow2 63);
    M.small_mod (pow2 k - 1) (pow2 63);
    U.logand_mask #63 a k;
    M.lemma_mod_lt a (pow2 k)

(* A shift right by [k] that leaves nothing holds a value between 0 and
   [2^k]: the test a setter makes before it shifts a value left. *)
let lsr_zero (a:int) (k:nat{k < 63})
  : Lemma (requires k >= 1 /\ lsr a k == 0) (ensures 0 <= a /\ a < pow2 k)
          [SMTPat (lsr a k)]
  = lsr_def a k;
    M.pow2_lt_compat 63 62;
    M.pow2_le_compat 62 k;
    M.pow2_double_sum 62;
    M.lemma_div_lt_nat (pattern a) 63 k;
    M.pow2_le_compat 62 (63 - k);
    M.lemma_div_mod (pattern a) (pow2 k);
    if a >= 0 then M.small_mod a (pow2 63)
    else (M.lemma_mod_plus a 1 (pow2 63); M.small_mod (a + pow2 63) (pow2 63))

(* A mask [m] that is negative and keeps nothing of [a] leaves [a] between
   0 and [-m]: the test [x land (-8) <> 0] a setter makes before it shifts
   [x] left. On the 63-bit patterns, [a]'s bits are those [m] clears. *)
let land_neg_zero (a m:int)
  : Lemma (requires m < 0 /\ land a m == 0) (ensures 0 <= a /\ a < - m)
          [SMTPat (land a m)]
  = land_def a m;
    int_range ();
    M.pow2_double_sum 62;
    M.pow2_lt_compat 63 62;
    let pa = pattern a in
    let pm = pattern m in
    let nb = U.lognot #63 pm in
    assert (U.logand #63 pa pm == U.zero 63);
    let bit (i:nat{i < 63}) : Lemma (U.nth #63 pa i = U.nth #63 (U.logand #63 pa nb) i) =
      U.logand_definition #63 pa pm i;
      U.zero_nth_lemma #63 i;
      U.logand_definition #63 pa nb i;
      U.lognot_definition #63 pm i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #63 pa (U.logand #63 pa nb);
    U.logand_le #63 pa nb;
    U.lemma_lognot_value_mod #63 pm;
    M.lemma_mod_plus m 1 (pow2 63);
    M.small_mod (m + pow2 63) (pow2 63);
    if a >= 0 then M.small_mod a (pow2 63)
    else (M.lemma_mod_plus a 1 (pow2 63); M.small_mod (a + pow2 63) (pow2 63))

(* A logical shift right by [k] of a 64-bit pattern holds [64 - k] bits:
   [Int64.shift_right_logical w 32] is a 32-bit value. *)
let shift_right_logical_lt (w:int64) (k:nat{k < 64})
  : Lemma (shift_right_logical w k < pow2 (64 - k))
          [SMTPat (shift_right_logical w k)]
  = shift_right_logical_def w k;
    M.lemma_div_lt_nat w 64 k

(* It is the word it shifts over [2^k], rounded down: a field read from a
   word a mask, a parameter or a test bounds is in the range a callee
   states. *)
let shift_right_logical_le (w:int64) (k:nat{k < 64})
  : Lemma (shift_right_logical w k * pow2 k <= w /\
           w - shift_right_logical w k * pow2 k < pow2 k)
          [SMTPat (shift_right_logical w k)]
  = shift_right_logical_def w k;
    M.lemma_div_mod w (pow2 k)

(* A field taken out of a shared word: [to_int] keeps the low 63 bits,
   which a mask of at most 62 bits does not see. *)
let land_to_int_mask (w:int64) (k:nat)
  : Lemma (requires 1 <= k /\ k <= 62)
          (ensures land (to_int w) (pow2 k - 1) == w % pow2 k)
          [SMTPat (land (to_int w) (pow2 k - 1))]
  = land_def (to_int w) (pow2 k - 1);
    to_int_def w;
    M.pow2_le_compat 62 k;
    let r = w % pow2 63 in
    assert (pattern (to_int w) == r);
    M.small_mod (pow2 k - 1) (pow2 63);
    U.logand_mask #63 r k;
    M.pow2_modulo_modulo_lemma_1 w k 63

(* The low [k] bits of any int, negative ones included. *)
let land_low (a:int) (k:nat)
  : Lemma (requires 1 <= k /\ k <= 62) (ensures land a (pow2 k - 1) == a % pow2 k)
  = land_def a (pow2 k - 1);
    M.pow2_le_compat 62 k;
    M.pow2_lt_compat 63 62;
    M.small_mod (pow2 k - 1) (pow2 63);
    U.logand_mask #63 (pattern a) k;
    M.pow2_modulo_modulo_lemma_1 a k 63;
    M.lemma_mod_lt a (pow2 k)

(* A 32-bit word sign-extended, then masked to its 32 bits, is the word. *)
let land_int32 (x:int32) (m:Prims.int)
  : Lemma (requires m == pow2 32 - 1) (ensures land (int32_to_int x) m == x)
          [SMTPat (land (int32_to_int x) m)]
  = int32_to_int_def x;
    land_low (int32_to_int x) 32;
    if x >= pow2 31 then M.lemma_mod_plus x (-1) (pow2 32);
    M.small_mod x (pow2 32)

(* A 32-bit word sign-extended, then masked to its low [k] bits, is those
   bits of the word: its sign lies above them. *)
let land_int32_low (x:int32) (k:nat) (m:Prims.int)
  : Lemma (requires 1 <= k /\ k <= 32 /\ m == pow2 k - 1)
          (ensures land (int32_to_int x) m == x % pow2 k)
  = int32_to_int_def x;
    land_low (int32_to_int x) k;
    if x >= pow2 31 then begin
      M.pow2_plus (32 - k) k;
      M.lemma_mod_plus x (- (pow2 (32 - k))) (pow2 k)
    end

let to_int_small (w:int64)
  : Lemma (requires w < pow2 62) (ensures to_int w == w) [SMTPat (to_int w)]
  = to_int_def w; M.pow2_lt_compat 63 62; M.small_mod w (pow2 63)

let land_lit (k:nat) (m:Prims.int)
  : Lemma (requires 1 <= k /\ k <= 62 /\ m == pow2 k - 1)
          (ensures (forall (a:int). {:pattern (land a m)} a >= 0 ==> land a m == a % pow2 k) /\
                   (forall (w:int64). {:pattern (land (to_int w) m)} land (to_int w) m == w % pow2 k))
  = let aux (a:int) : Lemma (a >= 0 ==> land a m == a % pow2 k) =
      if a >= 0 then land_mask a k in
    FStar.Classical.forall_intro aux;
    FStar.Classical.forall_intro (fun (w:int64) -> land_to_int_mask w k)

(* An [int64] masked to its low [k] bits. *)
let int64_mask (w:int64) (k:nat)
  : Lemma (requires 1 <= k /\ k <= 63) (ensures int64_logand w (pow2 k - 1) == w % pow2 k)
  = int64_logand_def w (pow2 k - 1);
    M.pow2_le_compat 64 k;
    U.logand_mask #64 w k

let int64_land_lit (k:nat) (m:Prims.int)
  : Lemma (requires 1 <= k /\ k <= 63 /\ m == pow2 k - 1)
          (ensures forall (w:int64). {:pattern (int64_logand w m)} int64_logand w m == w % pow2 k)
  = FStar.Classical.forall_intro (fun (w:int64) -> int64_mask w k)

(* A 32-bit word sign-extended to 64 bits, then masked to its 32 bits, is
   the word. *)
let int64_land_int32 (x:int32) (m:Prims.int)
  : Lemma (requires m == pow2 32 - 1) (ensures int64_logand (int64_of_int32 x) m == x)
          [SMTPat (int64_logand (int64_of_int32 x) m)]
  = pow2_64 ();
    assert_norm (pow2 32 == 4294967296);
    int64_mask (int64_of_int32 x) 32;
    if x >= 2147483648 then M.lemma_mod_plus x 4294967295 4294967296;
    M.small_mod x (pow2 32)

(* The two bytes of a little-endian 16-bit load, as the OxCaml scanner reads
   a byte: the low one masked, the high one shifted down. *)
let le2 (b:buf) (o:nat)
  : Lemma (le b o 2 == be b o 1 + 256 * be b (o + 1) 1)
  = assert (Plan.Word.le (byte b) o 2 == byte b o + 256 * Plan.Word.le (byte b) (o + 1) 1);
    assert (Plan.Word.le (byte b) (o + 1) 1 == byte b (o + 1));
    assert (Plan.Word.be (byte b) o 1 == byte b o);
    assert (Plan.Word.be (byte b) (o + 1) 1 == byte b (o + 1))

(* A field inside a 64-bit word, as the OxCaml scanner reads one: shifted
   to the top, then down. Each step is a lemma of its own, its exponents
   related by a linear precondition, so that no query depends on Z3
   finding the products of powers of two: they hold with Z3's nonlinear
   arithmetic off. *)

#push-options "--z3rlimit 20 --fuel 0 --ifuel 0 --z3smtopt '(set-option :smt.arith.nl false)'"
let pow2_split (a b c:nat)
  : Lemma (requires a == b + c) (ensures pow2 a == pow2 b * pow2 c)
  = M.pow2_plus b c

(* Shifted left by [s] modulo 2^64, a pattern keeps its low [64 - s]
   bits. *)
let shl_mod (w:nat) (s:nat{s <= 64})
  : Lemma ((w * pow2 s) % pow2 64 == (w % pow2 (64 - s)) * pow2 s)
  = pow2_split 64 (64 - s) s;
    let r = w % pow2 (64 - s) in
    let q = w / pow2 (64 - s) in
    M.lemma_div_mod w (pow2 (64 - s));
    M.distributivity_add_left (q * pow2 (64 - s)) r (pow2 s);
    M.paren_mul_right q (pow2 (64 - s)) (pow2 s);
    M.lemma_mod_lt w (pow2 (64 - s));
    M.lemma_mult_lt_right (pow2 s) r (pow2 (64 - s));
    M.lemma_mod_plus (r * pow2 s) q (pow2 64);
    M.small_mod (r * pow2 s) (pow2 64)

(* Shifted left by [s], then right by [t = s + u], a value is shifted right
   by [u]. *)
let shr_shl (r:nat) (s u t:nat)
  : Lemma (requires t == s + u) (ensures (r * pow2 s) / pow2 t == r / pow2 u)
  = pow2_split t s u;
    M.division_multiplication_lemma (r * pow2 s) (pow2 s) (pow2 u);
    M.cancel_mul_div r (pow2 s)

(* The low [a = u + n] bits shifted right by [u] are the [n] bits from bit
   [u] up. *)
let low_shr (w:nat) (u n a:nat)
  : Lemma (requires a == u + n) (ensures (w % pow2 a) / pow2 u == (w / pow2 u) % pow2 n)
  = pow2_split a u n;
    M.modulo_division_lemma w (pow2 u) (pow2 n)

let shift_pair (w:int64) (k m:nat)
  : Lemma (requires 1 <= k /\ 1 <= m /\ k + m <= 8)
          (ensures shift_right_logical (shift_left w (8 * k)) (64 - 8 * m) ==
                   (w / pow2 (8 * (8 - k - m))) % pow2 (8 * m))
  = let s = 8 * k in
    let u = 8 * (8 - k - m) in
    let t = 64 - 8 * m in
    shift_left_def w s;
    shift_right_logical_def (shift_left w s) t;
    shl_mod w s;
    shr_shl (w % pow2 (64 - s)) s u t;
    low_shr w u (8 * m) (64 - s)
#pop-options

(* The [m] bytes at [o + k] out of the big-endian word at [o]. *)
let word_bytes (b:bytes) (o:nat) (k:nat) (m:nat)
  : Lemma (requires 1 <= m /\ m <= 7 /\ k + m <= 8)
          (ensures (be b o 8 / pow2 (8 * (8 - k - m))) % pow2 (8 * m) == be b (o + k) m /\
                   (k == 0 ==> be b o 8 / pow2 (8 * (8 - k - m)) == be b o m))
  = Plan.Word.word_field (byte b) o (o + k) m;
    let w = be b o 8 in
    let s = 8 * (8 - k - m) in
    M.pow2_modulo_modulo_lemma_1 (w / pow2 s) (8 * m) 63;
    if k = 0 then begin
      M.lemma_div_lt_nat w 64 s;
      M.pow2_le_compat 63 (64 - s);
      M.small_mod (w / pow2 s) (pow2 63);
      M.small_mod (be b o m) (pow2 (8 * m))
    end

let word_lit (k:nat) (m:nat) (sh:nat) (p:pos)
  : Lemma (requires 1 <= m /\ m <= 7 /\ k + m <= 8 /\ sh == 8 * (8 - k - m) /\ p == pow2 (8 * m))
          (ensures (forall (b:buf) (o:int). {:pattern (shift_right_logical (i64be b o) sh)}
                     (0 <= o /\ o + 8 <= length b) ==>
                     (shift_right_logical (i64be b o) sh % p == be b (o + k) m /\
                      (k == 0 ==> shift_right_logical (i64be b o) sh == be b o m))))
  = let aux (b:buf) (o:int) : Lemma ((0 <= o /\ o + 8 <= length b) ==>
                     (shift_right_logical (i64be b o) sh % p == be b (o + k) m /\
                      (k == 0 ==> shift_right_logical (i64be b o) sh == be b o m))) =
      if 0 <= o && o + 8 <= length b then begin
        i64be_def b o;
        shift_right_logical_def (i64be b o) sh;
        word_bytes b o k m
      end in
    FStar.Classical.forall_intro_2 aux

(* The [m] bytes that end the big-endian word at [o], which the emitter
   reads with no shift. *)
let word_end (k:nat) (m:nat) (p:pos)
  : Lemma (requires 1 <= m /\ m <= 7 /\ k + m == 8 /\ p == pow2 (8 * m))
          (ensures (forall (b:buf) (o:int). {:pattern (i64be b o)}
                     (0 <= o /\ o + 8 <= length b) ==> i64be b o % p == be b (o + k) m))
  = let aux (b:buf) (o:int) : Lemma ((0 <= o /\ o + 8 <= length b) ==>
                     i64be b o % p == be b (o + k) m) =
      if 0 <= o && o + 8 <= length b then begin
        i64be_def b o;
        assert_norm (pow2 0 == 1);
        word_bytes b o k m
      end in
    FStar.Classical.forall_intro_2 aux

(* The [m] bytes at [o + k] of the big-endian word at [o], shifted to
   the top of the word and down. *)
let word_pair (k m sl sr:nat)
  : Lemma (requires 1 <= k /\ 1 <= m /\ k + m <= 8 /\ sl == 8 * k /\ sr == 64 - 8 * m)
          (ensures (forall (b:buf) (o:int). {:pattern (shift_right_logical (shift_left (i64be b o) sl) sr)}
                     (0 <= o /\ o + 8 <= length b) ==>
                     shift_right_logical (shift_left (i64be b o) sl) sr == be b (o + k) m))
  = let aux (b:buf) (o:int) : Lemma ((0 <= o /\ o + 8 <= length b) ==>
                     shift_right_logical (shift_left (i64be b o) sl) sr == be b (o + k) m) =
      if 0 <= o && o + 8 <= length b then begin
        i64be_def b o;
        shift_pair (i64be b o) k m;
        word_bytes b o k m
      end in
    FStar.Classical.forall_intro_2 aux

(* {1 OxCaml loads} A big-endian load at an [int64_u] position is the load
   at the [int] one, whose rules then apply; a little-endian one is read a
   byte at a time, the low one masked, the high one shifted down; the low 16
   bits of a 32-bit big-endian load sign-extended to 64 bits are its last two
   bytes: where the OxCaml scanner is checked, they bound a size it reads through
   such a load. *)

let u16be_at_is (b:buf) (o:int64{o + 2 <= length b})
  : Lemma (u16be_at b o == u16be b o) [SMTPat (u16be_at b o)]
  = reveal_opaque (`%u16be_at) (u16be_at b o); u16be_def b o

let i32be_at_is (b:buf) (o:int64{o + 4 <= length b})
  : Lemma (i32be_at b o == i32be b o) [SMTPat (i32be_at b o)]
  = reveal_opaque (`%i32be_at) (i32be_at b o); i32be_def b o

let i64be_at_is (b:buf) (o:int64{o + 8 <= length b})
  : Lemma (i64be_at b o == i64be b o) [SMTPat (i64be_at b o)]
  = reveal_opaque (`%i64be_at) (i64be_at b o); i64be_def b o

let u16le_low (b:buf) (o:int64{o + 2 <= length b})
  : Lemma (int64_logand (int64_of_int (u16le_at b o)) 255 == be b o 1)
          [SMTPat (int64_logand (int64_of_int (u16le_at b o)) 255)]
  = u16le_at_def b o;
    le2 b o;
    assert_norm (pow2 8 == 256);
    int64_mask (int64_of_int (u16le_at b o)) 8;
    M.lemma_mod_plus (be b o 1) (be b (o + 1) 1) 256;
    M.small_mod (be b o 1) 256

let u16le_high (b:buf) (o:int64{o + 2 <= length b})
  : Lemma (shift_right_logical (int64_of_int (u16le_at b o)) 8 == be b (o + 1) 1)
          [SMTPat (shift_right_logical (int64_of_int (u16le_at b o)) 8)]
  = u16le_at_def b o;
    le2 b o;
    assert_norm (pow2 8 == 256);
    shift_right_logical_def (int64_of_int (u16le_at b o)) 8;
    M.lemma_div_plus (be b o 1) (be b (o + 1) 1) 256;
    M.small_div (be b o 1) 256

let i32_low16 (b:buf) (o:int64{o + 4 <= length b})
  : Lemma (int64_logand (int64_of_int32 (i32be_at b o)) 65535 == be b (o + 2) 2)
          [SMTPat (int64_logand (int64_of_int32 (i32be_at b o)) 65535)]
  = reveal_opaque (`%i32be_at) (i32be_at b o);
    pow2_64 ();
    assert_norm (pow2 16 == 65536 /\ pow2 32 == 4294967296);
    let x = i32be_at b o in
    int64_mask (int64_of_int32 x) 16;
    if x >= 2147483648 then M.lemma_mod_plus x 281474976645120 65536;
    Plan.Word.be_split (byte b) o 2 2;
    M.lemma_mod_plus (be b (o + 2) 2) (be b o 2) 65536;
    M.small_mod (be b (o + 2) 2) 65536

(* The same of a little-endian load: its low bytes are its first ones, as
   the OxCaml scanner reads a 16-bit or an 8-bit field from a 32-bit load. *)
let i32le_low16 (b:buf) (o:int64{o + 4 <= length b})
  : Lemma (int64_logand (int64_of_int32 (i32le_at b o)) 65535 == le b o 2)
          [SMTPat (int64_logand (int64_of_int32 (i32le_at b o)) 65535)]
  = reveal_opaque (`%i32le_at) (i32le_at b o);
    pow2_64 ();
    assert_norm (pow2 16 == 65536 /\ pow2 32 == 4294967296);
    let x = i32le_at b o in
    int64_mask (int64_of_int32 x) 16;
    if x >= 2147483648 then M.lemma_mod_plus x 281474976645120 65536;
    Plan.Word.le_split (byte b) o 2 2;
    M.lemma_mod_plus (le b o 2) (le b (o + 2) 2) 65536;
    M.small_mod (le b o 2) 65536

let i32le_low8 (b:buf) (o:int64{o + 4 <= length b})
  : Lemma (int64_logand (int64_of_int32 (i32le_at b o)) 255 == be b o 1)
          [SMTPat (int64_logand (int64_of_int32 (i32le_at b o)) 255)]
  = reveal_opaque (`%i32le_at) (i32le_at b o);
    pow2_64 ();
    assert_norm (pow2 8 == 256 /\ pow2 32 == 4294967296);
    let x = i32le_at b o in
    int64_mask (int64_of_int32 x) 8;
    if x >= 2147483648 then M.lemma_mod_plus x 72057594021150720 256;
    Plan.Word.le_split (byte b) o 1 3;
    assert (Plan.Word.le (byte b) o 1 == byte b o);
    assert (Plan.Word.be (byte b) o 1 == byte b o);
    M.lemma_mod_plus (be b o 1) (le b (o + 1) 3) 256;
    M.small_mod (be b o 1) 256

(* {1 The 3D value as ints} for the statement: a scanner output is the
   value 3d.exe parses, or bits of it. *)

let of_u8 (x:FStar.UInt8.t) : int = M.pow2_lt_compat 62 8; FStar.UInt8.v x
let of_u16 (x:FStar.UInt16.t) : int = M.pow2_lt_compat 62 16; FStar.UInt16.v x
let of_u32 (x:FStar.UInt32.t) : int = M.pow2_lt_compat 62 32; FStar.UInt32.v x

(* An integer of a computed width, which 3D reads as an array of its [w]
   bytes: the integer of those bytes, in their order or reversed. *)
let of_bytes_be (w:nat{w <= 7}) (l:list FStar.UInt8.t) : int =
  M.pow2_le_compat 62 (8 * w); be (Seq.seq_of_list l) 0 w
let of_bytes_le (w:nat{w <= 7}) (l:list FStar.UInt8.t) : int =
  M.pow2_le_compat 62 (8 * w); le (Seq.seq_of_list l) 0 w

(* A 64-bit field: the pattern of its bytes, which the walk hands out. *)
let of_u64 (x:FStar.UInt64.t) : int64 = FStar.UInt64.v x

(* The integer the low [w] bits of [x] stand for in two's complement: a
   signed field, which 3D reads as the unsigned word of its bytes. *)
let signed (x:Prims.int) (w:pos{w <= 32}) : int =
  M.pow2_le_compat 32 w; M.pow2_le_compat 62 32; assert_norm (pow2 32 == 4294967296);
  M.pow2_double_sum (w - 1);
  let p = x % pow2 w in
  if p >= pow2 (w - 1) then p - pow2 w else p

(* The [w] bits from bit [lo] up of a value that is not negative, bit 0
   the least significant (0 for a negative one, which no 3D value is). *)
let bits (x:int) (lo:nat) (w:nat) : int =
  if x < 0 then 0 else begin
    M.lemma_div_le x max_int (pow2 lo);
    M.lemma_mod_lt (x / pow2 lo) (pow2 w);
    M.modulo_range_lemma (x / pow2 lo) (pow2 w);
    if x / pow2 lo < pow2 w then (M.small_mod (x / pow2 lo) (pow2 w); x / pow2 lo)
    else (x / pow2 lo) % pow2 w
  end

(* The [w] bits from bit [lo] up of an [int64] pattern, as the step walk
   states a bitfield of its word. *)
let bits64 (x:int64) (lo:nat) (w:nat) : nat = (x / pow2 lo) % pow2 w

(* The step walk hands out a value as its [int64]: a bitfield's is the
   pattern's bits. *)
let int64_of_int_bits (x:int) (lo:nat) (w:nat)
  : Lemma (requires x >= 0) (ensures int64_of_int (bits x lo w) == bits64 x lo w)
          [SMTPat (int64_of_int (bits x lo w))]
  = M.lemma_div_le x max_int (pow2 lo);
    if x / pow2 lo < pow2 w then M.small_mod (x / pow2 lo) (pow2 w)
