module WireGen.Runtime

(* The primitives the members of a generated module call beyond those of
   its scanner, which are in WireGen.OCaml so that the scanners' proofs keep
   their rules: the carriers' ranges, the OCaml operators the scanner does
   not use, the little-endian, signed and int32 loads, and the stores of
   Wire_runtime.Unchecked.

   Each has OCaml's meaning on a 64-bit host, as WireGen.OCaml's do. An
   operation that raises or wraps in OCaml requires it does not, so that a
   member is typable only if it never does: [/] and [mod] by zero, [/] of
   [min_int] by [-1]. [-] is the exception: it wraps as OCaml's does, its
   value exact where it fits, since the one test of a frame,
   [off lor (length - n) lor (length - n - off) < 0], lets it wrap where
   [off] is negative and then fails by [off]'s sign. A store answers the
   buffer it leaves, of the same length: the model of a function that
   writes its buffer is the function from the bytes before to the bytes
   after. *)

open WireGen.Lib
module P = WireGen.OCaml
module U = FStar.UInt
module M = FStar.Math.Lemmas
module U8 = FStar.UInt8

(* {1 Carriers} The value a carrier of Wire_runtime holds: its [v] raises
   Invalid_argument outside the range, so a carrier is never out of it. *)

type uint8 = x:P.int{0 <= x /\ x <= 255}
type uint16 = x:P.int{0 <= x /\ x <= 65535}
type uint32 = x:P.int{0 <= x /\ x <= 4294967295}
type uint63 = x:P.int{0 <= x}
type sint8 = x:P.int{-128 <= x /\ x <= 127}
type sint16 = x:P.int{-32768 <= x /\ x <= 32767}
type sint32 = x:P.int{-2147483648 <= x /\ x <= 2147483647}

(* [UInt63.check_encode] of a field of fewer than 8 bytes raises unless its
   carrier's value is not negative and below [n], 2 to the bits of the
   field: a test of the carrier, which holds 63 bits on every host. *)
let below (x:uint63) (n:Prims.int) : bool = 0 <= x && x < n

(* A branch no input reaches: the type of the function it is in requires
   what makes it unreachable, as the Invalid_argument it stands for guards. *)
let unreachable (#a:Type) (_:unit) : Pure a (requires False) (ensures fun _ -> False) =
  false_elim ()

(* {1 int} *)

(* OCaml's [/] truncates toward zero, and [mod] answers the remainder with
   the sign of the dividend. *)
let tdiv (a:Prims.int) (b:Prims.int{b <> 0}) : Prims.int =
  if a >= 0 then (if b > 0 then a / b else - (a / (- b)))
  else (if b > 0 then - ((- a) / b) else (- a) / (- b))

let trem (a:Prims.int) (b:Prims.int{b <> 0}) : Prims.int = a - b * tdiv a b

let div (a b:P.int)
  : Pure P.int (requires b <> 0 /\ P.fits (tdiv a b))
               (ensures fun r -> r == tdiv a b /\ (a >= 0 /\ b > 0 ==> 0 <= r /\ r <= a))
  = if a >= 0 && b > 0 then M.lemma_div_le a a b;
    tdiv a b

let rem (a b:P.int)
  : Pure P.int (requires b <> 0)
               (ensures fun r -> r == trem a b /\ (a >= 0 /\ b > 0 ==> 0 <= r /\ r < b))
  = let q = tdiv a b in
    if a >= 0 && b > 0 then M.euclidean_division_definition a b
    else if a >= 0 then M.euclidean_division_definition a (- b)
    else if b > 0 then M.euclidean_division_definition (- a) b
    else M.euclidean_division_definition (- a) (- b);
    P.int_range ();
    a - b * q

(* [lor] and [lxor] on the 63-bit patterns: [lor] is negative exactly
   where an operand is, as the one test of a frame reads it. *)
let sign_pattern (a:P.int) : Lemma ((a < 0) <==> P.pattern a >= pow2 62)
  = P.int_range (); M.pow2_double_sum 62;
    if a >= 0 then (M.pow2_lt_compat 63 62; M.small_mod a (pow2 63))
    else M.lemma_mod_plus a 1 (pow2 63)

(* [-] wraps, its value exact where it fits. *)
let wrap_exact (x:P.int) : Lemma (P.of_pattern (x % pow2 63) == x)
  = P.int_range (); M.pow2_double_sum 62; M.pow2_lt_compat 63 62;
    if x >= 0 then M.small_mod x (pow2 63)
    else (M.lemma_mod_plus x 1 (pow2 63); M.small_mod (x + pow2 63) (pow2 63))

[@@"opaque_to_smt"]
let sub (a b:P.int) : r:P.int{P.fits (a - b) ==> r == a - b} =
  M.pow2_double_sum 62;
  let r = P.of_pattern ((a - b) % pow2 63) in
  if P.fits (a - b) then wrap_exact (a - b);
  r

(* [+] wraps, its value exact where it fits. *)
[@@"opaque_to_smt"]
let add (a b:P.int) : r:P.int{P.fits (a + b) ==> r == a + b} =
  M.pow2_double_sum 62;
  let r = P.of_pattern ((a + b) % pow2 63) in
  if P.fits (a + b) then wrap_exact (a + b);
  r

[@@"opaque_to_smt"]
let lor (a b:P.int) : r:P.int{r < 0 <==> (a < 0 \/ b < 0)} =
  let pa = P.pattern a in
  let pb = P.pattern b in
  let r = U.logor #63 pa pb in
  sign_pattern a; sign_pattern b;
  U.lemma_msb_pow2 #63 pa;
  U.lemma_msb_pow2 #63 pb;
  U.lemma_msb_pow2 #63 r;
  U.logor_definition #63 pa pb 0;
  P.of_pattern r
(* [lor] is 0 only of two zeros: the test a writer makes that no value it
   takes has a bit its mask clears. *)
let lor_zero (a b:P.int)
  : Lemma (requires lor a b == 0) (ensures a == 0 /\ b == 0) [SMTPat (lor a b)]
  = reveal_opaque (`%lor) (lor a b);
    let pa = P.pattern a in
    let pb = P.pattern b in
    U.logor_ge #63 pa pb;
    P.int_range (); M.pow2_double_sum 62; M.pow2_lt_compat 63 62;
    if a >= 0 then M.small_mod a (pow2 63)
    else M.lemma_mod_plus a 1 (pow2 63);
    if b >= 0 then M.small_mod b (pow2 63)
    else M.lemma_mod_plus b 1 (pow2 63)

(* Two values of a word assembled with [lor], one shifted past the bits
   of the other: their sum, as a walk assembles an integer of a computed
   width from its loads. *)
let lor_lsl (a c:P.int) (k:pos{k < 62})
  : Lemma (requires 0 <= a /\ a < pow2 k /\ 0 <= c /\ P.fits (c * pow2 k))
          (ensures lor a (P.lsl c k) == a + c * pow2 k /\
                   lor (P.lsl c k) a == a + c * pow2 k)
          [SMTPatOr [[SMTPat (lor a (P.lsl c k))]; [SMTPat (lor (P.lsl c k) a)]]]
  = reveal_opaque (`%lor) (lor a (P.lsl c k));
    reveal_opaque (`%lor) (lor (P.lsl c k) a);
    let b = c * pow2 k in
    P.int_range (); M.pow2_lt_compat 63 62; M.pow2_lt_compat 62 k;
    M.small_mod a (pow2 63);
    M.small_mod b (pow2 63);
    M.cancel_mul_mod c (pow2 k);
    U.logor_disjoint #63 b a k;
    U.logor_commutative #63 b a;
    M.small_mod (a + b) (pow2 63)

(* The same, of a value whose low bytes are clear and one that fits in
   them: the last load of a big-endian integer of a computed width, or'ed
   into those before it. *)
let lor_disjoint (a b:P.int) (k:pos{k < 62})
  : Lemma (requires 0 <= a /\ 0 <= b /\ b < pow2 k /\ a % pow2 k == 0)
          (ensures lor a b == a + b)
  = reveal_opaque (`%lor) (lor a b);
    P.int_range (); M.pow2_lt_compat 63 62; M.pow2_lt_compat 62 k;
    M.small_mod a (pow2 63);
    M.small_mod b (pow2 63);
    U.logor_disjoint #63 a b k;
    M.small_mod (a + b) (pow2 63)

let lor_bytes (a b:P.int)
  : Lemma ((0 <= a /\ 0 <= b /\ b < 256 /\ a % 256 == 0 ==> lor a b == a + b) /\
           (0 <= a /\ 0 <= b /\ b < 65536 /\ a % 65536 == 0 ==> lor a b == a + b) /\
           (0 <= a /\ 0 <= b /\ b < 4294967296 /\ a % 4294967296 == 0 ==> lor a b == a + b))
          [SMTPat (lor a b)]
  = assert_norm (pow2 8 == 256 /\ pow2 16 == 65536 /\ pow2 32 == 4294967296);
    if 0 <= a && 0 <= b && b < 256 && a % 256 = 0 then lor_disjoint a b 8;
    if 0 <= a && 0 <= b && b < 65536 && a % 65536 = 0 then lor_disjoint a b 16;
    if 0 <= a && 0 <= b && b < 4294967296 && a % 4294967296 = 0 then lor_disjoint a b 32

(* The pattern of an int is the pattern it was made of. *)
let pattern_of_pattern (r:nat{r < pow2 63})
  : Lemma (P.pattern (P.of_pattern r) == r)
  = P.int_range (); M.pow2_double_sum 62;
    if r >= pow2 62 then M.lemma_mod_plus r (-1) (pow2 63)
    else M.small_mod r (pow2 63)

(* A mask that keeps nothing of an [lor] keeps nothing of either operand:
   the test a writer makes that none of the values of a word's fields has
   a bit their mask clears, those of one width or'ed together. *)
let land_lor_zero (a b m:P.int)
  : Lemma (requires P.land (lor a b) m == 0)
          (ensures P.land a m == 0 /\ P.land b m == 0)
          [SMTPat (P.land (lor a b) m)]
  = reveal_opaque (`%lor) (lor a b);
    let pa = P.pattern a in
    let pb = P.pattern b in
    let pm = P.pattern m in
    let r = U.logor #63 pa pb in
    pattern_of_pattern r;
    P.land_def (lor a b) m;
    P.land_def a m;
    P.land_def b m;
    pattern_of_pattern (U.logand #63 r pm);
    P.int_range (); M.pow2_double_sum 62; M.pow2_lt_compat 63 62;
    M.small_mod 0 (pow2 63);
    assert (U.logand #63 r pm == U.zero 63);
    let bit (i:nat{i < 63})
      : Lemma (U.nth (U.logand #63 pa pm) i = U.nth (U.zero 63) i /\
               U.nth (U.logand #63 pb pm) i = U.nth (U.zero 63) i)
      = U.logand_definition #63 pa pm i;
        U.logand_definition #63 pb pm i;
        U.logand_definition #63 r pm i;
        U.logor_definition #63 pa pb i;
        U.zero_nth_lemma #63 i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #63 (U.logand #63 pa pm) (U.zero 63);
    U.nth_lemma #63 (U.logand #63 pb pm) (U.zero 63)

[@@"opaque_to_smt"]
let lxor (a b:P.int) : P.int = P.of_pattern (U.logxor #63 (P.pattern a) (P.pattern b))

(* [asr] rounds toward minus infinity, as F*'s [/] by a positive number
   does. *)
let asr (a:P.int) (k:nat{k < 63}) : r:P.int{r == a / pow2 k /\ (a >= 0 ==> 0 <= r /\ r <= a)} =
  let p = pow2 k in
  M.pow2_le_compat k 0;
  M.lemma_div_mod a p;
  if a >= 0 then M.lemma_div_le a a p
  else begin
    M.lemma_div_le (- a) (- a) p;
    assert (a / p >= a)
  end;
  a / p

(* [Int.min] and [Int.max]. *)
let min (a b:P.int) : P.int = if a <= b then a else b
let max (a b:P.int) : P.int = if a >= b then a else b

(* The comparisons of two ints as unsigned, which OCaml writes with
   [min_int] added to each side: their 63-bit patterns compared. *)
let ult (a b:P.int) : bool = P.pattern a < P.pattern b
let ule (a b:P.int) : bool = P.pattern a <= P.pattern b
let ugt (a b:P.int) : bool = P.pattern a > P.pattern b
let uge (a b:P.int) : bool = P.pattern a >= P.pattern b

(* {1 int32} A 32-bit pattern, as WireGen.OCaml holds it. *)

let pow2_32 () : Lemma (pow2 31 == 2147483648 /\ pow2 32 == 4294967296)
  = assert_norm (pow2 31 == 2147483648 /\ pow2 32 == 4294967296)

let signed32 (x:P.int32) : Prims.int =
  pow2_32 (); if x >= 2147483648 then x - 4294967296 else x

let int32_wrap (x:Prims.int) : P.int32 = pow2_32 (); x % 4294967296

(* [Int32.of_int] and [Int64.to_int32] keep the low 32 bits. *)
let int32_of_int (x:P.int) : P.int32 = int32_wrap x
let int32_of_int64 (x:P.int64) : P.int32 = int32_wrap x

let int32_add (a b:P.int32) : P.int32 = int32_wrap (a + b)
let int32_sub (a b:P.int32) : P.int32 = int32_wrap (a - b)
[@@"opaque_to_smt"]
let int32_mul (a b:P.int32) : P.int32 = int32_wrap (a * b)
[@@"opaque_to_smt"]
let int32_logand (a b:P.int32) : P.int32 = pow2_32 (); U.logand #32 a b
[@@"opaque_to_smt"]
let int32_logor (a b:P.int32) : P.int32 = pow2_32 (); U.logor #32 a b
[@@"opaque_to_smt"]
let int32_logxor (a b:P.int32) : P.int32 = pow2_32 (); U.logxor #32 a b
[@@"opaque_to_smt"]
let int32_shift_left (a:P.int32) (k:nat{k < 32}) : P.int32 = int32_wrap (a * pow2 k)
[@@"opaque_to_smt"]
let int32_shift_right_logical (a:P.int32) (k:nat{k < 32}) : P.int32 =
  pow2_32 (); M.pow2_le_compat k 0; M.lemma_div_le a 4294967295 (pow2 k); a / pow2 k
[@@"opaque_to_smt"]
let int32_shift_right (a:P.int32) (k:nat{k < 32}) : P.int32 = int32_wrap (signed32 a / pow2 k)
let int32_div (a b:P.int32) : Pure P.int32 (requires b <> 0) (ensures fun _ -> True) =
  int32_wrap (tdiv (signed32 a) (signed32 b))
let int32_rem (a b:P.int32) : Pure P.int32 (requires b <> 0) (ensures fun _ -> True) =
  int32_wrap (trem (signed32 a) (signed32 b))
let int32_min (a b:P.int32) : P.int32 = if signed32 a <= signed32 b then a else b
let int32_max (a b:P.int32) : P.int32 = if signed32 a >= signed32 b then a else b

let int32_lt (a b:P.int32) : bool = signed32 a < signed32 b
let int32_le (a b:P.int32) : bool = signed32 a <= signed32 b
let int32_gt (a b:P.int32) : bool = signed32 a > signed32 b
let int32_ge (a b:P.int32) : bool = signed32 a >= signed32 b
let int32_eq (a b:P.int32) : bool = a = b
let int32_ne (a b:P.int32) : bool = a <> b
let int32_ult (a b:P.int32) : bool = a < b
let int32_ule (a b:P.int32) : bool = a <= b
let int32_ugt (a b:P.int32) : bool = a > b
let int32_uge (a b:P.int32) : bool = a >= b

(* {1 int64} The [Int64] operations the scanner does not use, on 64-bit
   patterns. *)

let int64_wrap (x:Prims.int) : P.int64 = P.pow2_64 (); x % 18446744073709551616

[@@"opaque_to_smt"]
let int64_logxor (a b:P.int64) : P.int64 = U.logxor #64 a b
[@@"opaque_to_smt"]
let int64_shift_right (a:P.int64) (k:nat{k < 64}) : P.int64 = int64_wrap (P.signed64 a / pow2 k)

(* The high half of a sign-extended 32-bit word, shifted down
   arithmetically and masked to 16 bits, is the high half of the word: the
   mask clears what the shift brings down from the sign. The OxCaml walk
   reads a 16-bit field so from a signed 32-bit load. *)
let int64_shift_right_int32_high (x:P.int32)
  : Lemma (P.int64_logand (int64_shift_right (P.int64_of_int32 x) 16) 65535 == x / 65536)
          [SMTPat (P.int64_logand (int64_shift_right (P.int64_of_int32 x) 16) 65535)]
  = let w = P.int64_of_int32 x in
    reveal_opaque (`%int64_shift_right) (int64_shift_right w 16);
    P.pow2_64 ();
    assert_norm (pow2 16 == 65536 /\ pow2 32 == 4294967296);
    P.int64_mask (int64_shift_right w 16) 16;
    M.small_mod (x / 65536) 65536;
    if x >= 2147483648 then begin
      M.lemma_div_plus x (-65536) 65536;
      M.lemma_mod_plus (x / 65536 - 65536) 1 18446744073709551616;
      M.small_mod (x / 65536 - 65536 + 18446744073709551616) 18446744073709551616;
      M.lemma_mod_plus (x / 65536) 281474976710655 65536
    end
    else M.small_mod (x / 65536) 18446744073709551616

let int64_div (a b:P.int64) : Pure P.int64 (requires b <> 0) (ensures fun _ -> True) =
  P.pow2_64 (); int64_wrap (tdiv (P.signed64 a) (P.signed64 b))
let int64_rem (a b:P.int64) : Pure P.int64 (requires b <> 0) (ensures fun _ -> True) =
  P.pow2_64 (); int64_wrap (trem (P.signed64 a) (P.signed64 b))
let int64_min (a b:P.int64) : P.int64 = if P.int64_le a b then a else b
let int64_max (a b:P.int64) : P.int64 = if P.int64_ge a b then a else b
let int64_ult (a b:P.int64) : bool = a < b
let int64_ule (a b:P.int64) : bool = a <= b
let int64_uge (a b:P.int64) : bool = a >= b

(* {2 Integers of a computed width} as the OxCaml walk assembles one from
   its loads: shifts that lose nothing, and the [logor] of values whose
   bits do not meet, their sum. *)

let shift_left_small (w:P.int64) (k:nat{k < 64})
  : Lemma (requires w * pow2 k < pow2 64) (ensures P.shift_left w k == w * pow2 k)
          [SMTPat (P.shift_left w k)]
  = P.shift_left_def w k;
    M.small_mod (w * pow2 k) (pow2 64)

(* Two [int64] values assembled with [Int64.logor], one shifted past the
   bits of the other: their sum, as the OxCaml walk assembles an integer of
   a computed width from its loads. *)
let int64_logor_shift (a c:P.int64) (k:pos{k < 64})
  : Lemma (requires a < pow2 k /\ c * pow2 k < pow2 64)
          (ensures P.int64_logor a (P.shift_left c k) == a + c * pow2 k /\
                   P.int64_logor (P.shift_left c k) a == a + c * pow2 k)
          [SMTPatOr [[SMTPat (P.int64_logor a (P.shift_left c k))];
                     [SMTPat (P.int64_logor (P.shift_left c k) a)]]]
  = P.int64_logor_def a (P.shift_left c k);
    P.int64_logor_def (P.shift_left c k) a;
    P.shift_left_def c k;
    M.small_mod (c * pow2 k) (pow2 64);
    M.cancel_mul_mod c (pow2 k);
    U.logor_disjoint #64 (c * pow2 k) a k;
    U.logor_commutative #64 (c * pow2 k) a

(* The same, of a value whose low bytes are clear and one that fits in
   them: the last load of a big-endian integer of a computed width, or'ed
   into those before it. *)
let int64_logor_bytes (a b:P.int64)
  : Lemma ((b < 256 /\ a % 256 == 0 ==> P.int64_logor a b == a + b) /\
           (b < 65536 /\ a % 65536 == 0 ==> P.int64_logor a b == a + b) /\
           (b < 4294967296 /\ a % 4294967296 == 0 ==> P.int64_logor a b == a + b))
          [SMTPat (P.int64_logor a b)]
  = P.int64_logor_def a b;
    assert_norm (pow2 8 == 256 /\ pow2 16 == 65536 /\ pow2 32 == 4294967296);
    if b < 256 && a % 256 = 0 then U.logor_disjoint #64 a b 8;
    if b < 65536 && a % 65536 = 0 then U.logor_disjoint #64 a b 16;
    if b < 4294967296 && a % 4294967296 = 0 then U.logor_disjoint #64 a b 32

(* {1 Loads} Wire_runtime.Unchecked's little-endian loads at an [int]
   position, its 64-bit one at an [int64_u] position, and the sign of a
   field of [n] bits, which OCaml takes with [lsl] then [asr] by
   [Sys.int_size - n]. *)

[@@"opaque_to_smt"]
let u16le (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) : r:P.int{0 <= r /\ r <= 0xffff} =
  assert_norm (pow2 16 == 0x10000); M.pow2_lt_compat 62 16; le b o 2
[@@"opaque_to_smt"]
let i32le (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b}) : P.int32 = le b o 4
[@@"opaque_to_smt"]
let i64le (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b}) : P.int64 = le b o 8
[@@"opaque_to_smt"]
let i64le_at (b:P.buf) (o:P.int64{o + 8 <= P.length b}) : P.int64 = le b o 8

let sign_extend (x:P.int) (n:nat{n == 8 \/ n == 16})
  : r:P.int{- pow2 (n - 1) <= r /\ r < pow2 (n - 1)} =
  assert_norm (pow2 7 == 128 /\ pow2 8 == 256 /\ pow2 15 == 32768 /\ pow2 16 == 65536);
  let p = x % pow2 n in
  if p >= pow2 (n - 1) then p - pow2 n else p

(* A signed load is the two's complement value of its bytes, as the
   reading of a signed field states it. *)
let sign_extend_signed (x:P.int) (n:nat{n == 8 \/ n == 16})
  : Lemma (sign_extend x n == P.signed x n) [SMTPat (sign_extend x n)]
  = ()

(* The two's complement value at the widths of a field, its moduli
   written out, as a writer's read-back is checked without unfolding
   [pow2]. *)
let signed_lit (x:Prims.int) (w:pos{w == 8 \/ w == 16 \/ w == 32})
  : Lemma (P.signed x w ==
           (if w = 8 then (if x % 256 >= 128 then x % 256 - 256 else x % 256)
            else if w = 16 then (if x % 65536 >= 32768 then x % 65536 - 65536 else x % 65536)
            else (if x % 4294967296 >= 2147483648 then x % 4294967296 - 4294967296
                  else x % 4294967296)))
          [SMTPat (P.signed x w)]
  = assert_norm (pow2 7 == 128 /\ pow2 8 == 256 /\ pow2 15 == 32768 /\ pow2 16 == 65536 /\
                 pow2 31 == 2147483648 /\ pow2 32 == 4294967296)

(* A negative value masked to the bits of its field, as a writer of a
   signed field stores it: the low bits of its two's complement. *)
let land_signed (a:P.int) (m:Prims.int)
  : Lemma (requires a < 0 /\ (m == 255 \/ m == 65535 \/ m == 4294967295))
          (ensures P.land a m == a % (m + 1))
          [SMTPat (P.land a m)]
  = assert_norm (pow2 8 == 256 /\ pow2 16 == 65536 /\ pow2 32 == 4294967296);
    if m = 255 then P.land_low a 8
    else if m = 65535 then P.land_low a 16
    else P.land_low a 32

let int32_to_int_signed (x:P.int32)
  : Lemma (P.int32_to_int x == P.signed x 32) [SMTPat (P.signed x 32)]
  = P.int32_to_int_def x;
    assert_norm (pow2 31 == 2147483648 /\ pow2 32 == 4294967296);
    M.small_mod x (pow2 32)

let u16le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b})
  : Lemma (u16le b o == le b o 2) [SMTPat (u16le b o)]
  = reveal_opaque (`%u16le) (u16le b o)
let i32le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b})
  : Lemma (i32le b o == le b o 4) [SMTPat (i32le b o)]
  = reveal_opaque (`%i32le) (i32le b o)
let i64le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b})
  : Lemma (i64le b o == le b o 8) [SMTPat (i64le b o)]
  = reveal_opaque (`%i64le) (i64le b o)
let i64le_at_eq (b:P.buf) (o:P.int64{o + 8 <= P.length b})
  : Lemma (i64le_at b o == le b o 8) [SMTPat (i64le_at b o)]
  = reveal_opaque (`%i64le_at) (i64le_at b o)

(* {1 Stores} The [n] bytes of [v] at [o], big-endian or little-endian, as
   LowParse's [n_to_be] and [n_to_le] lay them out, the other bytes kept. *)

let byte_mod (v:nat) : U8.t = assert_norm (pow2 8 == 256); U8.uint_to_t (v % 256)

let rec set_be (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)})
  : Tot (r:bytes{Seq.length r == Seq.length s}) (decreases n)
  = if n = 0 then s
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      set_be (Seq.upd s (o + n - 1) (byte_mod v)) o (n - 1) (v / 256)
    end

let rec set_le (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)})
  : Tot (r:bytes{Seq.length r == Seq.length s}) (decreases n)
  = if n = 0 then s
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      set_le (Seq.upd s o (byte_mod v)) (o + 1) (n - 1) (v / 256)
    end

(* A store keeps every byte outside the ones it writes. *)
let rec set_be_frame (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (i:nat)
  : Lemma (requires i < Seq.length s /\ (i < o \/ o + n <= i))
          (ensures Seq.index (set_be s o n v) i == Seq.index s i)
          (decreases n)
  = if n = 0 then ()
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      set_be_frame (Seq.upd s (o + n - 1) (byte_mod v)) o (n - 1) (v / 256) i
    end

let rec set_le_frame (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (i:nat)
  : Lemma (requires i < Seq.length s /\ (i < o \/ o + n <= i))
          (ensures Seq.index (set_le s o n v) i == Seq.index s i)
          (decreases n)
  = if n = 0 then ()
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      set_le_frame (Seq.upd s o (byte_mod v)) (o + 1) (n - 1) (v / 256) i
    end

(* The same, of the bytes as Plan.Word reads them. *)
let set_be_byte (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (i:nat)
  : Lemma ((i < o \/ o + n <= i) ==> byte (set_be s o n v) i == byte s i)
  = if i < Seq.length s && (i < o || o + n <= i) then set_be_frame s o n v i

let set_le_byte (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (i:nat)
  : Lemma ((i < o \/ o + n <= i) ==> byte (set_le s o n v) i == byte s i)
  = if i < Seq.length s && (i < o || o + n <= i) then set_le_frame s o n v i

(* A big-endian or little-endian read depends on its bytes alone. *)
let rec be_same (s1 s2:bytes) (k m:nat)
  : Lemma (requires (forall (i:nat). k <= i /\ i < k + m ==> byte s1 i == byte s2 i))
          (ensures be s1 k m == be s2 k m) (decreases m)
  = if m = 0 then () else be_same s1 s2 k (m - 1)

let rec le_same (s1 s2:bytes) (k m:nat)
  : Lemma (requires (forall (i:nat). k <= i /\ i < k + m ==> byte s1 i == byte s2 i))
          (ensures le s1 k m == le s2 k m) (decreases m)
  = if m = 0 then () else le_same s1 s2 (k + 1) (m - 1)

(* What a store writes reads back. *)
let rec be_set_be (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)})
  : Lemma (ensures be (set_be s o n v) o n == v) (decreases n)
  = if n = 0 then assert_norm (pow2 0 == 1)
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      let s' = Seq.upd s (o + n - 1) (byte_mod v) in
      be_set_be s' o (n - 1) (v / 256);
      set_be_frame s' o (n - 1) (v / 256) (o + n - 1);
      M.euclidean_division_definition v 256
    end

let rec le_set_le (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)})
  : Lemma (ensures le (set_le s o n v) o n == v) (decreases n)
  = if n = 0 then assert_norm (pow2 0 == 1)
    else begin
      assert_norm (pow2 8 == 256);
      M.lemma_div_lt_nat v (8 * n) 8;
      let s' = Seq.upd s o (byte_mod v) in
      le_set_le s' (o + 1) (n - 1) (v / 256);
      set_le_frame s' (o + 1) (n - 1) (v / 256) o;
      M.euclidean_division_definition v 256
    end

(* As rewrite rules: a read of the bytes a store wrote is its value, a read
   of bytes it did not write is the read before it. *)
let be_set_be_same (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k == o /\ m == n) (ensures be (set_be s o n v) k m == v)
          [SMTPat (be (set_be s o n v) k m)]
  = be_set_be s o n v

let be_set_be_apart (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k + m <= o \/ o + n <= k)
          (ensures be (set_be s o n v) k m == be s k m)
          [SMTPat (be (set_be s o n v) k m)]
  = FStar.Classical.forall_intro (set_be_byte s o n v);
    be_same (set_be s o n v) s k m

let le_set_le_same (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k == o /\ m == n) (ensures le (set_le s o n v) k m == v)
          [SMTPat (le (set_le s o n v) k m)]
  = le_set_le s o n v

let le_set_le_apart (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k + m <= o \/ o + n <= k)
          (ensures le (set_le s o n v) k m == le s k m)
          [SMTPat (le (set_le s o n v) k m)]
  = FStar.Classical.forall_intro (set_le_byte s o n v);
    le_same (set_le s o n v) s k m

let be_set_le_apart (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k + m <= o \/ o + n <= k)
          (ensures be (set_le s o n v) k m == be s k m)
          [SMTPat (be (set_le s o n v) k m)]
  = FStar.Classical.forall_intro (set_le_byte s o n v);
    be_same (set_le s o n v) s k m

let le_set_be_apart (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires k + m <= o \/ o + n <= k)
          (ensures le (set_be s o n v) k m == le s k m)
          [SMTPat (le (set_be s o n v) k m)]
  = FStar.Classical.forall_intro (set_be_byte s o n v);
    le_same (set_be s o n v) s k m

(* A read of some of the bytes one store wrote, as a writer stores two
   adjacent fields as one word: those bits of its value. *)
let be_set_be_part (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (k m:nat)
  : Lemma (requires o <= k /\ k + m <= o + n /\ (o < k \/ k + m < o + n))
          (ensures be (set_be s o n v) k m == (v / pow2 (8 * (o + n - k - m))) % pow2 (8 * m))
          [SMTPat (be (set_be s o n v) k m)]
  = let s' = set_be s o n v in
    let h = k - o in
    let r = o + n - k - m in
    be_set_be s o n v;
    Plan.Word.be_split (byte s') o (h + m) r;
    Plan.Word.be_split (byte s') o h m;
    let a = be s' o h in
    let b = be s' k m in
    let c = be s' (k + m) r in
    let q = a * pow2 (8 * m) + b in
    assert (v == q * pow2 (8 * r) + c);
    M.lemma_div_plus c q (pow2 (8 * r));
    M.small_div c (pow2 (8 * r));
    assert (v / pow2 (8 * r) == q);
    M.lemma_mod_plus b a (pow2 (8 * m));
    M.small_mod b (pow2 (8 * m));
    assert (q % pow2 (8 * m) == b)

(* A read of [k] bytes whose last [n] a store wrote, as a writer of an
   integer of a computed width stores it in parts: the bytes before, then
   the value. *)
let be_set_be_tail (s:bytes) (p:nat) (n:nat{p + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (o k:nat)
  : Lemma (requires o < p /\ p + n == o + k)
          (ensures be (set_be s p n v) o k == be s o (k - n) * pow2 (8 * n) + v)
          [SMTPat (be (set_be s p n v) o k)]
  = Plan.Word.be_split (byte (set_be s p n v)) o (k - n) n;
    be_set_be_apart s p n v o (k - n);
    be_set_be s p n v

let le_set_le_tail (s:bytes) (p:nat) (n:nat{p + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (o k:nat)
  : Lemma (requires o < p /\ p + n == o + k)
          (ensures le (set_le s p n v) o k == le s o (k - n) + pow2 (8 * (k - n)) * v)
          [SMTPat (le (set_le s p n v) o k)]
  = Plan.Word.le_split (byte (set_le s p n v)) o (k - n) n;
    le_set_le_apart s p n v o (k - n);
    le_set_le s p n v

(* A byte reads the same in either order. *)
#push-options "--fuel 2"
let le_be_one (s:bytes) (o:nat) : Lemma (le s o 1 == be s o 1) = ()
#pop-options

let le_set_be_tail (s:bytes) (p:nat{p + 1 <= Seq.length s}) (v:nat{v < pow2 8}) (o k:nat)
  : Lemma (requires o < p /\ p + 1 == o + k)
          (ensures le (set_be s p 1 v) o k == le s o (k - 1) + pow2 (8 * (k - 1)) * v)
          [SMTPat (le (set_be s p 1 v) o k)]
  = let s' = set_be s p 1 v in
    Plan.Word.le_split (byte s') o (k - 1) 1;
    FStar.Classical.forall_intro (set_be_byte s p 1 v);
    le_same s' s o (k - 1);
    be_set_be s p 1 v;
    le_be_one s' p

(* The stores of Wire_runtime.Unchecked: [set_u8] and [set_u16*] write the
   low 8 and 16 bits of an int, [set_i32*] an int32, [set_i64*] an
   int64. *)

[@@"opaque_to_smt"]
let set_u8 (b:P.buf) (o:P.int{0 <= o /\ o + 1 <= P.length b}) (v:P.int)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 8 == 256); set_be b o 1 (v % 256)
[@@"opaque_to_smt"]
let set_u16be (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) (v:P.int)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 16 == 65536); set_be b o 2 (v % 65536)
[@@"opaque_to_smt"]
let set_u16le (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) (v:P.int)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 16 == 65536); set_le b o 2 (v % 65536)
[@@"opaque_to_smt"]
let set_i32be (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b}) (v:P.int32)
  : r:P.buf{P.length r == P.length b} = set_be b o 4 v
[@@"opaque_to_smt"]
let set_i32le (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b}) (v:P.int32)
  : r:P.buf{P.length r == P.length b} = set_le b o 4 v
[@@"opaque_to_smt"]
let set_i64be (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} = set_be b o 8 v
[@@"opaque_to_smt"]
let set_i64le (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} = set_le b o 8 v

let set_u8_eq (b:P.buf) (o:P.int{0 <= o /\ o + 1 <= P.length b}) (v:P.int)
  : Lemma (set_u8 b o v == set_be b o 1 (v % 256)) [SMTPat (set_u8 b o v)]
  = reveal_opaque (`%set_u8) (set_u8 b o v)
let set_u16be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) (v:P.int)
  : Lemma (set_u16be b o v == set_be b o 2 (v % 65536)) [SMTPat (set_u16be b o v)]
  = reveal_opaque (`%set_u16be) (set_u16be b o v)
let set_u16le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) (v:P.int)
  : Lemma (set_u16le b o v == set_le b o 2 (v % 65536)) [SMTPat (set_u16le b o v)]
  = reveal_opaque (`%set_u16le) (set_u16le b o v)
let set_i32be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b}) (v:P.int32)
  : Lemma (set_i32be b o v == set_be b o 4 v) [SMTPat (set_i32be b o v)]
  = reveal_opaque (`%set_i32be) (set_i32be b o v)
let set_i32le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b}) (v:P.int32)
  : Lemma (set_i32le b o v == set_le b o 4 v) [SMTPat (set_i32le b o v)]
  = reveal_opaque (`%set_i32le) (set_i32le b o v)
let set_i64be_eq (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b}) (v:P.int64)
  : Lemma (set_i64be b o v == set_be b o 8 v) [SMTPat (set_i64be b o v)]
  = reveal_opaque (`%set_i64be) (set_i64be b o v)
let set_i64le_eq (b:P.buf) (o:P.int{0 <= o /\ o + 8 <= P.length b}) (v:P.int64)
  : Lemma (set_i64le b o v == set_le b o 8 v) [SMTPat (set_i64le b o v)]
  = reveal_opaque (`%set_i64le) (set_i64le b o v)

(* The stores of Target.Local at an [int64_u] position, on OxCaml:
   [set_u32*_at] writes the low 32 bits of an [int64_u]. *)

[@@"opaque_to_smt"]
let set_u16be_at (b:P.buf) (o:P.int64{o + 2 <= P.length b}) (v:P.int)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 16 == 65536); set_be b o 2 (v % 65536)
[@@"opaque_to_smt"]
let set_u16le_at (b:P.buf) (o:P.int64{o + 2 <= P.length b}) (v:P.int)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 16 == 65536); set_le b o 2 (v % 65536)
[@@"opaque_to_smt"]
let set_i32be_at (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int32)
  : r:P.buf{P.length r == P.length b} = set_be b o 4 v
[@@"opaque_to_smt"]
let set_i32le_at (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int32)
  : r:P.buf{P.length r == P.length b} = set_le b o 4 v
[@@"opaque_to_smt"]
let set_u32be_at (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 32 == 4294967296); set_be b o 4 (v % 4294967296)
[@@"opaque_to_smt"]
let set_u32le_at (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} =
  assert_norm (pow2 32 == 4294967296); set_le b o 4 (v % 4294967296)
[@@"opaque_to_smt"]
let set_i64be_at (b:P.buf) (o:P.int64{o + 8 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} = set_be b o 8 v
[@@"opaque_to_smt"]
let set_i64le_at (b:P.buf) (o:P.int64{o + 8 <= P.length b}) (v:P.int64)
  : r:P.buf{P.length r == P.length b} = set_le b o 8 v

let set_u16be_at_eq (b:P.buf) (o:P.int64{o + 2 <= P.length b}) (v:P.int)
  : Lemma (set_u16be_at b o v == set_be b o 2 (v % 65536)) [SMTPat (set_u16be_at b o v)]
  = reveal_opaque (`%set_u16be_at) (set_u16be_at b o v)
let set_u16le_at_eq (b:P.buf) (o:P.int64{o + 2 <= P.length b}) (v:P.int)
  : Lemma (set_u16le_at b o v == set_le b o 2 (v % 65536)) [SMTPat (set_u16le_at b o v)]
  = reveal_opaque (`%set_u16le_at) (set_u16le_at b o v)
let set_i32be_at_eq (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int32)
  : Lemma (set_i32be_at b o v == set_be b o 4 v) [SMTPat (set_i32be_at b o v)]
  = reveal_opaque (`%set_i32be_at) (set_i32be_at b o v)
let set_i32le_at_eq (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int32)
  : Lemma (set_i32le_at b o v == set_le b o 4 v) [SMTPat (set_i32le_at b o v)]
  = reveal_opaque (`%set_i32le_at) (set_i32le_at b o v)
let set_u32be_at_eq (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int64)
  : Lemma (set_u32be_at b o v == set_be b o 4 (v % 4294967296)) [SMTPat (set_u32be_at b o v)]
  = reveal_opaque (`%set_u32be_at) (set_u32be_at b o v)
let set_u32le_at_eq (b:P.buf) (o:P.int64{o + 4 <= P.length b}) (v:P.int64)
  : Lemma (set_u32le_at b o v == set_le b o 4 (v % 4294967296)) [SMTPat (set_u32le_at b o v)]
  = reveal_opaque (`%set_u32le_at) (set_u32le_at b o v)
let set_i64be_at_eq (b:P.buf) (o:P.int64{o + 8 <= P.length b}) (v:P.int64)
  : Lemma (set_i64be_at b o v == set_be b o 8 v) [SMTPat (set_i64be_at b o v)]
  = reveal_opaque (`%set_i64be_at) (set_i64be_at b o v)
let set_i64le_at_eq (b:P.buf) (o:P.int64{o + 8 <= P.length b}) (v:P.int64)
  : Lemma (set_i64le_at b o v == set_le b o 8 v) [SMTPat (set_i64le_at b o v)]
  = reveal_opaque (`%set_i64le_at) (set_i64le_at b o v)

(* {1 Errors} Wire_runtime.Error.t as a value, and a result. *)

type predicate = | Where | Field | Action | Per_byte

type kind =
  | Unexpected_eof : expected:P.int -> got:P.int -> kind
  | Trailing_bytes : P.int -> kind
  | Invalid_enum : value:P.int -> valid:list P.int -> kind
  | Invalid_tag : P.int64 -> kind
  | Missing_terminator : kind
  | Non_zero_padding : kind
  | Value_out_of_range : P.int64 -> kind
  | Zero_divisor : kind
  | Constraint_failed : predicate -> option P.int64 -> kind
  | Encoding_rule : string -> kind

type error = { at : P.int; field : list string; kind : kind }

type result (a b:Type) =
  | Ok : a -> result a b
  | Error : b -> result a b

let is_ok (#a #b:Type) (r:result a b) : bool = Ok? r
let ok_value (#a #b:Type) (r:result a b) : option a =
  match r with Ok x -> Some x | Error _ -> None

(* {2 Records a field holds} [Errors.is_eof], [Errors.within] and
   [Errors.framed]: what the walk that finds the error of a record does to
   the error found in a record one of its fields holds. *)

let is_eof (e:error) : bool = Unexpected_eof? e.kind

let within (name:string) (e:error) : error = { e with field = name :: e.field }

(* [Errors.window], on the bytes of [buf] from its start: the end of input
   at [off] for a window [buf] does not hold; otherwise the error [validate]
   answers on the bytes of the window alone, at its offset in [buf], and the
   bytes from [off] as trailing where [validate] accepts. *)
let window (validate:(b:P.buf -> o:P.int{o == 0} -> result unit error))
    (min_size:P.int) (buf:P.buf) (off len:P.int) : error =
  let length = P.length buf in
  if off < 0 || off > length then
    { at = off; field = []; kind = Unexpected_eof min_size 0 }
  else if len < 0 || len > length - off then
    { at = off; field = []; kind = Unexpected_eof min_size (length - off) }
  else
    match validate (Seq.slice buf off (off + len)) 0 with
    | Error e -> { e with at = add e.at off }
    | Ok _ -> { at = off; field = []; kind = Trailing_bytes (length - off) }

let framed (at expected got:P.int) (r:result P.int error) : result P.int error =
  match r with
  | Error e ->
      if got < expected && is_eof e then
        Error ({ at = at; field = [];
                 kind = Unexpected_eof expected (if got < 0 then 0 else got) })
      else r
  | _ -> r

(* {1 Powers of two} at the literal exponents a member writes, as Z3 reads
   them: [pow2 k] is the decimal of [2^k] for [k] up to 64, so that a bound
   such as [x * pow2 16 <= max_int] or [r < pow2 32] is linear. Last, so
   that no proof of this module or of WireGen.OCaml sees it: on an exponent
   that is not a literal the rule is a case split of 65 cases, which times
   out the proofs of the stores above. *)

let pow2_value (k:nat) : pos =
  match k with
  | 0 -> 1
  | 1 -> 2
  | 2 -> 4
  | 3 -> 8
  | 4 -> 16
  | 5 -> 32
  | 6 -> 64
  | 7 -> 128
  | 8 -> 256
  | 9 -> 512
  | 10 -> 1024
  | 11 -> 2048
  | 12 -> 4096
  | 13 -> 8192
  | 14 -> 16384
  | 15 -> 32768
  | 16 -> 65536
  | 17 -> 131072
  | 18 -> 262144
  | 19 -> 524288
  | 20 -> 1048576
  | 21 -> 2097152
  | 22 -> 4194304
  | 23 -> 8388608
  | 24 -> 16777216
  | 25 -> 33554432
  | 26 -> 67108864
  | 27 -> 134217728
  | 28 -> 268435456
  | 29 -> 536870912
  | 30 -> 1073741824
  | 31 -> 2147483648
  | 32 -> 4294967296
  | 33 -> 8589934592
  | 34 -> 17179869184
  | 35 -> 34359738368
  | 36 -> 68719476736
  | 37 -> 137438953472
  | 38 -> 274877906944
  | 39 -> 549755813888
  | 40 -> 1099511627776
  | 41 -> 2199023255552
  | 42 -> 4398046511104
  | 43 -> 8796093022208
  | 44 -> 17592186044416
  | 45 -> 35184372088832
  | 46 -> 70368744177664
  | 47 -> 140737488355328
  | 48 -> 281474976710656
  | 49 -> 562949953421312
  | 50 -> 1125899906842624
  | 51 -> 2251799813685248
  | 52 -> 4503599627370496
  | 53 -> 9007199254740992
  | 54 -> 18014398509481984
  | 55 -> 36028797018963968
  | 56 -> 72057594037927936
  | 57 -> 144115188075855872
  | 58 -> 288230376151711744
  | 59 -> 576460752303423488
  | 60 -> 1152921504606846976
  | 61 -> 2305843009213693952
  | 62 -> 4611686018427387904
  | 63 -> 9223372036854775808
  | 64 -> 18446744073709551616
  | _ -> pow2 k

let pow2_lit (k:nat) : Lemma (pow2 k == pow2_value k) [SMTPat (pow2 k)]
  = assert_norm (
    pow2 0 == 1 /\
    pow2 1 == 2 /\
    pow2 2 == 4 /\
    pow2 3 == 8 /\
    pow2 4 == 16 /\
    pow2 5 == 32 /\
    pow2 6 == 64 /\
    pow2 7 == 128 /\
    pow2 8 == 256 /\
    pow2 9 == 512 /\
    pow2 10 == 1024 /\
    pow2 11 == 2048 /\
    pow2 12 == 4096 /\
    pow2 13 == 8192 /\
    pow2 14 == 16384 /\
    pow2 15 == 32768 /\
    pow2 16 == 65536 /\
    pow2 17 == 131072 /\
    pow2 18 == 262144 /\
    pow2 19 == 524288 /\
    pow2 20 == 1048576 /\
    pow2 21 == 2097152 /\
    pow2 22 == 4194304 /\
    pow2 23 == 8388608 /\
    pow2 24 == 16777216 /\
    pow2 25 == 33554432 /\
    pow2 26 == 67108864 /\
    pow2 27 == 134217728 /\
    pow2 28 == 268435456 /\
    pow2 29 == 536870912 /\
    pow2 30 == 1073741824 /\
    pow2 31 == 2147483648 /\
    pow2 32 == 4294967296 /\
    pow2 33 == 8589934592 /\
    pow2 34 == 17179869184 /\
    pow2 35 == 34359738368 /\
    pow2 36 == 68719476736 /\
    pow2 37 == 137438953472 /\
    pow2 38 == 274877906944 /\
    pow2 39 == 549755813888 /\
    pow2 40 == 1099511627776 /\
    pow2 41 == 2199023255552 /\
    pow2 42 == 4398046511104 /\
    pow2 43 == 8796093022208 /\
    pow2 44 == 17592186044416 /\
    pow2 45 == 35184372088832 /\
    pow2 46 == 70368744177664 /\
    pow2 47 == 140737488355328 /\
    pow2 48 == 281474976710656 /\
    pow2 49 == 562949953421312 /\
    pow2 50 == 1125899906842624 /\
    pow2 51 == 2251799813685248 /\
    pow2 52 == 4503599627370496 /\
    pow2 53 == 9007199254740992 /\
    pow2 54 == 18014398509481984 /\
    pow2 55 == 36028797018963968 /\
    pow2 56 == 72057594037927936 /\
    pow2 57 == 144115188075855872 /\
    pow2 58 == 288230376151711744 /\
    pow2 59 == 576460752303423488 /\
    pow2 60 == 1152921504606846976 /\
    pow2 61 == 2305843009213693952 /\
    pow2 62 == 4611686018427387904 /\
    pow2 63 == 9223372036854775808 /\
    pow2 64 == 18446744073709551616)

(* {1 Fields of a word} A setter of a bitfield writes [lor (land word m) y]:
   the word with the field's bits cleared by the mask [m], or'ed with the
   value [y] shifted into place. A reading of the word takes [w] bits from
   bit [lo] up, which are [field] of what the setter wrote: the word's
   where [m] keeps every bit of them, [y]'s where [m] keeps none. *)

(* The [w] bits from bit [lo] up of an int, read in two's complement.
   Opaque: Z3 reads a field through the rules below alone, never as the
   division and modulo that define it, which a word of many fields turns
   into arithmetic it cannot bound. *)
[@@"opaque_to_smt"]
let field (v:Prims.int) (lo w:nat) : nat = (v % pow2 (lo + w)) / pow2 lo

let field_def (v:Prims.int) (lo w:nat)
  : Lemma (field v lo w == (v % pow2 (lo + w)) / pow2 lo)
  = reveal_opaque (`%field) (field v lo w)

let field_mod (v:Prims.int) (k:nat) (lo w:nat)
  : Lemma (requires lo + w <= k) (ensures field (v % pow2 k) lo w == field v lo w)
  = field_def (v % pow2 k) lo w; field_def v lo w;
    M.pow2_modulo_modulo_lemma_1 v (lo + w) k

let field_nonneg (x:P.int) (lo w:nat)
  : Lemma (requires x >= 0)
          (ensures field x lo w == P.bits x lo w /\
                   (x < pow2 lo ==> field x lo w == 0))
          [SMTPat (field x lo w); SMTPat (P.bits x lo w)]
  = field_def x lo w;
    M.pow2_modulo_division_lemma_1 x lo (lo + w);
    M.nat_over_pos_is_nat x (pow2 lo);
    let q : nat = x / pow2 lo in
    if q < pow2 w then M.small_mod q (pow2 w);
    if x < pow2 lo then M.small_division_lemma_1 x (pow2 lo)

let field_int32 (u:P.int32) (lo w:nat)
  : Lemma (requires lo + w <= 32)
          (ensures field (P.int32_to_int u) lo w == P.bits u lo w)
          [SMTPat (field (P.int32_to_int u) lo w)]
  = field_def (P.int32_to_int u) lo w; field_def u lo w;
    P.int32_to_int_def u;
    M.pow2_lt_compat 62 32;
    field_nonneg u lo w;
    let k = lo + w in
    if u >= pow2 31 then begin
      let p = pow2 (32 - k) in
      let q = pow2 k in
      M.pow2_plus (32 - k) k;
      assert (p * q == pow2 32);
      M.neg_mul_left p q;
      M.lemma_mod_plus u (- p) q;
      assert (P.int32_to_int u % q == u % q)
    end

let field_shift (x:Prims.int) (k:nat) (lo w:nat)
  : Lemma (requires 1 <= w)
          (ensures (lo >= k ==> field (x * pow2 k) lo w == field x (lo - k) w) /\
                   (lo + w <= k ==> field (x * pow2 k) lo w == 0))
          [SMTPat (field (x * pow2 k) lo w)]
  = field_def (x * pow2 k) lo w;
    if lo >= k then begin
      field_def x (lo - k) w;
      let j = lo - k in
      let r = x % pow2 (j + w) in
      M.pow2_multiplication_modulo_lemma_2 x (lo + w) k;
      assert ((x * pow2 k) % pow2 (lo + w) == r * pow2 k);
      M.pow2_multiplication_division_lemma_2 r lo k;
      assert ((r * pow2 k) / pow2 lo == r / pow2 j)
    end
    else if lo + w <= k then begin
      M.pow2_multiplication_modulo_lemma_1 x (lo + w) k;
      M.small_division_lemma_1 0 (pow2 lo)
    end

(* The field of a 63-bit pattern as the pattern's own operators take it. *)
let fmask (w:nat{1 <= w /\ w < 63}) : U.uint_t 63 =
  M.pow2_lt_compat 63 w; pow2 w - 1

let fld (p:U.uint_t 63) (lo:nat) (w:nat{1 <= w /\ w < 63}) : U.uint_t 63 =
  U.logand #63 (U.shift_right #63 p lo) (fmask w)

let fld_field (p:U.uint_t 63) (lo:nat) (w:nat{1 <= w /\ lo + w <= 62})
  : Lemma (fld p lo w == field p lo w /\ field p lo w < pow2 w)
  = field_def p lo w;
    M.pow2_modulo_division_lemma_1 p lo (lo + w);
    U.shift_right_value_lemma #63 p lo;
    U.logand_mask #63 (U.shift_right #63 p lo) w;
    M.lemma_mod_lt (p / pow2 lo) (pow2 w)

let fld_logand (p q:U.uint_t 63) (lo:nat) (w:nat{1 <= w /\ w < 63})
  : Lemma (fld (U.logand #63 p q) lo w == U.logand #63 (fld p lo w) (fld q lo w))
  = let a = U.shift_right #63 p lo in
    let b = U.shift_right #63 q lo in
    let k = fmask w in
    U.shift_right_logand_lemma #63 p q lo;
    let bit (i:nat{i < 63})
      : Lemma (U.nth (U.logand #63 (U.logand #63 a b) k) i =
               U.nth (U.logand #63 (U.logand #63 a k) (U.logand #63 b k)) i)
      = U.logand_definition #63 (U.logand #63 a b) k i;
        U.logand_definition #63 a b i;
        U.logand_definition #63 (U.logand #63 a k) (U.logand #63 b k) i;
        U.logand_definition #63 a k i;
        U.logand_definition #63 b k i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #63 (U.logand #63 (U.logand #63 a b) k)
      (U.logand #63 (U.logand #63 a k) (U.logand #63 b k))

let fld_logor (p q:U.uint_t 63) (lo:nat) (w:nat{1 <= w /\ w < 63})
  : Lemma (fld (U.logor #63 p q) lo w == U.logor #63 (fld p lo w) (fld q lo w))
  = let a = U.shift_right #63 p lo in
    let b = U.shift_right #63 q lo in
    let k = fmask w in
    U.shift_right_logor_lemma #63 p q lo;
    let bit (i:nat{i < 63})
      : Lemma (U.nth (U.logand #63 (U.logor #63 a b) k) i =
               U.nth (U.logor #63 (U.logand #63 a k) (U.logand #63 b k)) i)
      = U.logand_definition #63 (U.logor #63 a b) k i;
        U.logor_definition #63 a b i;
        U.logor_definition #63 (U.logand #63 a k) (U.logand #63 b k) i;
        U.logand_definition #63 a k i;
        U.logand_definition #63 b k i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #63 (U.logand #63 (U.logor #63 a b) k)
      (U.logor #63 (U.logand #63 a k) (U.logand #63 b k))

(* [lor] on the patterns. *)
let lor_pattern (a b:P.int)
  : Lemma (lor a b == P.of_pattern (U.logor #63 (P.pattern a) (P.pattern b)))
  = reveal_opaque (`%lor) (lor a b)

(* A field of an int is the field of its pattern. *)
let field_pattern (v:P.int) (lo:nat) (w:nat{1 <= w /\ lo + w <= 62})
  : Lemma (field v lo w == fld (P.pattern v) lo w)
  = field_mod v 63 lo w; fld_field (P.pattern v) lo w

(* The field of what a setter writes, as the pattern's operators take it. *)
let field_lor_land (a m y:P.int) (lo:nat) (w:nat{1 <= w /\ lo + w <= 62})
  : Lemma (field (lor (P.land a m) y) lo w ==
           U.logor #63 (U.logand #63 (fld (P.pattern a) lo w) (fld (P.pattern m) lo w))
             (fld (P.pattern y) lo w))
  = let t = lor (P.land a m) y in
    lor_pattern (P.land a m) y;
    P.land_def a m;
    let pl = U.logand #63 (P.pattern a) (P.pattern m) in
    let pt = U.logor #63 pl (P.pattern y) in
    pattern_of_pattern pl;
    assert (P.pattern (P.land a m) == pl);
    pattern_of_pattern pt;
    assert (P.pattern t == pt);
    field_pattern t lo w;
    fld_logor pl (P.pattern y) lo w;
    fld_logand (P.pattern a) (P.pattern m) lo w

(* The field a setter leaves: the word's where its mask keeps the field,
   the value's where the mask clears it. The mask is a literal, its field
   stated as the arithmetic Z3 evaluates. *)
let field_set (a m y:P.int) (lo w:nat)
  : Lemma (requires 1 <= w /\ lo + w <= 62)
          (ensures ((m % pow2 (lo + w)) / pow2 lo == pow2 w - 1 /\ field y lo w == 0 ==>
                    field (lor (P.land a m) y) lo w == field a lo w) /\
                   ((m % pow2 (lo + w)) / pow2 lo == 0 ==>
                    field (lor (P.land a m) y) lo w == field y lo w))
          [SMTPat (field (lor (P.land a m) y) lo w)]
  = field_def m lo w;
    field_lor_land a m y lo w;
    field_pattern a lo w; field_pattern m lo w; field_pattern y lo w;
    fld_field (P.pattern a) lo w;
    let fa = fld (P.pattern a) lo w in
    let fy = fld (P.pattern y) lo w in
    U.logand_mask #63 fa w;
    M.small_mod fa (pow2 w);
    U.logor_lemma_1 #63 fa;
    U.logand_lemma_1 #63 fa;
    U.logor_commutative #63 (U.zero 63) fy;
    U.logor_lemma_1 #63 fy

(* The field of values or'ed together: the one's where the other's is 0,
   as a writer of every field of a word builds it. *)
let field_lor (a b:P.int) (lo w:nat)
  : Lemma (requires 1 <= w /\ lo + w <= 62)
          (ensures (field a lo w == 0 ==> field (lor a b) lo w == field b lo w) /\
                   (field b lo w == 0 ==> field (lor a b) lo w == field a lo w))
          [SMTPat (field (lor a b) lo w)]
  = let t = lor a b in
    lor_pattern a b;
    pattern_of_pattern (U.logor #63 (P.pattern a) (P.pattern b));
    field_pattern t lo w;
    field_pattern a lo w;
    field_pattern b lo w;
    fld_logor (P.pattern a) (P.pattern b) lo w;
    let fa = fld (P.pattern a) lo w in
    let fb = fld (P.pattern b) lo w in
    U.logor_lemma_1 #63 fa;
    U.logor_commutative #63 fa fb;
    U.logor_lemma_1 #63 fb

(* A word a writer assembles from its fields, the highest first: each
   value shifted to its place and or'ed into those before. A field of it is
   that of the higher fields where the value below it has no bit there,
   and the value's own where the higher fields have none, so that each
   field is found in one step per [lor] and no field is divided. *)
let field_zero_below (b:Prims.int) (lo w:nat)
  : Lemma (requires 0 <= b /\ b < pow2 lo) (ensures field b lo w == 0)
          [SMTPat (field b lo w)]
  = field_def b lo w;
    M.pow2_le_compat (lo + w) lo;
    M.small_mod b (pow2 (lo + w));
    M.small_div b (pow2 lo)

let field_lor_below (a b:P.int) (lo w:nat)
  : Lemma (requires 1 <= w /\ lo + w <= 62 /\ 0 <= b /\ b < pow2 lo)
          (ensures field (lor a b) lo w == field a lo w)
          [SMTPat (field (lor a b) lo w)]
  = field_nonneg b lo w; field_lor a b lo w

let field_lsl (c:P.int) (k:nat{k < 63}) (lo w:nat)
  : Lemma (requires 1 <= w /\ 0 <= c /\ P.fits (c * pow2 k))
          (ensures (lo + w <= k ==> field (P.lsl c k) lo w == 0) /\
                   (lo == k /\ c < pow2 w ==> field (P.lsl c k) lo w == c))
          [SMTPat (field (P.lsl c k) lo w)]
  = assert (P.lsl c k == c * pow2 k);
    field_shift c k lo w;
    if lo = k && c < pow2 w then begin
      field_def c 0 w;
      assert_norm (pow2 0 == 1);
      M.small_mod c (pow2 w);
      M.cancel_mul_div c 1;
      assert (field c (lo - k) w == c)
    end

let field_small (c:Prims.int) (w:nat)
  : Lemma (requires 0 <= c /\ c < pow2 w) (ensures field c 0 w == c)
          [SMTPat (field c 0 w)]
  = field_def c 0 w; assert_norm (pow2 0 == 1); M.small_mod c (pow2 w)

(* The same of an [int64] word, assembled with [Int64.logor] and
   [Int64.shift_left] as a writer of a 64-bit store builds it. *)
let fld64 (p:U.uint_t 64) (lo:nat) (w:nat{1 <= w /\ w < 64}) : U.uint_t 64 =
  M.pow2_lt_compat 64 w;
  U.logand #64 (U.shift_right #64 p lo) (pow2 w - 1)

let fld64_field (p:U.uint_t 64) (lo:nat) (w:nat{1 <= w /\ w < 64 /\ lo + w <= 64})
  : Lemma (fld64 p lo w == field p lo w)
  = field_def p lo w;
    M.pow2_modulo_division_lemma_1 p lo (lo + w);
    U.shift_right_value_lemma #64 p lo;
    U.logand_mask #64 (U.shift_right #64 p lo) w

let fld64_logor (p q:U.uint_t 64) (lo:nat) (w:nat{1 <= w /\ w < 64})
  : Lemma (fld64 (U.logor #64 p q) lo w == U.logor #64 (fld64 p lo w) (fld64 q lo w))
  = M.pow2_lt_compat 64 w;
    let a = U.shift_right #64 p lo in
    let b = U.shift_right #64 q lo in
    let k : U.uint_t 64 = pow2 w - 1 in
    U.shift_right_logor_lemma #64 p q lo;
    let bit (i:nat{i < 64})
      : Lemma (U.nth (U.logand #64 (U.logor #64 a b) k) i =
               U.nth (U.logor #64 (U.logand #64 a k) (U.logand #64 b k)) i)
      = U.logand_definition #64 (U.logor #64 a b) k i;
        U.logor_definition #64 a b i;
        U.logor_definition #64 (U.logand #64 a k) (U.logand #64 b k) i;
        U.logand_definition #64 a k i;
        U.logand_definition #64 b k i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #64 (U.logand #64 (U.logor #64 a b) k)
      (U.logor #64 (U.logand #64 a k) (U.logand #64 b k))

let field_logor (a b:P.int64) (lo w:nat)
  : Lemma (requires 1 <= w /\ w < 64 /\ lo + w <= 64)
          (ensures (field a lo w == 0 ==> field (P.int64_logor a b) lo w == field b lo w) /\
                   (field b lo w == 0 ==> field (P.int64_logor a b) lo w == field a lo w))
          [SMTPat (field (P.int64_logor a b) lo w)]
  = P.int64_logor_def a b;
    fld64_logor a b lo w;
    fld64_field (U.logor #64 a b) lo w;
    fld64_field a lo w;
    fld64_field b lo w;
    let fa = fld64 a lo w in
    let fb = fld64 b lo w in
    U.logor_lemma_1 #64 fa;
    U.logor_commutative #64 fa fb;
    U.logor_lemma_1 #64 fb

let field_logor_below (a b:P.int64) (lo w:nat)
  : Lemma (requires 1 <= w /\ w < 64 /\ lo + w <= 64 /\ b < pow2 lo)
          (ensures field (P.int64_logor a b) lo w == field a lo w)
          [SMTPat (field (P.int64_logor a b) lo w)]
  = field_def b lo w;
    M.pow2_le_compat (lo + w) lo;
    M.small_mod b (pow2 (lo + w));
    M.small_div b (pow2 lo);
    field_logor a b lo w

let field_shift_left (c:P.int64) (k:nat{k < 64}) (lo w:nat)
  : Lemma (requires 1 <= w /\ c * pow2 k < pow2 64)
          (ensures (lo + w <= k ==> field (P.shift_left c k) lo w == 0) /\
                   (lo == k /\ c < pow2 w ==> field (P.shift_left c k) lo w == c))
          [SMTPat (field (P.shift_left c k) lo w)]
  = shift_left_small c k;
    field_shift c k lo w;
    if lo = k && c < pow2 w then begin
      field_def c 0 w;
      assert_norm (pow2 0 == 1);
      M.small_mod c (pow2 w)
    end

(* A read of part of a stored word is a field of it. *)
let field_logor_part (a b:P.int64) (lo w:nat)
  : Lemma ((P.int64_logor a b / pow2 lo) % pow2 w == field (P.int64_logor a b) lo w)
          [SMTPat ((P.int64_logor a b / pow2 lo) % pow2 w)]
  = let v = P.int64_logor a b in
    field_def v lo w; M.pow2_modulo_division_lemma_1 v lo (lo + w)

(* The bits of a word a store keeps: the low 8, 16 or 32 bits of an int. *)
let bits_mod (v:Prims.int) (n:nat{n <= 32}) (lo w:nat)
  : Lemma (requires lo + w <= n) (ensures P.fits (v % pow2 n) /\ P.bits (v % pow2 n) lo w == field v lo w)
  = P.int_range (); M.pow2_le_compat 32 n; M.pow2_lt_compat 62 32;
    field_nonneg (v % pow2 n) lo w; field_mod v n lo w

let bits_mod8 (v:Prims.int) (lo w:nat)
  : Lemma (requires lo + w <= 8) (ensures P.bits (v % 256) lo w == field v lo w)
          [SMTPat (P.bits (v % 256) lo w)]
  = assert_norm (pow2 8 == 256); bits_mod v 8 lo w

let bits_mod16 (v:Prims.int) (lo w:nat)
  : Lemma (requires lo + w <= 16) (ensures P.bits (v % 65536) lo w == field v lo w)
          [SMTPat (P.bits (v % 65536) lo w)]
  = assert_norm (pow2 16 == 65536); bits_mod v 16 lo w

let bits_mod32 (v:Prims.int) (lo w:nat)
  : Lemma (requires lo + w <= 32) (ensures P.bits (v % 4294967296) lo w == field v lo w)
          [SMTPat (P.bits (v % 4294967296) lo w)]
  = assert_norm (pow2 32 == 4294967296); bits_mod v 32 lo w

(* The word a setter reads before it masks it, as the bytes a reading
   takes. *)
let word8 (b:P.buf) (o:P.int{0 <= o /\ o + 1 <= P.length b}) (m:P.int)
  : Lemma (P.u8 b o == be b o 1) [SMTPat (P.land (P.u8 b o) m)]
  = P.u8_def b o

let word16 (b:P.buf) (o:P.int{0 <= o /\ o + 2 <= P.length b}) (m:P.int)
  : Lemma (P.u16be b o == be b o 2) [SMTPat (P.land (P.u16be b o) m)]
  = P.u16be_def b o

let word32 (b:P.buf) (o:P.int{0 <= o /\ o + 4 <= P.length b})
  : Lemma (P.i32be b o == be b o 4) [SMTPat (P.int32_to_int (P.i32be b o))]
  = P.i32be_def b o

(* A signed value masked to the bits of its field reads back as itself:
   Z3 otherwise searches the two's complement of the mask in the context
   of the whole reading of a writer. Last, so that no proof above has it
   in its context. *)
let signed_land (a:P.int) (m:Prims.int) (w:pos{w == 8 \/ w == 16 \/ w == 32})
  : Lemma (requires (w == 8 /\ m == 255 /\ -128 <= a /\ a < 128) \/
                    (w == 16 /\ m == 65535 /\ -32768 <= a /\ a < 32768) \/
                    (w == 32 /\ m == 4294967295 /\ -2147483648 <= a /\ a < 2147483648))
          (ensures P.signed (P.land a m) w == a)
          [SMTPat (P.signed (P.land a m) w)]
  = assert_norm (pow2 8 == 256 /\ pow2 16 == 65536 /\ pow2 32 == 4294967296);
    P.land_low a w

(* {1 Strings} An OCaml string a member answers, a copy of bytes of the
   buffer: the sequence of its bytes, as long as a Bytes.t may be.
   [Unchecked.sub_string b o n] requires its bytes in the buffer. After
   the errors, whose field names are F*'s strings, and after the proofs,
   so that none has these in its context. *)

type string = P.buf

let empty_string : string = Seq.empty

let sub_string (b:P.buf) (o n:P.int)
  : Pure string (requires 0 <= o /\ 0 <= n /\ o + n <= P.length b)
                (ensures fun r -> r == Seq.slice b o (o + n))
  = Seq.slice b o (o + n)

(* {1 Scans} [Unchecked.nul_end b o n], how many of the [n] bytes at [o]
   the first zero ends, that byte included, or [-1]: of bytes in the
   buffer, as [nul_in] reads them of a sequence, which the reading of 3D's
   [zeroterm] reads too. *)

let rec nul_in (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s})
  : Tot (r:int{r == -1 \/ (1 <= r /\ r <= n)}) (decreases n)
  = if n = 0 then -1
    else if U8.v (Seq.index s o) = 0 then 1
    else (let r = nul_in s (o + 1) (n - 1) in if r < 0 then -1 else r + 1)

let rec nul_in_slice (s:bytes) (a:nat) (b:nat{a <= b /\ b <= Seq.length s})
    (o:nat) (n:nat{o + n <= b - a})
  : Lemma (ensures nul_in (Seq.slice s a b) o n == nul_in s (a + o) n)
          (decreases n)
          [SMTPat (nul_in (Seq.slice s a b) o n)]
  = if n = 0 then () else nul_in_slice s a b (o + 1) (n - 1)

let nul_end (b:P.buf) (o n:P.int)
  : Pure P.int (requires 0 <= o /\ 0 <= n /\ o + n <= P.length b)
               (ensures fun r -> r == nul_in b o n)
  = nul_in b o n

(* [Unchecked.zeros b o n], whether each of the [n] bytes at [o] is zero:
   of bytes in the buffer, as [zeros_in] reads them of a sequence, which the
   reading of 3D's [all_zeros] reads too. *)

let rec zeros_in (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s})
  : Tot bool (decreases n)
  = n = 0 || (U8.v (Seq.index s o) = 0 && zeros_in s (o + 1) (n - 1))

let rec zeros_in_slice (s:bytes) (a:nat) (b:nat{a <= b /\ b <= Seq.length s})
    (o:nat) (n:nat{o + n <= b - a})
  : Lemma (ensures zeros_in (Seq.slice s a b) o n == zeros_in s (a + o) n)
          (decreases n)
          [SMTPat (zeros_in (Seq.slice s a b) o n)]
  = if n = 0 then () else zeros_in_slice s a b (o + 1) (n - 1)

let zeros (b:P.buf) (o n:P.int)
  : Pure bool (requires 0 <= o /\ 0 <= n /\ o + n <= P.length b)
              (ensures fun r -> r == zeros_in b o n)
  = zeros_in b o n
