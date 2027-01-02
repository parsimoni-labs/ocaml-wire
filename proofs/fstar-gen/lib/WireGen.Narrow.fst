module WireGen.Narrow

(* OCaml's [int] and its operations at the width of the host that loads a
   generated module, WireGen.Width.int_size: 31, 32 or 63 bits. WireGen.OCaml
   is the same at 63 bits alone, which a module that holds an integer of more
   than 31 bits requires where it is loaded.

   A module that loads on every width is written with these in place of
   WireGen.OCaml's: an [int] is one of [int_size] bits, a buffer one no longer
   than [Sys.max_string_length] of that host, and [+], [-], [*] and [lsl]
   require their exact result to fit such an [int]. That the rendering is
   typable is the proof that none wraps at any of the three widths, and that
   no load leaves a buffer of any of the three hosts.

   Each operation is stated on two's complement patterns of [int_size] bits,
   as WireGen.OCaml states its own on patterns of 63. An [int] here is one of
   WireGen.OCaml's, so the loads and the [int64] operations, whose meaning
   does not depend on the width of an [int], are WireGen.OCaml's. *)

module O = WireGen.OCaml
module W = WireGen.Width
module U = FStar.UInt
module M = FStar.Math.Lemmas

let max_int : m:Prims.int{1073741823 <= m /\ m <= O.max_int} =
  if W.int_size = 31 then 1073741823
  else if W.int_size = 32 then 2147483647
  else 4611686018427387903

let min_int : Prims.int = - max_int - 1

(* [2^int_size] is twice [max_int + 1]. *)
let width () : Lemma (pow2 W.int_size == 2 * (max_int + 1))
  = assert_norm (pow2 31 == 2147483648 /\ pow2 32 == 4294967296 /\
                 pow2 63 == 9223372036854775808)

(* [2^(int_size - 1)] is [max_int + 1]. *)
let half () : Lemma (pow2 (W.int_size - 1) == max_int + 1)
  = assert_norm (pow2 30 == 1073741824 /\ pow2 31 == 2147483648 /\
                 pow2 62 == 4611686018427387904);
    if W.int_size = 31 then assert (W.int_size - 1 == 30)
    else if W.int_size = 32 then assert (W.int_size - 1 == 31)
    else assert (W.int_size - 1 == 62)

let fits (x:Prims.int) : bool = min_int <= x && x <= max_int

(* OCaml's int, of [int_size] bits. *)
type int = x:O.int{fits x}

(* Sys.max_string_length: on a 64-bit host WireGen.OCaml's; under
   js_of_ocaml and wasm_of_ocaml four bytes short of [max_int], and less on
   a 32-bit native host, whose buffers these bound too. *)
let max_string_length
  : m:Prims.int{0 <= m /\ m <= max_int - 4 /\ m <= O.max_string_length} =
  if W.int_size = 63 then O.max_string_length else max_int - 4

(* A Bytes.t of that host. *)
type buf = b:O.buf{FStar.Seq.length b <= max_string_length}

(* An [int array] of that host, and Array.unsafe_get of an index it holds. *)
type array = s:FStar.Seq.seq int{FStar.Seq.length s <= max_string_length}

let array_length (a:array) : int = FStar.Seq.length a

let unsafe_get (a:array) (i:int{0 <= i /\ i < array_length a}) : int = FStar.Seq.index a i

(* The pattern of an int of [int_size] bits, and back. *)
let pattern (a:int) : r:nat{r < pow2 W.int_size} =
  M.lemma_mod_lt a (pow2 W.int_size); a % pow2 W.int_size

let of_pattern (r:nat{r < pow2 W.int_size}) : int =
  width (); if r > max_int then r - 2 * (max_int + 1) else r

let pattern_nonneg (a:int)
  : Lemma (requires a >= 0) (ensures pattern a == a) [SMTPat (pattern a)]
  = width (); M.small_mod a (pow2 W.int_size)

let pattern_neg (a:int)
  : Lemma (requires a < 0) (ensures pattern a == a + 2 * (max_int + 1))
  = width ();
    M.lemma_mod_plus a 1 (pow2 W.int_size);
    M.small_mod (a + pow2 W.int_size) (pow2 W.int_size)

let pattern_of_pattern (r:nat{r < pow2 W.int_size})
  : Lemma (pattern (of_pattern r) == r)
  = width ();
    if r > max_int then pattern_neg (of_pattern r)
    else pattern_nonneg (of_pattern r)

(* What an operation whose exact result is [x] answers: [x] modulo
   [2^int_size]. *)
let wrap (x:Prims.int) : int =
  M.lemma_mod_lt x (pow2 W.int_size); of_pattern (x % pow2 W.int_size)

let wrap_exact (x:Prims.int) : Lemma (requires fits x) (ensures wrap x == x)
  = width ();
    if x >= 0 then M.small_mod x (pow2 W.int_size)
    else begin
      M.lemma_mod_plus x 1 (pow2 W.int_size);
      M.small_mod (x + pow2 W.int_size) (pow2 W.int_size)
    end

(* [+], [-], [*] and [lsl] wrap in OCaml: each requires its exact result to
   fit, where it is what OCaml answers. *)
let add (a b:int) : Pure int (requires fits (a + b)) (ensures fun r -> r == a + b) = a + b
let sub (a b:int) : Pure int (requires fits (a - b)) (ensures fun r -> r == a - b) = a - b
let mul (a b:int) : Pure int (requires fits (a * b)) (ensures fun r -> r == a * b) = a * b
let lsl (a:int) (k:nat{k < W.int_size})
  : Pure int (requires fits (a * pow2 k)) (ensures fun r -> r == a * pow2 k) = a * pow2 k

let add_wraps (a b:int) : Lemma (requires fits (a + b)) (ensures add a b == wrap (a + b))
  = wrap_exact (a + b)
let sub_wraps (a b:int) : Lemma (requires fits (a - b)) (ensures sub a b == wrap (a - b))
  = wrap_exact (a - b)
let mul_wraps (a b:int) : Lemma (requires fits (a * b)) (ensures mul a b == wrap (a * b))
  = wrap_exact (a * b)
let lsl_wraps (a:int) (k:nat{k < W.int_size})
  : Lemma (requires fits (a * pow2 k)) (ensures lsl a k == wrap (a * pow2 k))
  = wrap_exact (a * pow2 k)

let lt (a b:int) : bool = a < b
let le (a b:int) : bool = a <= b
let gt (a b:int) : bool = a > b
let ge (a b:int) : bool = a >= b
let eq (a b:int) : bool = a = b
let ne (a b:int) : bool = a <> b

(* A mask that is not negative keeps a value between 0 and itself. *)
[@@"opaque_to_smt"]
let land (a b:int) : r:int{b >= 0 ==> 0 <= r /\ r <= b} =
  width ();
  if b >= 0 then begin
    M.small_mod b (pow2 W.int_size);
    U.logand_le #W.int_size (pattern a) (pattern b)
  end;
  of_pattern (U.logand #W.int_size (pattern a) (pattern b))

let land_def (a b:int)
  : Lemma (land a b == of_pattern (U.logand #W.int_size (pattern a) (pattern b)))
  = reveal_opaque (`%land) (land a b)

(* A quotient by a power of two lies between 0 and its dividend. *)
let div_le (a:nat) (k:nat) : Lemma (0 <= a / pow2 k /\ a / pow2 k <= a)
  = M.nat_over_pos_is_nat a (pow2 k);
    M.lemma_div_mod a (pow2 k);
    M.lemma_mod_lt a (pow2 k);
    M.lemma_mult_le_right (a / pow2 k) 1 (pow2 k)

(* A shift right of a value that is not negative keeps it between 0 and
   itself. *)
[@@"opaque_to_smt"]
let lsr (a:int) (k:nat{k < W.int_size}) : r:int{a >= 0 ==> 0 <= r /\ r <= a} =
  width ();
  let p = pattern a in
  M.lemma_div_lt_nat p W.int_size k;
  M.pow2_le_compat W.int_size (W.int_size - k);
  M.nat_over_pos_is_nat p (pow2 k);
  if a >= 0 then begin
    M.small_mod a (pow2 W.int_size);
    div_le a k
  end;
  of_pattern (p / pow2 k)

let lsr_def (a:int) (k:nat{k < W.int_size})
  : Lemma (lsr a k == of_pattern (pattern a / pow2 k))
  = reveal_opaque (`%lsr) (lsr a k)

(* [Int64.to_int] keeps the low [int_size] bits: the pattern of an [int],
   which [Int64.of_int] sign-extends, is that [int]. *)
[@@"opaque_to_smt"]
let to_int (w:O.int64)
  : r:int{(w <= max_int ==> r == w) /\
          (w >= 18446744073709551616 + min_int ==> r == w - 18446744073709551616)} =
  width ();
  assert_norm (pow2 64 == 18446744073709551616);
  M.lemma_mod_lt w (pow2 W.int_size);
  if w <= max_int then M.small_mod w (pow2 W.int_size);
  if w >= 18446744073709551616 + min_int then begin
    M.pow2_plus (64 - W.int_size) W.int_size;
    M.lemma_mod_plus (w - pow2 64) (pow2 (64 - W.int_size)) (pow2 W.int_size);
    wrap_exact (w - pow2 64)
  end;
  of_pattern (w % pow2 W.int_size)

(* [Int32.to_int] sign-extends, then keeps the low [int_size] bits. *)
let int32_to_int (x:O.int32) : r:int{fits (O.int32_to_int x) ==> r == O.int32_to_int x} =
  let v = O.int32_to_int x in
  if fits v then wrap_exact v;
  wrap v

(* [Int64.of_int] sign-extends, whatever the width. *)
let int64_of_int (x:int) : O.int64 = O.int64_of_int x

(* An [int64_u] position as an [int]: its low [int_size] bits. *)
let offset (x:O.int64)
  : r:int{(x <= max_int ==> r == x) /\
          (x >= 18446744073709551616 + min_int ==> r == x - 18446744073709551616)} =
  to_int x

(* {1 What a walk reads these as} *)

(* A shift right of a value that is not negative is its quotient. *)
let lsr_nonneg (a:int) (k:nat{k < W.int_size})
  : Lemma (requires a >= 0 /\ k >= 1) (ensures lsr a k == a / pow2 k) [SMTPat (lsr a k)]
  = lsr_def a k;
    width ();
    pattern_nonneg a;
    div_le a k

(* A shift right by [k] that leaves nothing holds a value between 0 and
   [2^k]: the test a setter makes before it shifts a value left. *)
let lsr_zero (a:int) (k:nat{k < W.int_size})
  : Lemma (requires k >= 1 /\ lsr a k == 0) (ensures 0 <= a /\ a < pow2 k)
          [SMTPat (lsr a k)]
  = lsr_def a k;
    width (); half ();
    let p = pattern a in
    M.lemma_div_lt_nat p W.int_size k;
    M.pow2_le_compat (W.int_size - 1) (W.int_size - k);
    M.pow2_le_compat (W.int_size - 1) k;
    M.lemma_div_mod p (pow2 k);
    M.lemma_mod_lt p (pow2 k);
    if a >= 0 then pattern_nonneg a else pattern_neg a

(* A mask [m] that is negative and keeps nothing of [a] leaves [a] between
   0 and [-m]: the test [x land (-8) <> 0] a setter makes before it shifts
   [x] left. On the patterns, [a]'s bits are those [m] clears. *)
let land_neg_zero (a m:int)
  : Lemma (requires m < 0 /\ land a m == 0) (ensures 0 <= a /\ a < - m)
          [SMTPat (land a m)]
  = land_def a m;
    width ();
    let pa = pattern a in
    let pm = pattern m in
    let nb = U.lognot #W.int_size pm in
    assert (U.logand #W.int_size pa pm == U.zero W.int_size);
    let bit (i:nat{i < W.int_size})
      : Lemma (U.nth #W.int_size pa i = U.nth #W.int_size (U.logand #W.int_size pa nb) i) =
      U.logand_definition #W.int_size pa pm i;
      U.zero_nth_lemma #W.int_size i;
      U.logand_definition #W.int_size pa nb i;
      U.lognot_definition #W.int_size pm i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #W.int_size pa (U.logand #W.int_size pa nb);
    U.logand_le #W.int_size pa nb;
    U.lemma_lognot_value_mod #W.int_size pm;
    pattern_neg m;
    if a >= 0 then pattern_nonneg a else pattern_neg a
