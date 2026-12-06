module WireGen.Pack

(* What a writer stores, read back: a field of a word it builds from
   several values, each shifted to its place and or'ed into the word, and
   the bytes of a store. A writer's proof states these once per word it
   stores, before it splits the paths of its reading, so that no path asks
   Z3 to take a word of many fields apart again: in the context of the
   writer of IPv4's two 64-bit words, that search runs past any limit.
   Each lemma is called with the word or the store it reads; none is a
   rule Z3 applies. *)

open WireGen.Lib
module P = WireGen.OCaml
module R = WireGen.Runtime
module M = FStar.Math.Lemmas

(* The proofs below are of any exponent: the rule of WireGen.Runtime that
   gives [pow2 k] as its literal splits on [k] in 65 cases. *)
#push-options "--using_facts_from '* -WireGen.Runtime.pow2_lit'"

(* {1 Words} A word's pieces, the highest first: each value with the bit
   it starts at. The word is the first shifted to its place, each next one
   or'ed in: on [int64] with [Int64.logor] and [Int64.shift_left], on
   [int] with [lor] and [lsl], the last unshifted. *)

type piece64 = P.int64 & k:nat{k < 64}

let shifted64 (p:piece64) : P.int64 =
  let (c, k) = p in if k = 0 then c else P.shift_left c k

let rec word64 (acc:P.int64) (ps:list piece64) : Tot P.int64 (decreases ps) =
  match ps with
  | [] -> acc
  | p :: t -> word64 (P.int64_logor acc (shifted64 p)) t

(* Each value fits between its bit and the bit of the one before, [top]
   that of the first. *)
let rec fit64 (top:nat) (ps:list piece64) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t -> k < top /\ top - k < 64 /\ c < pow2 (top - k) /\ fit64 k t

(* The fields of [w] are the pieces' values. *)
let rec fields64 (w:P.int64) (top:nat) (ps:list piece64) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t -> (if k < top then R.field w k (top - k) == c else True) /\ fields64 w k t

(* A value whose bits below [top] are clear has no bit in a field below
   it. *)
let field_clear (a:Prims.int) (top lo w:nat)
  : Lemma (requires a % pow2 top == 0 /\ lo + w <= top) (ensures R.field a lo w == 0)
  = R.field_def a lo w;
    M.pow2_modulo_modulo_lemma_1 a (lo + w) top;
    M.small_mod 0 (pow2 (lo + w));
    M.small_div 0 (pow2 lo)

let low_clear (a:Prims.int) (k:nat)
  : Lemma (requires 1 <= k) (ensures a % pow2 k == R.field a 0 k)
  = R.field_def a 0 k; assert_norm (pow2 0 == 1)

let piece_fits (p:piece64) (top:nat)
  : Lemma (requires (let (c, k) = p in k < top /\ top <= 64 /\ c < pow2 (top - k)))
          (ensures (let (c, k) = p in shifted64 p == c * pow2 k /\ shifted64 p < pow2 top /\
                    (shifted64 p) % pow2 k == 0))
  = let (c, k) = p in
    M.pow2_plus (top - k) k;
    M.lemma_mult_lt_right (pow2 k) c (pow2 (top - k));
    M.pow2_le_compat 64 top;
    if k > 0 then R.shift_left_small c k else assert_norm (pow2 0 == 1);
    M.cancel_mul_mod c (pow2 k)

let piece_field (p:piece64) (top:nat)
  : Lemma (requires (let (c, k) = p in k < top /\ top <= 64 /\ top - k < 64 /\ c < pow2 (top - k)))
          (ensures (let (c, k) = p in R.field (shifted64 p) k (top - k) == c))
  = let (c, k) = p in
    piece_fits p top;
    R.field_shift c k k (top - k);
    R.field_small c (top - k)

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
let rec word64_go (acc:P.int64) (top:nat) (ps:list piece64) (lo w:nat)
  : Lemma (requires top <= 64 /\ acc % pow2 top == 0 /\ fit64 top ps)
          (ensures fields64 (word64 acc ps) top ps /\
                   (top <= lo /\ 1 <= w /\ w < 64 /\ lo + w <= 64 ==>
                    R.field (word64 acc ps) lo w == R.field acc lo w))
          (decreases ps)
  = match ps with
    | [] -> ()
    | (c, k) :: t ->
        let s = shifted64 (c, k) in
        let acc' = P.int64_logor acc s in
        piece_fits (c, k) top;
        piece_field (c, k) top;
        (* acc' has no bit below k *)
        if k > 0 then begin
          M.pow2_modulo_modulo_lemma_1 acc k top;
          low_clear acc k; low_clear s k; low_clear acc' k;
          R.field_logor acc s 0 k
        end else assert_norm (pow2 0 == 1);
        (* the field at k is the value *)
        field_clear acc top k (top - k);
        R.field_logor acc s k (top - k);
        (* the fields at or above top are acc's *)
        if top <= lo && 1 <= w && w < 64 && lo + w <= 64 then begin
          M.pow2_le_compat lo top;
          R.field_logor_below acc s lo w
        end;
        word64_go acc' k t lo w;
        word64_go acc' k t k (top - k)
#pop-options

(* The fields of a word of [int64] values, the first [(c, k)]. Each bound
   [pow2 (top - k)] it requires is normalised to its literal. *)
let word64_fields (c:P.int64) (k:nat{k < 64}) (ps:list piece64)
  : Lemma (requires norm [delta_only [`%fit64; `%pow2]; zeta; iota; primops] (fit64 64 ((c, k) :: ps)))
          (ensures norm [delta_only [`%fields64; `%word64; `%shifted64]; zeta; iota; primops]
                     (fields64 (word64 (shifted64 (c, k)) ps) 64 ((c, k) :: ps)))
  = norm_spec [delta_only [`%fit64; `%pow2]; zeta; iota; primops] (fit64 64 ((c, k) :: ps));
    norm_spec [delta_only [`%fields64; `%word64; `%shifted64]; zeta; iota; primops]
      (fields64 (word64 (shifted64 (c, k)) ps) 64 ((c, k) :: ps));
    let s = shifted64 (c, k) in
    piece_fits (c, k) 64;
    piece_field (c, k) 64;
    word64_go s k ps k (64 - k)

(* The same of [int] values, or'ed with [lor] and shifted with [lsl], as
   a writer builds a byte of several bitfields or a word of an [int32]
   store, read back as a reading takes a bitfield, with [P.bits]. *)

type piece = (c:P.int & k:nat{k < 62 /\ (k > 0 ==> P.fits (c * pow2 k))})

let shifted (p:piece) : P.int =
  let (| c, k |) = p in if k = 0 then c else P.lsl c k

(* Each value fits between its bit and the bit of the one before, [top]
   that of the first, below the sign of an int. *)
let rec fit (top:nat) (ps:list piece) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (| c, k |) :: t -> k < top /\ top < 62 /\ 0 <= c /\ c < pow2 (top - k) /\ fit k t

let fit_shift (c:P.int) (k:nat) (top:nat)
  : Lemma (requires k < top /\ top < 62 /\ 0 <= c /\ c < pow2 (top - k))
          (ensures 0 <= c * pow2 k /\ c * pow2 k + pow2 k <= pow2 top /\ (c * pow2 k) % pow2 k == 0)
  = M.pow2_plus (top - k) k;
    M.lemma_mult_le_right (pow2 k) c (pow2 (top - k) - 1);
    M.cancel_mul_mod c (pow2 k)

let shifted_value (p:piece)
  : Lemma (let (| c, k |) = p in shifted p == c * pow2 k)
  = let (| c, k |) = p in if k = 0 then assert_norm (pow2 0 == 1)

let rec word (acc:P.int) (ps:list piece) : Tot P.int (decreases ps) =
  match ps with
  | [] -> acc
  | p :: t -> word (R.lor acc (shifted p)) t

let rec fields (w:P.int) (top:nat) (ps:list piece) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (| c, k |) :: t -> (if k < top then P.bits w k (top - k) == c else True) /\ fields w k t

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
let rec word_go (acc:P.int) (top:nat) (ps:list piece) (lo w:nat)
  : Lemma (requires 0 <= acc /\ top < 62 /\ acc % pow2 top == 0 /\ fit top ps)
          (ensures 0 <= word acc ps /\ word acc ps < acc + pow2 top /\ fields (word acc ps) top ps /\
                   (top <= lo /\ 1 <= w /\ lo + w <= 62 ==>
                    R.field (word acc ps) lo w == R.field acc lo w))
          (decreases ps)
  = match ps with
    | [] -> ()
    | (| c, k |) :: t ->
        fit_shift c k top;
        let s = shifted (| c, k |) in
        shifted_value (| c, k |);
        let acc' = R.lor acc s in
        R.lor_disjoint acc s top;
        if k > 0 then begin
          M.pow2_modulo_modulo_lemma_1 acc k top;
          low_clear acc k; low_clear s k; low_clear acc' k;
          R.field_lor acc s 0 k
        end else assert_norm (pow2 0 == 1);
        field_clear acc top k (top - k);
        R.field_lor acc s k (top - k);
        R.field_shift c k k (top - k);
        R.field_small c (top - k);
        if top <= lo && 1 <= w && lo + w <= 62 then begin
          M.pow2_le_compat lo top;
          R.field_lor_below acc s lo w
        end;
        word_go acc' k t lo w;
        word_go acc' k t k (top - k);
        R.field_nonneg (word acc' t) k (top - k)
#pop-options

(* The bitfields of a word of [int] values below bit [top], the first
   [(c, k)]. *)
let word_fields (top:nat) (c:P.int) (k:nat{k < 62 /\ (k > 0 ==> P.fits (c * pow2 k))}) (ps:list piece)
  : Lemma (requires norm [delta_only [`%fit; `%pow2]; zeta; iota; primops] (fit top ((| c, k |) :: ps)))
          (ensures norm [delta_only [`%fields; `%word; `%shifted]; zeta; iota; primops]
                     (0 <= word (shifted (| c, k |)) ps /\ word (shifted (| c, k |)) ps < pow2 top /\
                      fields (word (shifted (| c, k |)) ps) top ((| c, k |) :: ps)))
  = norm_spec [delta_only [`%fit; `%pow2]; zeta; iota; primops] (fit top ((| c, k |) :: ps));
    let s = shifted (| c, k |) in
    norm_spec [delta_only [`%fields; `%word; `%shifted]; zeta; iota; primops]
      (0 <= word s ps /\ word s ps < pow2 top /\ fields (word s ps) top ((| c, k |) :: ps));
    fit_shift c k top;
    shifted_value (| c, k |);
    R.field_shift c k k (top - k);
    R.field_small c (top - k);
    word_go s k ps k (top - k);
    R.field_nonneg (word s ps) k (top - k)

(* {1 Stores} The [m] bytes at [j] of a store of [n] bytes, read
   big-endian: the field of its value they hold. *)
let be_set_be_field (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (j m:nat)
  : Lemma (requires 1 <= m /\ j + m <= n)
          (ensures be (R.set_be s o n v) (o + j) m == R.field v (8 * (n - j - m)) (8 * m))
  = R.field_def v (8 * (n - j - m)) (8 * m);
    if j = 0 && m = n then begin
      R.be_set_be s o n v;
      assert_norm (pow2 0 == 1);
      M.small_mod v (pow2 (8 * n))
    end else begin
      R.be_set_be_part s o n v (o + j) m;
      M.pow2_modulo_division_lemma_1 v (8 * (n - j - m)) (8 * (n - j - m) + 8 * m)
    end

(* All the bytes of a store. *)
let be_set_be_whole (s:bytes) (o:nat) (n:nat{1 <= n /\ o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)})
  : Lemma (be (R.set_be s o n v) o n == v)
  = be_set_be_field s o n v 0 n;
    R.field_def v 0 (8 * n);
    assert_norm (pow2 0 == 1);
    M.small_mod v (pow2 (8 * n))
#pop-options
