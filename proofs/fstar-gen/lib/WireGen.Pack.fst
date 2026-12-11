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
module U = FStar.UInt
module L = FStar.List.Tot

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

(* The same of [int32] values, or'ed with [Int32.logor] and shifted with
   [Int32.shift_left]: as a writer stores two 16-bit words of bitfields in
   one 32-bit store. Each such word is the [int64] one of the same pieces,
   whose fields the lemmas above give. *)

type piece32 = P.int32 & k:nat{k < 32}

let shifted32 (p:piece32) : P.int32 =
  let (c, k) = p in if k = 0 then c else R.int32_shift_left c k

let rec word32 (acc:P.int32) (ps:list piece32) : Tot P.int32 (decreases ps) =
  match ps with
  | [] -> acc
  | p :: t -> word32 (R.int32_logor acc (shifted32 p)) t

let rec as64 (ps:list piece32) : Tot (list piece64) (decreases ps) =
  match ps with
  | [] -> []
  | (c, k) :: t -> M.pow2_lt_compat 64 32; (c, k) :: as64 t

let shifted32_is_64 (p:piece32) (top:nat)
  : Lemma (requires (let (c, k) = p in k < top /\ top <= 32 /\ c < pow2 (top - k)))
          (ensures (M.pow2_lt_compat 64 32; let (c, k) = p in
                    shifted32 p == shifted64 (c, k)))
  = let (c, k) = p in
    M.pow2_lt_compat 64 32;
    piece_fits (c, k) top;
    if k > 0 then begin
      reveal_opaque (`%R.int32_shift_left) (R.int32_shift_left c k);
      R.pow2_32 ();
      M.pow2_le_compat 32 top;
      M.small_mod (c * pow2 k) (pow2 32)
    end

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
let rec word32_is_64 (acc:P.int32) (top:nat) (ps:list piece32)
  : Lemma (requires top < 32 /\ acc % pow2 top == 0 /\ fit64 top (as64 ps))
          (ensures (M.pow2_lt_compat 64 32; word32 acc ps == word64 acc (as64 ps)))
          (decreases ps)
  = M.pow2_lt_compat 64 32;
    match ps with
    | [] -> ()
    | (c, k) :: t ->
        shifted32_is_64 (c, k) top;
        piece_fits (c, k) top;
        let s = shifted32 (c, k) in
        reveal_opaque (`%R.int32_logor) (R.int32_logor acc s);
        R.pow2_32 ();
        M.pow2_le_compat 32 top;
        U.logor_disjoint #32 acc s top;
        P.int64_logor_def acc s;
        U.logor_disjoint #64 acc s top;
        M.pow2_modulo_modulo_lemma_1 acc k top;
        M.lemma_mod_plus_distr_l acc s (pow2 k);
        word32_is_64 (acc + s) k t
#pop-options

(* The same of [int] values, each taken to an [int32] with [Int32.of_int],
   as the writer packs them: the fields are the values. *)

type ipiece32 = P.int & k:nat{k < 32}

let rec of_ints (ps:list ipiece32) : Tot (list piece32) (decreases ps) =
  match ps with
  | [] -> []
  | (c, k) :: t -> (R.int32_of_int c, k) :: of_ints t

let rec ifit (top:nat) (ps:list ipiece32) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t -> k < top /\ 0 <= c /\ c < pow2 (top - k) /\ ifit k t

let rec ifields (w:P.int32) (top:nat) (ps:list ipiece32) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t -> (if k < top then R.field w k (top - k) == c else True) /\ ifields w k t

let small32 (c:P.int) (top k:nat)
  : Lemma (requires k < top /\ top <= 32 /\ 0 <= c /\ c < pow2 (top - k))
          (ensures R.int32_of_int c == c)
  = R.pow2_32 ();
    M.pow2_le_compat 32 (top - k);
    M.small_mod c (pow2 32)

#push-options "--fuel 1 --ifuel 1 --z3rlimit 20"
let rec of_ints_fit (top:nat) (ps:list ipiece32)
  : Lemma (requires top <= 32 /\ ifit top ps)
          (ensures (M.pow2_lt_compat 64 32; fit64 top (as64 (of_ints ps))))
          (decreases ps)
  = M.pow2_lt_compat 64 32;
    match ps with
    | [] -> ()
    | (c, k) :: t -> small32 c top k; of_ints_fit k t

let rec of_ints_fields (w:P.int32) (top:nat) (ps:list ipiece32)
  : Lemma (requires top <= 32 /\ ifit top ps /\
                    (M.pow2_lt_compat 64 32; fields64 w top (as64 (of_ints ps))))
          (ensures ifields w top ps)
          (decreases ps)
  = M.pow2_lt_compat 64 32;
    match ps with
    | [] -> ()
    | (c, k) :: t -> small32 c top k; of_ints_fields w k t
#pop-options

let word32_go (c:P.int32) (k:nat{k < 32}) (ps:list piece32)
  : Lemma (requires (M.pow2_lt_compat 64 32; fit64 32 (as64 ((c, k) :: ps))))
          (ensures (M.pow2_lt_compat 64 32;
                    fields64 (word32 (shifted32 (c, k)) ps) 32 (as64 ((c, k) :: ps))))
  = M.pow2_lt_compat 64 32;
    shifted32_is_64 (c, k) 32;
    let s = shifted64 (c, k) in
    piece_fits (c, k) 32;
    piece_field (c, k) 32;
    word32_is_64 (shifted32 (c, k)) k ps;
    word64_go s k (as64 ps) k (32 - k)

(* The fields of a word of [int] values stored as an [int32], the first
   [(c, k)]: each bound [pow2 (top - k)] it requires is normalised to its
   literal. *)
let word32_fields (c:P.int) (k:nat{k < 32}) (ps:list ipiece32)
  : Lemma (requires norm [delta_only [`%ifit; `%pow2]; zeta; iota; primops] (ifit 32 ((c, k) :: ps)))
          (ensures norm [delta_only [`%ifields; `%word32; `%shifted32; `%of_ints]; zeta; iota; primops]
                     (ifields (word32 (shifted32 (R.int32_of_int c, k)) (of_ints ps)) 32 ((c, k) :: ps)))
  = norm_spec [delta_only [`%ifit; `%pow2]; zeta; iota; primops] (ifit 32 ((c, k) :: ps));
    norm_spec [delta_only [`%ifields; `%word32; `%shifted32; `%of_ints]; zeta; iota; primops]
      (ifields (word32 (shifted32 (R.int32_of_int c, k)) (of_ints ps)) 32 ((c, k) :: ps));
    of_ints_fit 32 ((c, k) :: ps);
    word32_go (R.int32_of_int c) k (of_ints ps);
    of_ints_fields (word32 (shifted32 (R.int32_of_int c, k)) (of_ints ps)) 32 ((c, k) :: ps)

(* {1 Trees} A word the writer or's in any grouping, as the OxCaml one
   does: a tree of pieces, read left to right from the highest. *)

noeq type tree = | Leaf : piece64 -> tree | Node : tree -> tree -> tree

let rec eval (t:tree) : Tot P.int64 (decreases t) =
  match t with
  | Leaf p -> shifted64 p
  | Node a b -> P.int64_logor (eval a) (eval b)

let rec leaves (t:tree) : Tot (list piece64) (decreases t) =
  match t with
  | Leaf p -> [p]
  | Node a b -> leaves a @ leaves b

(* The bit below the pieces [ps] fitting from [top]. *)
let rec low (top:nat) (ps:list piece64) : Tot nat (decreases ps) =
  match ps with [] -> top | (_, k) :: t -> low k t

let rec sum64 (ps:list piece64) : Tot nat (decreases ps) =
  match ps with [] -> 0 | (c, k) :: t -> c * pow2 k + sum64 t

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
let rec fit_append (top:nat) (a b:list piece64)
  : Lemma (fit64 top (a @ b) <==> (fit64 top a /\ fit64 (low top a) b))
          (decreases a)
  = match a with [] -> () | (_, k) :: t -> fit_append k t b

let rec low_le (top:nat) (ps:list piece64)
  : Lemma (requires fit64 top ps) (ensures low top ps <= top) (decreases ps)
  = match ps with [] -> () | (_, k) :: t -> low_le k t

(* The pieces' sum lies below [top], its bits below their lowest clear. *)
let rec sum_range (top:nat) (ps:list piece64)
  : Lemma (requires fit64 top ps)
          (ensures sum64 ps < pow2 top /\ sum64 ps % pow2 (low top ps) == 0)
          (decreases ps)
  = match ps with
    | [] -> M.small_mod 0 (pow2 top)
    | (c, k) :: t ->
        sum_range k t;
        low_le k t;
        M.pow2_plus (top - k) k;
        M.lemma_mult_le_right (pow2 k) c (pow2 (top - k) - 1);
        M.pow2_le_compat k (low k t);
        let l = low k t in
        M.pow2_plus (k - l) l;
        M.paren_mul_right c (pow2 (k - l)) (pow2 l);
        M.lemma_mod_plus (sum64 t) (c * pow2 (k - l)) (pow2 l)

let rec low_lt (top:nat) (ps:list piece64)
  : Lemma (requires Cons? ps) (ensures low top ps < 64) (decreases ps)
  = match ps with
    | [(_, k)] -> assert (low k [] == k)
    | (_, k) :: t -> low_lt k t

let fit_pos (top:nat) (ps:list piece64)
  : Lemma (requires fit64 top ps /\ Cons? ps) (ensures top > 0)
  = match ps with (_, k) :: _ -> ()

let rec nonempty (t:tree) : Lemma (Cons? (leaves t)) =
  match t with Leaf _ -> () | Node a _ -> nonempty a

let rec sum_append (a b:list piece64)
  : Lemma (sum64 (a @ b) == sum64 a + sum64 b) (decreases a)
  = match a with [] -> () | _ :: t -> sum_append t b

(* A tree is the sum of its pieces. *)
let rec eval_sum (top:nat) (t:tree)
  : Lemma (requires top <= 64 /\ fit64 top (leaves t)) (ensures eval t == sum64 (leaves t))
          (decreases t)
  = match t with
    | Leaf (c, k) ->
        piece_fits (c, k) top;
        assert (sum64 [(c, k)] == c * pow2 k + sum64 [])
    | Node a b ->
        fit_append top (leaves a) (leaves b);
        let m = low top (leaves a) in
        low_le top (leaves a);
        eval_sum top a;
        eval_sum m b;
        sum_range top (leaves a);
        sum_range m (leaves b);
        nonempty a;
        low_lt top (leaves a);
        nonempty b;
        fit_pos m (leaves b);
        sum_append (leaves a) (leaves b);
        P.int64_logor_def (eval a) (eval b);
        U.logor_disjoint #64 (eval a) (eval b) m
#pop-options

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
(* Each piece is the field of the sum at its bits, whatever lies above. *)
let rec fields_of (hi:Prims.int) (top:nat) (ps:list piece64)
  : Lemma (requires fit64 top ps /\ hi % pow2 top == 0 /\ 0 <= hi /\ hi + pow2 top <= pow2 64)
          (ensures (sum_range top ps; fields64 (hi + sum64 ps) top ps))
          (decreases ps)
  = sum_range top ps;
    match ps with
    | [] -> ()
    | (c, k) :: t ->
        sum_range k t;
        M.pow2_plus (top - k) k;
        M.lemma_mult_le_right (pow2 k) c (pow2 (top - k) - 1);
        let lo = c * pow2 k + sum64 t in
        assert (0 <= lo /\ lo < pow2 top);
        R.field_def (hi + lo) k (top - k);
        M.lemma_div_mod hi (pow2 top);
        M.lemma_mod_plus lo (hi / pow2 top) (pow2 top);
        M.small_mod lo (pow2 top);
        M.lemma_div_plus (sum64 t) c (pow2 k);
        M.small_div (sum64 t) (pow2 k);
        M.pow2_le_compat top k;
        M.lemma_mod_plus 0 (hi / pow2 top * pow2 (top - k)) (pow2 k);
        M.paren_mul_right (hi / pow2 top) (pow2 (top - k)) (pow2 k);
        M.cancel_mul_mod c (pow2 k);
        M.lemma_mod_plus_distr_l hi (c * pow2 k) (pow2 k);
        M.pow2_modulo_modulo_lemma_1 hi k top;
        fields_of (hi + c * pow2 k) k t
#pop-options

(* The fields of a tree of pieces fitting below [top], and its range. *)
let tree_fields (top:nat) (t:tree)
  : Lemma (requires top <= 64 /\ norm [delta_only [`%leaves; `%fit64; `%pow2; `%L.append]; zeta; iota; primops] (fit64 top (leaves t)))
          (ensures eval t < pow2 top /\
                   norm [delta_only [`%leaves; `%fields64; `%L.append]; zeta; iota; primops] (fields64 (eval t) top (leaves t)))
  = norm_spec [delta_only [`%leaves; `%fit64; `%pow2; `%L.append]; zeta; iota; primops] (fit64 top (leaves t));
    norm_spec [delta_only [`%leaves; `%fields64; `%L.append]; zeta; iota; primops] (fields64 (eval t) top (leaves t));
    eval_sum top t;
    sum_range top (leaves t);
    M.small_mod 0 (pow2 top);
    M.pow2_le_compat 64 top;
    fields_of 0 top (leaves t)

let field_lt (x:Prims.int) (lo w:nat)
  : Lemma (requires w <= 62) (ensures P.fits (R.field x lo w))
  = R.field_def x lo w;
    M.lemma_div_lt_nat (x % pow2 (lo + w)) (lo + w) lo;
    M.pow2_le_compat 62 w;
    P.int_range ()

(* The bits of a field of [x] are a field of [x]. *)
let bits_field (x:P.int64) (lo w a n:nat)
  : Lemma (requires a + n <= w /\ w <= 62)
          (ensures (field_lt x lo w; P.bits (R.field x lo w) a n == R.field x (lo + a) n))
  = field_lt x lo w;
    R.field_nonneg (R.field x lo w) a n;
    R.field_def x lo w;
    R.field_def (R.field x lo w) a n;
    R.field_def x (lo + a) n;
    M.pow2_plus lo a;
    M.pow2_le_compat w (a + n);
    M.pow2_modulo_modulo_lemma_1 (x % pow2 (lo + w)) (lo + a + n) (lo + w);
    M.pow2_le_compat (lo + w) (lo + a + n);
    M.pow2_modulo_modulo_lemma_1 x (lo + a + n) (lo + w);
    M.pow2_modulo_division_lemma_1 (x % pow2 (lo + w)) lo (lo + a + n);
    M.division_multiplication_lemma (x % pow2 (lo + w)) (pow2 lo) (pow2 a);
    M.pow2_modulo_division_lemma_1 (x % pow2 (lo + w) / pow2 lo) a (a + n);
    M.division_multiplication_lemma (x % pow2 (lo + a + n)) (pow2 lo) (pow2 a)

(* A tree read right to left, from the highest: as a little-endian
   writer or's its pieces, from the lowest. Its value is the tree's. *)
let rec mirror (t:tree) : Tot tree (decreases t) =
  match t with
  | Leaf p -> Leaf p
  | Node a b -> Node (mirror b) (mirror a)

let rec eval_mirror (t:tree) : Lemma (ensures eval (mirror t) == eval t) (decreases t) =
  match t with
  | Leaf _ -> ()
  | Node a b ->
      eval_mirror a;
      eval_mirror b;
      P.int64_logor_def (eval a) (eval b);
      P.int64_logor_def (eval (mirror b)) (eval (mirror a));
      U.logor_commutative #64 (eval a) (eval b)

(* The fields of a tree whose pieces, read right to left, fit below
   [top], and its range. *)
let tree_fields_le (top:nat) (t:tree)
  : Lemma (requires top <= 64 /\ norm [delta_only [`%mirror; `%leaves; `%fit64; `%pow2; `%L.append]; zeta; iota; primops] (fit64 top (leaves (mirror t))))
          (ensures eval t < pow2 top /\
                   norm [delta_only [`%mirror; `%leaves; `%fields64; `%L.append]; zeta; iota; primops] (fields64 (eval t) top (leaves (mirror t))))
  = norm_spec [delta_only [`%mirror; `%leaves; `%fit64; `%pow2; `%L.append]; zeta; iota; primops] (fit64 top (leaves (mirror t)));
    norm_spec [delta_only [`%mirror; `%leaves; `%fields64; `%L.append]; zeta; iota; primops] (fields64 (eval t) top (leaves (mirror t)));
    norm_spec [delta_only [`%leaves; `%fit64; `%pow2; `%L.append]; zeta; iota; primops] (fit64 top (leaves (mirror t)));
    norm_spec [delta_only [`%leaves; `%fields64; `%L.append]; zeta; iota; primops] (fields64 (eval (mirror t)) top (leaves (mirror t)));
    eval_mirror t;
    tree_fields top (mirror t)

(* A field of a value below its width: the value. *)
let field_narrow (x:P.int64) (k w n:nat) (c:P.int)
  : Lemma (requires n <= w /\ w <= 62 /\ R.field x k w == c /\ 0 <= c /\ c < pow2 n)
          (ensures R.field x k n == c)
  = bits_field x k w 0 n;
    R.field_nonneg c 0 n;
    R.field_small c n

(* The same of [int] values, or'ed with [lor] and shifted with [lsl], as
   a writer builds a byte of several bitfields or a word of an [int32]
   store, read back as a reading takes a bitfield, with [P.bits]. *)

type piece =(c:P.int & k:nat{k < 62 /\ (k > 0 ==> P.fits (c * pow2 k))})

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

(* The same of a little-endian store: the [m] bytes at [j], read
   little-endian, or big-endian where they are one byte. *)
let le_set_le_field (s:bytes) (o:nat) (n:nat{o + n <= Seq.length s}) (v:nat{v < pow2 (8 * n)}) (j m:nat)
  : Lemma (requires 1 <= m /\ j + m <= n)
          (ensures le (R.set_le s o n v) (o + j) m == R.field v (8 * j) (8 * m) /\
                   (m == 1 ==> be (R.set_le s o n v) (o + j) 1 == R.field v (8 * j) 8))
  = let s' = R.set_le s o n v in
    let r = n - j - m in
    R.le_set_le s o n v;
    Plan.Word.le_split (byte s') o j (m + r);
    Plan.Word.le_split (byte s') (o + j) m r;
    let a = le s' o j in
    let b = le s' (o + j) m in
    let c = le s' (o + j + m) r in
    let low = b * pow2 (8 * j) + a in
    assert (v == a + pow2 (8 * j) * (b + pow2 (8 * m) * c));
    M.distributivity_add_right (pow2 (8 * j)) b (pow2 (8 * m) * c);
    M.paren_mul_right (pow2 (8 * j)) (pow2 (8 * m)) c;
    M.pow2_plus (8 * j) (8 * m);
    M.swap_mul (pow2 (8 * j + 8 * m)) c;
    M.swap_mul (pow2 (8 * j)) b;
    assert (v == a + pow2 (8 * j) * b + pow2 (8 * j + 8 * m) * c);
    assert (v == c * pow2 (8 * j + 8 * m) + low);
    M.lemma_mult_le_right (pow2 (8 * j)) b (pow2 (8 * m) - 1);
    Plan.Word.mod_shift c low (8 * j + 8 * m);
    Plan.Word.div_shift b a (8 * j);
    R.field_def v (8 * j) (8 * m);
    if m = 1 then R.le_be_one s' (o + j)

(* {1 Little-endian words} A little-endian writer or's a word's pieces
   from the lowest up, each [(c, k)] an [int] value converted with
   [Int32.of_int] and shifted to bit [k]: its fields are the values, each
   up to the bit of the next, [top] above the last. *)

let next (top:nat) (ps:list ipiece32) : nat =
  match ps with [] -> top | (_, k) :: _ -> k

let rec ufit (top:nat) (ps:list ipiece32) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t ->
      next top t <= top /\ 0 <= c /\ ufit top t /\
      (if k < next top t then c < pow2 (next top t - k) else False)

let rec ufields (w:Prims.int) (top:nat) (ps:list ipiece32) : Tot prop (decreases ps) =
  match ps with
  | [] -> True
  | (c, k) :: t ->
      (if k < next top t then R.field w k (next top t - k) == c else True) /\ ufields w top t

let rec usum (ps:list ipiece32) : Tot Prims.int (decreases ps) =
  match ps with [] -> 0 | (c, k) :: t -> c * pow2 k + usum t

#push-options "--fuel 1 --ifuel 1 --z3rlimit 40"
(* The pieces' sum: below [top], a multiple of the bit of the first. *)
let rec usum_range (top:nat) (ps:list ipiece32)
  : Lemma (requires ufit top ps)
          (ensures 0 <= usum ps /\ usum ps < pow2 top /\ usum ps % pow2 (next top ps) == 0)
          (decreases ps)
  = match ps with
    | [] -> M.small_mod 0 (pow2 top)
    | (c, k) :: t ->
        let k' = next top t in
        usum_range top t;
        M.pow2_plus (k' - k) k;
        M.lemma_mult_le_right (pow2 k) c (pow2 (k' - k) - 1);
        M.pow2_le_compat top k';
        (* usum t is a multiple of 2^k', so of 2^k *)
        M.pow2_le_compat k' k;
        M.pow2_plus (k' - k) k;
        M.lemma_div_mod (usum t) (pow2 k');
        M.paren_mul_right (usum t / pow2 k') (pow2 (k' - k)) (pow2 k);
        M.lemma_mod_plus (c * pow2 k) (usum t / pow2 k' * pow2 (k' - k)) (pow2 k);
        M.cancel_mul_mod c (pow2 k);
        (* below 2^top: c 2^k < 2^k', usum t < 2^top, usum t a multiple of 2^k' *)
        if t = [] then ()
        else begin
          let u = usum t / pow2 k' in
          M.lemma_div_lt_nat (usum t) top k';
          M.pow2_plus (top - k') k';
          M.lemma_mult_le_right (pow2 k') u (pow2 (top - k') - 1)
        end

(* The fields of [a + usum ps], [a] the pieces below them. *)
let rec usum_fields (a:Prims.int) (top:nat) (ps:list ipiece32)
  : Lemma (requires ufit top ps /\ 0 <= a /\ a < pow2 (next top ps))
          (ensures ufields (a + usum ps) top ps)
          (decreases ps)
  = match ps with
    | [] -> ()
    | (c, k) :: t ->
        let k' = next top t in
        usum_range top t;
        let x = a + c * pow2 k in
        M.pow2_plus (k' - k) k;
        M.lemma_mult_le_right (pow2 k) c (pow2 (k' - k) - 1);
        assert (0 <= x /\ x < pow2 k');
        usum_fields x top t;
        (* the field at k *)
        R.field_def (x + usum t) k (k' - k);
        M.lemma_div_mod (usum t) (pow2 k');
        M.lemma_mod_plus x (usum t / pow2 k') (pow2 k');
        M.small_mod x (pow2 k');
        M.lemma_div_plus a c (pow2 k);
        M.small_div a (pow2 k)

(* A word of pieces or'ed from the lowest up is their sum. *)
let rec word32_usum (acc:P.int32) (top:nat) (ps:list ipiece32)
  : Lemma (requires top <= 32 /\ ufit top ps /\ acc < pow2 (next top ps))
          (ensures word32 acc (of_ints ps) == acc + usum ps)
          (decreases ps)
  = match ps with
    | [] -> ()
    | (c, k) :: t ->
        let k' = next top t in
        small32 c k' k;
        M.pow2_plus (k' - k) k;
        M.lemma_mult_le_right (pow2 k) c (pow2 (k' - k) - 1);
        M.pow2_le_compat 32 k';
        R.pow2_32 ();
        let s = shifted32 (R.int32_of_int c, k) in
        if k > 0 then begin
          reveal_opaque (`%R.int32_shift_left) (R.int32_shift_left c k);
          M.small_mod (c * pow2 k) (pow2 32);
          reveal_opaque (`%R.int32_logor) (R.int32_logor acc s);
          M.cancel_mul_mod c (pow2 k);
          U.logor_commutative #32 acc s;
          U.logor_disjoint #32 s acc k
        end else begin
          (* nothing below the lowest piece *)
          assert_norm (pow2 0 == 1);
          reveal_opaque (`%R.int32_logor) (R.int32_logor acc s);
          U.logor_commutative #32 acc s;
          U.logor_lemma_1 #32 s
        end;
        word32_usum (R.int32_logor acc s) top t
#pop-options

(* The fields of a word of [int] values a little-endian writer stores as an
   [int32], the first [(c, k)] the lowest: each bound it requires is
   normalised to its literal. *)
let word32_fields_le (c:P.int) (k:nat{k < 32}) (ps:list ipiece32)
  : Lemma (requires norm [delta_only [`%ufit; `%next; `%pow2]; zeta; iota; primops] (ufit 32 ((c, k) :: ps)))
          (ensures norm [delta_only [`%ufields; `%next; `%word32; `%shifted32; `%of_ints]; zeta; iota; primops]
                     (ufields (word32 (shifted32 (R.int32_of_int c, k)) (of_ints ps)) 32 ((c, k) :: ps)))
  = norm_spec [delta_only [`%ufit; `%next; `%pow2]; zeta; iota; primops] (ufit 32 ((c, k) :: ps));
    norm_spec [delta_only [`%ufields; `%next; `%word32; `%shifted32; `%of_ints]; zeta; iota; primops]
      (ufields (word32 (shifted32 (R.int32_of_int c, k)) (of_ints ps)) 32 ((c, k) :: ps));
    let k' = next 32 ps in
    small32 c k' k;
    M.pow2_plus (k' - k) k;
    M.lemma_mult_le_right (pow2 k) c (pow2 (k' - k) - 1);
    R.pow2_32 ();
    M.pow2_le_compat 32 k';
    let s = shifted32 (R.int32_of_int c, k) in
    if k > 0 then begin
      reveal_opaque (`%R.int32_shift_left) (R.int32_shift_left c k);
      M.small_mod (c * pow2 k) (pow2 32)
    end else assert_norm (pow2 0 == 1);
    word32_usum s 32 ps;
    usum_fields 0 32 ((c, k) :: ps)
#pop-options
