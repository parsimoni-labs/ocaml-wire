module WireGen.NarrowRuntime

(* The operators of WireGen.Runtime that answer an [int], at the width of
   the host that loads a generated module: WireGen.Narrow's [int], of
   WireGen.Width.int_size bits. The carriers, the loads, the stores and the
   [int32] and [int64] operations of WireGen.Runtime do not depend on that
   width. *)

module N = WireGen.Narrow
module R = WireGen.Runtime
module W = WireGen.Width
module U = FStar.UInt
module M = FStar.Math.Lemmas

(* The carrier of an unsigned field of up to 63 bits is an [int] of the
   host: of 31 or 32 bits here. *)
type uint63 = x:N.int{0 <= x}

(* [-] wraps, its value exact where it fits, as WireGen.Runtime's does. *)
[@@"opaque_to_smt"]
let sub (a b:N.int) : r:N.int{N.fits (a - b) ==> r == a - b} =
  if N.fits (a - b) then N.wrap_exact (a - b);
  N.wrap (a - b)

(* [/] of a dividend that is not negative by a positive divisor: at most
   the dividend, so it fits. *)
let div (a b:N.int)
  : Pure N.int (requires a >= 0 /\ b > 0)
               (ensures fun r -> r == R.tdiv a b /\ 0 <= r /\ r <= a)
  = M.euclidean_division_definition a b;
    M.lemma_mult_le_left (a / b) 1 b;
    R.tdiv a b

(* [mod] of a dividend that is not negative by a positive divisor. *)
let rem (a b:N.int)
  : Pure N.int (requires a >= 0 /\ b > 0)
               (ensures fun r -> r == R.trem a b /\ 0 <= r /\ r < b)
  = R.rem a b

let sign_pattern (a:N.int) : Lemma ((a < 0) <==> N.pattern a > N.max_int)
  = if a >= 0 then N.pattern_nonneg a else N.pattern_neg a

(* [lor] on the patterns: negative exactly where an operand is, as the one
   test of a frame reads it. *)
[@@"opaque_to_smt"]
let lor (a b:N.int) : r:N.int{r < 0 <==> (a < 0 \/ b < 0)} =
  let pa = N.pattern a in
  let pb = N.pattern b in
  let r = U.logor #W.int_size pa pb in
  sign_pattern a; sign_pattern b;
  N.width (); N.half ();
  U.lemma_msb_pow2 #W.int_size pa;
  U.lemma_msb_pow2 #W.int_size pb;
  U.lemma_msb_pow2 #W.int_size r;
  U.logor_definition #W.int_size pa pb 0;
  N.of_pattern r

(* [lor] is 0 only of two zeros: the test a writer makes that no value it
   takes has a bit its mask clears. *)
let lor_zero (a b:N.int)
  : Lemma (requires lor a b == 0) (ensures a == 0 /\ b == 0) [SMTPat (lor a b)]
  = reveal_opaque (`%lor) (lor a b);
    let pa = N.pattern a in
    let pb = N.pattern b in
    N.width ();
    U.logor_ge #W.int_size pa pb;
    if a >= 0 then N.pattern_nonneg a else N.pattern_neg a;
    if b >= 0 then N.pattern_nonneg b else N.pattern_neg b

(* A mask that keeps nothing of an [lor] keeps nothing of either operand:
   the test a writer makes that none of the values of a word's fields has
   a bit their mask clears, those of one width or'ed together. *)
let land_lor_zero (a b m:N.int)
  : Lemma (requires N.land (lor a b) m == 0)
          (ensures N.land a m == 0 /\ N.land b m == 0)
          [SMTPat (N.land (lor a b) m)]
  = reveal_opaque (`%lor) (lor a b);
    let pa = N.pattern a in
    let pb = N.pattern b in
    let pm = N.pattern m in
    let r = U.logor #W.int_size pa pb in
    N.pattern_of_pattern r;
    N.land_def (lor a b) m;
    N.land_def a m;
    N.land_def b m;
    N.width ();
    assert (U.logand #W.int_size r pm == U.zero W.int_size);
    let bit (i:nat{i < W.int_size})
      : Lemma (U.nth (U.logand #W.int_size pa pm) i = U.nth (U.zero W.int_size) i /\
               U.nth (U.logand #W.int_size pb pm) i = U.nth (U.zero W.int_size) i)
      = U.logand_definition #W.int_size pa pm i;
        U.logand_definition #W.int_size pb pm i;
        U.logand_definition #W.int_size r pm i;
        U.logor_definition #W.int_size pa pb i;
        U.zero_nth_lemma #W.int_size i
    in
    FStar.Classical.forall_intro bit;
    U.nth_lemma #W.int_size (U.logand #W.int_size pa pm) (U.zero W.int_size);
    U.nth_lemma #W.int_size (U.logand #W.int_size pb pm) (U.zero W.int_size)

(* WireGen.Runtime's [window], of positions of this width: the error's
   position, an [int] of this width, wraps at it. *)
let window (validate:(b:N.buf -> o:N.int{o == 0} -> R.result unit R.error))
    (min_size:N.int) (buf:N.buf) (off len:N.int) : R.error =
  let length = FStar.Seq.length buf in
  if off < 0 || off > length then
    { R.at = off; R.field = []; R.kind = R.Unexpected_eof min_size 0 }
  else if len < 0 || len > length - off then
    { R.at = off; R.field = []; R.kind = R.Unexpected_eof min_size (length - off) }
  else
    match validate (FStar.Seq.slice buf off (off + len)) 0 with
    | R.Error e -> { e with R.at = N.wrap (e.R.at + off) }
    | R.Ok _ ->
        { R.at = off; R.field = []; R.kind = R.Trailing_bytes (length - off) }

(* WireGen.Runtime's [framed], of positions of this width. *)
let framed (at expected got:N.int) (r:R.result N.int R.error) : R.result N.int R.error =
  match r with
  | R.Error e ->
      if got < expected && R.is_eof e then
        R.Error ({ R.at = at; R.field = [];
                   R.kind = R.Unexpected_eof expected (if got < 0 then 0 else got) })
      else r
  | _ -> r
