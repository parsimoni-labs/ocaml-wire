module WireGen.Loop

(* Written once for every codec with a list of elements that have checks:
   the loop a generated scanner runs over them ([elems]), the test of each
   element the reading states ([all]), and 3D's list of them, which holds
   where the parser of each element holds of its own bytes ([fldata_all]).
   Z3 takes the loop for the test and the test of two equal functions for
   one another (SMTPat). *)

module LP = LowParse.Spec.Base
module LL = LowParse.Spec.List
module LF = LowParse.Spec.FLData
module M = FStar.Math.Lemmas
module Seq = FStar.Seq

(* The start of an element of [k] bytes from [lo] that ends by [n], and of
   the elements left from there. *)
type at (lo n:int) (k:pos) = i:int{lo <= i /\ i + k <= n /\ (i - lo) % k == 0}
type from (lo n:int) (k:pos) = i:int{lo <= i /\ i <= n /\ (i - lo) % k == 0}

(* The bytes of whole elements of [k] bytes from [lo] up to [n]. *)
type whole (lo n:int) (k:pos) = squash (lo <= n /\ (n - lo) % k == 0)

let step_in (lo n:int) (k:pos) (i:int)
  : Lemma (requires lo <= i /\ i < n /\ (i - lo) % k == 0 /\ (n - lo) % k == 0)
          (ensures i + k <= n /\ (i + k - lo) % k == 0)
  = M.lemma_div_exact (n - lo) k;
    M.lemma_div_exact (i - lo) k;
    let a = (n - lo) / k in
    let b = (i - lo) / k in
    M.distributivity_sub_left a b k;
    if a - b <= 0 then M.lemma_mult_le_right k (a - b) 0;
    M.lemma_mult_le_right k 1 (a - b);
    M.lemma_mod_plus (i - lo) 1 k

(* Whether [f] holds of each element from [i]. *)
let rec all (lo n:int) (k:pos) (w:whole lo n k) (f:at lo n k -> bool) (i:from lo n k)
  : Tot bool (decreases (n - i))
  = if i < n then begin
      step_in lo n k i;
      f i && all lo n k w f (i + k)
    end
    else true

(* The scanner's loop over the elements from [i], from [ok] true: it stops
   at the first [f] refuses, answering its start and [false], or at [n],
   answering [true], as the generated
   [while !ok && !i < n do if f !i then i := !i + k else ok := false done]. *)
let rec elems (lo n:int) (k:pos) (w:whole lo n k) (f:at lo n k -> bool) (i:from lo n k)
  : Tot (r:(int & bool){lo <= fst r /\ fst r <= n /\ (fst r - lo) % k == 0 /\
                       (snd r ==> fst r == n) /\ (not (snd r) ==> fst r + k <= n)})
        (decreases (n - i))
  = if i < n then begin
      step_in lo n k i;
      if f i then elems lo n k w f (i + k) else (i, false)
    end
    else (i, true)

let rec elems_all (lo n:int) (k:pos) (w:whole lo n k) (f:at lo n k -> bool) (i:from lo n k)
  : Lemma (ensures snd (elems lo n k w f i) == all lo n k w f i)
          (decreases (n - i))
          [SMTPat (elems lo n k w f i)]
  = if i < n then begin
      step_in lo n k i;
      if f i then elems_all lo n k w f (i + k)
    end

let rec all_ext (lo n:int) (k:pos) (w:whole lo n k) (f g:at lo n k -> bool) (i:from lo n k)
  : Lemma (requires forall (j:at lo n k). f j == g j)
          (ensures all lo n k w f i == all lo n k w g i)
          (decreases (n - i))
          [SMTPat (all lo n k w f i); SMTPat (all lo n k w g i)]
  = if i < n then begin
      step_in lo n k i;
      all_ext lo n k w f g (i + k)
    end

(* {2 3D's list} *)

(* [all] of a ghost test, as a parser's is. *)
let rec holds (lo n:int) (k:pos) (w:whole lo n k) (f:at lo n k -> GTot bool) (i:from lo n k)
  : GTot bool (decreases (n - i))
  = if i < n then begin
      step_in lo n k i;
      f i && holds lo n k w f (i + k)
    end
    else true

let rec holds_all (lo n:int) (k:pos) (w:whole lo n k) (f:at lo n k -> GTot bool)
  (g:at lo n k -> bool) (i:from lo n k)
  : Lemma (requires forall (j:at lo n k). f j == g j)
          (ensures holds lo n k w f i == all lo n k w g i)
          (decreases (n - i))
          [SMTPat (holds lo n k w f i); SMTPat (all lo n k w g i)]
  = if i < n then begin
      step_in lo n k i;
      holds_all lo n k w f g (i + k)
    end

(* A parser that takes a constant number of bytes, at least one, and no
   more. *)
let const_size (kd:LP.parser_kind) =
  kd.LP.parser_kind_subkind == Some LP.ParserStrong /\
  kd.LP.parser_kind_low > 0 /\ kd.LP.parser_kind_high == Some kd.LP.parser_kind_low

(* Whether [p] holds of the [k] bytes at [e] of [s]. *)
let parsed #kd #t (p:LP.parser kd t) (s:LP.bytes) (lo:nat) (n:int) (k:pos{n <= Seq.length s})
  (e:at lo n k) : GTot bool =
  Some? (LP.parse p (Seq.slice s e (e + k)))

let rec holds_shift #kd #t (p:LP.parser kd t) (s:LP.bytes) (a:nat) (lo:nat) (n:nat)
  (k:pos{a + n <= Seq.length s}) (w:whole lo n k) (i:from lo n k)
  : Lemma (ensures holds lo n k w (parsed p (Seq.slice s a (Seq.length s)) lo n k) i ==
                   holds (a + lo) (a + n) k () (parsed p s (a + lo) (a + n) k) (a + i))
          (decreases (n - i))
          [SMTPat (holds lo n k w (parsed p (Seq.slice s a (Seq.length s)) lo n k) i)]
  = if i < n then begin
      step_in lo n k i;
      Seq.slice_slice s a (Seq.length s) i (i + k);
      holds_shift p s a lo n k w (i + k)
    end

(* Whether the [n] bytes of [s] are there and are elements of [p], each
   one [p] holds of. *)
let each #kd #t (p:LP.parser kd t) (n:nat) (s:LP.bytes)
  : Ghost bool (requires const_size kd) (ensures fun _ -> True) =
  let k = kd.LP.parser_kind_low in
  n <= Seq.length s && n % k = 0 && holds 0 n k () (parsed p s 0 n k) 0

let rec list_holds (#kd:LP.parser_kind{const_size kd}) #t (p:LP.parser kd t)
  (s:LP.bytes) (lo n:nat) (w:whole lo n kd.LP.parser_kind_low)
  (i:from lo n kd.LP.parser_kind_low)
  : Lemma (requires n <= Seq.length s)
          (ensures (Some? (LP.parse (LL.parse_list p) (Seq.slice s i n)) <==>
                    holds lo n kd.LP.parser_kind_low w (parsed p s lo n kd.LP.parser_kind_low) i))
          (decreases (n - i))
  = let k = kd.LP.parser_kind_low in
    let y = Seq.slice s i n in
    LL.parse_list_eq' p y;
    LP.parser_kind_prop_equiv kd p;
    if i < n then begin
      step_in lo n k i;
      let x = Seq.slice s i (i + k) in
      let rest = Seq.slice s (i + k) n in
      assert (Seq.equal (Seq.slice y 0 k) x);
      assert (Seq.equal (Seq.slice y k (Seq.length y)) rest);
      (match LP.parse p x with
       | Some _ -> LP.parse_strong_prefix p x y
       | None ->
         (match LP.parse p y with
          | Some _ -> LP.parse_strong_prefix p y x
          | None -> ()));
      list_holds p s lo n w (i + k)
    end

(* 3D's list of [n] bytes of elements of [p] at the start of [s]: it holds
   exactly where they are there, a whole number of elements, each one [p]
   holds of, and takes them. *)
let fldata_all #kd #t (p:LP.parser kd t) (n:nat) (s:LP.bytes)
  : Lemma (requires const_size kd)
          (ensures (let r = LP.parse (LF.parse_fldata (LL.parse_list p) n) s in
                    (Some? r <==> each p n s) /\
                    (match r with Some (_, c) -> c == n | None -> True)))
  = let k = kd.LP.parser_kind_low in
    let l = LL.parse_list p in
    LP.parser_kind_prop_equiv (LL.parse_list_kind kd.LP.parser_kind_injective) l;
    if n <= Seq.length s then begin
      if n % k = 0 then list_holds p s 0 n () 0
      else begin
        (* A list of elements of [k] bytes each takes a multiple of [k]. *)
        match LP.parse l (Seq.slice s 0 n) with
        | Some (v, _) ->
          LL.list_length_constant_size_parser_correct p (Seq.slice s 0 n);
          M.cancel_mul_mod (List.Tot.length v) k
        | None -> ()
      end
    end
