module Plan.Expr

(* Integer expressions of a plan, their value in the native int, and the
   interval analysis the planner decides plain arithmetic with
   (Ranges.range, Ranges.corners). *)


(* OCaml's native int on a 64-bit host. *)
let max_int : int = pow2 62 - 1
let min_int : int = - (pow2 62)
let in_int (x:int) : bool = min_int <= x && x <= max_int

(* OCaml's wrapping [+] on the native int. *)
let wrap (x:int) : int = ((x + pow2 62) % pow2 63) - pow2 62

let wrap_id (x:int) : Lemma (requires in_int x) (ensures wrap x == x) =
  FStar.Math.Lemmas.small_mod (x + pow2 62) (pow2 63);
  FStar.Math.Lemmas.pow2_double_sum 62

(* Sys.max_string_length on a 64-bit host: no Bytes is longer, and
   Codec_seal.add_min_size keeps a record's fixed bytes below it. *)
let max_string_length : int = pow2 57 - 9

let max_string_length_small () : Lemma (0 < max_string_length /\ 2 * max_string_length <= max_int) =
  assert_norm (0 < max_string_length /\ 2 * max_string_length <= max_int)

(* Ranges.extent: the sum of two generation-time extents, which stops at
   [Sys.max_string_length + 1], past any bytes. *)
let extent (a b:nat) : nat =
  if a + b > max_string_length then max_string_length + 1 else a + b

type var = nat
type env = var -> int
let upd (en:env) (v:var) (x:int) (w:var) : int = if w = v then x else en w

(* The variables bound at a point of the plan. *)
type scope = var -> bool
let extend (sc:scope) (v:var) (w:var) : bool = w = v || sc w

type expr =
  | Lit : int -> expr
  | V : var -> expr
  | Add : expr -> expr -> expr
  | Sub : expr -> expr -> expr
  | Mul : expr -> expr -> expr
  | Shl : expr -> nat -> expr
  (* Lower_walk_terms.unsigned_divide: [quot] and [rem] below. *)
  | Div : expr -> expr -> expr
  | Rem : expr -> expr -> expr
  (* [Low a k] is the low [k] bits of [a], a cast to an unsigned type of
     [k] bits ([a land (2^k - 1)]). *)
  | Low : expr -> nat -> expr

(* A quotient as the generated code computes it (Lower_walk_terms.unsigned_divide): OCaml's
   [/], which rounds towards zero, and 0 where the divisor is 0, which the
   code tests unless the ranges prove the divisor positive
   ([divides_plain]). Codec.make refuses a divisor that can be zero where its
   checks run in order, so in a walk the codec divides by no zero either.
   The solver sees these three only where a lemma below reveals them: the
   proofs about walks need none of their arithmetic. *)
[@@"opaque_to_smt"]
let quot (x y:int) : int =
  if y = 0 then 0
  else if x >= 0 then (if y > 0 then x / y else - (x / (- y)))
  else (if y > 0 then - ((- x) / y) else (- x) / (- y))

(* OCaml's [mod], of the sign of [x], and 0 where the divisor is 0. *)
[@@"opaque_to_smt"]
let rem (x y:int) : int = if y = 0 then 0 else x - y * quot x y

(* The low [k] bits of [x]. *)
[@@"opaque_to_smt"]
let low (x:int) (k:nat) : int = x % pow2 k

(* The mathematical value. *)
let rec eval (en:env) (e:expr) : int =
  match e with
  | Lit n -> n
  | V v -> en v
  | Add a b -> eval en a + eval en b
  | Sub a b -> eval en a - eval en b
  | Mul a b -> eval en a * eval en b
  | Shl a k -> eval en a * pow2 k
  | Div a b -> quot (eval en a) (eval en b)
  | Rem a b -> rem (eval en a) (eval en b)
  | Low a k -> low (eval en a) k

let chk (x:int) : option int = if in_int x then Some x else None

(* The value in the native int: [None] when it or any intermediate value
   leaves it. This is the checked arithmetic of Wire_runtime.Arith; a plain
   operation is only correct where this is [Some]. *)
let rec ev (en:env) (e:expr) : option int =
  match e with
  | Lit n -> chk n
  | V v -> chk (en v)
  | Add a b -> (match ev en a, ev en b with Some x, Some y -> chk (x + y) | _ -> None)
  | Sub a b -> (match ev en a, ev en b with Some x, Some y -> chk (x - y) | _ -> None)
  | Mul a b -> (match ev en a, ev en b with Some x, Some y -> chk (x * y) | _ -> None)
  | Shl a k -> (match ev en a with Some x -> chk (x * pow2 k) | None -> None)
  | Div a b -> (match ev en a, ev en b with Some x, Some y -> chk (quot x y) | _ -> None)
  | Rem a b -> (match ev en a, ev en b with Some x, Some y -> chk (rem x y) | _ -> None)
  | Low a k -> (match ev en a with Some x -> chk (low x k) | None -> None)

let rec ev_eval (en:env) (e:expr)
  : Lemma (match ev en e with Some x -> x == eval en e /\ in_int x | None -> True)
  = match e with
    | Lit _ | V _ -> ()
    | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> ev_eval en a; ev_eval en b
    | Shl a _ | Low a _ -> ev_eval en a

let rec closed (sc:scope) (e:expr) : bool =
  match e with
  | Lit _ -> true
  | V v -> sc v
  | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> closed sc a && closed sc b
  | Shl a _ | Low a _ -> closed sc a

let rec closed_extend (sc:scope) (v:var) (e:expr)
  : Lemma (requires closed sc e) (ensures closed (extend sc v) e)
  = match e with
    | Lit _ | V _ -> ()
    | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> closed_extend sc v a; closed_extend sc v b
    | Shl a _ | Low a _ -> closed_extend sc v a

(* Binding a variable the expression does not mention leaves its value. *)
let rec eval_upd (sc:scope) (en:env) (v:var) (x:int) (e:expr)
  : Lemma (requires closed sc e /\ not (sc v))
          (ensures eval (upd en v x) e == eval en e /\ ev (upd en v x) e == ev en e)
  = match e with
    | Lit _ | V _ -> ()
    | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> eval_upd sc en v x a; eval_upd sc en v x b
    | Shl a _ | Low a _ -> eval_upd sc en v x a

let rec closed_mono (sc sc':scope) (e:expr)
  : Lemma (requires closed sc e /\ (forall (v:var). sc v ==> sc' v)) (ensures closed sc' e)
  = match e with
    | Lit _ | V _ -> ()
    | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> closed_mono sc sc' a; closed_mono sc sc' b
    | Shl a _ | Low a _ -> closed_mono sc sc' a

(* Two environments that agree on the variables an expression reads give it
   the same value. *)
let rec ev_agree (sc:scope) (en en':env) (e:expr)
  : Lemma (requires closed sc e /\ (forall (v:var). sc v ==> en' v == en v))
          (ensures ev en' e == ev en e /\ eval en' e == eval en e)
  = match e with
    | Lit _ | V _ -> ()
    | Add a b | Sub a b | Mul a b | Div a b | Rem a b -> ev_agree sc en en' a; ev_agree sc en en' b
    | Shl a _ | Low a _ -> ev_agree sc en en' a

(* {1 Ranges} *)

type ranges = var -> option (int & int)

(* Every range holds of the environment and lies in the native int. *)
let sound_ranges (r:ranges) (en:env) : prop =
  forall (v:var). match r v with
             | Some (lo, hi) -> in_int lo /\ in_int hi /\ lo <= en v /\ en v <= hi
             | None -> True

let both (a b:int) : option (int & int) =
  if in_int a && in_int b then Some (a, b) else None

(* The interval of [e], or [None] when it may leave the native int. The
   planner also bounds products by their corners; the model leaves a product
   of two non-literals unbounded, which only makes it decide less. *)
let rec range (r:ranges) (e:expr) : option (int & int) =
  match e with
  | Lit n -> both n n
  | V v -> (match r v with Some (lo, hi) -> both lo hi | None -> None)
  | Add a b ->
    (match range r a, range r b with
     | Some (l1, h1), Some (l2, h2) -> both (l1 + l2) (h1 + h2)
     | _ -> None)
  | Sub a b ->
    (match range r a, range r b with
     | Some (l1, h1), Some (l2, h2) -> both (l1 - h2) (h1 - l2)
     | _ -> None)
  | Mul (Lit c) (Lit d) -> if in_int c && in_int d then both (c * d) (c * d) else None
  | Mul _ _ -> None
  | Shl a k ->
    (match range r a with
     | Some (lo, hi) -> both (lo * pow2 k) (hi * pow2 k)
     | None -> None)
  (* Ranges.range: a quotient of a dividend that is not negative, by a
     divisor that is positive, or by one that may be zero, where the code
     answers 0. *)
  | Div a b ->
    (match range r a, range r b with
     | Some (lo, hi), Some (lo', hi') ->
       if lo >= 0 && lo' > 0 && hi' > 0 then both (lo / hi') (hi / lo')
       else if lo >= 0 && lo' >= 0 then both 0 hi
       else None
     | _ -> None)
  | Rem a b ->
    (match range r a, range r b with
     | Some (lo, hi), Some (lo', hi') ->
       if lo >= 0 && lo' > 0 then both 0 (if hi < hi' - 1 then hi else hi' - 1)
       else if lo >= 0 && lo' >= 0 then both 0 hi
       else None
     | _ -> None)
  (* Ranges.range gives a cast its type's range whatever it casts; the
     model, whose ranges also say the value stays in the native int, only
     where what it casts does. *)
  | Low a k -> (match range r a with Some _ -> both 0 (pow2 k - 1) | None -> None)

(* A quotient shrinks as its divisor grows. *)
let div_antitone (x:nat) (y:Prims.pos) (z:Prims.pos)
  : Lemma (requires y <= z) (ensures x / z <= x / y)
  = let q = x / z in
    FStar.Math.Lemmas.euclidean_division_definition x z;
    FStar.Math.Lemmas.lemma_mult_le_left q y z;
    FStar.Math.Lemmas.lemma_div_le (q * y) x y;
    FStar.Math.Lemmas.cancel_mul_div q y

(* The quotient and the remainder of a dividend that is not negative by a
   positive divisor are F*'s, and lie between 0 and the dividend. *)
let quot_rem_nat (x:nat) (y:Prims.pos)
  : Lemma (quot x y == x / y /\ rem x y == x % y /\
           0 <= x / y /\ x / y <= x /\ 0 <= x % y /\ x % y < y /\ x % y <= x)
  = reveal_opaque (`%quot) quot;
    reveal_opaque (`%rem) rem;
    FStar.Math.Lemmas.euclidean_division_definition x y;
    div_antitone x 1 y

(* By 0 both are the 0 the code answers. *)
let quot_rem_zero (x:int) : Lemma (quot x 0 == 0 /\ rem x 0 == 0)
  = reveal_opaque (`%quot) quot;
    reveal_opaque (`%rem) rem

let low_range (x:int) (k:nat) : Lemma (0 <= low x k /\ low x k < pow2 k)
  = reveal_opaque (`%low) low;
    FStar.Math.Lemmas.lemma_mod_lt x (pow2 k)

let rec range_sound (r:ranges) (en:env) (e:expr)
  : Lemma (requires sound_ranges r en)
          (ensures (match range r e with
                    | Some (lo, hi) ->
                      ev en e == Some (eval en e) /\ lo <= eval en e /\ eval en e <= hi
                    | None -> True))
  = match e with
    | Lit _ -> ()
    | V v -> ()
    | Add a b | Sub a b -> range_sound r en a; range_sound r en b
    | Mul _ _ -> ()
    | Shl a k ->
      range_sound r en a;
      (match range r a with
       | Some (lo, hi) ->
         FStar.Math.Lemmas.lemma_mult_le_right (pow2 k) lo (eval en a);
         FStar.Math.Lemmas.lemma_mult_le_right (pow2 k) (eval en a) hi
       | None -> ())
    | Div a b ->
      range_sound r en a; range_sound r en b;
      (match range r a, range r b with
       | Some (lo, hi), Some (lo', hi') ->
         let x = eval en a in
         let y = eval en b in
         if lo >= 0 && lo' > 0 && hi' > 0 then begin
           quot_rem_nat x y;
           FStar.Math.Lemmas.lemma_div_le lo x hi';
           div_antitone x y hi';
           div_antitone x lo' y;
           FStar.Math.Lemmas.lemma_div_le x hi lo'
         end
         else if lo >= 0 && lo' >= 0 then (if y = 0 then quot_rem_zero x else quot_rem_nat x y)
         else ()
       | _ -> ())
    | Rem a b ->
      range_sound r en a; range_sound r en b;
      (match range r a, range r b with
       | Some (lo, hi), Some (lo', hi') ->
         let x = eval en a in
         let y = eval en b in
         if lo >= 0 && lo' >= 0 then (if y = 0 then quot_rem_zero x else quot_rem_nat x y) else ()
       | _ -> ())
    | Low a k ->
      range_sound r en a;
      low_range (eval en a) k

(* [e] can be written as plain arithmetic: the ranges keep it, and every
   intermediate value, inside the native int (no [ov] in Lower_walk_terms.expr). *)
let fits (r:ranges) (e:expr) : bool = Some? (range r e)

let fits_ev (r:ranges) (en:env) (e:expr)
  : Lemma (requires sound_ranges r en /\ fits r e) (ensures ev en e == Some (eval en e))
  = range_sound r en e

(* Lower_walk_terms.unsigned_divide writes a division or a remainder with no test of its
   divisor where the ranges prove the divisor positive: it is then not
   zero, so the plain operation divides by no zero and is [quot] or [rem]. *)
let divides_plain (r:ranges) (b:expr) : bool =
  match range r b with Some (lo, _) -> lo > 0 | None -> false

let divides_plain_ok (r:ranges) (en:env) (b:expr)
  : Lemma (requires sound_ranges r en /\ divides_plain r b)
          (ensures ev en b == Some (eval en b) /\ eval en b > 0)
  = range_sound r en b
