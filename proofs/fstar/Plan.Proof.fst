module Plan.Proof

(* The code the emitter writes runs as the codec does, with or without the O1
   rewrites, and never reads outside its window nor wraps an operation. *)

open FStar.List.Tot
open Plan.Expr
open Plan.Sum
open Plan.Scan

#set-options "--fuel 1 --ifuel 1 --z3rlimit 40"

(* {1 The invariant of a walk} *)

let fact_holds (en:env) (a b:expr) : prop =
  match ev en a, ev en b with Some x, Some y -> x >= y | _ -> False

let rec facts_ok (sc:scope) (en:env) (fs:list (expr & expr)) : prop =
  match fs with
  | [] -> True
  | (a, b) :: r -> closed sc a /\ closed sc b /\ fact_holds en a b /\ facts_ok sc en r

let bound_holds (len:int) (en:env) (s:expr) (q:pos) : prop =
  match ev en s with Some k -> k >= 0 /\ posval en q + k <= len | None -> False

let rec bounded_ok (sc:scope) (len:int) (en:env) (bs:list (expr & pos)) : prop =
  match bs with
  | [] -> True
  | (s, q) :: r -> closed sc s /\ pos_closed sc q /\ bound_holds len en s q /\ bounded_ok sc len en r

let sums_ok (w:st) (en:env) : prop =
  forall (v:var). match w.sums v with
             | Some s -> w.sc v /\ closed_sum w.sc s /\ unique s.terms /\ eval_sum en s == en v
             | None -> True

let pos_ok (w:st) (en:env) : prop =
  pos_closed w.sc w.p /\
  (match w.p.pv with Some v -> 0 <= en v /\ en v <= max_int | None -> True)

let inv (len:nat) (lim:var) (w:st) (en:env) (pending:bool) : prop =
  len <= max_string_length /\ len <= max_int /\
  w.sc lim /\ en lim == len /\
  sound_ranges w.rg en /\
  facts_ok w.sc en w.facts /\
  sums_ok w en /\
  bounded_ok w.sc len en w.bounded /\
  pos_ok w en /\
  w.known >= 0 /\
  (pending ==> (w.known == 0 /\ w.p.at == 0 /\ Some? w.p.pv)) /\
  (not pending ==> posval en w.p + w.known <= len)

(* {1 Binding a fresh variable} *)

let rec facts_upd (sc:scope) (en:env) (v:var) (x:int) (fs:list (expr & expr))
  : Lemma (requires facts_ok sc en fs /\ not (sc v))
          (ensures facts_ok (extend sc v) (upd en v x) fs)
  = match fs with
    | [] -> ()
    | (a, b) :: r ->
      eval_upd sc en v x a; eval_upd sc en v x b;
      closed_extend sc v a; closed_extend sc v b;
      facts_upd sc en v x r

let rec bounded_upd (sc:scope) (len:int) (en:env) (v:var) (x:int) (bs:list (expr & pos))
  : Lemma (requires bounded_ok sc len en bs /\ not (sc v))
          (ensures bounded_ok (extend sc v) len (upd en v x) bs)
  = match bs with
    | [] -> ()
    | (s, q) :: r ->
      eval_upd sc en v x s; closed_extend sc v s;
      bounded_upd sc len en v x r

let rec facts_mem (sc:scope) (en:env) (fs:list (expr & expr)) (a b:expr)
  : Lemma (requires facts_ok sc en fs /\ mem (a, b) fs) (ensures fact_holds en a b)
  = match fs with [] -> () | (a', b') :: r -> if (a', b') = (a, b) then () else facts_mem sc en r a b

let rec bounded_mem (sc:scope) (len:int) (en:env) (bs:list (expr & pos)) (s:expr) (q:pos)
  : Lemma (requires bounded_ok sc len en bs /\ mem (s, q) bs) (ensures bound_holds len en s q)
  = match bs with [] -> () | (s', q') :: r -> if (s', q') = (s, q) then () else bounded_mem sc len en r s q

let sums_upd (w:st) (en:env) (v:var) (x:int)
  : Lemma (requires sums_ok w en /\ not (w.sc v))
          (ensures (forall (u:var). match w.sums u with
                      | Some s -> extend w.sc v u /\ closed_sum (extend w.sc v) s /\ unique s.terms /\
                                 eval_sum (upd en v x) s == upd en v x u
                      | None -> True))
  = introduce forall (u:var). (match w.sums u with
                      | Some s -> extend w.sc v u /\ closed_sum (extend w.sc v) s /\ unique s.terms /\
                                 eval_sum (upd en v x) s == upd en v x u
                      | None -> True)
    with (match w.sums u with
          | Some s -> eval_terms_upd w.sc en v x s.terms; closed_terms_extend w.sc v s.terms
          | None -> ())

(* {1 Prefixes} *)

let pow2_width (wd:nat{1 <= wd /\ wd <= 7}) : Lemma (pow2 (8 * wd) - 1 <= max_int) =
  FStar.Math.Lemmas.pow2_le_compat 62 (8 * wd)

(* Binding the fields of a prefix keeps the invariant's parts that do not
   depend on the position. *)
let rec bind_fields_ok (len:nat) (lim:var) (rd:reader) (w:st) (en:env) (p:int) (fs:list field) (size:nat)
  : Lemma (requires fields_ok w.sc fs size /\ len <= max_int /\
                    w.sc lim /\ en lim == len /\
                    sound_ranges w.rg en /\ facts_ok w.sc en w.facts /\ sums_ok w en /\
                    bounded_ok w.sc len en w.bounded)
          (ensures (let w' = bind_fields w fs in
                    let en' = read_fields rd en p fs in
                    w'.sc == fields_scope w.sc fs /\
                    w'.sc lim /\ en' lim == len /\
                    sound_ranges w'.rg en' /\ facts_ok w'.sc en' w'.facts /\ sums_ok w' en' /\
                    bounded_ok w'.sc len en' w'.bounded /\
                    w'.facts == w.facts /\ w'.bounded == w.bounded /\ w'.sums == w.sums /\
                    w'.known == w.known /\ w'.p == w.p /\
                    (forall (u:var). w.sc u ==> (w'.sc u /\ en' u == en u))))
          (decreases fs)
  = match fs with
    | [] -> ()
    | f :: r ->
      let x = rd (p + f.off) f.width in
      pow2_width f.width;
      facts_upd w.sc en f.id x w.facts;
      bounded_upd w.sc len en f.id x w.bounded;
      sums_upd w en f.id x;
      let w1 = bind_field w f in
      bind_fields_ok len lim rd w1 (upd en f.id x) p r size

let rec reads_ok (wb:int) (len:nat) (rd:reader) (en:env) (p:int) (fs:list field) (sc:scope) (size:nat)
  : Lemma (requires fields_ok sc fs size /\ 0 <= p /\ p + size <= len)
          (ensures reads wb len rd en p fs == Some (read_fields rd en (wb + p) fs))
          (decreases fs)
  = match fs with
    | [] -> ()
    | f :: r -> reads_ok wb len rd (upd en f.id (rd (wb + p + f.off) f.width)) p r (extend sc f.id) size

let rec ahead_reject (rd:reader) (wb:int) (len:int) (fr:list (int & int & int)) (en:env) (p:int) (l:list node)
  : Lemma (requires p <= len /\ p + ahead l > len)
          (ensures spec rd wb len fr en p l == Reject)
          (decreases l)
  = match l with
    | Prefix fs size :: r ->
      if p + size > len then () else ahead_reject rd wb len fr (read_fields rd en (wb + p) fs) (p + size) r
    | Test c :: r -> (match holds en c with Some true -> ahead_reject rd wb len fr en p r | _ -> ())
    | _ -> ()

(* {1 The windows around the current one} *)

let rec frames_ok (sc:scope) (en:env) (wb len:int) (fs:list frame) : Tot prop (decreases fs) =
  match fs with
  | [] -> True
  | f :: r ->
    sc f.flim /\ en f.flim == f.flen /\ 0 <= f.flen /\ f.flen <= max_string_length /\
    pos_closed sc f.fp /\ f.fp.at == 0 /\ Some? f.fp.pv /\
    (match f.fp.pv with Some v -> 0 <= en v /\ en v <= max_int | None -> True) /\
    (* The current window lies in this one and ends where the code after
       the region resumes: a region cannot borrow bytes from beyond it. *)
    0 <= posval en f.fp - len /\ posval en f.fp <= f.flen /\
    wb == f.fwb + (posval en f.fp - len) /\
    (* The current window's length lies in the range its region opened
       with. *)
    fst f.frg <= len /\ len <= snd f.frg /\
    bounded_ok sc f.flen en f.fbounded /\
    frames_ok sc en f.fwb f.flen r

(* What the codec's walk keeps of the windows around. *)
let rec spec_frames (en:env) (fs:list frame) : Tot (list (int & int & int)) (decreases fs) =
  match fs with [] -> [] | f :: r -> (f.fwb, f.flen, posval en f.fp) :: spec_frames en r

let agrees (sc sc':scope) (en en':env) : prop =
  (forall (v:var). sc v ==> sc' v) /\ (forall (v:var). sc v ==> en' v == en v)

let rec bounded_agree (sc sc':scope) (len:int) (en en':env) (bs:list (expr & pos))
  : Lemma (requires bounded_ok sc len en bs /\ agrees sc sc' en en')
          (ensures bounded_ok sc' len en' bs)
          (decreases bs)
  = match bs with
    | [] -> ()
    | (s, q) :: r -> ev_agree sc en en' s; closed_mono sc sc' s; bounded_agree sc sc' len en en' r

(* Binding variables the windows around do not read keeps them. *)
let rec frames_agree (sc sc':scope) (en en':env) (wb len:int) (fs:list frame)
  : Lemma (requires frames_ok sc en wb len fs /\ agrees sc sc' en en')
          (ensures frames_ok sc' en' wb len fs /\ spec_frames en' fs == spec_frames en fs)
          (decreases fs)
  = match fs with
    | [] -> ()
    | f :: r ->
      bounded_agree sc sc' f.flen en en' f.fbounded;
      (match f.fp.pv with Some v -> assert (en' v == en v) | None -> ());
      frames_agree sc sc' en en' f.fwb f.flen r

(* {1 Spans} *)

#push-options "--fuel 2"
let pos_sum_ok (w:st) (en:env) (expand:bool) (p:pos)
  : Lemma (requires sums_ok w en /\ pos_closed w.sc p)
          (ensures (match pos_sum w expand p with
                    | Some s -> unique s.terms /\ closed_sum w.sc s /\ eval_sum en s == posval en p
                    | None -> True))
  = let var = match p.pv with
      | None -> sum_int 0
      | Some v -> (match w.sums v with Some s -> if expand then s else sum_atom (V v) | None -> sum_atom (V v)) in
    (match p.pv with
     | Some v ->
       assert (match w.sums v with
               | Some s -> w.sc v /\ closed_sum w.sc s /\ unique s.terms /\ eval_sum en s == en v
               | None -> True)
     | None -> ());
    assert (unique var.terms);
    assert (closed_sum w.sc var);
    sum_add_ok en var (sum_int p.at);
    closed_sum_add w.sc var (sum_int p.at)
#pop-options

let used_ok (w:st) (en:env) (expand:bool) (p:pos) (s:expr)
  : Lemma (requires sums_ok w en /\ pos_closed w.sc p)
          (ensures (match pos_sum w expand p, sum_of s with
                    | Some ps, Some n ->
                      (match sum_add ps n with
                       | Some u -> unique u.terms /\ eval_sum en u == posval en p + eval en s
                       | None -> True)
                    | _ -> True))
  = pos_sum_ok w en expand p;
    sum_of_ok en s;
    match pos_sum w expand p, sum_of s with
    | Some ps, Some n -> sum_add_ok en ps n
    | _ -> ()

#push-options "--fuel 2"
let room_ok (en:env) (lim:var) (u:sum)
  : Lemma (requires unique u.terms)
          (ensures (match sum_sub (sum_atom (V lim)) u with
                    | Some d -> eval_sum en d == en lim - eval_sum en u
                    | None -> True))
  = sum_sub_ok en (sum_atom (V lim)) u
#pop-options

(* Emitter.cancelled tests what the plain bound tests. *)
let cancelled_ok (w:st) (en:env) (lim:var) (s:expr)
  : Lemma (requires sums_ok w en /\ pos_closed w.sc w.p /\ sound_ranges w.rg en)
          (ensures (match cancelled w lim s w.p with
                    | Some (l, r) ->
                      ev en l == Some (eval en l) /\ ev en r == Some (eval en r) /\
                      (eval en l > eval en r <==> posval en w.p + eval en s > en lim)
                    | None -> True))
  = used_ok w en false w.p s;
    used_ok w en true w.p s;
    let used (expand:bool) =
      match pos_sum w expand w.p, sum_of s with
      | Some ps, Some n -> sum_add ps n
      | _ -> None in
    (match used false with Some u -> room_ok en lim u | None -> ());
    (match used true with Some u -> room_ok en lim u | None -> ());
    match cancelled w lim s w.p with
    | Some (l, r) ->
      fits_ev w.rg en l; fits_ev w.rg en r;
      let room (u:option sum) = match u with None -> None | Some u -> sum_sub (sum_atom (V lim)) u in
      (match room (used false) with Some d -> sum_fails_ok en d | None -> ());
      (match room (used true) with Some d -> sum_fails_ok en d | None -> ())
    | None -> ()

let nonnegative_ok (w:st) (en:env) (s:expr)
  : Lemma (requires sound_ranges w.rg en /\ facts_ok w.sc en w.facts /\ fits w.rg s /\ nonnegative w s)
          (ensures ev en s == Some (eval en s) /\ eval en s >= 0)
  = range_sound w.rg en s;
    match s with
    | Sub a b ->
      if mem (a, b) w.facts then (facts_mem w.sc en w.facts a b; ev_eval en a; ev_eval en b) else ()
    | _ -> ()

(* The room left after a position, as the code computes it, plain. *)
#push-options "--fuel 3"
let room_value (len:nat) (lim:var) (w:st) (en:env) (pending:bool)
  : Lemma (requires inv len lim w en pending)
          (ensures ev en (room_expr lim w.p) == Some (len - posval en w.p))
  = match w.p.pv with
    | Some v -> assert (en v <= max_int /\ 0 <= en v)
    | None -> ()
#pop-options

let cancelled_value (len:nat) (lim:var) (w:st) (en:env) (pending:bool) (s:expr) (k:int)
  : Lemma (requires inv len lim w en pending /\ ev en s == Some k)
          (ensures (match cancelled w lim s w.p with
                    | Some (l, r) ->
                      (match ev en l, ev en r with
                       | Some x, Some y -> (x > y <==> posval en w.p + k > len)
                       | _ -> False)
                    | None -> True))
  = ev_eval en s; cancelled_ok w en lim s

(* What the bound of a span at the position decides: with the size the code
   binds, it rejects exactly when the codec does, and passing it means the
   span fits. [P > len] only when the bound before was left to this one. *)
let outside_ok (o:opts) (len:nat) (lim:var) (w:st) (en:env) (pending:bool) (s:expr)
  : Lemma (requires inv len lim w en pending /\ closed w.sc s)
          (ensures (let ov = not (fits w.rg s) in
                    let nonneg = not ov && nonnegative w s in
                    match span_size w en s with
                    | Some k ->
                      (match outside o w lim en s ov nonneg k with
                       | Some rej ->
                         (rej <==> (posval en w.p > len \/
                                    (match ev en s with None -> True | Some k' -> k' < 0 \/ posval en w.p + k' > len))) /\
                         (not rej ==> (ev en s == Some k /\ k >= 0))
                       | None -> False)
                    | None -> False))
  = let ov = not (fits w.rg s) in
    let nonneg = not ov && nonnegative w s in
    if not ov then fits_ev w.rg en s;
    if nonneg then nonnegative_ok w en s;
    room_value len lim w en pending;
    match span_size w en s with
    | Some k ->
      if not ov then cancelled_value len lim w en pending s k;
      assert (posval en w.p >= 0)
    | None -> ()

(* The size a span binds when a dispatch already checked its bound. *)
let bounded_size (len:nat) (lim:var) (w:st) (en:env) (pending:bool) (s:expr)
  : Lemma (requires inv len lim w en pending /\ mem (s, w.p) w.bounded)
          (ensures (match ev en s, span_size w en s with
                    | Some k, Some k' -> k == k' /\ k >= 0 /\ posval en w.p + k <= len
                    | _ -> False))
  = bounded_mem w.sc len en w.bounded s w.p;
    if fits w.rg s then fits_ev w.rg en s

let end_range_ok (w:st) (en:env) (s:expr) (k:int)
  : Lemma (requires sound_ranges w.rg en /\ pos_ok w en /\ k >= 0 /\
                    (fits w.rg s ==> ev en s == Some k) /\ in_int k)
          (ensures (let nr = size_range w s in
                    fst nr <= k /\ k <= snd nr /\ in_int (fst nr) /\ in_int (snd nr) /\
                    (match end_range w nr w.p with
                     | Some (lo, hi) -> lo <= posval en w.p + k /\ posval en w.p + k <= hi /\ in_int lo /\ in_int hi
                     | None -> True)))
  = range_sound w.rg en s;
    ev_eval en s

#push-options "--z3rlimit 120 --fuel 1 --ifuel 1"
(* Binding a span keeps the invariant. *)
let bind_span_ok (len:nat) (lim:var) (w:st) (en:env) (pending:bool) (implied:bool) (n e:var) (s:expr) (k:int)
  : Lemma (requires inv len lim w en pending /\ closed w.sc s /\ not (w.sc n) /\ not (w.sc e) /\ n <> e /\
                    k >= 0 /\ in_int k /\ (fits w.rg s ==> ev en s == Some k) /\
                    in_int (posval en w.p + k) /\
                    (not implied ==> posval en w.p + k <= len) /\
                    (implied ==> Some? (end_range w (size_range w s) w.p)))
          (ensures (let ends = end_range w (size_range w s) w.p in
                    let w' = bind_span w implied n e s ends in
                    let en' = upd (upd en n k) e (posval en w.p + k) in
                    inv len lim w' en' (posval en w.p + k > len) /\
                    posval en' w'.p == posval en w.p + k))
  = let x = posval en w.p + k in
    let en1 = upd en n k in
    let en' = upd en1 e x in
    let sc1 = extend w.sc n in
    let ends = end_range w (size_range w s) w.p in
    let w' = bind_span w implied n e s ends in
    end_range_ok w en s k;
    facts_upd w.sc en n k w.facts;
    facts_upd sc1 en1 e x w.facts;
    bounded_upd w.sc len en n k w.bounded;
    bounded_upd sc1 len en1 e x w.bounded;
    sums_upd w en n k;
    sums_upd ({ w with sc = sc1 }) en1 e x;
    pos_sum_ok w en true w.p;
    sum_of_ok en s;
    closed_sum_of w.sc s;
    if fits w.rg s then fits_ev w.rg en s;
    ev_eval en s;
    (match pos_sum w true w.p, sum_of s with
     | Some ps, Some y ->
       sum_add_ok en ps y;
       closed_sum_add w.sc ps y;
       (match sum_add ps y with
        | Some sm ->
          eval_terms_upd w.sc en n k sm.terms;
          closed_terms_extend w.sc n sm.terms;
          eval_terms_upd sc1 en1 e x sm.terms;
          closed_terms_extend sc1 e sm.terms
        | None -> ())
     | _ -> ());
    assert (sums_ok w' en');
    assert (sound_ranges w'.rg en')
#pop-options

(* Binding the size of a tail keeps the invariant: the size is no more
   than a window holds. *)
let bind_tail_ok (len:nat) (lim:var) (w:st) (en:env) (k:var) (j:int)
  : Lemma (requires inv len lim w en false /\ not (w.sc k) /\ 0 <= j /\ j <= len)
          (ensures (let w1 = bind_tail w k in
                    let en1 = upd en k j in
                    inv len lim w1 en1 false /\
                    posval en1 w1.p == posval en w.p /\
                    agrees w.sc w1.sc en en1))
  = let w1 = bind_tail w k in
    let en1 = upd en k j in
    max_string_length_small ();
    facts_upd w.sc en k j w.facts;
    bounded_upd w.sc len en k j w.bounded;
    sums_upd w en k j;
    assert (sums_ok w1 en1);
    assert (sound_ranges w1.rg en1)

(* {1 Where clauses} *)

let refine_ok (len:nat) (lim:var) (w:st) (en:env) (c:cond)
  : Lemma (requires inv len lim w en false /\ cond_closed w.sc c /\ holds en c == Some true)
          (ensures inv len lim (refine w c) en false)
  = match c with
    | Ge a b ->
      ev_eval en a; ev_eval en b;
      let w' = refine w c in
      introduce forall (v:var). (match w'.rg v with
             | Some (lo, hi) -> in_int lo /\ in_int hi /\ lo <= en v /\ en v <= hi
             | None -> True)
      with (match a, b with
            | V x, Lit _ -> assert (match w.rg x with Some (lo, hi) -> lo <= en x /\ en x <= hi | None -> True)
            | Lit _, V x -> assert (match w.rg x with Some (lo, hi) -> lo <= en x /\ en x <= hi | None -> True)
            | _ -> ())
    | Eq _ _ -> ()

(* {1 The theorem} *)

let span_first (sc:scope) (b:list node) (r:list node) (s:expr)
  : Lemma (requires wf sc (b @ (Join :: r)) /\ first_span b == Some s) (ensures closed sc s)
  = ()

let rec all_first_pick (s:expr) (t:int) (cs:list (int & list node))
  : Lemma (requires all_first s cs)
          (ensures (match pick t cs with Some b -> first_span b == Some s | None -> True))
  = match cs with [] -> () | (k, _) :: r -> if k = t then () else all_first_pick s t r

(* The position as the code computes it, plain. *)
#push-options "--fuel 3"
let pos_expr_ev (len:nat) (lim:var) (w:st) (en:env)
  : Lemma (requires inv len lim w en false)
          (ensures ev en (pos_expr w.p) == Some (posval en w.p))
  = max_string_length_small ()
#pop-options

(* The window a region opens: the contents start at its offset 0, with the
   bytes its size's range proves known (95f307ce) and no bound checked in
   it. *)
let region_inv (len:nat) (lim:var) (w1:st) (en1:env) (k:nat) (n:var)
  : Lemma (requires inv len lim w1 en1 false /\ w1.sc n /\ en1 n == k /\ k <= len /\
                    0 <= fst (region_range w1 n))
          (ensures (let r = region_range w1 n in
                    fst r <= k /\ k <= snd r /\
                    inv k n ({ w1 with p = { pv = None; at = 0 }; known = fst r; bounded = []; held = [] }) en1 false))
  = assert (match w1.rg n with Some (lo, hi) -> lo <= en1 n /\ en1 n <= hi | None -> True)

(* b633f225: the base the emitter gives a region, the base of the window
   around plus the start's expression, and its displacement, that of the
   window around plus the start's constant, add up to the region's window,
   so a load at the displacement plus [k] from that base reads the byte at
   [k] of the window, as [exec] does. *)
#push-options "--fuel 3"
let region_start_ok (len:nat) (lim:var) (w:st) (en:env) (pending:bool) (base disp:int)
  : Lemma (requires inv len lim w en pending /\ in_int (posval en w.p))
          (ensures (let (e, d) = region_start w w.p in
                    match ev en e with
                    | Some s -> (base + s) + (disp + d) == (base + disp) + posval en w.p
                    | None -> False))
  = match w.p.pv with
    | None -> ()
    | Some v ->
      assert (0 <= en v /\ en v <= max_int);
      match w.sums v with
      | Some s ->
        (match s.terms with
         | [ (e, c1) ] ->
           if c1 = 1 && s.const + w.p.at > 0 && fits w.rg e then begin
             assert (eval_sum en s == en v);
             fits_ev w.rg en e
           end
         | _ -> ())
      | None -> ()
#pop-options

(* The window around once the contents are read: the code resumes after the
   region, with the bounds checked in that window. *)
let close_inv (len:nat) (lim:var) (w:st) (en:env) (f:frame) (fs:list frame) (wb:int)
  : Lemma (requires inv len lim w en false /\ frames_ok w.sc en wb len (f :: fs))
          (ensures inv f.flen f.flim ({ w with known = 0; p = f.fp; bounded = f.fbounded; held = f.fheld }) en false /\
                   frames_ok w.sc en f.fwb f.flen fs)
  = max_string_length_small ()

(* {1 Shared words (057ff551)} *)

(* What the int64 step scanner assumes of the buffer: a field taken out of a
   word of 8 bytes that holds it is the field read on its own. A big-endian
   reader of bytes is one (Plan.Word.word_field). *)
let consistent (rd:reader) : prop =
  forall (a k:int) (m:nat{1 <= m /\ m <= 7}).
    (a <= k /\ k + m <= a + 8) ==> word_field (rd a 8) (k - a) m == rd k m

(* Words loaded in a window of [len] bytes at [wb]: inside it, each the value
   of its 8 bytes. *)
let rec words_ok (wb len:int) (rd:reader) (ws:list (int & nat)) : Tot prop (decreases ws) =
  match ws with
  | [] -> True
  | (b, v) :: r -> 0 <= b /\ b + 8 <= len /\ v == rd (wb + b) 8 /\ words_ok wb len rd r

let rec words_ok_append (wb len:int) (rd:reader) (a b:list (int & nat))
  : Lemma (requires words_ok wb len rd a /\ words_ok wb len rd b) (ensures words_ok wb len rd (a @ b))
          (decreases a)
  = match a with [] -> () | _ :: r -> words_ok_append wb len rd r b

(* The words the windows around hold, each in its own window. *)
let rec frames_held (o:opts) (rd:reader) (fs:list frame) : Tot prop (decreases fs) =
  match fs with
  | [] -> True
  | f :: r -> words_ok f.fwb f.flen rd f.fheld /\ (o.words \/ f.fheld == []) /\ frames_held o rd r

(* The words the walk holds: in its window, none without [words], and a
   consistent reader with them. *)
let held_ok (o:opts) (rd:reader) (x:win) (w:st) : prop =
  words_ok x.wb x.len rd w.held /\ frames_held o rd x.frames /\
  (o.words \/ w.held == []) /\ (o.words ==> consistent rd)

let rec all_in (lo hi:int) (ws:list int) : Tot prop (decreases ws) =
  match ws with [] -> True | a :: r -> lo <= a /\ a + 8 <= hi /\ all_in lo hi r

(* Every word Emitter.shared_words chooses lies between [lo] and [hi]. *)
let rec choose_in (keep:int -> int -> nat -> bool) (lo hi:int) (fs:list (int & nat))
  : Lemma (ensures all_in lo hi (choose keep lo hi fs)) (decreases fs)
  = match fs with [] -> () | _ :: r -> choose_in keep lo hi r

(* Words between [lo] and [hi] from an address [v0] that keeps them in the
   window are loaded, each the value of its bytes. *)
let rec load_words_ok (wb len:int) (rd:reader) (v0 lo hi:int) (ws:list int)
  : Lemma (requires all_in lo hi ws /\ 0 <= v0 + lo /\ v0 + hi <= len)
          (ensures (match load_words wb len rd v0 ws with
                    | Some fw -> words_ok wb len rd fw
                    | None -> False))
          (decreases ws)
  = match ws with [] -> () | _ :: r -> load_words_ok wb len rd v0 lo hi r

let rec from_words_ok (wb len:int) (rd:reader) (ws:list (int & nat)) (q:int) (m:nat{1 <= m /\ m <= 7})
  : Lemma (requires words_ok wb len rd ws /\ (ws == [] \/ consistent rd))
          (ensures (match from_words ws q m with Some v -> v == rd (wb + q) m | None -> True))
          (decreases ws)
  = match ws with
    | [] -> ()
    | (b, v) :: r ->
      if 0 <= b && b <= q && q + m <= b + 8 then
        assert (word_field (rd (wb + b) 8) ((wb + q) - (wb + b)) m == rd (wb + q) m)
      else from_words_ok wb len rd r q m

(* With the words, the prefix's fields are what it reads on its own. *)
let rec reads_w_ok (wb:int) (len:nat) (rd:reader) (ws:list (int & nat)) (en:env) (p:int)
    (fs:list field) (sc:scope) (size:nat)
  : Lemma (requires words_ok wb len rd ws /\ (ws == [] \/ consistent rd) /\
                    fields_ok sc fs size /\ 0 <= p /\ p + size <= len)
          (ensures reads_w wb len rd ws en p fs == Some (read_fields rd en (wb + p) fs))
          (decreases fs)
  = match fs with
    | [] -> ()
    | f :: r ->
      from_words_ok wb len rd ws (p + f.off) f.width;
      let v = rd (wb + p + f.off) f.width in
      reads_w_ok wb len rd ws (upd en f.id v) p r (extend sc f.id) size

(* M5: a prefix's words lie between [lo], the window's start or the
   prefix's address, and [hi], the end of the bytes the check covered, so
   they are loaded inside the window; with the words held before, they
   answer each field as the field read on its own; and the words held after
   it are in the window. *)
let prefix_words (o:opts) (rd:reader) (x:win) (w:st) (en:env) (fs:list field) (size:nat) (k:int)
  : Lemma (requires held_ok o rd x w /\ fields_ok w.sc fs size /\ x.len <= max_string_length /\
                    0 <= w.p.at /\ (match w.p.pv with Some v -> 0 <= en v | None -> True) /\
                    size <= k /\ posval en w.p + k <= x.len)
          (ensures (match prefix_reads o rd x w en fs k with
                    | Some (ws, en') ->
                      en' == read_fields rd en (x.wb + posval en w.p) fs /\
                      words_ok x.wb x.len rd ws /\ (o.words \/ ws == [])
                    | None -> False))
  = let v0 = match w.p.pv with None -> 0 | Some v -> en v in
    let constant = None? w.p.pv in
    let lo = if constant then 0 else w.p.at in
    let hi = extent w.p.at (if k < 0 then 0 else k) in
    max_string_length_small ();
    assert (hi == w.p.at + k);
    let cands = map (fun (f:field) -> ((w.p.at + f.off <: int), (f.width <: nat))) fs in
    choose_in o.keep lo hi cands;
    let fresh = if o.words then choose o.keep lo hi cands else [] in
    load_words_ok x.wb x.len rd v0 lo hi fresh;
    let Some fw = load_words x.wb x.len rd v0 fresh in
    let held = if constant then w.held else [] in
    words_ok_append x.wb x.len rd held fw;
    reads_w_ok x.wb x.len rd (held @ fw) en (posval en w.p) fs w.sc size

(* {1 A region whose contents load no byte (f0bd4b6b)} *)

(* The walk of such contents keeps the variables, sums and held words it
   started from, and its ranges and facts hold. *)
let like (w0 w:st) (en:env) : prop =
  w.sc == w0.sc /\ w.sums == w0.sums /\ w.held == [] /\ None? w.p.pv /\
  sound_ranges w.rg en /\ facts_ok w.sc en w.facts

let refine_sound (w:st) (en:env) (c:cond)
  : Lemma (requires sound_ranges w.rg en /\ facts_ok w.sc en w.facts /\ cond_closed w.sc c /\
                    holds en c == Some true)
          (ensures sound_ranges (refine w c).rg en /\ facts_ok (refine w c).sc en (refine w c).facts)
  = match c with
    | Ge a b ->
      ev_eval en a; ev_eval en b;
      let w' = refine w c in
      introduce forall (v:var). (match w'.rg v with
             | Some (lo, hi) -> in_int lo /\ in_int hi /\ lo <= en v /\ en v <= hi
             | None -> True)
      with (match a, b with
            | V x, Lit _ -> assert (match w.rg x with Some (lo, hi) -> lo <= en x /\ en x <= hi | None -> True)
            | Lit _, V x -> assert (match w.rg x with Some (lo, hi) -> lo <= en x /\ en x <= hi | None -> True)
            | _ -> ())
    | Eq _ _ -> ()

let rec ahead_unread (b tail:list node)
  : Lemma (requires unread_nodes b) (ensures ahead (b @ tail) == ahead b + ahead tail)
  = match b with [] -> () | _ :: r -> ahead_unread r tail

let rec wf_unread (sc:scope) (b tail:list node)
  : Lemma (requires unread_nodes b /\ wf sc (b @ tail)) (ensures wf sc tail)
  = match b with [] -> () | _ :: r -> wf_unread sc r tail

(* Contents that load no byte reject, or reach [tail] from a walk like the
   one they started from, at a constant position no further than the bytes
   they need: so where every such walk of [tail] rejects, they reject. *)
#push-options "--fuel 2 --ifuel 2 --z3rlimit 100"
let rec unread_reject (o:opts) (rd:reader) (x:win) (w0 w:st) (en:env) (b tail:list node)
  : Lemma (requires unread_nodes b /\ like w0 w en /\ w.p.at + ahead b <= max_string_length /\
                    in_int (en x.lim) /\ wf w.sc (b @ tail) /\ ahead tail == 0 /\
                    (forall (w2:st). (like w0 w2 en /\ w2.p.at <= max_string_length) ==>
                                exec o rd x w2 en tail == Reject))
          (ensures exec o rd x w en (b @ tail) == Reject)
          (decreases b)
  = match b with
    | [] -> ()
    | Prefix fs size :: b' ->
      ahead_unread b tail;
      ahead_unread b' tail;
      let need = ahead (b @ tail) in
      let k = if w.known >= need then w.known else need in
      let w2 = { w with known = k - size; p = { w.p with at = w.p.at + size }; held = [] } in
      unread_reject o rd x w0 w2 en b' tail
    | Test c :: b' ->
      (match holds en c with
       | Some true -> refine_sound w en c; unread_reject o rd x w0 (refine w c) en b' tail
       | _ -> ())
#pop-options

(* The walk after such contents, at the end of the region the bound of
   which was left to it: what the walk before the region knew. *)
let close_pending (len:nat) (lim:var) (w1 w2:st) (en:env) (h:list (int & nat))
  : Lemma (requires inv len lim w1 en true /\ w2.sc == w1.sc /\ w2.sums == w1.sums /\
                    sound_ranges w2.rg en /\ facts_ok w2.sc en w2.facts)
          (ensures inv len lim ({ w2 with known = 0; p = w1.p; bounded = w1.bounded; held = h }) en true)
  = ()

let pos_bound (len:nat) (lim:var) (w:st) (en:env) (pending:bool)
  : Lemma (requires inv len lim w en pending) (ensures 0 <= w.p.at /\ (not pending ==> w.p.at <= len))
  = match w.p.pv with Some v -> assert (0 <= en v) | None -> ()

#push-options "--z3rlimit 200 --fuel 2 --ifuel 2"
let rec exec_spec (o:opts) (rd:reader) (x:win) (w:st) (en:env) (pending:bool) (l:list node)
  : Lemma (requires 0 <= x.len /\ inv x.len x.lim w en pending /\ frames_ok w.sc en x.wb x.len x.frames /\
                    held_ok o rd x w /\ wf w.sc l /\ (pending ==> checks_next l))
          (ensures exec o rd x w en l ==
                   (if posval en w.p > x.len then Reject
                    else spec rd x.wb x.len (spec_frames en x.frames) en (posval en w.p) l))
          (decreases lsize l)
  = let pv = posval en w.p in
    let len : nat = x.len in
    let lim = x.lim in
    let fr = spec_frames en x.frames in
    match l with
    | [] -> ()
    | Prefix fs size :: r ->
      let need = ahead l in
      (match w.p.pv with Some v -> assert (0 <= en v /\ en v <= max_int) | None -> ());
      (* The constant the emitter adds stops past any window: where the
         run's bytes take it there, the check rejects, as the codec does. *)
      max_string_length_small ();
      pos_bound len lim w en pending;
      assert (w.known < need ==>
              (en lim - (match w.p.pv with Some v -> en v | None -> 0) < extent w.p.at need <==> pv + need > len));
      if w.known < need && pv + need > len then begin
        if pv <= len then ahead_reject rd x.wb len fr en pv l
      end
      else begin
        let k = if w.known >= need then w.known else need in
        assert (size <= need);
        prefix_words o rd x w en fs size k;
        let Some (ws, en') = prefix_reads o rd x w en fs k in
        bind_fields_ok len lim rd w en (x.wb + pv) fs size;
        let w' = bind_fields w fs in
        let w2 = { w' with known = k - size; p = { w.p with at = w.p.at + size };
                           held = (if None? w.p.pv then ws else w.held) } in
        assert (held_ok o rd x w2);
        assert (posval en' w2.p == pv + size);
        frames_agree w.sc w2.sc en en' x.wb len x.frames;
        exec_spec o rd x w2 en' false r
      end
    | Span n e s :: r ->
      let ov = not (fits w.rg s) in
      let nonneg = not ov && nonnegative w s in
      let ends = end_range w (size_range w s) w.p in
      let implied = o.drop && checks_next r && nonneg && Some? ends in
      if fits w.rg s then fits_ev w.rg en s;
      ev_eval en s;
      if mem (s, w.p) w.bounded then begin
        bounded_size len lim w en pending s;
        let k = Some?.v (ev en s) in
        bind_span_ok len lim w en pending implied n e s k;
        let en1 = upd (upd en n k) e (pv + k) in
        frames_agree w.sc (bind_span w implied n e s ends).sc en en1 x.wb len x.frames;
        exec_spec o rd x (bind_span w implied n e s ends) en1 false r
      end
      else if implied then begin
        nonnegative_ok w en s;
        let k = eval en s in
        end_range_ok w en s k;
        bind_span_ok len lim w en pending implied n e s k;
        let en1 = upd (upd en n k) e (pv + k) in
        frames_agree w.sc (bind_span w implied n e s ends).sc en en1 x.wb len x.frames;
        exec_spec o rd x (bind_span w implied n e s ends) en1 (pv + k > len) r
      end
      else begin
        outside_ok o len lim w en pending s;
        match span_size w en s with
        | Some k ->
          (match outside o w lim en s ov nonneg k with
           | Some false ->
             bind_span_ok len lim w en pending implied n e s k;
             let en1 = upd (upd en n k) e (pv + k) in
             frames_agree w.sc (bind_span w implied n e s ends).sc en en1 x.wb len x.frames;
             exec_spec o rd x (bind_span w implied n e s ends) en1 false r
           | _ -> ())
        | None -> ()
      end
    | Tail t k n e :: r ->
      (* No bound is left to a tail, so the position is in the window and
         the room the code computes is the window's; the tail takes no more
         of it, so its size binds as a span's that fits. *)
      room_value len lim w en pending;
      pos_bound len lim w en pending;
      (match w.p.pv with Some v -> assert (0 <= en v) | None -> ());
      assert (0 <= pv /\ pv <= len);
      let room : nat = len - pv in
      tail_size_le t rd (x.wb + pv) room;
      (match tail_size t rd (x.wb + pv) room with
       | None -> ()
       | Some j ->
         let w1 = bind_tail w k in
         let en1 = upd en k j in
         bind_tail_ok len lim w en k j;
         frames_agree w.sc w1.sc en en1 x.wb len x.frames;
         let ends = end_range w1 (size_range w1 (V k)) w1.p in
         bind_span_ok len lim w1 en1 false false n e (V k) j;
         let w2 = bind_span w1 false n e (V k) ends in
         let en2 = upd (upd en1 n j) e (pv + j) in
         frames_agree w1.sc w2.sc en1 en2 x.wb len x.frames;
         assert (w2.held == w.held);
         assert (held_ok o rd x w2);
         exec_spec o rd x w2 en2 false r)
    | Test c :: r ->
      (match holds en c with
       | Some true ->
         refine_ok len lim w en c;
         exec_spec o rd x (refine w c) en false r
       | _ -> ())
    | Gate sel cs d :: r ->
      chosen_size en sel cs d r;
      pick_size (en sel) cs;
      wf_pick w.sc (en sel) cs r;
      (match hoisted cs d with
       | Some s ->
         let Some b0 = d in
         span_first w.sc b0 r s;
         all_first_pick s (en sel) cs;
         let Some b = chosen en sel cs d in
         lsize_append b (Join :: r);
         if mem (s, w.p) w.bounded then begin
           bounded_size len lim w en pending s;
           exec_spec o rd x w en false (b @ (Join :: r))
         end
         else begin
           outside_ok o len lim w en pending s;
           let ov = not (fits w.rg s) in
           let nonneg = not ov && nonnegative w s in
           match span_size w en s with
           | Some k ->
             (match outside o w lim en s ov nonneg k with
              | Some false ->
                let w1 = { w with bounded = (s, w.p) :: w.bounded } in
                assert (inv len lim w1 en false);
                exec_spec o rd x w1 en false (b @ (Join :: r))
              | _ -> ())
           | None -> ()
         end
       | None ->
         (match chosen en sel cs d with
          | Some b -> lsize_append b (Join :: r); exec_spec o rd x w en false (b @ (Join :: r))
          | None -> exec_spec o rd x w en false (Join :: r)))
    | Join :: r -> exec_spec o rd x w en false r
    | Region n e s am b :: r ->
      region_size b am r;
      lsize_append b (Close am :: r);
      let ov = not (fits w.rg s) in
      let nonneg = not ov && nonnegative w s in
      let ends = end_range w (size_range w s) w.p in
      let implied = o.drop && unread b && checks_next r && nonneg && Some? ends in
      if fits w.rg s then fits_ev w.rg en s;
      ev_eval en s;
      let opened (k:int)
        : Lemma (requires ev en s == Some k /\ k >= 0 /\ pv + k <= len /\ span_size w en s == Some k /\ pv >= 0)
                (ensures (let w1 = bind_span w implied n e s ends in
                          let en1 = upd (upd en n k) e (pv + k) in
                          let f = { fwb = x.wb; flen = len; flim = lim; fp = w1.p; fbounded = w1.bounded; fheld = w1.held;
                                    frg = region_range w1 n } in
                          let x' = { wb = x.wb + pv; len = k; lim = n; frames = f :: x.frames } in
                          let w' = { w1 with p = { pv = None; at = 0 }; known = fst (region_range w1 n); bounded = []; held = [] } in
                          exec o rd x' w' en1 (b @ (Close am :: r)) ==
                          spec rd (x.wb + pv) k ((x.wb, len, pv + k) :: fr) en1 0 (b @ (Close am :: r))))
        = let w1 = bind_span w implied n e s ends in
          let en1 = upd (upd en n k) e (pv + k) in
          bind_span_ok len lim w en pending implied n e s k;
          let f = { fwb = x.wb; flen = len; flim = lim; fp = w1.p; fbounded = w1.bounded; fheld = w1.held;
                    frg = region_range w1 n } in
          let x' = { wb = x.wb + pv; len = k; lim = n; frames = f :: x.frames } in
          let w' = { w1 with p = { pv = None; at = 0 }; known = fst (region_range w1 n); bounded = []; held = [] } in
          assert (w1.rg n == Some (size_range w s));
          region_inv len lim w1 en1 k n;
          frames_agree w.sc w1.sc en en1 x.wb len x.frames;
          assert (frames_ok w'.sc en1 x'.wb k x'.frames);
          (* The words held in the window around stay there. *)
          assert (w1.held == w.held);
          assert (held_ok o rd x' w');
          exec_spec o rd x' w' en1 false (b @ (Close am :: r))
      in
      if implied then begin
        nonnegative_ok w en s;
        let k = eval en s in
        end_range_ok w en s k;
        if pv + k <= len then opened k
        else begin
          (* The region runs past the window: its contents read nothing and
             reject, or the check after it rejects. *)
          let w1 = bind_span w implied n e s ends in
          let en1 = upd (upd en n k) e (pv + k) in
          bind_span_ok len lim w en pending implied n e s k;
          let f = { fwb = x.wb; flen = len; flim = lim; fp = w1.p; fbounded = w1.bounded; fheld = w1.held;
                    frg = region_range w1 n } in
          let x' = { wb = x.wb + pv; len = k; lim = n; frames = f :: x.frames } in
          let w' = { w1 with p = { pv = None; at = 0 }; known = fst (region_range w1 n); bounded = []; held = [] } in
          frames_agree w.sc w1.sc en en1 x.wb len x.frames;
          wf_unread w1.sc b (Close am :: r);
          let close (w2:st)
            : Lemma (requires like w' w2 en1 /\ w2.p.at <= max_string_length)
                    (ensures exec o rd x' w2 en1 (Close am :: r) == Reject)
            = max_string_length_small ();
              close_pending len lim w1 w2 en1 w1.held;
              let w3 = { w2 with known = 0; p = w1.p; bounded = w1.bounded; held = w1.held } in
              let xo = { wb = x.wb; len = len; lim = lim; frames = x.frames } in
              assert (held_ok o rd xo w3);
              assert (frames_ok w3.sc en1 xo.wb xo.len xo.frames);
              assert (wf w3.sc r);
              exec_spec o rd xo w3 en1 true r;
              assert (posval en1 w3.p == pv + k);
              assert (exec o rd xo w3 en1 r == Reject);
              assert (ev en1 (pos_expr w2.p) == Some w2.p.at);
              assert (exec o rd x' w2 en1 (Close am :: r) ==
                      (if am || ends_exact f.frg w2.p || w2.p.at = k then exec o rd xo w3 en1 r else Reject))
          in
          FStar.Classical.forall_intro (FStar.Classical.move_requires close);
          unread_reject o rd x' w' w' en1 b (Close am :: r)
        end
      end
      else if mem (s, w.p) w.bounded then begin
        bounded_size len lim w en pending s;
        let k = Some?.v (ev en s) in
        opened k
      end
      else begin
        outside_ok o len lim w en pending s;
        match span_size w en s with
        | Some k ->
          (match outside o w lim en s ov nonneg k with
           | Some false -> opened k
           | _ -> ())
        | None -> ()
      end
    | Close am :: r ->
      (match x.frames with
       | [] -> ()
       | f :: fs ->
         if not am then pos_expr_ev len lim w en;
         (* A range that pins the end pins the window's length there. *)
         assert (ends_exact f.frg w.p ==> posval en w.p == len);
         close_inv len lim w en f fs x.wb;
         exec_spec o rd ({ wb = f.fwb; len = f.flen; lim = f.flim; frames = fs })
           ({ w with known = 0; p = f.fp; bounded = f.fbounded; held = f.fheld }) en false r)
#pop-options

(* {1 Corollaries for a walk from the start of a buffer} *)

#push-options "--fuel 2 --ifuel 2"
let rec spec_no_fault (rd:reader) (wb len:int) (fr:list (int & int & int)) (en:env) (p:int) (l:list node)
  : Lemma (ensures ~ (Fault? (spec rd wb len fr en p l))) (decreases lsize l)
  = match l with
    | [] -> ()
    | Prefix fs size :: r ->
      if p + size > len then () else spec_no_fault rd wb len fr (read_fields rd en (wb + p) fs) (p + size) r
    | Span n e s :: r ->
      (match ev en s with
       | Some k -> if k < 0 || p + k > len then () else spec_no_fault rd wb len fr (upd (upd en n k) e (p + k)) (p + k) r
       | None -> ())
    | Tail t k n e :: r ->
      if p > len then ()
      else
        (match tail_size t rd (wb + p) (len - p) with
         | None -> ()
         | Some j -> spec_no_fault rd wb len fr (upd (upd (upd en k j) n j) e (p + j)) (p + j) r)
    | Test c :: r -> spec_no_fault rd wb len fr en p r
    | Gate sel cs d :: r ->
      chosen_size en sel cs d r;
      (match chosen en sel cs d with
       | Some b -> spec_no_fault rd wb len fr en p (b @ (Join :: r))
       | None -> spec_no_fault rd wb len fr en p (Join :: r))
    | Join :: r -> spec_no_fault rd wb len fr en p r
    | Region n e s am b :: r ->
      region_size b am r;
      (match ev en s with
       | Some k ->
         if k < 0 || p + k > len then ()
         else spec_no_fault rd (wb + p) k ((wb, len, p + k) :: fr) (upd (upd en n k) e (p + k)) 0 (b @ (Close am :: r))
       | None -> ())
    | Close am :: r ->
      (match fr with
       | [] -> ()
       | (wb', len', p') :: fr' -> if not am && p <> len then () else spec_no_fault rd wb' len' fr' en p' r)
#pop-options

(* The walk at the start of a window whose length [lim] holds (Emitter.start). *)
let start (lim:var) : st = {
  sc = (fun v -> v = lim);
  rg = (fun v -> if v = lim then Some (0, max_int) else None);
  facts = [];
  sums = (fun _ -> None);
  bounded = [];
  known = 0;
  p = { pv = None; at = 0 };
  held = [];
}

(* The buffer's window: [len] bytes at 0, none around it. *)
let top (len:nat) (lim:var) : win = { wb = 0; len = len; lim = lim; frames = [] }

(* M1, M2 and M3: the generated code accepts exactly what the codec accepts,
   binding the same values, with or without the O1 rewrites and the shared
   words of the int64 step scanner, given a reader that answers a field
   taken out of a word as the field read on its own. It never reads outside
   the innermost window it is in, whose bytes lie in the windows around it
   and so in the buffer, nor wraps an operation. *)
let scanner_correct (o:opts) (len:nat) (lim:var) (rd:reader) (en:env) (l:list node)
  : Lemma (requires len <= max_string_length /\ en lim == len /\ wf (start lim).sc l /\
                    (o.words ==> consistent rd))
          (ensures exec o rd (top len lim) (start lim) en l == spec rd 0 len [] en 0 l /\
                   ~ (Fault? (exec o rd (top len lim) (start lim) en l)))
  = max_string_length_small ();
    exec_spec o rd (top len lim) (start lim) en false l;
    spec_no_fault rd 0 len [] en 0 l

(* bd97743d: a walk that starts with the check of a prefix of some bytes
   rejects a negative length before it reads a byte, so the entry of a scan
   need not test it. *)
let negative_rejects (o:opts) (rd:reader) (len:int) (lim:var) (en:env) (fs:list field) (size:nat) (r:list node)
  : Lemma (requires len < 0 /\ in_int len /\ en lim == len /\ size > 0)
          (ensures exec o rd ({ wb = 0; len = len; lim = lim; frames = [] }) (start lim) en (Prefix fs size :: r) == Reject)
  = ()

let plain : opts = { cancel = false; drop = false; words = false; keep = (fun _ _ _ -> true) }

(* The O1 rewrites and the shared words change no answer. *)
let o1_preserves (o:opts) (len:nat) (lim:var) (rd:reader) (en:env) (l:list node)
  : Lemma (requires len <= max_string_length /\ en lim == len /\ wf (start lim).sc l /\
                    (o.words ==> consistent rd))
          (ensures exec o rd (top len lim) (start lim) en l == exec plain rd (top len lim) (start lim) en l)
  = scanner_correct o len lim rd en l;
    scanner_correct plain len lim rd en l
