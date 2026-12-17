(* The nodes of a plan that hold no other: prefixes, spans, tails,
   actions and the walk of an element, each built as the emitter wrote it. *)

open Wire.Private
module T = Types
module Layout = Wire.Private.Layout
open Plan
open Lower_walk_terms

(* {1 Prefixes} *)

(* The bytes a run of prefixes and tests from here needs, checked at once. *)
let rec ahead = function
  | Prefix (_, n) :: rest -> extent n (ahead rest)
  | Test _ :: rest -> ahead rest
  | _ -> 0

let word_range_of w bitwords f g =
  if not w.ranged then None
  else
    Option.bind (Plan.word_range f g) (fun (at, lo, hi) ->
        Option.map (fun x -> (x, lo, hi)) (List.assoc_opt at bitwords))

let outside_range w x ~lo ~hi =
  let vr = w.vr in
  match vr with
  | Ir.U64 ->
      let d = if lo = 0 then x else Ir.Op (vr, Sub, x, int vr lo) in
      Ir.Cmp (vr, Unsigned, Gt, d, int vr (hi - lo))
  | _ ->
      Ir.Or
        ( Ir.Cmp (vr, Signed, Lt, x, int vr lo),
          Ir.Cmp (vr, Signed, Gt, x, int vr hi) )

(* How the walk holds the value of [f]: a field of 8 bytes as its word. *)
let field_rep w (f : field) =
  if Layout.is_word f.store then word_rep w else w.vr

(* The variable [f] is read into: its slot, {!w.slots}, where it has one
   that holds it as the walk does. *)
let field_var w (f : field) =
  let ty = Ir.Rep (field_rep w f) in
  match Smap.find_opt f.id w.slots with
  | Some (s : Ir.var) when s.ty = ty -> s
  | _ -> var f.id ty

(* [body] with [x] bound to [v]: a slot assigned. *)
let read_into w (x : Ir.var) v body =
  if Smap.exists (fun _ (s : Ir.var) -> s.id = x.id) w.slots then
    Ir.Seq [ Ir.Set (x, v); body ]
  else Ir.Let (x, v, body)

(* The value of a field [f] at [k] of the guard window [g]. *)
let field_value w g ~words ~bitwords ~k (f : field) =
  match f.store with
  | Layout.Int { width = 8; signed; _ } ->
      if signed then
        Ir.Load
          {
            win = g;
            at = k;
            width = W8;
            endian = Big;
            sign = Signed;
            into = w.vr;
          }
      else unsigned w g ~words ~k ~bytes:1 ~endian:Big
  | Layout.Int { width = (16 | 32) as width; signed = false; endian = e } ->
      unsigned w g ~words ~k ~bytes:(width / 8) ~endian:(endian e)
  | Layout.Int { width = (16 | 32) as width; signed = true; endian = e } ->
      Ir.Load
        {
          win = g;
          at = k;
          width = (if width = 16 then W16 else W32);
          endian = endian e;
          sign = Signed;
          into = w.vr;
        }
  | Layout.Bits { base; shift; width } ->
      let word = List.assoc (f.offset, base) bitwords in
      let v =
        if shift = 0 then Ir.Var word
        else Ir.Op (w.vr, Shr, Var word, int Int shift)
      in
      if shift + width >= 8 * bytes_of_base base then v
      else Ir.Op (w.vr, And, v, int w.vr (mask width))
  | Layout.Num { bytes = 8; endian = e; _ } ->
      Ir.Load
        {
          win = g;
          at = k;
          width = W64;
          endian = endian e;
          sign = Unsigned;
          into = word_rep w;
        }
  | Layout.Num { kind = Float; endian = e; _ } ->
      (* A 32-bit float is held as its bits. *)
      unsigned w g ~words:[] ~k ~bytes:4 ~endian:(endian e)
  | Layout.Num { bytes; endian = e; _ } ->
      let part (o, n, sh) =
        let v = unsigned w g ~words:[] ~k:(k + o) ~bytes:n ~endian:(endian e) in
        if sh = 0 then v else Ir.Op (w.vr, Shl, v, int Int sh)
      in
      List.map part (Layout.uint_chunks ~bytes ~endian:e)
      |> List.fold_left
           (fun acc v ->
             match acc with
             | None -> Some v
             | Some a -> Some (Ir.Op (w.vr, Or, a, v)))
           None
      |> Option.get
  | Layout.Int { width; _ } -> unsupported "an integer of %d bits" width
  | Layout.Bytes _ -> unsupported "a field of bytes read by the walk"

(* The bitfield words of [live], each with the range of its value known. *)
let bitwords w live =
  let bases =
    List.filter_map
      (fun f ->
        match f.store with
        | Layout.Bits { base; _ } -> Some (f.offset, base)
        | _ -> None)
      live
    |> List.sort_uniq compare
  in
  let bitwords =
    List.map (fun (o, base) -> ((o, base), var "bw" (Rep w.vr))) bases
  in
  let know w ((_, base), (x : Ir.var)) =
    let width = 8 * bytes_of_base base in
    if width < 63 then
      {
        w with
        env = Smap.add x.name (Ir.Var x) w.env;
        ranges = Smap.add x.name (0, mask width) w.ranges;
        words = (x.name, mask width) :: w.words;
      }
    else w
  in
  (List.fold_left know w bitwords, bitwords)

let load_word w g (a, x) acc =
  let load : Ir.t =
    Load
      {
        win = g;
        at = a;
        width = W64;
        endian = Big;
        sign = Unsigned;
        into = word_rep w;
      }
  in
  Ir.Let (x, load, acc)

(* Whether the live bitfields of the big-endian 16-bit word at [o] all lie
   in its first byte, which each reads shifted down past the second. *)
let first_byte live o base =
  base = T.U16 T.Big
  && List.for_all
       (fun (f : field) ->
         match f.store with
         | Layout.Bits { base = b; shift; _ } when f.offset = o && b = base ->
             shift >= 8
         | _ -> true)
       live

(* The word of the bitfields at [o] of a prefix at [k] of [g]. Where values
   are [int64_u] and they lie in its first byte, the 16-bit little-endian
   load that ends on that byte, as {!u8_unboxed} reads a byte: it holds the
   byte where the word does, with no swap, and the byte below it, which the
   shift of each field drops. *)
let bitword w g ~words ~k live (o, base) =
  if w.vr = Ir.U64 && k + o >= 1 && first_byte live o base then
    Ir.Load
      {
        win = g;
        at = k + o - 1;
        width = W16;
        endian = Little;
        sign = Unsigned;
        into = U64;
      }
  else
    unsigned w g ~words ~k:(k + o) ~bytes:(bytes_of_base base)
      ~endian:(base_endian base)

(* The words of the live fields of a prefix at [k] of [g]: shared 64-bit
   words, then the word of each live bitfield. Rust shares none: a field is
   read at its own width from the guard's array, and LLVM merges adjacent
   loads itself, where the shifts and masks out of a shared word cost
   instructions on every path. *)
let load_words w g ~k ~size ~constant ~lo ~hi ~later live body =
  let at f = { f with offset = extent k f.offset } in
  let fresh =
    if w.t.slices then []
    else if w.vr = Ir.I64 then
      Wide_loads.shared_words
        ~held:(List.map fst (if constant then w.held else []))
        ~lo ~hi ~later (List.map at live)
    else
      List.map
        (fun a -> k + a)
        (Wide_loads.words ~unboxed:(w.vr = Ir.U64) ~size live)
  in
  let fresh =
    List.map (fun a -> (a, var (Fmt.str "w%d" a) (Rep (word_rep w)))) fresh
  in
  let words = (if constant then w.held else []) @ fresh in
  let w = if constant && w.vr = Ir.I64 then { w with held = words } else w in
  let w, bitwords = bitwords w live in
  let inner =
    List.fold_right
      (fun ((o, base), x) acc ->
        Ir.Let (x, bitword w g ~words ~k live (o, base), acc))
      bitwords (body w words bitwords)
  in
  List.fold_right (load_word w g) fresh inner

(* {1 The walk} *)

(* The checks of [f], none in a placing walk: the check that gave the view
   made them, and the bytes may have been written since. *)
let checks w f k =
  let rec go w = function
    | _ when Option.is_some w.place -> k w
    | [] -> k (refine w (List.map (fun c -> c.cond) f.checks))
    | c :: rest ->
        check ~owner:f.id w (Check (f, c)) c.cond (fun w -> go w rest)
  in
  go w f.checks

let gate_tags nodes =
  let rec tags acc : bool T.expr -> _ = function
    | T.Eq (T.Ref (T.I, v), T.Int _) | T.Eq (T.Int _, T.Ref (T.I, v)) ->
        Sset.add v acc
    | T.And (a, b) | T.Or (a, b) -> tags (tags acc a) b
    | T.Not a -> tags acc a
    | _ -> acc
  in
  let rec go acc = function
    | Gate (c, _, _, _) :: rest -> go (tags acc c) rest
    | _ -> acc
  in
  go Sset.empty nodes

let sinks fields after =
  let tags = gate_tags after in
  List.exists (fun f -> Sset.mem f.id tags && f.checks <> []) fields

let sink fields after =
  let tags = gate_tags after in
  let tag f = Sset.mem f.id tags in
  let moved =
    List.concat_map (fun f -> if tag f then f.checks else []) fields
  in
  let keep f = if tag f then { f with checks = [] } else f in
  let rec insert = function
    | (Gate _ as g) :: rest -> g :: insert rest
    | rest -> List.map (fun c -> Test c.cond) moved @ rest
  in
  (List.map keep fields, insert after)

let known_after w p size =
  match w.guard with
  | Some (_, gp, n) when gp.var = p.var -> max 0 (n - (p.at - gp.at) - size)
  | _ -> 0

(* A prefix read field by field, each in a guard of the bytes up to its end,
   whose failure is that of the bounds; then the guard of all its bytes,
   which those of the fields it reads may not cover. *)
let prefix_short w fields size p k =
  let rec go w = function
    | [] when size = 0 -> k w p
    | [] -> bound w p size (fun w _ _ -> k w { p with at = extent p.at size })
    | (f : field) :: rest when not (w.eofs || Sset.mem f.id w.live) -> go w rest
    | f :: rest ->
        let w = { (leave w f.path) with record = record_of f } in
        enter w (starting_at w f) { p with at = p.at + f.offset } @@ fun w ->
        let width = Layout.width_bytes f.store in
        let need = f.offset + width in
        let failure =
          short_at w
            { p with at = p.at + f.offset }
            ~expected:(int Int width) ~field:(named_by w f)
        in
        bound ~failure w p need (fun w g d ->
            if not (Sset.mem f.id w.live) then go w rest
            else
              let bitwords =
                match f.store with
                | Layout.Bits { base; _ } ->
                    [ ((f.offset, base), var "bw" (Rep w.vr)) ]
                | _ -> []
              in
              let x = field_var w f in
              let v = field_value w g ~words:[] ~bitwords ~k:(d + f.offset) f in
              let body =
                read_into w x v
                  (checks (bind w f.id (Var x)) f (fun w -> go w rest))
              in
              List.fold_right
                (fun ((o, base), bw) acc ->
                  Ir.Let
                    ( bw,
                      unsigned w g ~words:[] ~k:(d + o)
                        ~bytes:(bytes_of_base base) ~endian:(base_endian base),
                      acc ))
                bitwords body)
  in
  go { w with here = p } fields

(* [w] knowing the load of the bytes of [f] at [k] of [g] little-endian
   where [f] is of 16 bits read big-endian and values are [int64_u]
   ({!w.raws}), which a test of [f] against a constant reads. *)
let with_raw w g ~k (f : field) =
  match (w.vr, f.store) with
  | Ir.U64, Layout.Int { width = 16; signed = false; endian = T.Big } ->
      let load : Ir.t =
        Load
          {
            win = g;
            at = k;
            width = W16;
            endian = Little;
            sign = Unsigned;
            into = U64;
          }
      in
      { w with raws = (f.id, load) :: w.raws }
  | _ -> w

(* The term of the field [f] read in [g] at [d], with [w] knowing it. *)
let field_in w g ~words ~bitwords ~d f =
  let v = field_value w g ~words ~bitwords ~k:(d + f.offset) f in
  let x = field_var w f in
  let w =
    match f.store with
    | Layout.Bits { base; shift; width } when 8 * bytes_of_base base < 63 ->
        let word = List.assoc (f.offset, base) bitwords in
        let view =
          T.Land
            (T.Lsr (T.Ref (T.I, word.name), T.Int shift), T.Int (mask width))
        in
        { w with views = (f.id, view) :: w.views }
    | _ -> w
  in
  (x, v, bind w f.id (Ir.Var x))

(* The fields of a prefix and their checks, two fields whose checks are one
   range of their shared word tested at once. *)
let rec prefix_fields w ~field_in ~raw ~bitwords ~finish = function
  | [] -> finish w
  | f :: rest ->
      Lower_walk_cuts.mark (field_label w f)
      @@ prefix_field w ~field_in ~raw ~bitwords ~finish f rest

and prefix_field w ~field_in ~raw ~bitwords ~finish f rest =
  begin
    let next w rest = prefix_fields w ~field_in ~raw ~bitwords ~finish rest in
    let range =
      match rest with g' :: _ -> word_range_of w bitwords f g' | [] -> None
    in
    match (range, rest) with
    | Some (word, lo, hi), g' :: rest' ->
        let w, binds =
          List.fold_left
            (fun (w, acc) f ->
              if Sset.mem f.id w.live then
                let x, v, w = field_in w f in
                (w, (x, v) :: acc)
              else (w, acc))
            (w, []) [ f; g' ]
        in
        let conds = List.map (fun c -> c.cond) (f.checks @ g'.checks) in
        let body =
          Ir.If
            ( outside_range w (Ir.Var word) ~lo ~hi,
              w.fail w Bounds,
              next (refine w conds) rest' )
        in
        List.fold_left (fun acc (x, v) -> read_into w x v acc) body binds
    | _ ->
        if Sset.mem f.id w.live then
          let x, v, w = field_in w f in
          let w = raw w f in
          read_into w x v (checks w f (fun w -> next w rest))
        else checks w f (fun w -> next w rest)
  end

(* The fields that follow a prefix of constant offset, within the word past
   its end, which its shared words may cover. *)
let following w p size d after =
  if Option.is_none p.var then
    List.map
      (fun f -> { f with offset = extent (d - p.at) f.offset })
      (Wide_loads.following w.live
         ~until:(extent (extent p.at size) 8)
         (extent p.at size) after)
  else []

let prefix w fields size p ~need ~after k =
  if w.short then prefix_short w fields size p k
  else
    bound { w with here = p } p need (fun w g d ->
        let live = List.filter (fun f -> Sset.mem f.id w.live) fields in
        let constant = Option.is_none p.var in
        let lo = d - p.at and hi = extent d (known_after w p 0) in
        let later = following w p size d after in
        load_words w g ~k:d ~size ~constant ~lo ~hi ~later live
          (fun w words bitwords ->
            prefix_fields w
              ~field_in:(fun w f -> field_in w g ~words ~bitwords ~d f)
              ~raw:(fun w f -> with_raw w g ~k:(d + f.offset) f)
              ~bitwords
              ~finish:(fun w -> k w { p with at = extent p.at size })
              fields))

(* {2 Spans} *)

let span_key w size p =
  String.concat "/"
    [
      w.limit;
      key size;
      (match p.var with Some v -> v | None -> "");
      string_of_int p.at;
    ]

let pos_sum w ~expand p =
  let v =
    match p.var with
    | None -> sum_int 0
    | Some v -> (
        match List.assoc_opt v w.sums with
        | Some s when expand -> s
        | _ -> sum_atom (T.Ref (T.I, v)))
  in
  sum_add v (sum_int p.at)

let cancelled w size p =
  if w.t.slices then None
  else
    let used expand =
      match (pos_sum w ~expand p, sum_of size) with
      | Some pos, Some n -> sum_add pos n
      | _ -> None
    in
    let plain =
      Option.fold ~none:0 ~some:sum_size (sum_of size)
      + (if p.var = None then 0 else 1)
      + if p.at = 0 then 0 else 1
    in
    let room u = sum_sub (sum_atom (T.Ref (T.I, w.limit))) u in
    match
      List.filter_map (fun e -> Option.bind (used e) room) [ false; true ]
      |> List.sort (fun a b -> compare (sum_size a) (sum_size b))
    with
    | d :: _ when sum_size d - 1 < plain -> (
        match sum_fails d with
        | Some (l, r) when not (past_native w.ranges l || past_native w.ranges r)
          ->
            Some (l, r)
        | _ -> None)
    | _ -> None

let end_range w n_range p =
  let pos =
    match p.var with
    | None -> Some (p.at, p.at)
    | Some v ->
        corners T.checked_add
          (Option.value ~default:(min_int, max_int) (Smap.find_opt v w.ranges))
          (p.at, p.at)
  in
  Option.bind pos (fun r -> corners T.checked_add r n_range)

type bound =
  | Next
  | Hoisted
  | Checked of bool * (int T.expr * int T.expr) option

(* The test that a span of [n] bytes at [p] fails. *)
let span_fails w n p ~negative ~cancelled =
  let upper =
    match cancelled with
    | Some (l, r) -> Ir.Cmp (w.vr, Signed, Gt, expr w l, expr w r)
    | None -> Ir.Cmp (w.vr, Signed, Gt, Var n, as_rep w.vr (snd (room w p)))
  in
  if negative then Ir.Or (Ir.Cmp (w.vr, Signed, Lt, Var n, int w.vr 0), upper)
  else upper

let span_bound w size p ~implied ~nonneg =
  if implied then Next
  else if List.mem (span_key w size p) w.bounded then Hoisted
  else Checked (not nonneg, cancelled w size p)

let span ?(implied = false) ?(field = []) w size p k =
  let n = var "n" (Rep w.vr) in
  let nonneg = nonnegative_in w.ranges w.facts size in
  let lo, hi = range w.ranges size in
  let n_range = (max 0 lo, max 0 hi) in
  let ends = end_range w n_range p in
  let implied = implied && nonneg && Option.is_some ends && not w.eofs in
  let e = var "e" (Rep w.pr) in
  let nname = Fmt.str "n%d" n.id and ename = Fmt.str "e%d" e.id in
  let w' = bind (bind w nname (Ir.Var n)) ename (Ir.Var e) in
  let e_range =
    match ends with
    | Some r when implied -> r
    | Some (lo, hi) -> (max 0 lo, hi)
    | None -> (0, max_int)
  in
  let sum =
    Option.bind (pos_sum w ~expand:true p) (fun pos ->
        Option.bind (sum_of size) (sum_add pos))
  in
  let w' =
    {
      w' with
      ranges = Smap.add ename e_range (Smap.add nname n_range w'.ranges);
      sums = (match sum with Some s -> (ename, s) :: w.sums | None -> w.sums);
      guard = None;
    }
  in
  let rest =
    Ir.Let
      ( e,
        Ir.Op (w.pr, Add, pos_term { w with disp = 0 } p, to_pos w (Var n)),
        k w' nname { var = Some ename; at = 0 } )
  in
  let body =
    match span_bound w size p ~implied ~nonneg with
    | Next | Hoisted -> rest
    | Checked (negative, cancelled) ->
        (* The codec names the record that holds a short span, or the field
           [field] names. *)
        let expected =
          Ir.Op (Int, Max, int Int 0, conv ~from:w.vr ~into:Int (Var n))
        in
        let failure = short_at w p ~expected ~field in
        Ir.If (span_fails w n p ~negative ~cancelled, w.fail w failure, rest)
  in
  Ir.Let (n, expr w size, body)

(* Whether [w] is a walk that answers the error where a check fails: its
   failures say only where the window ends and which field fails. *)
let finds_error w = (not w.ranged) && Option.is_none w.place

(* {2 Tails}

   A field that takes the rest of its window: its size, bound to [v], and
   where it ends. No bound is left to a tail ({!checks_next}), so [p] lies
   in the window, and the tail takes no more than the window has left, so
   its end needs no check. [All] reads nothing, [Zeros] rejects a byte that
   is not zero, [Nul] a window with no zero byte left, and [Each] a byte
   that breaks its condition, which a loop over them tests. A placing walk
   tests none of them, but finds the end of a [Nul] again. *)

(* A loop over [n] from [first] by [step] while [body i] holds, then [ok]
   where every one held, [bad i] at the first that did not otherwise. The
   body answers [Set (ok, false)] where it does not hold, and [next]
   otherwise. *)
let while_all ~rep ~first ~n ~step body ~ok:k ~bad =
  let i = var "i" (Rep rep) and ok = var "ok" Bool in
  let next = Ir.Set (i, Ir.Op (rep, Add, Var i, int rep step)) in
  Ir.Mut
    ( i,
      first,
      Ir.Mut
        ( ok,
          Ir.Bool true,
          Ir.Seq
            [
              Ir.While
                ( Ir.And (Var ok, Ir.Cmp (rep, Signed, Lt, Var i, n)),
                  body (Ir.Var i) ~next ~stop:(Ir.Set (ok, Bool false)) );
              Ir.If (Var ok, k, bad (Ir.Var i));
            ] ) )

(* [k] past a tail at [p] of [n] bytes, its size bound to [v]. *)
let past_tail w v p n k =
  let e = var "e" (Rep w.pr) in
  let ename = Fmt.str "e%d" e.id in
  let w' =
    {
      (bind (bind w v (Ir.Var n)) ename (Ir.Var e)) with
      ranges = Smap.add ename (0, max_int) (Smap.add v (0, beyond) w.ranges);
      guard = None;
      held = [];
    }
  in
  Ir.Let
    ( e,
      Ir.Op (w.pr, Add, pos_term { w with disp = 0 } p, Var n),
      k w' { var = Some ename; at = 0 } )

(* The loop that tests [cond] of each of the [n] bytes of [tw], the byte
   bound to [byte]: [ok] where each holds, [bad i] at the first byte [i]
   where it does not. *)
let each_byte_at w tw byte cond ~n ~ok ~bad =
  let b = var byte (Rep w.vr) in
  let wb =
    { (bind w byte (Ir.Var b)) with ranges = Smap.add byte (0, 255) w.ranges }
  in
  let body i ~next ~stop =
    let bw = var "b" Window in
    let load : Ir.t =
      Load
        {
          win = bw;
          at = 0;
          width = W8;
          endian = Big;
          sign = Unsigned;
          into = w.vr;
        }
    in
    Ir.Within
      {
        win = bw;
        of_ = Var tw;
        at = i;
        known = 1;
        in_ = Ir.Let (b, load, Ir.If (expr wb cond, next, stop));
      }
  in
  while_all ~rep:w.pr ~first:(int w.pr 0) ~n ~step:1 body ~ok ~bad

let each_byte w tw byte cond ~n ~ok ~bad =
  each_byte_at w tw byte cond ~n ~ok ~bad:(fun _ -> bad)

(* In a walk that finds the error, a tail names its field where a byte
   fails: the first that is not zero, the first that breaks its condition,
   or its start where no byte is zero. *)
let tail w kind v p k =
  let pr = w.pr in
  let n = var "n" (Rep pr) and tw = var "t" Window in
  let lr, room = room w p in
  let room = conv ~from:lr ~into:pr room in
  let int_ x = conv ~from:pr ~into:Int x in
  let after = past_tail w v p n k in
  let errors = finds_error w in
  let fail error i =
    if not errors then w.fail w Bounds
    else
      let at = absolute w (Ir.Op (pr, Add, pos_term w p, i)) in
      let field = Option.value ~default:[] (Smap.find_opt v w.tails) in
      w.fail w (Error { at; field; error })
  in
  let scan test error = Ir.If (test, after, fail error (int pr 0)) in
  let size, rest =
    match kind with
    | All -> (room, after)
    | (Zeros | Each _) when Option.is_some w.place -> (room, after)
    | Zeros when errors ->
        ( room,
          each_byte_at w tw "zero"
            (T.Eq (T.Ref (T.I, "zero"), T.Int 0))
            ~n:(Var n) ~ok:after
            ~bad:(fail (Static Non_zero_padding)) )
    | Zeros ->
        let zeros =
          Ir.Rt ("Unchecked.zeros", [ (Pos, Var tw); (Pos, int_ (Var n)) ])
        in
        (room, scan zeros (Static Non_zero_padding))
    | Nul ->
        let ends =
          Ir.Rt ("Unchecked.nul_end", [ (Pos, Var tw); (Pos, int_ room) ])
        in
        ( conv ~from:Int ~into:pr ends,
          scan
            (Ir.Cmp (pr, Signed, Ge, Var n, int pr 0))
            (Static Missing_terminator) )
    | Each (byte, cond) ->
        ( room,
          each_byte_at w tw byte cond ~n:(Var n) ~ok:after
            ~bad:(fail (Constraint (Per_byte, None))) )
  in
  Ir.Within
    {
      win = tw;
      of_ = Var w.win;
      at = pos_term w p;
      known = 0;
      in_ = Ir.Let (n, size, rest);
    }

(* {2 Actions}

   An action is two kinds of expressions over the plan's variables, as the
   emitter writes them ([Legacy_planner.act_text]): one that holds where it
   succeeds, tested as a check is, and one for the value each output it
   sets has where it ends, bound to a variable that shadows the output's
   last binding. A statement after a [Cond] is copied into both branches,
   and a variable the action binds is read as the expression it was last
   bound to on that path, so no join and no mutable variable holds it. *)

let act_text w ~leaf stmts =
  let branch c a b = if a = b then a else Ir.If (expr w c, a, b) in
  let rec go env = function
    | [] -> leaf env true
    | Bind (v, e) :: rest -> go ((v, T.subst_expr env e) :: env) rest
    | Return (T.Bool b) :: _ -> leaf env b
    | Return c :: _ ->
        branch (T.subst_expr env c) (leaf env true) (leaf env false)
    | Abort :: _ -> leaf env false
    | Cond (c, t, e) :: rest -> (
        match T.subst_expr env c with
        | T.Bool b -> go env ((if b then t else e) @ rest)
        | c -> branch c (go env (t @ rest)) (go env (e @ rest)))
  in
  go [] stmts

let act w (a : act) p k =
  let ok = act_text w ~leaf:(fun _ ok -> Ir.Bool ok) a.body in
  let value v =
    act_text w
      ~leaf:(fun env _ ->
        match List.assoc_opt v env with
        | Some e -> expr w e
        | None -> expr w (T.Ref (T.I, v)))
      a.body
  in
  let bound =
    List.fold_left
      (fun (w', binds) v ->
        let x = var v (Rep w.vr) in
        (bind w' v (Ir.Var x), (x, value v) :: binds))
      (w, [])
      (List.filter (fun v -> Sset.mem v w.live) a.sets)
  in
  let w', binds = bound in
  let ranges =
    List.fold_left
      (fun r v ->
        match Smap.find_opt v w.planned with
        | Some range -> Smap.add v range r
        | None -> r)
      w'.ranges a.sets
  in
  let body =
    List.fold_left
      (fun acc (x, e) -> Ir.Let (x, e, acc))
      (k { w' with ranges; facts = no_facts })
      binds
  in
  match ok with
  | Ir.Bool true -> body
  | ok ->
      (* The codec names the field of a failed action, where it starts. *)
      let failure =
        if not (finds_error w) then Action a.field
        else
          let at = absolute w (pos_term w p) in
          Error
            {
              at = Ir.Op (Int, Sub, at, int Int a.back);
              field = a.field.path;
              error = Constraint (Action, None);
            }
      in
      Ir.If (Ir.Not ok, w.fail w failure, body)

(* The walk of an element of [e] in the window [ew] of its bytes, which
   knows nothing of the walk around it, hands out no output and answers
   [bad] at a failed check. *)
let element w ew (e : elems) ~bad =
  {
    w with
    env = Smap.singleton "limit" (int w.pr e.stride);
    ranges = Smap.add "limit" (e.stride, e.stride) w.planned;
    facts = no_facts;
    sums = [];
    views = [];
    words = [];
    win = ew;
    disp = 0;
    limit = "limit";
    guard = Some (ew, { var = None; at = 0 }, e.stride);
    bounded = [];
    tail = false;
    copies = 1;
    settled = [];
    live = Sset.of_list (references e.body);
    exported = Sset.empty;
    held = [];
    region = None;
    naming = false;
    framed = [];
    fail = (fun _ _ -> bad);
    place = None;
  }
