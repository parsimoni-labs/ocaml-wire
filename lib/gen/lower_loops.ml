(* Each loop writes the walk of the records it folds through the one walk,
   {!Lower_walk.run}: an unrolled loop writes it once per frame of an
   iteration, and a field the loop reads ahead is given to the walk of its
   frame, which does not read it again. *)

open Ir
module W = Lower_walk
module C = Lower_check
module T = Wire.Private.Types
module Layout = Wire.Private.Layout

let int = W.int
let var = Ir.var
let unit : Ir.t = Seq []

let fn ?(attrs = []) ?(requires = []) ?doc name params ret body : Ir.fn =
  { name; params; requires; ret; attrs; body; doc }

(* {1 Terms} *)

let iop o a b : Ir.t = Op (Int, o, a, b)
let icmp c a b : Ir.t = Cmp (Int, Signed, c, a, b)
let any l = List.fold_left (fun a b -> Ir.Or (a, b)) (List.hd l) (List.tl l)

(* Positions and sizes as the target holds them: [int], [int64_u] on
   OxCaml. *)
let pop (t : Target.t) o a b : Ir.t = Op (t.pos, o, a, b)
let pcmp (t : Target.t) c a b : Ir.t = Cmp (t.pos, Signed, c, a, b)
let pint (t : Target.t) n = int t.pos n
let of_int (t : Target.t) e = W.conv ~from:Int ~into:t.pos e
let to_int (t : Target.t) e = W.conv ~from:t.pos ~into:Int e
let map = Lower_walk_tree.map

(* The walk [e] with each field [ahead] names bound to the value given, as
   the walk binds a field it reads, and the fields so bound. *)
let given ahead e =
  let hit = ref [] in
  let rec go (e : Ir.t) : Ir.t =
    match e with
    | Let (x, _, b) when List.mem_assoc x.name ahead ->
        if not (List.mem x.name !hit) then hit := x.name :: !hit;
        Let (x, List.assoc x.name ahead, go b)
    | e -> map go e
  in
  let e = go e in
  (e, !hit)

(* {1 What a walk hands [f]} *)

(* What a walk does with a record it accepts. *)
type call =
  | Visit  (** [f acc ~fields]: the caller's [f], or a reduction's step. *)
  | Run of { state : Ir.ty; run : Ir.var -> (Ir.label * Ir.t) list -> Ir.t }
      (** A reduction's step in place, where no closure holds it
          ({!Target.inlines_closures}): [f] is the state, of type [state], and
          [run f fields] updates it. *)

type consumer = {
  name : string;  (** The fold's or the reduction's name. *)
  step : string;  (** The name of its walks, {!Parts.step_of}. *)
  plan : Plan.t;
  selected : Plan.output list;  (** The outputs its walk binds. *)
  params : (Ir.label * Ir.ty) list;  (** What [f] takes after [acc]. *)
  args : C.shared list -> W.w -> (Ir.label * Ir.t) list;
      (** Those values, where it accepts, of the views bound there. *)
  fold : bool;
      (** A fold, whose steps {!Lower_check.fold_steps} writes, rather than a
          reduction. *)
  views : C.shared list;  (** The views it hands out again. *)
  call : call;
}

let fty c : Ir.ty =
  match c.call with
  | Visit -> Fun ((Pos, Poly "a") :: c.params, Poly "a")
  | Run r -> r.state

(* The [f] a walk takes: the caller's, with the views it hands out again. *)
let walk_fty c = C.walk_fty (fty c) c.views

let of_fold (t : Target.t) ~maps plan (f : Parts.resolved) =
  let views = C.shared t f in
  {
    name = f.name;
    step = Parts.step_of f.name;
    plan;
    selected = f.selected;
    params = List.map (C.arg_ty t ~maps) f.args;
    args = (fun views w -> List.map (C.arg t ~views w) f.args);
    fold = true;
    views;
    call = Visit;
  }

(* A reduction's walks hand [f] the fields its expressions read, as [int]s
   labelled by the fields' labels, as {!Lower_reduce} calls them. *)
let of_reduce (t : Target.t) plan ((r : Parts.reduce), fields) =
  {
    name = r.name;
    step = Parts.step_of r.name;
    plan;
    selected = List.map (fun (_, (_, o)) -> o) fields;
    params =
      List.map
        (fun (_, ((f : Plan.field), _)) -> (Ir.Lab f.label, Ir.Rep Int))
        fields;
    args =
      (fun _ w ->
        List.map
          (fun (_, ((f : Plan.field), o)) ->
            ( Ir.Lab f.label,
              W.conv ~from:(W.values_rep w) ~into:Int (W.output_value w o) ))
          fields);
    fold = false;
    views = [];
    call =
      (if t.inlines_closures then Visit
       else
         let state, run = Lower_reduce.step t r fields in
         Run { state; run });
  }

(* The consumer of a walk: [init], [f], [invalid] and the arguments that
   pass them on. *)
let consumer c =
  let init = var "init" (Poly "a") in
  let f = var "f" (walk_fty c) in
  let invalid = var "invalid" (Fun ([ (Pos, Poly "a") ], Poly "a")) in
  (init, f, invalid)

let pass ?(init = fun v -> Ir.Var v) (i, f, v) : (Ir.label * Ir.t) list =
  [ (Lab "init", init i); (Lab "f", Var f); (Lab "invalid", Var v) ]

let params (i, f, v) : (Ir.label * Ir.var) list =
  [ (Lab "init", i); (Lab "f", f); (Lab "invalid", v) ]

(* The walk of the record of [c] in [win], [limit] bytes long of which
   [known] lie in the buffer: [accept e app] where it accepts, [app] the call
   of [f] on [init] and [e] where the record ends, [fail] where it does not.
   Each field [ahead] names is given its value. *)
let record ?(ahead = []) ?origin (t : Target.t) c ~win ~limit ~known ~fail
    ~accept =
  let body =
    W.run ?origin t c.plan (Fold c.selected) ~win ~limit ~known
      ~fail:(fun _ _ -> fail)
      ~accept:(fun w p -> accept w p)
  in
  given ahead body

let apply c ~f ~init w =
  match c.call with
  | Visit -> C.apply_f ~f c.views (fun views -> (Pos, init) :: c.args views w)
  | Run r -> Ir.Seq [ r.run f (c.args c.views w); init ]

(* [acc] set to the walk of the record of [limit] bytes at [at] in [buf],
   [known] of them in the buffer. [at] is bound first: the local functions
   of the walk read no mutable variable on OxCaml. A frame of a variable
   [limit] is the guard of its bytes, which the loop's bound measured to
   fit, so that a cut of its walk requires them. *)
let frame ?(named = false) (t : Target.t) c ~buf ~at ~limit ~known ~acc ~f
    ~invalid =
  let g = var "g" Window and cur = var "current" (Poly "a") in
  let base = var "base" (Rep t.pos) in
  let invalid = Ir.Apply (Var invalid, [ (Pos, Var cur) ]) in
  let body, _ =
    record
      ~origin:(buf, to_int t (Var base))
      t c ~win:g ~limit ~known ~fail:invalid
      ~accept:(fun w _ -> apply c ~f ~init:(Var cur) w)
  in
  let body =
    if named then Lower_walk_cuts.mark ~record:true "" body else body
  in
  let within of_ at = Ir.Within { win = g; of_; at; known; in_ = body } in
  let frame =
    match limit with
    | Var _ when not t.slices ->
        let fw = var "frame" Window in
        Ir.Guard
          {
            win = fw;
            of_ = Var buf;
            at = Var base;
            len = limit;
            fails = Bool false;
            rest = None;
            ok = within (Var fw) (Int (t.pos, 0L));
            fail = invalid;
          }
    | _ -> within (Var buf) (Var base)
  in
  Ir.Let (base, at, Let (cur, Var acc, Set (acc, frame)))

(* [body] in the scope of [bindings], in order. *)
let lets bindings body =
  List.fold_right (fun (x, v) body -> Ir.Let (x, v, body)) bindings body

(* While [cursor <= last], [body] then [cursor] moved [by]. *)
let stepping (t : Target.t) ~cursor ~last ~by body =
  Ir.While
    ( pcmp t Le (Var cursor) last,
      Seq (body @ [ Set (cursor, pop t Add (Var cursor) by) ]) )

(* What a loop that moves [cursor] from [first] to [stop] keeps and how it
   ends: the cursor between the two, and the bytes left before [stop] fewer
   each iteration. *)
let within_region (t : Target.t) ~cursor ~first ~stop : Ir.req list =
  let left = pop t Sub (of_int t stop) (Var cursor) in
  [
    Nat (pop t Sub (Var cursor) (of_int t first));
    Nat left;
    Decreases (cursor, left);
  ]

(* {1 The bytes a frame needs} *)

(* The bytes a frame needs before its first variable offset: the leading
   prefixes, then those of the first optional field. A loop whose frames hold
   that many tests none of their bounds per frame. *)
let rec fixed_need = function
  | Plan.Prefix (_, n) :: rest -> Plan.extent n (fixed_need rest)
  | Plan.Gate (_, _, _, inner) :: _ -> fixed_need inner
  | _ -> 0

(* Whether the walk starts with the bound check of a prefix, which rejects a
   record of no bytes. *)
let checks_len (plan : Plan.t) =
  match plan.nodes with Prefix (_, n) :: _ -> n > 0 | _ -> false

(* The fields at constant offsets in the bytes {!fixed_need} counts that an
   optional field holds, with the leading prefixes' where [gated], each with
   its offset in the frame. *)
let rec gated_fields ~gated at = function
  | Plan.Prefix (fields, n) :: rest ->
      (if gated then
         List.map (fun (f : Plan.field) -> (f, Plan.extent at f.offset)) fields
       else [])
      @ gated_fields ~gated (Plan.extent at n) rest
  | Plan.Gate (_, _, _, inner) :: _ -> gated_fields ~gated:true at inner
  | _ -> []

(* The variables the conditions of the optional fields of [nodes] read. *)
let rec tested = function
  | [] -> []
  | Plan.Gate (e, _, _, body) :: rest ->
      T.collect_refs e @ tested body @ tested rest
  | Plan.Region (_, _, body) :: rest -> tested body @ tested rest
  | ( Plan.Prefix _ | Plan.Span _ | Plan.Test _ | Plan.Tail _ | Plan.Elems _
    | Plan.Act _ )
    :: rest ->
      tested rest

(* How a walk of [t] holds the values of its fields. *)
let values_rep (t : Target.t) : Ir.rep =
  if t.pos = Int && not t.slices then t.wide else t.pos

(* The load of the field [f] at [k] of a window holding [need] bytes: a byte on
   every target, a big-endian unsigned word of 16 or 32 bits where values are
   [int64_u], one of 16 bits through a 32-bit load as a walk reads it. *)
let ahead_load (t : Target.t) (f : Plan.field) ~k ~need =
  let vr = values_rep t in
  let load width bytes sign =
    Some
      ( bytes,
        fun win : Ir.t ->
          Load { win; at = k; width; endian = Big; sign; into = vr } )
  in
  let word = Lower_walk_terms.u16_word vr ~held:(Some need) ~k ~endian:Big in
  match (f.store, word) with
  | Layout.Int { width = 8; signed = false; _ }, _ when vr = Ir.U64 ->
      (* The 16-bit little-endian load that ends on the byte, or starts on
         it: at an [int64_u] position, one load with no tagging of the
         address, as [Lower_walk_terms.unsigned] reads a byte. *)
      let le16 win at : Ir.t =
        Load
          { win; at; width = W16; endian = Little; sign = Unsigned; into = vr }
      in
      if k >= 1 then
        Some (1, fun win -> Ir.Op (vr, Shr, le16 win (k - 1), int Int 8))
      else Some (2, fun win -> Ir.Op (vr, And, le16 win k, Ir.Int (vr, 255L)))
  | Layout.Int { width = 8; signed; _ }, _ ->
      load W8 1 (if signed then Ir.Signed else Unsigned)
  | Layout.Int { width = 16; signed = false; endian = T.Big }, Some read ->
      Some (2, read)
  | Layout.Int { width = (16 | 32) as width; signed = false; endian = T.Big }, _
    when vr = Ir.U64 ->
      load (if width = 16 then W16 else W32) (width / 8) Unsigned
  | _ -> None

(* The fields a loop reads for each of its frames before it walks them: those
   that choose an optional field, in the [need] bytes every frame holds. A
   frame's walk then dispatches on a value loaded before the branches of the
   frames before it, so a mispredicted branch of one frame does not delay the
   next frame's choice by a load. *)
let read_aheads ?(leading = false) (t : Target.t) (plan : Plan.t) ~need =
  let tested = tested plan.nodes in
  List.filter_map
    (fun ((f : Plan.field), k) ->
      if not (List.mem f.id tested) then None
      else
        match ahead_load t f ~k ~need with
        | Some (bytes, load) when k + bytes <= need -> Some (f.id, load)
        | _ -> None)
    (gated_fields ~gated:leading 0 plan.nodes)

(* {1 The walk of a frame}

   A frame known to hold the [need] bytes before the first variable offset
   of its record, and so every frame of the loop over slots at least [need]
   bytes apart and each frame the loop over an index tests to hold them, is
   walked by one function, [<step>_index_frame], given the fields in those
   bytes that choose an optional field. *)

type index = {
  idx : string;
  need : int;
  ahead : (string * (Ir.var -> Ir.t)) list;  (** The fields read ahead. *)
  tuple : bool;  (** One function reads them all, as an unboxed tuple. *)
}

let ahead_name l k =
  match l.ahead with
  | [ _ ] -> l.idx ^ "_ahead"
  | _ when l.tuple -> l.idx ^ "_ahead"
  | _ -> Fmt.str "%s_ahead_%d" l.idx k

(* The walk of a frame of [c] known to hold its leading bytes, where it has
   any: the bytes it knows, and the fields read ahead for it that its walk
   reads. *)
let index_of (t : Target.t) c =
  match fixed_need c.plan.nodes with
  | 0 -> None
  | need ->
      let ahead = read_aheads ~leading:true t c.plan ~need in
      let _, used =
        record t c ~win:(var "g" Window) ~limit:(pint t need) ~known:need
          ~ahead:(List.map (fun (id, _) -> (id, int (values_rep t) 0)) ahead)
          ~fail:unit
          ~accept:(fun _ _ -> unit)
      in
      let ahead = List.filter (fun (id, _) -> List.mem id used) ahead in
      Some
        {
          idx = c.step ^ "_index";
          need;
          ahead;
          tuple = t.mutable_locals && List.length ahead >= 2;
        }

(* [acc] set to [<idx>_frame] of the frame at [base], [stop] bytes long,
   [known] whether it holds [need] bytes, given the read-ahead fields
   [fields]. *)
let frame_call l ~buf ~length ~known ~base ~stop ~acc ~f ~invalid fields =
  Ir.Set
    ( acc,
      Call
        ( l.idx ^ "_frame",
          [
            (Ir.Pos, Ir.Var buf);
            (Lab "length", Var length);
            (Lab "known", known);
            (Lab "base", base);
            (Lab "stop", stop);
            (Lab "current", Var acc);
          ]
          @ List.map2 (fun (id, _) x -> (Ir.Lab id, x)) l.ahead fields
          @ [ (Lab "f", Var f); (Lab "invalid", Var invalid) ] ) )

(* [call] where the [stop] bytes at [base] of [buf] lie in it: the guard of
   those bytes, which the loop's bound measured to fit, as a frame of a
   variable limit is ({!frame}), which OCaml prints as [call] alone. A slice
   holds its own length. *)
let spanned (t : Target.t) ~buf ~base ~stop call =
  if t.slices then call
  else
    Ir.Guard
      {
        win = var "frame" Window;
        of_ = Var buf;
        at = base;
        len = stop;
        fails = Bool false;
        rest = None;
        ok = call;
        fail = unit;
      }

(* {1 A reduction's steps}

   The walk of one record of a reduction, in a window of its own, as
   {!Lower_check.fold_steps} writes a fold's. *)

let step_within (t : Target.t) c =
  let buf = var "buf" Window and length = var "length" (Rep Int) in
  let off = var "off" (Rep Int) and len = var "len" (Rep Int) in
  let ((init, f, invalid) as cs) = consumer c in
  let r = var "r" Window in
  let reject = Ir.Apply (Var invalid, [ (Pos, Var init) ]) in
  let walk, _ =
    record ~origin:(buf, Var off) t c ~win:r ~limit:(of_int t (Var len))
      ~known:0 ~fail:reject ~accept:(fun w _ -> apply c ~f ~init:(Var init) w)
  in
  let fails =
    any
      ([ icmp Lt (Var off) (int Int 0) ]
      @ (if checks_len c.plan then [] else [ icmp Lt (Var len) (int Int 0) ])
      @ [ icmp Gt (Var len) (iop Sub (Var length) (Var off)) ])
  in
  let body =
    Ir.Guard
      {
        win = r;
        of_ = Var buf;
        at = Var off;
        len = Var len;
        fails;
        rest = None;
        ok = walk;
        fail = reject;
      }
  in
  fn (c.step ^ "_within") ~attrs:[ Inline_always ]
    ~requires:[ Is (length, Length buf) ]
    ([ (Ir.Pos, buf); (Lab "length", length); (Pos, off); (Pos, len) ]
    @ params cs)
    (Poly "a") body

let steps (t : Target.t) c =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) in
  let cs = consumer c in
  [
    step_within t c;
    fn c.step ~attrs:[ Inline_always ]
      ([ (Ir.Pos, buf); (Pos, off); (Pos, len) ] @ params cs)
      (Poly "a")
      (Call
         ( c.step ^ "_within",
           [
             (Ir.Pos, Ir.Var buf);
             (Lab "length", Length buf);
             (Pos, Var off);
             (Pos, Var len);
           ]
           @ pass cs ));
  ]

(* {1 Slots}

   [<step>_frames buf off len ~stride] folds the records in the slots of
   [stride] bytes from [off], [len] bytes in all. The frame guard and a
   positive stride keep [off + len - stride] from overflowing and every frame
   inside [off + len]; each frame gets all its checks, so a short frame
   cannot borrow bytes from the next. *)

(* The frames walked per iteration of the loop over slots: OCaml polls for
   signals at each loop back edge, so unrolling amortises one poll over
   [unroll] frames. *)
let unroll = 4

(* The loads of the read-ahead fields of each frame the walks [used]. *)
let ahead_loads ~buf ~known ~base ~used bases loaded =
  List.concat_map
    (fun ((j, _), vs) ->
      List.filter_map
        (fun (id, x, load) ->
          if List.mem id used then
            let a = var "a" Window in
            Some
              ( x,
                Ir.Within
                  { win = a; of_ = Var buf; at = base j; known; in_ = load a }
              )
          else None)
        vs)
    (List.combine bases loaded)

(* The read-ahead fields [ahead] of each frame at [bases], each named after
   its frame. *)
let ahead_vars (t : Target.t) ahead bases =
  List.map
    (fun (j, _) ->
      List.map
        (fun (id, load) ->
          (id, var (Fmt.str "%s_%d" id j) (Rep (values_rep t)), load))
        ahead)
    bases

(* The walks of the frames at [bases], in order, each knowing [known]
   bytes, and the loads before them. With [index], each is [<idx>_frame],
   given its read-ahead fields: those that choose an optional field are loaded
   for every frame before the walk of the first, those of the leading prefixes
   before its own walk. The loop over the rest walks its one frame so too, so
   that it calls the same walk as an iteration of [unroll] frames. *)
let ahead_frames ?index (t : Target.t) c ~buf ~length ~stride_p ~acc ~f ~invalid
    ~known bases =
  let base j = Ir.Var (List.assoc j bases) in
  match index with
  | None ->
      ( [],
        List.map
          (fun (j, _) ->
            frame t c ~buf ~at:(base j) ~limit:stride_p ~known ~acc ~f ~invalid)
          bases )
  | Some l ->
      let early = read_aheads t c.plan ~need:known in
      let loaded = ahead_vars t l.ahead bases in
      let all = List.map fst l.ahead in
      let is_early (id, _, _) = List.mem_assoc id early in
      let walk ((j, _) as b) vs =
        let late = List.filter (fun x -> not (is_early x)) vs in
        lets
          (ahead_loads ~buf ~known ~base ~used:all [ b ] [ late ])
          (spanned t ~buf ~base:(base j) ~stop:stride_p
             (frame_call l ~buf ~length ~known:(Bool true) ~base:(base j)
                ~stop:stride_p ~acc ~f ~invalid
                (List.map (fun (_, x, _) -> Ir.Var x) vs)))
      in
      let loads =
        ahead_loads ~buf ~known ~base ~used:all bases
          (List.map (List.filter is_early) loaded)
      in
      (loads, List.map2 walk bases loaded)

(* The [unroll] frames at [cursor] and [stride_of j] past it, then [cursor]
   moved past them. *)
let unrolled_frames ?index (t : Target.t) c ~buf ~length ~stride_p ~stride_of
    ~cursor ~acc ~f ~invalid ~known =
  let bases =
    List.init unroll (fun j -> (j, var (Fmt.str "base_%d" j) (Rep t.pos)))
  in
  let loads, walks =
    ahead_frames ?index t c ~buf ~length ~stride_p ~acc ~f ~invalid ~known bases
  in
  let at (j, b) =
    (b, if j = 0 then Ir.Var cursor else pop t Add (Var cursor) (stride_of j))
  in
  lets (List.map at bases)
    (lets loads
       (Seq (walks @ [ Set (cursor, pop t Add (Var cursor) (stride_of unroll)) ])))

(* The loop over frames that each hold [known] bytes: [unroll] frames an
   iteration where [stride <= len / unroll], which keeps
   [off + len - unroll * stride] from overflowing or falling below [off],
   the read-ahead fields of each loaded before the walk of the first; then
   the rest one by one. *)
let slot_loops ?index (t : Target.t) c ~buf ~off ~len ~stride ~stride_p ~cursor
    ~last ~acc ~f ~invalid ~known =
  let length = var "length" (Rep Int) in
  let last_n = var (Fmt.str "last_%d" unroll) (Rep t.pos) in
  let strides =
    List.init (unroll - 1) (fun i ->
        let j = i + 2 in
        (j, var (Fmt.str "stride_%d" j) (Rep t.pos)))
  in
  let stride_of j = if j = 1 then stride_p else Ir.Var (List.assoc j strides) in
  let iteration =
    unrolled_frames ?index t c ~buf ~length ~stride_p ~stride_of ~cursor ~acc ~f
      ~invalid ~known
  in
  let unrolled =
    Ir.If
      ( icmp Le (Var stride) (iop Div (Var len) (int Int unroll)),
        Let
          ( last_n,
            of_int t
              (iop Sub
                 (iop Add (Var off) (Var len))
                 (iop Mul (int Int unroll) (Var stride))),
            List.fold_right
              (fun (j, s) acc ->
                Ir.Let (s, of_int t (iop Mul (int Int j) (Var stride)), acc))
              strides
              (While (pcmp t Le (Var cursor) (Var last_n), iteration)) ),
        unit )
  in
  let rest =
    let b = var "base_0" (Rep t.pos) in
    let loads, walks =
      ahead_frames ?index t c ~buf ~length ~stride_p ~acc ~f ~invalid ~known
        [ (0, b) ]
    in
    stepping t ~cursor ~last:(Var last) ~by:stride_p
      [ Let (b, Var cursor, lets loads (Seq walks)) ]
  in
  (* [<idx>_frame] takes the length of the buffer. *)
  let bound =
    if Option.is_some index then [ (length, Ir.Length buf) ] else []
  in
  lets bound (Seq [ unrolled; rest ])

(* The loop of [<step>] over frames too short to hold the bytes the frame
   loop knows. *)
let short_loop (t : Target.t) c ~buf ~stride ~stride_p ~cursor ~last ~acc ~f
    ~invalid =
  let base = var "base" (Rep t.pos) and cur = var "current" (Poly "a") in
  Ir.While
    ( pcmp t Le (Var cursor) (Var last),
      Let
        ( base,
          Var cursor,
          Let
            ( cur,
              Var acc,
              Seq
                [
                  Set
                    ( acc,
                      Call
                        ( c.step,
                          [
                            (Pos, Var buf);
                            (Pos, to_int t (Var base));
                            (Pos, Var stride);
                          ]
                          @ pass ~init:(fun _ -> Var cur) (cur, f, invalid) ) );
                  Set (cursor, pop t Add (Var base) stride_p);
                ] ) ) )

(* On OCaml the loop over frames too short for the frame loop is a function
   of its own, so that the variables of the walk it calls take no register
   from the frame loop. *)
let frames_short (t : Target.t) c =
  let buf = var "buf" Window and stride = var "stride" (Rep Int) in
  let last = var "last" (Rep Int) and off = var "off" (Rep Int) in
  let ((init, f, invalid) as cs) = consumer c in
  let acc = var "acc" (Poly "a") and cursor = var "cursor" (Rep t.pos) in
  fn (c.step ^ "_frames_short") ~attrs:[ Inline_never ]
    ~requires:
      [
        Nat (iop Sub (Var stride) (int Int 1));
        Nat (iop Sub (iop Sub (Length buf) (Var last)) (Var stride));
        Decreases
          (cursor, iop Add (iop Sub (Var last) (Var cursor)) (Var stride));
      ]
    ([
       (Ir.Pos, buf);
       (Lab "stride", stride);
       (Lab "last", last);
       (Lab "off", off);
     ]
    @ params cs)
    (Poly "a")
    (Mut
       ( acc,
         Var init,
         Mut
           ( cursor,
             Var off,
             Seq
               [
                 short_loop t c ~buf ~stride ~stride_p:(Var stride) ~cursor
                   ~last ~acc ~f ~invalid;
                 Var acc;
               ] ) ))

let short_apart (t : Target.t) = not t.mutable_locals

(* Whether [len] bytes at [off] leave [buf] or [stride] is not positive. *)
let bad_frames ~buf ~off ~len ~stride =
  any
    [
      icmp Le (Var stride) (int Int 0);
      icmp Lt (Var off) (int Int 0);
      icmp Lt (Var len) (int Int 0);
      icmp Gt (Var len) (iop Sub (Length buf) (Var off));
    ]

(* [acc] set to [<name>_short] of the frames from [off] to [last]. *)
let short_call t ~name ~buf ~stride ~last ~off ~acc cs =
  Ir.Set
    ( acc,
      Call
        ( name ^ "_short",
          [
            (Pos, Var buf);
            (Lab "stride", Var stride);
            (Lab "last", to_int t (Var last));
            (Lab "off", Var off);
          ]
          @ pass ~init:(fun _ -> Var acc) cs ) )

let frames (t : Target.t) c =
  let name = c.step ^ "_frames" in
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) and stride = var "stride" (Rep Int) in
  let ((init, f, invalid) as cs) = consumer c in
  let acc = var "acc" (Poly "a") and cursor = var "cursor" (Rep t.pos) in
  let last = var "last" (Rep t.pos) in
  let stride_w = var "stride_word" (Rep t.pos) in
  let stride_p = if t.pos = Int then Ir.Var stride else Var stride_w in
  let loops known =
    slot_loops ?index:(index_of t c) t c ~buf ~off ~len ~stride ~stride_p
      ~cursor ~last ~acc ~f ~invalid ~known
  in
  let short =
    if short_apart t then short_call t ~name ~buf ~stride ~last ~off ~acc cs
    else short_loop t c ~buf ~stride ~stride_p ~cursor ~last ~acc ~f ~invalid
  in
  (* The loop over frames that hold the leading prefixes comes last, where
     the compiler closes it with one conditional branch. *)
  let loops =
    match fixed_need c.plan.nodes with
    | 0 -> loops 0
    | need -> Ir.If (icmp Lt (Var stride) (int Int need), short, loops need)
  in
  let body =
    Ir.Mut
      ( acc,
        Var init,
        Mut
          ( cursor,
            of_int t (Var off),
            Let
              ( last,
                of_int t (iop Sub (iop Add (Var off) (Var len)) (Var stride)),
                Seq [ loops; Var acc ] ) ) )
  in
  let body =
    if t.pos = Int then body else Ir.Let (stride_w, of_int t (Var stride), body)
  in
  fn name ~attrs:[ Inline_always ]
    ~requires:
      (within_region t ~cursor ~first:(Var off)
         ~stop:(iop Add (Var off) (Var len)))
    ([ (Ir.Pos, buf); (Pos, off); (Pos, len); (Lab "stride", stride) ]
    @ params cs)
    (Poly "a")
    (Seq
       [
         If
           ( bad_frames ~buf ~off ~len ~stride,
             Invalid_arg (name ^ ": invalid frame bounds or stride"),
             unit );
         body;
       ])

(* {1 Records back to back} *)

(* The records an iteration of [<step>_back] walks: [unroll], or as many as
   32 bytes hold for smaller records, at most 8. *)
let back_unroll size = max unroll (min 8 (32 / size))

(* Where the walks of records back to back start: at the [~off] a reduction
   passes, at [0] for a fold. *)
let start c =
  if c.fold then ([], int Int 0)
  else
    let off = var "off" (Rep Int) in
    ([ (Ir.Lab "off", off) ], Ir.Var off)

(* [<step>_back buf ~whole], the fold of records of constant [size] bytes
   back to back over the [whole] bytes from {!start}, a multiple of [size]
   its caller tests to lie in [buf]. An iteration walks [back_unroll size]
   records, each knowing its [size] bytes, so the loop tests no bound per
   record and polls once per iteration; the records left are walked one at a
   time. *)
let back (t : Target.t) c ~size =
  let buf = var "buf" Window and whole = var "whole" (Rep Int) in
  let off, start = start c in
  let ((init, f, invalid) as cs) = consumer c in
  let acc = var "acc" (Poly "a") and cursor = var "cursor" (Rep t.pos) in
  let k = back_unroll size in
  let last = var "last" (Rep t.pos) and last1 = var "last" (Rep t.pos) in
  let at j =
    if j = 0 then Ir.Var cursor else pop t Add (Var cursor) (pint t (j * size))
  in
  let one j =
    frame ~named:true t c ~buf ~at:(at j) ~limit:(pint t size) ~known:size ~acc
      ~f ~invalid
  in
  let stop = if c.fold then Ir.Var whole else iop Add start (Var whole) in
  let past n = of_int t (iop Sub stop (int Int n)) in
  fn (c.step ^ "_back") ~attrs:[ Inline_always ]
    ~requires:
      ((if c.fold then [] else [ Ir.Nat start ])
      @ [ Nat (Var whole); Nat (iop Sub (Length buf) stop) ]
      @ within_region t ~cursor ~first:start ~stop)
    (((Ir.Pos, buf) :: off) @ [ (Lab "whole", whole) ] @ params cs)
    (Poly "a")
    (Mut
       ( acc,
         Var init,
         Mut
           ( cursor,
             (if c.fold then pint t 0 else of_int t start),
             Let
               ( last,
                 past (k * size),
                 Seq
                   [
                     stepping t ~cursor ~last:(Var last)
                       ~by:(pint t (k * size))
                       (List.init k one);
                     Let
                       ( last1,
                         past size,
                         Seq
                           [
                             stepping t ~cursor ~last:(Var last1)
                               ~by:(pint t size)
                               [ one 0 ];
                             Var acc;
                           ] );
                   ] ) ) ))

(* Where [<step>_seq] stops: at the [~stop] a reduction passes, at the end of
   [buf] for a fold. *)
let seq_stop c ~buf =
  if c.fold then ([], Ir.Length buf)
  else
    let stop = var "stop" (Rep Int) in
    ([ (Ir.Lab "stop", stop) ], Ir.Var stop)

(* [<step>_seq buf ~refused], the fold of records of variable size back to
   back from {!start} to {!seq_stop}, which its caller tests to lie in [buf].
   The loop's condition keeps the cursor before that end, so each record is
   walked to it with no test of its window; a refused record sets [refused] to its offset and ends the
   loop. Unless the walk starts with the bound check of a prefix, a record of
   no bytes ends the loop too, since it would not move the cursor.

   On OxCaml the walk answers the accumulator and the record's end as one
   unboxed pair, the end of a refused record at [base] being
   [length + 1 + base], past the buffer, which ends the loop. On OCaml the walk
   sets [next] where it accepts the record; a refused record leaves it where
   the record before ended, or sets it to [-1] where an accepted record may
   hold no bytes. *)
(* The record at [cursor] walked into [acc], [cursor] moved past it. *)
let seq_boxed_step (t : Target.t) c ~buf ~refused ~f ~next ~length ~acc ~cursor
    =
  let base = var "base" (Rep Int) and stop = var "stop" (Rep Int) in
  let cur = var "init" (Poly "a") and n = var "n" (Rep Int) in
  let r = var "r" Window in
  (* A record whose walk starts with the bound check of a prefix ends past
     [base] where it is accepted, so a refused one leaves [next] at [base],
     where the record before ended. *)
  let moves = checks_len c.plan in
  let walk, _ =
    record ~origin:(buf, Var base) t c ~win:r ~limit:(Var stop) ~known:0
      ~fail:
        (if moves then Var cur else Seq [ Set (next, int Int (-1)); Var cur ])
      ~accept:(fun w p ->
        Seq
          [
            Set (next, iop Add (Var base) (W.pos_term w p));
            apply c ~f ~init:(Var cur) w;
          ])
  in
  let refused_at = Ir.Set (refused, Var base) in
  lets
    [
      (base, Var cursor); (stop, iop Sub (Var length) (Var base)); (cur, Var acc);
    ]
    (Seq
       [
         Set
           ( acc,
             Within
               { win = r; of_ = Var buf; at = Var base; known = 0; in_ = walk }
           );
         Let
           ( n,
             Var next,
             If
               ( icmp Gt (Var n) (Var base),
                 Set (cursor, Var n),
                 Seq
                   [
                     (if moves then refused_at
                      else If (icmp Lt (Var n) (int Int 0), refused_at, unit));
                     Set (cursor, Var length);
                   ] ) );
       ])

let seq_boxed (t : Target.t) c =
  let buf = var "buf" Window and refused = var "refused" (Ref (Rep Int)) in
  let init = var "init" (Poly "a") and f = var "f" (walk_fty c) in
  let next = var "next" (Rep Int) and length = var "length" (Rep Int) in
  let acc = var "acc" (Poly "a") and cursor = var "cursor" (Rep Int) in
  let step = seq_boxed_step t c ~buf ~refused ~f ~next ~length ~acc ~cursor in
  let off, start = start c and stop, limit = seq_stop c ~buf in
  fn (c.step ^ "_seq") ~attrs:[ Inline_always ]
    (((Ir.Pos, buf) :: off) @ stop
    @ [ (Lab "refused", refused); (Lab "init", init); (Lab "f", f) ])
    (Poly "a")
    (Mut
       ( next,
         int Int 0,
         Let
           ( length,
             limit,
             Mut
               ( acc,
                 Var init,
                 Mut
                   ( cursor,
                     start,
                     Seq
                       [
                         While (icmp Lt (Var cursor) (Var length), step);
                         Var acc;
                       ] ) ) ) ))

(* The record at [cursor] walked into [acc], [cursor] moved past it, past
   [length] where it is refused. Where a record ends at one term plus a
   constant, [fixed] is [base] plus the constant, so that the next cursor is
   one addition after the load of the term. [stop] is measured from [fixed] as
   well: a second use keeps the compiler from adding the constant last. *)
let seq_unboxed_step (t : Target.t) c ~buf ~f ~length ~acc ~cursor ~known =
  let base = var "base" (Rep t.pos) and stop = var "stop" (Rep t.pos) in
  let cur = var "init" (Poly "a") and r = var "r" Window in
  let a = var "a" (Poly "a") and next = var "next" (Rep t.pos) in
  let fixed = var "fixed" (Rep t.pos) and constant = ref None in
  let ends w p =
    match (W.offset w p, !constant) with
    | Some (e, n), None ->
        constant := Some n;
        pop t Add (Var fixed) e
    | Some (e, n), Some m when n = m -> pop t Add (Var fixed) e
    | _ -> pop t Add (Var base) (W.pos_term w p)
  in
  let walk, _ =
    record
      ~origin:(buf, to_int t (Var base))
      t c ~win:r ~limit:(Var stop) ~known
      ~fail:
        (Tuple
           [ Var cur; pop t Add (Var length) (pop t Add (Var base) (pint t 1)) ])
      ~accept:(fun w p -> Tuple [ apply c ~f ~init:(Var cur) w; ends w p ])
  in
  let advance =
    if checks_len c.plan then Ir.Var next
    else If (pcmp t Gt (Var next) (Var base), Var next, Var length)
  in
  let bindings =
    match !constant with
    | None -> [ (stop, pop t Sub (Var length) (Var cursor)) ]
    | Some n ->
        [
          (fixed, pop t Add (Var cursor) (pint t n));
          (stop, pop t Add (pop t Sub (Var length) (Var fixed)) (pint t n));
        ]
  in
  Ir.Let
    ( base,
      Var cursor,
      lets bindings
        (Let
           ( cur,
             Var acc,
             Let_tuple
               ( [ a; next ],
                 Within
                   { win = r; of_ = Var buf; at = Var base; known; in_ = walk },
                 Seq [ Set (acc, Var a); Set (cursor, advance) ] ) )) )

(* Where the walk starts with the bound check of a prefix of [n] bytes, the
   loop runs while [n] bytes are left, which is that check: a record walks
   knowing them, and bytes left that are fewer are a record refused at the
   cursor. *)
let seq_unboxed (t : Target.t) c =
  let buf = var "buf" Window and refused = var "refused" (Ref (Rep Int)) in
  let init = var "init" (Poly "a") and f = var "f" (walk_fty c) in
  let length = var "length" (Rep t.pos) and last = var "last" (Rep t.pos) in
  let acc = var "acc" (Poly "a") and cursor = var "cursor" (Rep t.pos) in
  let known =
    match c.plan.nodes with Plan.Prefix (_, n) :: _ when n > 0 -> n | _ -> 0
  in
  let step () = seq_unboxed_step t c ~buf ~f ~length ~acc ~cursor ~known in
  let inside =
    if known = 0 then pcmp t Lt (Var cursor) (Var length)
    else pcmp t Le (Var cursor) (Var last)
  in
  let refuse at = Ir.Set (refused, to_int t at) in
  let past =
    refuse (pop t Sub (pop t Sub (Var cursor) (Var length)) (pint t 1))
  in
  let short =
    if known = 0 then unit
    else If (pcmp t Lt (Var cursor) (Var length), refuse (Var cursor), unit)
  in
  let off, start = start c and stop, limit = seq_stop c ~buf in
  fn (c.step ^ "_seq") ~attrs:[ Inline_always ]
    (((Ir.Pos, buf) :: off) @ stop
    @ [ (Lab "refused", refused); (Lab "init", init); (Lab "f", f) ])
    (Poly "a")
    (Let
       ( length,
         of_int t limit,
         lets
           (if known = 0 then []
            else [ (last, pop t Sub (Var length) (pint t known)) ])
           (Mut
              ( acc,
                Var init,
                Mut
                  ( cursor,
                    (if c.fold then pint t 0 else of_int t start),
                    Seq
                      [
                        While
                          (inside, Seq [ step (); If (inside, step (), unit) ]);
                        If (pcmp t Gt (Var cursor) (Var length), past, short);
                        Var acc;
                      ] ) )) ))

let seq (t : Target.t) c =
  if t.mutable_locals then seq_unboxed t c else seq_boxed t c

(* {1 An index of frames}

   [<step>_index buf ~offs ~lens] folds the records in the frames of
   [lens.(i)] bytes at [offs.(i)]. The loop is pipelined one frame deep:
   before it walks a frame it loads the next frame's offset and length (the
   last frame's again after the last), tests that the next frame lies in the
   buffer and holds the [need] bytes before its first variable offset, and if
   so loads the fields in those bytes that choose an optional field. A frame
   so tested is walked with those fields given; any other goes through
   [<step>_within]. On OCaml the loop walks one frame an iteration, so the
   function it is inlined into holds one copy of the walk and its cuts; on
   OxCaml two frames an iteration first, which hold two more. *)

(* [<idx>_known ~length base stop]: the frame lies in the buffer and holds
   [need] bytes. On OxCaml the bounds are the sign of one [logor] of
   [int64_u]s, which hold the differences of two [int]s without wrapping. *)
let index_known (t : Target.t) l =
  let length = var "length" (Rep t.pos) in
  let base = var "base" (Rep t.pos) and stop = var "stop" (Rep t.pos) in
  let body =
    if t.pos = U64 then
      pcmp t Ge
        (pop t Or
           (pop t Or (Var base)
              (pop t Sub (pop t Sub (Var length) (Var base)) (Var stop)))
           (pop t Sub (Var stop) (pint t l.need)))
        (pint t 0)
    else
      Ir.And
        ( And
            ( pcmp t Ge (Var base) (pint t 0),
              pcmp t Ge (Var stop) (pint t l.need) ),
          pcmp t Le (Var stop) (pop t Sub (Var length) (Var base)) )
  in
  fn (l.idx ^ "_known") ~attrs:[ Inline_always ]
    [ (Lab "length", length); (Pos, base); (Pos, stop) ]
    Bool body

let index_ahead (t : Target.t) l =
  let vr = values_rep t in
  let one name loads =
    let buf = var "buf" Window and known = var "known" Bool in
    let base = var "base" (Rep t.pos) in
    let a = var "a" Window in
    let value =
      match loads with
      | [ load ] -> load a
      | loads -> Ir.Tuple (List.map (fun load -> load a) loads)
    in
    let zero =
      match loads with
      | [ _ ] -> int vr 0
      | loads -> Ir.Tuple (List.map (fun _ -> int vr 0) loads)
    in
    let ret : Ir.ty =
      match loads with
      | [ _ ] -> Rep vr
      | loads -> Tuple (List.map (fun _ -> Ir.Rep vr) loads)
    in
    fn name ~attrs:[ Inline_always ]
      [ (Pos, buf); (Lab "known", known); (Pos, base) ]
      ret
      (If
         ( Var known,
           Within
             {
               win = a;
               of_ = Var buf;
               at = Var base;
               known = l.need;
               in_ = value;
             },
           zero ))
  in
  if l.tuple then [ one (ahead_name l 0) (List.map snd l.ahead) ]
  else List.mapi (fun k (_, load) -> one (ahead_name l k) [ load ]) l.ahead

(* What [<idx>_frame] requires of the frame [g] it walks where [known]: its
   [stop] bytes lie in the buffer, as the caller tested or its loop's bound
   measured, and each field read ahead, [aheads], lies in what its load
   holds. *)
let frame_requires (t : Target.t) l ~g ~stop aheads =
  let spans = if t.slices then [] else [ Ir.Spans (g, stop) ] in
  spans
  @ List.filter_map
      (fun ((_, load), (_, x)) ->
        Option.map
          (fun (lo, hi) -> Ir.Bounded (x, lo, hi))
          (Ir.range (fun _ -> None) (load g)))
      (List.combine l.ahead aheads)

(* [<idx>_frame]: the walk of a frame, knowing [need] bytes where [known],
   through [<step>_within] otherwise. *)
let index_frame (t : Target.t) c l =
  let buf = var "buf" Window and length = var "length" (Rep Int) in
  let known = var "known" Bool in
  let base = var "base" (Rep t.pos) and stop = var "stop" (Rep t.pos) in
  let current = var "current" (Poly "a") in
  let vr = values_rep t in
  let aheads = List.map (fun (id, _) -> (id, var id (Rep vr))) l.ahead in
  let _, f, invalid = consumer c in
  let g = var "g" Window in
  let walk, _ =
    record
      ~origin:(buf, to_int t (Var base))
      t c ~win:g ~limit:(Var stop) ~known:l.need
      ~ahead:(List.map (fun (id, x) -> (id, Ir.Var x)) aheads)
      ~fail:(Apply (Var invalid, [ (Pos, Var current) ]))
      ~accept:(fun w _ -> apply c ~f ~init:(Var current) w)
  in
  fn (l.idx ^ "_frame") ~attrs:[ Inline_always ]
    ~requires:(Is (length, Length buf) :: frame_requires t l ~g ~stop aheads)
    ([
       (Ir.Pos, buf);
       (Lab "length", length);
       (Lab "known", known);
       (Lab "base", base);
       (Lab "stop", stop);
       (Lab "current", current);
     ]
    @ List.map (fun (id, x) -> (Ir.Lab id, x)) aheads
    @ [ (Lab "f", f); (Lab "invalid", invalid) ])
    (Poly "a")
    (If
       ( Var known,
         Within
           { win = g; of_ = Var buf; at = Var base; known = l.need; in_ = walk },
         Call
           ( c.step ^ "_within",
             [
               (Pos, Var buf);
               (Lab "length", Var length);
               (Pos, to_int t (Var base));
               (Pos, to_int t (Var stop));
               (Lab "init", Var current);
               (Lab "f", Var f);
               (Lab "invalid", Var invalid);
             ] ) ))

(* The variables of a frame of the loop: its start, its length, [known] and
   the fields read ahead. *)
type slot = {
  base : Ir.var;
  stop : Ir.var;
  known : Ir.var;
  fields : Ir.var list;
}

(* The function [idx] of an index: [Invalid_argument] where [offs] and
   [lens] differ in length, else [loops] from [init] with [length] the
   length of [buf], and the accumulator [acc]. *)
let index_fn ?(requires = []) idx ~buf ~offs ~lens ~n cs ~length ~acc loops =
  let init, _, _ = cs in
  fn idx ~attrs:[ Inline_always ] ~requires
    ([ (Ir.Pos, buf); (Lab "offs", offs); (Lab "lens", lens) ] @ params cs)
    (Poly "a")
    (Let
       ( n,
         Length offs,
         Seq
           [
             If
               ( icmp Ne (Length lens) (Var n),
                 Invalid_arg (idx ^ ": offs and lens differ in length"),
                 unit );
             Let
               (length, Length buf, Mut (acc, Var init, Seq [ loops; Var acc ]));
           ] ))

(* The frame at index [at] of [l] bound as [s], then [k]: its start, its
   length, whether it holds [l.need] bytes, and the fields read ahead. *)
let index_next (t : Target.t) l ~buf ~offs ~lens ~length_p s at k =
  let fields =
    if l.tuple then fun k ->
      Ir.Let_tuple
        ( s.fields,
          Call
            ( ahead_name l 0,
              [ (Pos, Var buf); (Lab "known", Var s.known); (Pos, Var s.base) ]
            ),
          k )
    else fun k ->
      List.fold_right
        (fun (j, x) k ->
          Ir.Let
            ( x,
              Call
                ( ahead_name l j,
                  [
                    (Pos, Var buf); (Lab "known", Var s.known); (Pos, Var s.base);
                  ] ),
              k ))
        (List.mapi (fun j x -> (j, x)) s.fields)
        k
  in
  Ir.Let
    ( s.base,
      of_int t (Index (offs, at)),
      Let
        ( s.stop,
          of_int t (Index (lens, at)),
          Let
            ( s.known,
              Call
                ( l.idx ^ "_known",
                  [
                    (Lab "length", Var length_p);
                    (Pos, Var s.base);
                    (Pos, Var s.stop);
                  ] ),
              fields k ) ) )

(* [acc] set to the walk of the frame [s] of [l]. *)
let index_walk l ~buf ~length ~acc ~f ~invalid s =
  frame_call l ~buf ~length ~known:(Var s.known) ~base:(Var s.base)
    ~stop:(Var s.stop) ~acc ~f ~invalid
    (List.map (fun x -> Ir.Var x) s.fields)

(* The variables of a frame of [l], named with the suffix [x]. *)
let index_slot (t : Target.t) l x =
  let vr = values_rep t in
  {
    base = var ("base" ^ x) (Rep t.pos);
    stop = var ("stop" ^ x) (Rep t.pos);
    known = var ("known" ^ x) Bool;
    fields = List.map (fun (id, _) -> var (id ^ x) (Rep vr)) l.ahead;
  }

let slot_vars s = s.base :: s.stop :: s.known :: s.fields

(* The frames the loop over an index walks an iteration before the loop of
   one frame an iteration finishes it. *)
let index_unroll (t : Target.t) = if t.local then 2 else 1

(* The loop of [k] frames an iteration, while they lie before the last:
   [next] loads each frame's slot, [walk] walks the one loaded before it,
   [carry] keeps the last for the next iteration. *)
let index_unrolled k ~i ~n ~slot ~next ~walk ~carry ~carried =
  let ps = List.init k (fun j -> Fmt.kstr slot "_%d" (j + 1)) in
  let at j = if j = 0 then Ir.Var i else iop Add (Var i) (int Int j) in
  let rec go j prev = function
    | [] -> Ir.Seq (carry prev @ [ Set (i, iop Add (Var i) (int Int k)) ])
    | p :: rest -> next p (at j) (Seq [ walk prev; go (j + 1) p rest ])
  in
  Ir.While (icmp Lt (Var i) (iop Sub (Var n) (int Int (k - 1))), go 0 carried ps)

(* What the pipelined loop keeps and how it ends: [i] from 1 to past the
   last frame, the frame it carries in the buffer with its [l.need] bytes
   where its test said so, and each field read ahead in the range of its
   load. *)
let index_requires (t : Target.t) l ~n ~i ~length_p carried : Ir.req list =
  let one = int Int 1 in
  let left = iop Sub (iop Add (Var n) one) (Var i) in
  [
    Ir.Nat (iop Sub (Var i) one);
    Nat left;
    Decreases (i, left);
    Under
      ( carried.known,
        [
          Var carried.base;
          pop t Sub (Var carried.stop) (pint t l.need);
          pop t Sub
            (pop t Sub (Var length_p) (Var carried.base))
            (Var carried.stop);
        ] );
  ]
  @ List.filter_map
      (fun ((_, load), x) ->
        Option.map
          (fun (lo, hi) -> Ir.Bounded (x, lo, hi))
          (Ir.range (fun _ -> None) (load (var "g" Window))))
      (List.combine l.ahead carried.fields)

let index_main (t : Target.t) c l =
  let buf = var "buf" Window in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let ((_, f, invalid) as cs) = consumer c in
  let n = var "n" (Rep Int) and length = var "length" (Rep Int) in
  let length_p = var "length" (Rep t.pos) in
  let acc = var "acc" (Poly "a") and i = var "i" (Rep Int) in
  let slot = index_slot t l in
  let next = index_next t l ~buf ~offs ~lens ~length_p in
  let walk = index_walk l ~buf ~length ~acc ~f ~invalid in
  let vars = slot_vars in
  let s0 = slot "_0" and carried = slot "_c" and s1 = slot "_1" in
  let one = int Int 1 and j = var "j" (Rep Int) in
  let carry s =
    List.map2 (fun c x -> Ir.Set (c, Var x)) (vars carried) (vars s)
  in
  let loop =
    Ir.While
      ( icmp Le (Var i) (Var n),
        Let
          ( j,
            If (icmp Lt (Var i) (Var n), Var i, iop Sub (Var n) one),
            next s1 (Var j)
              (Seq
                 ((walk carried :: carry s1) @ [ Set (i, iop Add (Var i) one) ]))
          ) )
  in
  let loops =
    match index_unroll t with
    | 1 -> loop
    | k ->
        Ir.Seq
          [ index_unrolled k ~i ~n ~slot ~next ~walk ~carry ~carried; loop ]
  in
  let frames =
    next s0 (int Int 0)
      (List.fold_right
         (fun (c, x) k -> Ir.Mut (c, Ir.Var x, k))
         (List.combine (vars carried) (vars s0))
         (Mut (i, one, loops)))
  in
  let requires = index_requires t l ~n ~i ~length_p carried in
  index_fn ~requires l.idx ~buf ~offs ~lens ~n cs ~length ~acc
    (Let
       ( length_p,
         of_int t (Var length),
         If (icmp Gt (Var n) (int Int 0), frames, unit) ))

(* The plain [<step>_index] of a codec whose frames need no leading bytes,
   which folds [<step>_within] over the frames: four an iteration where the
   target has mutable locals, so the loop polls and tests its bound once per
   four frames. *)
let index_plain (t : Target.t) c =
  let idx = c.step ^ "_index" in
  let buf = var "buf" Window in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let ((_, f, invalid) as cs) = consumer c in
  let n = var "n" (Rep Int) and length = var "length" (Rep Int) in
  let acc = var "acc" (Poly "a") and i = var "i" (Rep Int) in
  let frame at =
    Ir.Set
      ( acc,
        Call
          ( c.step ^ "_within",
            [
              (Pos, Var buf);
              (Lab "length", Var length);
              (Pos, Index (offs, at));
              (Pos, Index (lens, at));
              (Lab "init", Var acc);
              (Lab "f", Var f);
              (Lab "invalid", Var invalid);
            ] ) )
  in
  let at k = if k = 0 then Ir.Var i else iop Add (Var i) (int Int k) in
  let step k = Ir.Set (i, iop Add (Var i) (int Int k)) in
  let loops =
    let one =
      Ir.While (icmp Lt (Var i) (Var n), Seq [ frame (at 0); step 1 ])
    in
    if t.mutable_locals then
      Ir.Seq
        [
          While
            ( icmp Lt (Var i) (iop Sub (Var n) (int Int (unroll - 1))),
              Seq (List.init unroll (fun k -> frame (at k)) @ [ step unroll ])
            );
          one;
        ]
    else one
  in
  let left = iop Sub (Var n) (Var i) in
  index_fn idx ~buf ~offs ~lens ~n cs ~length ~acc
    ~requires:[ Nat (Var i); Nat left; Decreases (i, left) ]
    (Mut (i, int Int 0, loops))

(* The walk of a frame and the loads of the fields read ahead for it, which
   the loop over slots makes too, then the loop over an index. *)
let index (t : Target.t) c =
  match index_of t c with
  | None -> ([], [ index_plain t c ])
  | Some l ->
      ( index_frame t c l :: index_ahead t l,
        [ index_known t l; index_main t c l ] )

(* {1 The errors}

   The error of the first refused window, slot or frame, which [fold] finds
   off its hot path: [validate] on the window alone. *)

let window_error ~min_size =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) in
  let b = var "b" Window and o = var "off" (Rep Int) in
  fn "window_error" ~attrs:[ Inline_never ]
    [ (Pos, buf); (Pos, off); (Pos, len) ]
    Err
    (Rt
       ( "Errors.window",
         [
           ( Lab "validate",
             Lambda
               ( [ (Pos, b); (Lab "off", o) ],
                 Call ("validate", [ (Pos, Var b); (Lab "off", Var o) ]) ) );
           (Lab "min_size", int Int min_size);
           (Pos, Var buf);
           (Pos, Var off);
           (Pos, Var len);
         ] ))

(* Whether the [len] bytes at [off] lie in [buf] and hold a record its check
   accepts in them alone. *)
let window_ok ~size =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) in
  let check : Ir.t =
    match size with
    | Some n ->
        And
          ( icmp Ge (Var len) (int Int n),
            icmp Ge
              (Call
                 ( "check'",
                   [ (Pos, Var buf); (Pos, Length buf); (Lab "off", Var off) ]
                 ))
              (int Int 0) )
    | None ->
        icmp Ge
          (Call
             ( "check'",
               [
                 (Pos, Var buf);
                 (Pos, Length buf);
                 (Lab "off", Var off);
                 (Lab "len", Var len);
               ] ))
          (int Int 0)
  in
  fn "window_ok"
    [ (Pos, buf); (Pos, off); (Pos, len) ]
    Bool
    (And
       ( And
           ( And (icmp Ge (Var off) (int Int 0), icmp Ge (Var len) (int Int 0)),
             icmp Le (Var len) (iop Sub (Length buf) (Var off)) ),
         check ))

let window_error_at buf at len =
  Ir.Call ("window_error", [ (Pos, Var buf); (Pos, at); (Pos, len) ])

let window_ok_at buf at len =
  Ir.Call ("window_ok", [ (Pos, Var buf); (Pos, at); (Pos, len) ])

let none ~codec =
  Ir.Invalid_arg (codec ^ ": the generated code found no error to report")

(* Where the first slot of [stride] bytes from [off] that [window_ok] refuses
   starts, or past the last slot where it refuses none. *)
let refused_slot =
  let buf = var "buf" Window and stride = var "stride" (Rep Int) in
  let off = var "off" (Rep Int) and cursor = var "cursor" (Rep Int) in
  let left = iop Sub (Length buf) (Var cursor) in
  fn "refused_slot"
    ~requires:
      [
        Nat (iop Sub (Var stride) (int Int 1));
        Nat (iop Sub (Length buf) (Var off));
        Nat left;
        Decreases (cursor, left);
      ]
    [ (Pos, buf); (Lab "off", off); (Lab "stride", stride) ]
    (Rep Int)
    (Mut
       ( cursor,
         Var off,
         Seq
           [
             While
               ( And
                   ( icmp Le (Var cursor) (iop Sub (Length buf) (Var stride)),
                     window_ok_at buf (Var cursor) (Var stride) ),
                 Set (cursor, iop Add (Var cursor) (Var stride)) );
             Var cursor;
           ] ))

(* The error of the first slot from [off] that is refused, which the caller
   knows there is. *)
let slot_error ~codec =
  let buf = var "buf" Window and stride = var "stride" (Rep Int) in
  let off = var "off" (Rep Int) and at = var "at" (Rep Int) in
  fn "slot_error" ~attrs:[ Inline_never ]
    ~requires:
      [
        Nat (iop Sub (Var stride) (int Int 1));
        Nat (iop Sub (Length buf) (Var off));
      ]
    [ (Pos, buf); (Lab "off", off); (Lab "stride", stride) ]
    Err
    (Let
       ( at,
         Call
           ( "refused_slot",
             [
               (Pos, Var buf); (Lab "off", Var off); (Lab "stride", Var stride);
             ] ),
         If
           ( icmp Gt (Var at) (iop Sub (Length buf) (Var stride)),
             none ~codec,
             window_error_at buf (Var at) (Var stride) ) ))

(* The frames an index of [offs] and [lens] gives: as many as the shorter. *)
let frames_of offs lens = Ir.Op (Int, Min, Length offs, Length lens)

(* The index of the first frame that [window_ok] refuses, or the number of
   frames where it refuses none. *)
let refused_frame =
  let buf = var "buf" Window in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let n = var "n" (Rep Int) and i = var "i" (Rep Int) in
  let left = iop Sub (Var n) (Var i) in
  fn "refused_frame"
    ~requires:
      [
        Nat (Var i);
        Nat left;
        Decreases (i, left);
        Ensures (int Int 0, frames_of offs lens);
      ]
    [ (Pos, buf); (Lab "offs", offs); (Lab "lens", lens) ]
    (Rep Int)
    (Let
       ( n,
         frames_of offs lens,
         Mut
           ( i,
             int Int 0,
             Seq
               [
                 While
                   ( And
                       ( icmp Lt (Var i) (Var n),
                         window_ok_at buf
                           (Index (offs, Var i))
                           (Index (lens, Var i)) ),
                     Set (i, iop Add (Var i) (int Int 1)) );
                 Var i;
               ] ) ))

(* The error of the first frame of the index that is refused, which the
   caller knows there is. *)
let frame_error ~codec =
  let buf = var "buf" Window in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let i = var "i" (Rep Int) in
  fn "frame_error" ~attrs:[ Inline_never ]
    [ (Pos, buf); (Lab "offs", offs); (Lab "lens", lens) ]
    Err
    (Let
       ( i,
         Call
           ( "refused_frame",
             [ (Pos, Var buf); (Lab "offs", Var offs); (Lab "lens", Var lens) ]
           ),
         If
           ( icmp Ge (Var i) (frames_of offs lens),
             none ~codec,
             window_error_at buf (Index (offs, Var i)) (Index (lens, Var i)) )
       ))

(* {1 The fold}

   [fold] places the records as its arguments say and calls the walks above.
   Without [invalid], a refused record stops the fold with the error of its
   window, slot or frame, which the helpers above find again off the hot
   path. *)

let ok x = Ir.Make ("Ok", [ x ])
let error e acc = Ir.Make ("Error", [ Tuple [ e; acc ] ])

(* A refused record leaves [fold] with [refusal] and the accumulator. *)
let stop refusal =
  let a = var "acc" (Poly "a") in
  Ir.Lambda ([ (Pos, a) ], Return (error refusal (Var a)))

(* The fold of records of [n] bytes back to back, then the error of the
   bytes left over. *)
let fold_back ~walk ~buf n =
  let length = var "length" (Rep Int) and whole = var "whole" (Rep Int) in
  let acc = var "acc" (Poly "a") in
  let slot_error =
    Ir.Call
      ( "slot_error",
        [ (Pos, Var buf); (Lab "off", int Int 0); (Lab "stride", int Int n) ] )
  in
  Ir.Let
    ( length,
      Length buf,
      Let
        ( whole,
          iop Mul (iop Div (Var length) (int Int n)) (int Int n),
          Let
            ( acc,
              walk "back" [ (Lab "whole", Var whole) ] (stop slot_error),
              If
                ( icmp Eq (Var whole) (Var length),
                  ok (Var acc),
                  error
                    (window_error_at buf (Var whole)
                       (iop Sub (Var length) (Var whole)))
                    (Var acc) ) ) ) )

(* The fold of records of variable size back to back, up to the first it
   refuses. *)
let fold_seq c ~buf ~init ~(f : Ir.t) =
  let refused = var "refused" (Ref (Rep Int)) in
  let acc = var "acc" (Poly "a") in
  let at = Ir.Get (Var refused, "contents") in
  Ir.Mut
    ( refused,
      int Int (-1),
      Let
        ( acc,
          Call
            ( c.step ^ "_seq",
              [
                (Pos, Var buf);
                (Lab "refused", Var refused);
                (Lab "init", Var init);
                (Lab "f", f);
              ] ),
          If
            ( icmp Lt at (int Int 0),
              ok (Var acc),
              error (window_error_at buf at (iop Sub (Length buf) at)) (Var acc)
            ) ) )

(* The fold's dispatch on its optional arguments: [slots stride],
   [frames offs lens], [back], or [Invalid_argument]. *)
let placement ~fold ~stride_o ~offs_o ~lens_o ~slots ~frames ~back =
  let stride = var "stride" (Rep Int) in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let both = Ir.Invalid_arg (fold ^ ": ~stride with ~offs and ~lens") in
  let alone = Ir.Invalid_arg (fold ^ ": ~offs without ~lens") in
  let any (v : Ir.var) =
    match v.ty with
    | Option ty -> ("Some", [ var "x" ty ])
    | _ -> invalid_arg "Lower_loops.fold: not an option"
  in
  let on v arms =
    Ir.Match (Var v, List.map (fun ((c, vs), e) -> (c, vs, e)) arms)
  in
  let none = ("None", []) in
  on stride_o
    [
      ( ("Some", [ stride ]),
        on offs_o
          [
            (any offs_o, both);
            (none, on lens_o [ (any lens_o, both); (none, slots stride) ]);
          ] );
      ( none,
        on offs_o
          [
            ( ("Some", [ offs ]),
              on lens_o
                [ (("Some", [ lens ]), frames offs lens); (none, alone) ] );
            (none, on lens_o [ (any lens_o, alone); (none, back) ]);
          ] );
    ]

let fold_doc name =
  Fmt.str
    "[%s ?stride ?offs ?lens ?invalid buf ~init ~f] folds [f] over the records \
     of [buf] its check accepts, from [init]: back to back from offset [0], in \
     the whole slots of [stride] bytes, or in the frames of [lens.(i)] bytes \
     at [offs.(i)], each checked in its window alone. A refused record is \
     passed to [invalid], or stops the fold with [Error (e, acc)], [e] the \
     error {!check} answers on the bytes of its window alone. Raises \
     [Invalid_argument] for [~invalid] with records back to back, a [stride] \
     that is not positive, [~stride] with [~offs] or [~lens], [~offs] without \
     [~lens] and [offs] and [lens] of different lengths."
    name

(* The fold of records back to back, which takes no [invalid]. *)
let fold_placed c ~fold ~size ~buf ~init ~f ~walk ~(invalid_o : Ir.var) =
  let back : Ir.t =
    match size with
    | Some 0 -> Invalid_arg (fold ^ ": records of no bytes back to back")
    | Some n -> fold_back ~walk ~buf n
    | None -> fold_seq c ~buf ~init ~f
  in
  let x =
    match invalid_o.ty with
    | Option ty -> var "invalid" ty
    | _ -> invalid_arg "Lower_loops.fold_placed: not an option"
  in
  Ir.Match
    ( Var invalid_o,
      [
        ( "Some",
          [ x ],
          Invalid_arg (fold ^ ": ~invalid with records back to back") );
        ("None", [], back);
      ] )

(* The fold of the slots of [stride] bytes. *)
let fold_slots ~fold ~buf ~walk ~with_invalid stride =
  let len = var "len" (Rep Int) in
  Ir.Seq
    [
      If
        ( icmp Le (Var stride) (int Int 0),
          Invalid_arg (fold ^ ": ~stride is not positive"),
          unit );
      Let
        ( len,
          iop Mul (iop Div (Length buf) (Var stride)) (Var stride),
          with_invalid
            ~refusal:
              (Call
                 ( "slot_error",
                   [
                     (Pos, Var buf);
                     (Lab "off", int Int 0);
                     (Lab "stride", Var stride);
                   ] ))
            (walk "frames"
               [ (Pos, int Int 0); (Pos, Var len); (Lab "stride", Var stride) ])
        );
    ]

(* The fold of the frames of [lens.(i)] bytes at [offs.(i)]. *)
let fold_frames ~buf ~walk ~with_invalid offs lens =
  with_invalid
    ~refusal:
      (Call
         ( "frame_error",
           [ (Pos, Var buf); (Lab "offs", Var offs); (Lab "lens", Var lens) ] ))
    (walk "index" [ (Lab "offs", Var offs); (Lab "lens", Var lens) ])

let fold_fn c ~modname ~size =
  let fold = modname ^ "." ^ c.name in
  let buf = var "buf" Window in
  let init = var "init" (Poly "a") and f = var "f" (fty c) in
  let fun_a : Ir.ty = Fun ([ (Pos, Poly "a") ], Poly "a") in
  let stride_o = var "stride" (Option (Rep Int)) in
  let offs_o = var "offs" (Option (Array (Rep Int))) in
  let lens_o = var "lens" (Option (Array (Rep Int))) in
  let invalid_o = var "invalid" (Option fun_a) in
  let walk_f = C.walk_f f c.views in
  let walk name args invalid =
    Ir.Call
      ( c.step ^ "_" ^ name,
        ((Ir.Pos, Ir.Var buf) :: args)
        @ [
            (Lab "init", Var init); (Lab "f", walk_f); (Lab "invalid", invalid);
          ] )
  in
  let with_invalid ~refusal k =
    let v = var "invalid" fun_a in
    Ir.Match
      ( Var invalid_o,
        [
          ("Some", [ v ], ok (k (Ir.Var v))); ("None", [], ok (k (stop refusal)));
        ] )
  in
  let back = fold_placed c ~fold ~size ~buf ~init ~f:walk_f ~walk ~invalid_o in
  let slots = fold_slots ~fold ~buf ~walk ~with_invalid in
  let frames = fold_frames ~buf ~walk ~with_invalid in
  let body = placement ~fold ~stride_o ~offs_o ~lens_o ~slots ~frames ~back in
  let body = List.fold_right (C.with_views ~buf) c.views body in
  fn c.name ~attrs:[ Inline ] ~doc:(fold_doc c.name)
    [
      (Opt "stride", stride_o);
      (Opt "offs", offs_o);
      (Opt "lens", lens_o);
      (Opt "invalid", invalid_o);
      (Pos, buf);
      (Lab "init", init);
      (Lab "f", f);
    ]
    (Result (Poly "a", Tuple [ Err; Poly "a" ]))
    body

(* The iter beside the fold [c]: the fold of [()], whose [f] passes the
   fields on to the caller's, so that both run the same loops. *)
let iter_fn c =
  let name = Parts.iter_of c.name in
  let buf = var "buf" Window in
  let unit_fun : Ir.ty = Fun ([ (Pos, Unit) ], Unit) in
  let f = var "f" (Fun (c.params, Unit)) in
  let stride_o = var "stride" (Option (Rep Int)) in
  let offs_o = var "offs" (Option (Array (Rep Int))) in
  let lens_o = var "lens" (Option (Array (Rep Int))) in
  let invalid_o = var "invalid" (Option unit_fun) in
  let u = var "u" Unit in
  let xs =
    List.mapi (fun i (l, ty) -> (l, var (Fmt.str "x%d" i) ty)) c.params
  in
  let e = var "e" Err and u1 = var "u" Unit and u2 = var "u" Unit in
  fn name ~attrs:[ Inline ]
    ~doc:
      (Fmt.str
         "[%s ?stride ?offs ?lens ?invalid buf ~f] is {!%s} with no \
          accumulator: [f] on the fields of each record its check accepts, \
          through the same loops."
         name c.name)
    [
      (Opt "stride", stride_o);
      (Opt "offs", offs_o);
      (Opt "lens", lens_o);
      (Opt "invalid", invalid_o);
      (Pos, buf);
      (Lab "f", f);
    ]
    (Result (Unit, Err))
    (Match
       ( Call
           ( c.name,
             [
               (Opt "stride", Var stride_o);
               (Opt "offs", Var offs_o);
               (Opt "lens", Var lens_o);
               (Opt "invalid", Var invalid_o);
               (Pos, Var buf);
               (Lab "init", unit);
               ( Lab "f",
                 Lambda
                   ( (Pos, u) :: xs,
                     Apply (Var f, List.map (fun (l, x) -> (l, Ir.Var x)) xs) )
               );
             ] ),
         [
           ("Ok", [ u1 ], Make ("Ok", [ unit ]));
           ("Error", [ e; u2 ], Make ("Error", [ Var e ]));
         ] ))

(* {1 The items} *)

(* The loops of [c]: a reduction's steps, the walk of a frame, then the
   walks over slots, an index and records back to back. *)
let loops (t : Target.t) c ~size =
  let own = if c.fold then [] else steps t c in
  let short =
    if short_apart t && fixed_need c.plan.nodes > 0 then [ frames_short t c ]
    else []
  in
  let placed =
    match size with
    | Some 0 -> []
    | Some n -> [ back t c ~size:n ]
    | None -> [ seq t c ]
  in
  let frame, index = index t c in
  own @ frame @ short @ [ frames t c ] @ index @ placed

(* A fold or reduction whose walk this lowering does not cover has no loops,
   and a fold none of its members. *)
let items ~left (target : Target.t) (Decl.T d as decl) =
  match d.parts.walk with
  | None -> []
  | Some _ when not target.fused -> []
  | Some w -> (
      let plan = w.plan and size = w.views.size in
      let codec = d.parts.codec in
      let modname = plan.Plan.record in
      let lowered name c =
        C.lowered ~left:(left name) (fun () ->
            let c = c () in
            (c, loops target c ~size))
      in
      let folds =
        List.filter_map
          (fun (f : Parts.resolved) ->
            lowered f.name (fun () ->
                of_fold target ~maps:(Decl.map_types decl) plan f))
          w.folds
      in
      let reduces =
        List.filter_map
          (fun (((r : Parts.reduce), _) as red) ->
            lowered r.name (fun () -> of_reduce target plan red))
          w.reduces
      in
      match folds @ reduces with
      | [] -> []
      | all ->
          List.map
            (fun f -> Fn f)
            (List.concat_map snd all
            @ [
                window_error ~min_size:(Lower_records.min_size decl);
                window_ok ~size;
                refused_slot;
                slot_error ~codec;
                refused_frame;
                frame_error ~codec;
              ]
            @ List.concat_map
                (fun (c, _) -> [ fold_fn c ~modname ~size; iter_fn c ])
                folds))
