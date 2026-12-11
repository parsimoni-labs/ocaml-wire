(* The loops of a module's folds and reductions on Rust, as code trees: the
   walk answers a record's outputs, [<name>_frame frame] the values [f]
   takes and the bytes the record takes, a reduction's fields alone, and
   [fold] and [for_each] loop over [Records] as Wire_rust's do: the slots
   through [chunks_exact], the frames of an index through [zip] of its
   offsets and lengths, the records back to back each where the one before
   ends. A reduction's loops are {!Lower_reduce}'s; its [<name>_frame] and
   [end_at] are here. *)

open Ir
module W = Lower_walk
module C = Lower_check
module L = Lower_loops

let int = W.int
let var = Ir.var
let unit : Ir.t = Seq []

let fn ?(attrs = []) ?doc name params ret body : Ir.fn =
  { name; params; requires = []; ret; attrs; body; doc }

let iop o a b : Ir.t = Op (Int, o, a, b)
let icmp c a b : Ir.t = Cmp (Int, Signed, c, a, b)

(* The functions of the OCaml runtime the Rust printer spells over a slice:
   the scans of a tail. *)
let spelled = [ "Unchecked.zeros"; "Unchecked.nul_end" ]

(* [walk], refused where it calls any other function of the OCaml runtime, a
   path of [Wire_runtime]: Rust has only the helpers of its prelude. *)
let no_runtime walk =
  let paths = ref [] in
  let rec go (e : Ir.t) =
    (match e with
    | Rt (n, _) when String.contains n '.' && not (List.mem n spelled) ->
        paths := n :: !paths
    | _ -> ());
    L.map go e
  in
  ignore (go walk);
  match !paths with
  | [] -> walk
  | n :: _ -> W.unsupported "the walk calls %s, which Rust has not" n

(* [<name>_frame], the values of [c]'s record in [frame] and, with [size],
   where it ends. *)
let frame_fn (t : Target.t) (c : L.consumer) ~size =
  let frame = var "frame" Window in
  let tys = List.map snd c.params @ if size then [ Ir.Rep Int ] else [] in
  let walk, _ =
    L.record
      ~origin:(frame, int Int 0)
      t c ~win:frame ~limit:(Length frame) ~known:0
      ~fail:(Make ("None", []))
      ~accept:(fun w p ->
        let ends =
          if size then [ W.conv ~from:t.pos ~into:Int (W.pos_term w p) ] else []
        in
        Make ("Some", [ Tuple (List.map snd (c.args w) @ ends) ]))
  in
  fn (c.name ^ "_frame") ~attrs:[ Inline_always ]
    [ (Pos, frame) ]
    (Option (Tuple tys)) (no_runtime walk)

(* [end_at buf off], where the record at [off] ends, for the records of a
   reduction back to back. *)
let end_at (t : Target.t) (c : L.consumer) =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let r = var "r" Window in
  let walk, _ =
    L.record t { c with selected = [] } ~win:r
      ~limit:(iop Sub (Length buf) (Var off))
      ~known:0
      ~fail:(Make ("None", []))
      ~accept:(fun w p ->
        Make
          ( "Some",
            [
              iop Add (Var off) (W.conv ~from:t.pos ~into:Int (W.pos_term w p));
            ] ))
  in
  fn "end_at" ~attrs:[ Inline_always ]
    [ (Pos, buf); (Pos, off) ]
    (Option (Rep Int))
    (Guard
       {
         win = r;
         of_ = Var buf;
         at = Var off;
         len = iop Sub (Length buf) (Var off);
         fails = Bool false;
         rest = None;
         ok = no_runtime walk;
         fail = Make ("None", []);
       })

(* [window_error buf off len]: the error [validate] answers on the [len]
   bytes at [off] alone, those up to the end of [buf] where they pass it.
   [validate] at [off] of the bytes of [buf] up to the window's end reads
   none before [off], so its error is at its offset in [buf]; it takes the
   window's length too for a record of variable size, as [check] does. *)
let window_error ~fixed ~min_size =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) and w = var "w" Window in
  let stop = var "stop" (Rep Int) in
  let u = var "u" Unit and e = var "e" Err in
  let none : Ir.t =
    Err { at = Var off; field = []; error = Constraint (Where, None) }
  in
  fn "window_error" ~attrs:[ Inline_never ]
    [ (Pos, buf); (Pos, off); (Pos, len) ]
    Err
    (If
       ( icmp Gt (Var off) (Length buf),
         Err
           {
             at = Var off;
             field = [];
             error = Eof { expected = int Int min_size; got = int Int 0 };
           },
         Let
           ( stop,
             If
               ( icmp Gt (Var len) (iop Sub (Length buf) (Var off)),
                 Length buf,
                 iop Add (Var off) (Var len) ),
             Guard
               {
                 win = w;
                 of_ = Var buf;
                 at = int Int 0;
                 len = Var stop;
                 fails = Bool false;
                 rest = None;
                 ok =
                   Match
                     ( Call
                         ( "validate",
                           [ (Pos, Var w); (Lab "off", Var off) ]
                           @
                           if fixed then []
                           else [ (Pos, iop Sub (Var stop) (Var off)) ] ),
                       [ ("Err", [ e ], Var e); ("Ok", [ u ], none) ] );
                 fail = none;
               } ) ))

(* What [fold] and [for_each] do with a record: [record xs] with its
   values, [refused e] with the error of its window, and their answer. *)
type loop = {
  record : Ir.t list -> Ir.t;
  refused : Ir.t -> Ir.t;
  answer : Ir.t;
  error : Ir.t -> Ir.t;  (** Leave with the error. *)
}

(* The record of [frame], through [<name>_frame]: [k size] after
   [l.record], or [refused]. *)
let each_record (c : L.consumer) l frame ~refused ~k =
  let xs = List.mapi (fun i (_, ty) -> var (Fmt.str "x%d" i) ty) c.params in
  let size = var "size" (Rep Int) in
  let t =
    var "t" (Tuple (List.map (fun (x : Ir.var) -> x.ty) (xs @ [ size ])))
  in
  Ir.Match
    ( Call (c.name ^ "_frame", [ (Pos, frame) ]),
      [
        ( "Some",
          [ t ],
          Let_tuple
            ( xs @ [ size ],
              Var t,
              Seq
                [ l.record (List.map (fun x -> Ir.Var x) xs); k (Ir.Var size) ]
            ) );
        ("None", [], refused);
      ] )

(* The records of [n] bytes back to back, then the error of the bytes left
   over. *)
let back_fixed c l ~buf n =
  let i = var "i" (Rep Int) and frame = var "frame" Window in
  let whole = var "whole" (Rep Int) in
  let at = iop Mul (Var i) (int Int n) in
  let rest at = L.window_error_at buf at (iop Sub (Length buf) at) in
  Ir.Let
    ( whole,
      iop Mul (iop Div (Length buf) (int Int n)) (int Int n),
      Seq
        [
          Each
            {
              vars = [ i; frame ];
              over = Chunks (buf, int Int n);
              collect = false;
              body =
                each_record c l (Var frame)
                  ~refused:(l.error (rest at))
                  ~k:(fun _ -> unit);
            };
          If (icmp Ne (Var whole) (Length buf), l.error (rest (Var whole)), unit);
          l.answer;
        ] )

(* The records back to back, each where the one before ends, up to a record
   of no bytes. *)
let back_seq c l ~buf =
  let off = var "off" (Rep Int) and frame = var "frame" Window in
  let rest = iop Sub (Length buf) (Var off) in
  let refused = l.error (L.window_error_at buf (Var off) rest) in
  let next size =
    Ir.If
      ( icmp Eq size (int Int 0),
        Return l.answer,
        Set (off, iop Add (Var off) size) )
  in
  Ir.Mut
    ( off,
      int Int 0,
      Seq
        [
          While
            ( icmp Lt (Var off) (Length buf),
              Guard
                {
                  win = frame;
                  of_ = Var buf;
                  at = Var off;
                  len = rest;
                  fails = Bool false;
                  rest = None;
                  ok = each_record c l (Var frame) ~refused ~k:next;
                  fail = refused;
                } );
          l.answer;
        ] )

(* The records back to back, which take no [invalid]. *)
let back (c : L.consumer) l ~buf ~size ~invalid =
  let name = c.name in
  let body : Ir.t =
    match size with
    | Some 0 -> Invalid_arg (name ^ ": records of no bytes back to back")
    | Some n -> back_fixed c l ~buf n
    | None -> back_seq c l ~buf
  in
  let g = var "g" (match invalid.ty with Option ty -> ty | ty -> ty) in
  Ir.Match
    ( Var invalid,
      [
        ( "Some",
          [ g ],
          Invalid_arg (name ^ ": invalid with records back to back") );
        ("None", [], body);
      ] )

let slots (c : L.consumer) l ~buf stride =
  let i = var "i" (Rep Int) and frame = var "frame" Window in
  Ir.Seq
    [
      If
        ( icmp Le (Var stride) (int Int 0),
          Invalid_arg (c.name ^ ": a stride of 0"),
          unit );
      Each
        {
          vars = [ i; frame ];
          over = Chunks (buf, Var stride);
          collect = false;
          body =
            each_record c l (Var frame)
              ~refused:
                (l.refused
                   (L.window_error_at buf
                      (iop Mul (Var i) (Var stride))
                      (Var stride)))
              ~k:(fun _ -> unit);
        };
      l.answer;
    ]

let frames (c : L.consumer) l ~buf offs lens =
  let off = var "off" (Rep Int) and len = var "len" (Rep Int) in
  let frame = var "frame" Window in
  let refused () = l.refused (L.window_error_at buf (Var off) (Var len)) in
  Ir.Seq
    [
      If
        ( icmp Ne (Length offs) (Length lens),
          Invalid_arg (c.name ^ ": offs and lens differ in length"),
          unit );
      Each
        {
          vars = [ off; len ];
          over = Pairs (offs, lens);
          collect = false;
          body =
            Guard
              {
                win = frame;
                of_ = Var buf;
                at = Var off;
                len = Var len;
                fails = Bool false;
                rest = None;
                ok =
                  each_record c l (Var frame) ~refused:(refused ()) ~k:(fun _ ->
                      unit);
                fail = refused ();
              };
        };
      l.answer;
    ]

(* The loops over [records] of [fold] or [for_each]. *)
let body c l ~buf ~records ~size ~invalid =
  let stride = var "stride" (Rep Int) in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  Ir.Match
    ( Var records,
      [
        ("BackToBack", [], back c l ~buf ~size ~invalid);
        ("Slots", [ stride ], slots c l ~buf stride);
        ("Frames", [ offs; lens ], frames (c : L.consumer) l ~buf offs lens);
      ] )

let fold (c : L.consumer) ~size =
  let buf = var "buf" Window and records = var "records" (Named "Records") in
  let init = var "init" (Poly "a") and f = var "f" (L.fty c) in
  let fun_a : Ir.ty = Fun ([ (Pos, Poly "a") ], Poly "a") in
  let invalid = var "invalid" (Option fun_a) in
  let acc = var "acc" (Poly "a") in
  let err e = Return (Make ("Err", [ Tuple [ e; Var acc ] ])) in
  let l =
    {
      record =
        (fun xs ->
          Set
            (acc, Apply (Var f, List.map (fun x -> (Ir.Pos, x)) (Var acc :: xs))));
      refused =
        (fun e ->
          let g = var "g" fun_a in
          Match
            ( Var invalid,
              [
                ("Some", [ g ], Set (acc, Apply (Var g, [ (Pos, Var acc) ])));
                ("None", [], err e);
              ] ));
      answer = Make ("Ok", [ Var acc ]);
      error = err;
    }
  in
  fn c.name ~attrs:[ Inline ]
    ~doc:
      (Fmt.str
         "Checks each record of `buf`, as [`check`] does, and folds `f` over \
          those that pass, from `init`. A record in a slot or a frame is \
          checked in its window alone. A refused record stops the fold with \
          `Err((e, acc))`, `e` the error [`validate`] answers on its window; \
          in slots or frames, with `invalid`, `invalid(acc)` is the \
          accumulator after it and the fold goes on. Panics if the stride of \
          [`Records::Slots`] is 0, if the slices of [`Records::Frames`] differ \
          in length, and if `invalid` is given with [`Records::BackToBack`].")
    [ (Pos, buf); (Pos, records); (Pos, init); (Pos, invalid); (Pos, f) ]
    (Result (Poly "a", Tuple [ Err; Poly "a" ]))
    (Mut (acc, Var init, body c l ~buf ~records ~size ~invalid))

let for_each (c : L.consumer) ~size =
  let buf = var "buf" Window and records = var "records" (Named "Records") in
  let f = var "f" (Fun (c.params, Unit)) in
  let fun_u : Ir.ty = Fun ([], Unit) in
  let invalid = var "invalid" (Option fun_u) in
  let err e = Return (Make ("Err", [ e ])) in
  let l =
    {
      record = (fun xs -> Apply (Var f, List.map (fun x -> (Ir.Pos, x)) xs));
      refused =
        (fun e ->
          let g = var "g" fun_u in
          Match
            ( Var invalid,
              [ ("Some", [ g ], Apply (Var g, [])); ("None", [], err e) ] ));
      answer = Make ("Ok", [ unit ]);
      error = err;
    }
  in
  fn (Parts.for_each_of c.name) ~attrs:[ Inline ]
    ~doc:
      (Fmt.str
         "Checks each record of `buf` as [`%s`] does and calls `f` on the \
          fields of those that pass: [`%s`] with no accumulator, through the \
          same loops. A refused record stops it with `Err(e)`; in slots or \
          frames, with `invalid`, `invalid()` is called for it and it goes on. \
          Panics as [`%s`] does."
         c.name c.name c.name)
    [ (Pos, buf); (Pos, records); (Pos, invalid); (Pos, f) ]
    (Result (Unit, Err))
    (body c l ~buf ~records ~size ~invalid)

let items ~left (target : Target.t) (Decl.T d as decl) =
  match d.parts.walk with
  | Some w when not target.fused -> (
      let plan = w.plan and size = w.views.size in
      let lowered name f = C.lowered ~left:(left name) f in
      let folds =
        List.filter_map
          (fun (f : Parts.resolved) ->
            lowered f.name (fun () ->
                let c = L.of_fold target plan f in
                (c, frame_fn target c ~size:true)))
          w.folds
      in
      let reduces =
        List.filter_map
          (fun (((r : Parts.reduce), _) as red) ->
            lowered r.name (fun () ->
                let c = L.of_reduce plan red in
                (c, frame_fn target c ~size:false)))
          w.reduces
      in
      let ends =
        match (reduces, size) with
        | (c, _) :: _, None ->
            Option.to_list (lowered "end_at" (fun () -> end_at target c))
        | _ -> []
      in
      match folds @ reduces with
      | [] -> []
      | all ->
          List.map
            (fun f -> Fn f)
            (List.map snd all @ ends
            @ [
                window_error ~fixed:(Option.is_some size)
                  ~min_size:(Lower_records.min_size decl);
              ]
            @ List.concat_map
                (fun (c, _) -> [ fold c ~size; for_each c ~size ])
                folds))
  | _ -> []
