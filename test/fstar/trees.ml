(* Code trees built by hand in the shapes of the walks proofs/fstar-gen
   proves, as lowering is to write them: Tiny (two fields and a
   constraint), Ethernet (one field of a fixed header), Gate (an optional
   codec of a variable size) and Region (an optional codec in a region),
   with the members around them. *)

module Ir = Wire_gen.Ir
open Ir

let int n = Int (Int, Int64.of_int n)
let i64 n = Int (I64, Int64.of_int n)
let u64 n = Int (U64, Int64.of_int n)
let acc = Poly "a"

let fn ?(requires = []) ?doc name params ret body =
  Fn { name; params; requires; ret; attrs = []; body; doc }

(* The visitor of a fold: [f] on the accumulator and the outputs, [invalid]
   on the accumulator alone. *)
let visitor outs =
  let f = var "f" (Fun ((Pos, acc) :: outs, acc)) in
  let invalid = var "invalid" (Fun ([ (Pos, acc) ], acc)) in
  (f, invalid, [ (Lab "f", f); (Opt "invalid", invalid) ])

let valid f init outs =
  Apply (Var f, (Pos, Var init) :: List.map (fun (n, e) -> (Lab n, e)) outs)

let refuse invalid init = Apply (Var invalid, [ (Pos, Var init) ])

let load ?(endian = Big) ?(into = I64) win at width =
  Load { win; at; width; endian; sign = Unsigned; into }

let lt rep a b = Cmp (rep, Signed, Lt, a, b)
let gt rep a b = Cmp (rep, Signed, Gt, a, b)

(* [fold_step_within] and [fold_step] over [body], the walk of a window that
   [len] bytes at [off] hold, which a guard binds as [base]: the window and
   the length of its bytes, held as [pos]. *)
let step ~ox outs body =
  let pos : rep = if ox then U64 else Int in
  let buf = var "buf" Window and length = var "length" (Rep pos) in
  let off = var "off" (Rep Int) and len = var "len" (Rep Int) in
  let init = var "init" acc in
  let f, invalid, vis = visitor outs in
  let base = var "base" Window in
  let stop = var "stop" (Rep pos) in
  (* The length of the buffer, an [int], held as [pos]. *)
  let length_of b : Ir.t =
    if ox then Conv { from = Int; into = U64; sign = Signed; e = Length b }
    else Length b
  in
  let fails, at, size =
    if ox then
      let b = Conv { from = Int; into = U64; sign = Signed; e = Var off } in
      let s = Conv { from = Int; into = U64; sign = Signed; e = Var len } in
      ( lt U64
          (Op (U64, Or, b, Op (U64, Sub, Op (U64, Sub, Var length, b), s)))
          (u64 0),
        b,
        s )
    else
      ( Or
          ( lt Int (Var off) (int 0),
            gt Int (Var len) (Op (Int, Sub, Var length, Var off)) ),
        Var off,
        Var len )
  in
  let within =
    fn "fold_step_within"
      ([ (Pos, buf); (Pos, length); (Pos, off); (Pos, len); (Pos, init) ] @ vis)
      ~requires:[ Is (length, length_of buf) ]
      acc
      (Guard
         {
           win = base;
           of_ = Var buf;
           at;
           len = size;
           fails;
           rest = None;
           fail = refuse invalid init;
           ok = Let (stop, size, body ~base ~stop ~init ~f ~invalid);
         })
  in
  let buf' = var "buf" Window and off' = var "off" (Rep Int) in
  let len' = var "len" (Rep Int) and init' = var "init" acc in
  let f', invalid', vis' = visitor outs in
  let fold =
    fn "fold_step"
      ([ (Pos, buf'); (Pos, off'); (Pos, len'); (Pos, init') ] @ vis')
      acc
      (Call
         ( "fold_step_within",
           [
             (Pos, Var buf');
             (Pos, length_of buf');
             (Pos, Var off');
             (Pos, Var len');
             (Pos, Var init');
             (Lab "f", Var f');
             (Opt "invalid", Var invalid');
           ] ))
  in
  [ within; fold ]

(* The walk of a frame the loops over slots and over an index share: the
   [stop] bytes at [base], where [known] a frame the loop knows to hold
   [need] bytes, which [body] reads as the window [g], and the walk of
   [fold_step_within] otherwise. *)
let frame ~ox ~need outs body =
  let pos : rep = if ox then U64 else Int in
  let buf = var "buf" Window and length = var "length" (Rep pos) in
  let known = var "known" Bool in
  let base = var "base" (Rep pos) and stop = var "stop" (Rep pos) in
  let current = var "current" acc in
  let f, invalid, vis = visitor outs in
  let g = var "g" Window in
  let length_of b : Ir.t =
    if ox then Conv { from = Int; into = U64; sign = Signed; e = Length b }
    else Length b
  in
  let to_int x : Ir.t =
    if ox then Conv { from = U64; into = Int; sign = Signed; e = Var x }
    else Var x
  in
  fn "fold_step_index_frame"
    ([
       (Pos, buf);
       (Lab "length", length);
       (Lab "known", known);
       (Lab "base", base);
       (Lab "stop", stop);
       (Lab "current", current);
     ]
    @ vis)
    ~requires:[ Is (length, length_of buf); Spans (g, stop) ]
    acc
    (If
       ( Var known,
         Within
           {
             win = g;
             of_ = Var buf;
             at = Var base;
             known = need;
             in_ = body ~base:g ~current ~f ~invalid;
           },
         Call
           ( "fold_step_within",
             [
               (Pos, Var buf);
               (Pos, Var length);
               (Pos, to_int base);
               (Pos, to_int stop);
               (Pos, Var current);
               (Lab "f", Var f);
               (Opt "invalid", Var invalid);
             ] ) ))

let guard ~win ~of_ ~at ~len ~fails ~fail ok =
  Guard { win; of_ = Var of_; at; len; fails; rest = None; ok; fail }

(* {1 Tiny} *)

let tiny_outs = [ (Lab "a", Rep I64); (Lab "b", Rep I64) ]

(* [a] and [b] of the window [w], then the constraint. *)
let tiny_fields ~ox w ~init ~f ~invalid =
  let a = var "f1_a" (Rep (if ox then U64 else I64)) in
  let b = var "f2_b" (Rep (if ox then U64 else I64)) in
  let a_load =
    if ox then Op (U64, And, load ~endian:Little ~into:U64 w 0 W16, u64 255)
    else load w 0 W8
  in
  let rep : rep = if ox then U64 else I64 in
  let out x =
    if ox then Conv { from = U64; into = I64; sign = Signed; e = Var x }
    else Var x
  in
  Let
    ( a,
      a_load,
      Let
        ( b,
          load ~into:rep w 1 W16,
          If
            ( Not (Cmp (rep, Signed, Ge, Var b, Int (rep, 4L))),
              refuse invalid init,
              valid f init [ ("a", out a); ("b", out b) ] ) ) )

let tiny_step ~ox =
  step ~ox tiny_outs (fun ~base ~stop ~init ~f ~invalid ->
      let w = var "w" Window in
      let pos : rep = if ox then U64 else Int in
      guard ~win:w ~of_:base
        ~at:(Int (pos, 0L))
        ~len:(Int (pos, 3L))
        ~fails:(lt pos (Var stop) (Int (pos, 3L)))
        ~fail:(refuse invalid init)
        (tiny_fields ~ox w ~init ~f ~invalid))

let tiny_frame ~ox =
  frame ~ox ~need:3 tiny_outs (fun ~base ~current ~f ~invalid ->
      tiny_fields ~ox base ~init:current ~f ~invalid)

(* What a module holds beside the fold: a record, a size, an accessor of a
   window, a setter that raises Invalid_argument out of range, a setter of a
   carrier, and a writer of both fields through the setters. *)
let members () =
  let buf = var "buf" Window and v = var "v" Window in
  let buf' = var "buf" Window and v' = var "v" Window in
  let x = var "x" (Rep Int) in
  [
    Record
      {
        name = "record";
        fields = [ ("a", Rep Int); ("b", Rep Int) ];
        pp = true;
        abstract = false;
        doc = "";
      };
    fn "min_size" [] (Rep Int) (int 3) ~doc:"";
    fn "a"
      [ (Pos, buf); (Pos, v) ]
      ~requires:[ Holds (v, 3) ]
      (Rep Int) (load ~into:Int v 0 W8) ~doc:"";
    fn "set_a"
      [ (Pos, buf'); (Pos, v'); (Pos, x) ]
      ~requires:[ Holds (v', 3) ]
      Unit
      (If
         ( Or (lt Int (Var x) (int 0), gt Int (Var x) (int 255)),
           Invalid_arg "Tiny.set_a",
           Store { win = v'; at = 0; width = W8; endian = Big; value = Var x }
         ))
      ~doc:"";
    (let buf = var "buf" Window and v = var "v" Window in
     let x = var "x" (Carrier U16) in
     fn "set_b"
       [ (Pos, buf); (Pos, v); (Pos, x) ]
       ~requires:[ Holds (v, 3) ]
       Unit
       (Store
          {
            win = v;
            at = 1;
            width = W16;
            endian = Big;
            value = Unwrap (U16, Var x);
          })
       ~doc:"");
    (let buf = var "buf" Window and v = var "v" Window in
     let a = var "a" (Carrier U8) and b = var "b" (Carrier U16) in
     fn "write"
       [ (Pos, buf); (Pos, v); (Pos, a); (Pos, b) ]
       ~requires:[ Holds (v, 3) ]
       Unit
       (Seq
          [
            Call
              ( "set_a",
                [ (Pos, Var buf); (Pos, Var v); (Pos, Unwrap (U8, Var a)) ] );
            Call ("set_b", [ (Pos, Var buf); (Pos, Var v); (Pos, Var b) ]);
          ])
       ~doc:"");
  ]

(* The error of a record the buffer holds too few bytes of, as Lower
   writes it. *)
let tiny_refused =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let got : Ir.t =
    If
      ( lt Int (Var off) (int 0),
        int 0,
        Op (Int, Max, Op (Int, Sub, Length buf, Var off), int 0) )
  in
  fn "refused"
    [ (Pos, buf); (Pos, off) ]
    Err
    (Err { at = Var off; field = []; error = Eof { expected = int 3; got } })
    ~doc:""

(* [check] answers the view of the record at [off], [decode] the record:
   the one test of a frame, the fields and the constraint, an error as a
   value. *)
let tiny_checked ~ox name =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let length = var "length" (Rep Int) and w = var "w" Window in
  let a = var "a" (Rep Int) and b = var "b" (Rep Int) in
  let room = Op (Int, Sub, Var length, int 3) in
  let fails =
    lt Int
      (Op (Int, Or, Op (Int, Or, Var off, room), Op (Int, Sub, room, Var off)))
      (int 0)
  in
  let ok : Ir.t =
    if name = "check" then Make ("t", [ Var buf; Var off ])
    else Make ("record", [ Var a; Var b ])
  in
  fn name
    [ (Pos, buf); (Lab "off", off) ]
    (Result (Named (if name = "check" then "t" else "record"), Err))
    (Let
       ( length,
         Length buf,
         Guard
           {
             win = w;
             of_ = Var buf;
             at =
               (if ox then
                  Conv { from = Int; into = U64; sign = Signed; e = Var off }
                else Var off);
             len = (if ox then u64 3 else int 3);
             fails;
             rest = None;
             ok =
               Let
                 ( a,
                   load ~into:Int w 0 W8,
                   Let
                     ( b,
                       load ~into:Int w 1 W16,
                       If
                         ( lt Int (Var b) (int 4),
                           Make
                             ( "Error",
                               [
                                 Err
                                   {
                                     at = Op (Int, Add, Var off, int 1);
                                     field = [ "b" ];
                                     error = Constraint (Where, Some (Var b));
                                   };
                               ] ),
                           Make ("Ok", [ ok ]) ) ) );
             fail =
               Make
                 ( "Error",
                   [ Call ("refused", [ (Pos, Var buf); (Pos, Var off) ]) ] );
           } ))
    ~doc:""

let tiny_view =
  Record
    {
      name = "t";
      fields = [ ("buf", Window); ("off", Rep Int) ];
      pp = false;
      abstract = true;
      doc = "";
    }

(* [check_len ?len buf ~off]: [check] of the [len] bytes at [off], the rest
   of [buf] by default, as Lower writes a check of a record of variable
   size. *)
let tiny_check_len : Ir.item =
  let len_o = var "len" (Option (Rep Int)) and l = var "l" (Rep Int) in
  let n = var "n" (Rep Int) in
  match tiny_checked ~ox:false "check" with
  | Fn ({ params = [ buf; offp ]; body = Let (length, e, Guard g); _ } as f) ->
      let off = Ir.Var (snd offp) in
      let rest = Ir.Op (Int, Sub, Var length, off) in
      let fails : Ir.t =
        Or (lt Int off (int 0), Or (lt Int (Var n) (int 3), lt Int rest (Var n)))
      in
      Fn
        {
          f with
          name = "check_len";
          params = [ (Opt "len", len_o); buf; offp ];
          body =
            Let
              ( length,
                e,
                Let
                  ( n,
                    Match
                      (Var len_o, [ ("Some", [ l ], Var l); ("None", [], rest) ]),
                    Guard { g with len = Var n; fails } ) );
        }
  | _ -> assert false

let tiny ~ox =
  {
    name = "Tiny";
    doc = "";
    wide = false;
    items =
      members ()
      @ [
          tiny_view;
          tiny_refused;
          tiny_checked ~ox "check";
          tiny_checked ~ox "decode";
        ]
      @ tiny_step ~ox
      @ [ tiny_frame ~ox ];
  }

(* {1 Ethernet} *)

let eth_outs = [ (Lab "ether_type", Rep I64) ]

let ethernet =
  let fields w ~init ~f =
    let t = var "f3_ether_type" (Rep I64) in
    Let (t, load w 12 W16, valid f init [ ("ether_type", Var t) ])
  in
  {
    name = "Ethernet";
    doc = "";
    wide = false;
    items =
      step ~ox:false eth_outs (fun ~base ~stop ~init ~f ~invalid ->
          let w = var "w" Window in
          guard ~win:w ~of_:base ~at:(int 0) ~len:(int 14)
            ~fails:(lt Int (Var stop) (int 14))
            ~fail:(refuse invalid init) (fields w ~init ~f))
      @ [
          frame ~ox:false ~need:14 eth_outs (fun ~base ~current ~f ~invalid:_ ->
              fields base ~init:current ~f);
        ];
  }

(* {1 Gate} *)

let gate_outs =
  [
    (Lab "tag", Rep I64);
    (Lab "o_present", Bool);
    (Lab "o_a", Rep I64);
    (Lab "x", Rep I64);
  ]

let to_int e = Conv { from = I64; into = Int; sign = Signed; e }
let of_int e = Conv { from = Int; into = I64; sign = Signed; e }

let gate =
  let body ~base ~stop ~init ~f ~invalid =
    let w0 = var "w" Window and w1 = var "w" Window in
    let w2 = var "w" Window and w3 = var "w" Window and w4 = var "w" Window in
    let tag = var "f1_tag" (Rep I64) and oa = var "f3_o_a" (Rep I64) in
    let x = var "f4_x" (Rep I64) and e = var "e" (Rep Int) in
    let fail = refuse invalid init in
    guard ~win:w0 ~of_:base ~at:(int 0) ~len:(int 1)
      ~fails:(lt Int (Var stop) (int 1))
      ~fail
      (Let
         ( tag,
           load w0 0 W8,
           If
             ( Cmp (I64, Signed, Eq, Var tag, i64 1),
               guard ~win:w1 ~of_:base ~at:(int 1) ~len:(int 1)
                 ~fails:(lt Int (Var stop) (int 2))
                 ~fail
                 (Let
                    ( oa,
                      load w1 0 W8,
                      (* The bytes of [o.b], which no load reads. *)
                      guard ~win:w2 ~of_:base ~at:(int 2) ~len:(to_int (Var oa))
                        ~fails:
                          (gt I64 (Var oa)
                             (Op (I64, Sub, of_int (Var stop), i64 2)))
                        ~fail
                        (Let
                           ( e,
                             Op (Int, Add, int 2, to_int (Var oa)),
                             guard ~win:w3 ~of_:base ~at:(Var e) ~len:(int 1)
                               ~fails:
                                 (lt Int
                                    (Op (Int, Sub, Var stop, Var e))
                                    (int 1))
                               ~fail
                               (Let
                                  ( x,
                                    load w3 0 W8,
                                    valid f init
                                      [
                                        ("tag", Var tag);
                                        ("o_present", Bool true);
                                        ("o_a", Var oa);
                                        ("x", Var x);
                                      ] )) )) )),
               guard ~win:w4 ~of_:base ~at:(int 1) ~len:(int 1)
                 ~fails:(lt Int (Var stop) (int 2))
                 ~fail
                 (Let
                    ( x,
                      load w4 0 W8,
                      valid f init
                        [
                          ("tag", Var tag);
                          ("o_present", Bool false);
                          ("o_a", i64 0);
                          ("x", Var x);
                        ] )) ) ))
  in
  {
    name = "Gate";
    doc = "";
    wide = false;
    items = step ~ox:false gate_outs body;
  }

(* {1 Region} *)

let region_outs =
  [
    (Lab "tag", Rep I64);
    (Lab "len", Rep I64);
    (Lab "o_present", Bool);
    (Lab "o_a", Rep I64);
    (Lab "x", Rep I64);
  ]

let region =
  let body ~base ~stop ~init ~f ~invalid =
    let w0 = var "w" Window and r = var "r" Window and r1 = var "w" Window in
    let rb = var "w" Window and w3 = var "w" Window and w4 = var "w" Window in
    let tag = var "f1_tag" (Rep I64) and n = var "f2_len" (Rep I64) in
    let oa = var "f4_o_a" (Rep I64) and x = var "f5_x" (Rep I64) in
    let e = var "e" (Rep Int) in
    let fail = refuse invalid init in
    let outs ~present ~oa x =
      [
        ("tag", Var tag);
        ("len", Var n);
        ("o_present", Bool present);
        ("o_a", oa);
        ("x", Var x);
      ]
    in
    guard ~win:w0 ~of_:base ~at:(int 0) ~len:(int 2)
      ~fails:(lt Int (Var stop) (int 2))
      ~fail
      (Let
         ( tag,
           load w0 0 W8,
           Let
             ( n,
               load w0 1 W8,
               If
                 ( Cmp (I64, Signed, Eq, Var tag, i64 1),
                   (* The region of [len] bytes after the two. *)
                   guard ~win:r ~of_:base ~at:(int 2) ~len:(to_int (Var n))
                     ~fails:
                       (gt I64 (Var n)
                          (Op (I64, Sub, of_int (Var stop), i64 2)))
                     ~fail
                     (Let
                        ( e,
                          Op (Int, Add, int 2, to_int (Var n)),
                          guard ~win:r1 ~of_:r ~at:(int 0) ~len:(int 1)
                            ~fails:(lt I64 (Var n) (i64 1))
                            ~fail
                            (Let
                               ( oa,
                                 load r1 0 W8,
                                 guard ~win:rb ~of_:r ~at:(int 1)
                                   ~len:(to_int (Var oa))
                                   ~fails:
                                     (gt I64 (Var oa)
                                        (Op (I64, Sub, Var n, i64 1)))
                                   ~fail
                                   (guard ~win:w3 ~of_:base ~at:(Var e)
                                      ~len:(int 1)
                                      ~fails:
                                        (lt Int
                                           (Op (Int, Sub, Var stop, Var e))
                                           (int 1))
                                      ~fail
                                      (Let
                                         ( x,
                                           load w3 0 W8,
                                           valid f init
                                             (outs ~present:true ~oa:(Var oa) x)
                                         ))) )) )),
                   guard ~win:w4 ~of_:base ~at:(int 2) ~len:(int 1)
                     ~fails:(lt Int (Var stop) (int 3))
                     ~fail
                     (Let
                        ( x,
                          load w4 0 W8,
                          valid f init (outs ~present:false ~oa:(i64 0) x) )) )
             ) ))
  in
  {
    name = "Region";
    doc = "";
    wide = false;
    items = step ~ox:false region_outs body;
  }

(* {1 Arithmetic} *)

(* The operations, comparisons, conversions and loads the scanner does not
   use, in one function over the 8 bytes of a window: OCaml's [/], [mod],
   [lor], [lxor], [asr], an unsigned comparison, a shift by a variable,
   [Int32] and [Int64] arithmetic, little-endian and signed loads, and on
   OxCaml a byte and a little-endian 64-bit word at an [int64_u]
   position. *)
let arith ~ox =
  let buf = var "buf" Window and v = var "v" Window in
  let x = var "x" (Rep Int) and y = var "y" (Rep I32) in
  let z = var "z" (Rep I64) and s8 = var "s8" (Rep Int) in
  let s16 = var "s16" (Rep Int) and q = var "q" (Rep Int) in
  let r = var "r" (Rep Int) and o = var "o" (Rep Int) in
  let xo = var "xo" (Rep Int) and sa = var "sa" (Rep Int) in
  let y2 = var "y2" (Rep I32) and z2 = var "z2" (Rep I64) in
  let z3 = var "z3" (Rep I64) and sh = var "sh" (Rep Int) in
  let ld ?(endian = Big) ?(sign = Unsigned) into at width =
    Load { win = v; at; width; endian; sign; into }
  in
  let i32 e = Conv { from = Int; into = I32; sign = Signed; e } in
  let lets l body = List.fold_right (fun (x, e) b -> Let (x, e, b)) l body in
  fn "arith"
    [ (Pos, buf); (Pos, v) ]
    ~requires:[ Holds (v, 8) ]
    (Rep Int)
    (lets
       [
         (x, ld ~endian:Little Int 0 W16);
         (y, ld ~endian:Little I32 2 W32);
         (z, ld ~endian:Little I64 0 W64);
         (s8, ld ~sign:Signed Int 6 W8);
         (s16, ld ~sign:Signed Int 6 W16);
         (q, Op (Int, Div, Var x, int 3));
         (r, Op (Int, Rem, Var x, int 7));
         (o, Op (Int, Or, Var x, Var s8));
         (xo, Op (Int, Xor, Var q, Var r));
         (sa, Op (Int, Sar, Var s16, int 2));
         (sh, Op (Int, Shr, Var x, Op (Int, And, Var s8, int 7)));
         (y2, Op (I32, Add, Var y, i32 (Var x)));
         ( z2,
           Op
             ( I64,
               Xor,
               Var z,
               Conv { from = I32; into = I64; sign = Signed; e = Var y2 } ) );
         ( z3,
           Op
             ( I64,
               Max,
               Op (I64, Div, Op (I64, Sar, Var z2, int 3), i64 5),
               Op (I64, Rem, Var z2, i64 (-7)) ) );
       ]
       (If
          ( And
              ( Cmp (Int, Unsigned, Lt, Var o, Var xo),
                Cmp (I32, Unsigned, Ge, Var y2, i32 (int 4)) ),
            Op (Int, Add, Var sa, Op (Int, Add, Var q, Var sh)),
            Conv { from = I64; into = Int; sign = Signed; e = Var z3 } )))
  |> fun f ->
  if not ox then f
  else
    (* On OxCaml, a byte and a little-endian 64-bit word at the window's
       [int64_u] position. *)
    let buf = var "buf" Window and v = var "v" Window in
    let b = var "b" (Rep Int) and w = var "w" (Rep U64) in
    let ld into at width endian =
      Load { win = v; at; width; endian; sign = Unsigned; into }
    in
    fn "arith"
      [ (Pos, buf); (Pos, v) ]
      ~requires:[ Holds (v, 8) ]
      (Rep Int)
      (Let
         ( b,
           ld Int 7 W8 Big,
           Let
             ( w,
               ld U64 0 W64 Little,
               Op
                 ( Int,
                   Add,
                   Var b,
                   Conv
                     {
                       from = U64;
                       into = Int;
                       sign = Unsigned;
                       e = Op (U64, And, Op (U64, Shr, Var w, int 56), u64 255);
                     } ) ) ))

(* {1 Loops} *)

(* The frames of a batch, each walked once, as a [While] over mutable locals
   and a [Join] that jumps to itself, each with its measure. *)
let loops =
  let buf = var "buf" Window and n = var "n" (Rep Int) in
  let i = var "i" (Rep Int) and c = var "c" (Rep Int) in
  let count =
    fn "count"
      [ (Pos, buf); (Pos, n) ]
      ~requires:[ Decreases (i, Op (Int, Sub, Var n, Var i)) ]
      (Rep Int)
      (Mut
         ( i,
           int 0,
           Mut
             ( c,
               int 0,
               Seq
                 [
                   While
                     ( lt Int (Var i) (Var n),
                       Seq
                         [
                           Set (c, Op (Int, Max, Var c, Var i));
                           Set (i, Op (Int, Add, Var i, int 1));
                         ] );
                   Var c;
                 ] ) ))
  in
  let buf' = var "buf" Window and k = var "k" (Rep Int) in
  let j = var "j" (Rep Int) in
  let go =
    fn "last"
      [ (Pos, buf'); (Pos, k) ]
      ~requires:[ Decreases (j, Op (Int, Sub, Var k, Var j)) ]
      (Rep Int)
      (Join
         {
           name = "go";
           params = [ j ];
           body =
             If
               ( Cmp (Int, Signed, Ge, Var j, Var k),
                 Var j,
                 Jump ("go", [ Op (Int, Add, Var j, int 1) ]) );
           in_ = Jump ("go", [ int 0 ]);
         })
  in
  { name = "Loops"; doc = ""; wide = false; items = [ count; go ] }
