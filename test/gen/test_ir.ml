module Ir = Wire_gen.Ir

let test_fresh () =
  let a = Ir.var "x" (Rep Int) and b = Ir.var "x" (Rep Int) in
  Alcotest.(check bool) "distinct" true (a.id <> b.id);
  Alcotest.(check string) "name" "x" a.name

let test_pp () =
  let x = Ir.var "x" (Rep Int) in
  let e : Ir.t = Let (x, Int (Int, 3L), Op (Int, Add, Var x, Int (I64, 1L))) in
  Alcotest.(check string)
    "sexp"
    (Fmt.str "(let x/%d 3 (add int x/%d (i64 1)))" x.id x.id)
    (Fmt.str "%a" Ir.pp e)

let fn ?(requires = []) name params body : Ir.item =
  Fn { name; params; requires; ret = Rep Int; attrs = []; body; doc = None }

let load ?(at = 0) win : Ir.t =
  Load { win; at; width = W16; endian = Big; sign = Unsigned; into = Int }

(* [read] needs a window of two bytes, [sized] the buffer's length, [frame] a
   window of the bytes its [n] counts; [check] guards four bytes at [off] and
   calls them. [body] is [check]'s guarded code, over its window and its
   buffer. *)
let modl body : Ir.modl =
  let w = Ir.var "w" Window in
  let read = fn "read" [ (Pos, w) ] ~requires:[ Holds (w, 2) ] (load w) in
  let buf = Ir.var "buf" Window and len = Ir.var "length" (Rep Int) in
  let sized =
    fn "sized"
      [ (Lab "buf", buf); (Lab "length", len) ]
      ~requires:[ Is (len, Length buf) ]
      (Int (Int, 0L))
  in
  let f = Ir.var "f" Window and n = Ir.var "n" (Rep Int) in
  let frame =
    fn "frame" [ (Pos, f); (Pos, n) ] ~requires:[ Spans (f, n) ] (Int (Int, 0L))
  in
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let win = Ir.var "win" Window in
  let check =
    fn "check"
      [ (Pos, buf); (Pos, off) ]
      (Guard
         {
           win;
           of_ = Var buf;
           at = Var off;
           len = Int (Int, 4L);
           fails = Bool false;
           rest = None;
           ok = body ~win ~buf;
           fail = Int (Int, -1L);
         })
  in
  {
    name = "m";
    doc = "";
    wide = false;
    items = [ read; Sub ("S", [ sized ]); frame; check ];
  }

(* A frame of the [n] bytes at 0 of [buf], which [check] passes to [frame]. *)
let framed ~buf =
  let n = Ir.var "n" (Rep Int) and fr = Ir.var "fr" Window in
  Ir.Let
    ( n,
      Int (Int, 1L),
      Guard
        {
          win = fr;
          of_ = Var buf;
          at = Int (Int, 0L);
          len = Var n;
          fails = Bool false;
          rest = None;
          ok = Call ("frame", [ (Pos, Var fr); (Pos, Var n) ]);
          fail = Int (Int, -1L);
        } )

let ok ~win ~buf : Ir.t =
  Seq
    [
      load ~at:2 win;
      Call ("read", [ (Pos, Var win) ]);
      Call ("S.sized", [ (Lab "buf", Var buf); (Lab "length", Length buf) ]);
      Call ("frame", [ (Pos, Var win); (Pos, Int (Int, 4L)) ]);
      framed ~buf;
    ]

(* [wf] refuses the module of [body], naming [check] and [why]. *)
let refused name ~why body =
  let rec mem i s =
    i + String.length why <= String.length s
    && (String.sub s i (String.length why) = why || mem (i + 1) s)
  in
  match Ir.wf (modl body) with
  | Ok () -> Alcotest.failf "%s: accepted" name
  | Error e when String.starts_with ~prefix:"check: " e && mem 0 e -> ()
  | Error e -> Alcotest.failf "%s: refused as %S" name e

let test_wf () =
  (match Ir.wf (modl ok) with
  | Ok () -> ()
  | Error e -> Alcotest.failf "well formed: %s" e);
  refused "a load past its guard" ~why:"a load of 2 bytes at 3"
    (fun ~win ~buf:_ -> load ~at:3 win);
  refused "a store in no window" ~why:"which no guard binds" (fun ~win:_ ~buf ->
      Store
        { win = buf; at = 0; width = W8; endian = Big; value = Int (Int, 0L) });
  refused "a call without the window it requires" ~why:"no window of 2 bytes"
    (fun ~win:_ ~buf -> Call ("read", [ (Pos, Var buf) ]));
  refused "a call without the length it requires" ~why:"passes length/"
    (fun ~win:_ ~buf ->
      Call ("S.sized", [ (Lab "buf", Var buf); (Lab "length", Int (Int, 4L)) ]));
  refused "a call of a function the module does not define"
    ~why:"calls sized, a function the module does not define"
    (fun ~win:_ ~buf ->
      Call ("sized", [ (Lab "buf", Var buf); (Lab "length", Length buf) ]));
  refused "a call without the frame it requires" ~why:"no window of n/"
    (fun ~win ~buf -> Call ("frame", [ (Pos, Var win); (Pos, Length buf) ]));
  refused "a frame longer than its window" ~why:"no window of n/"
    (fun ~win ~buf:_ ->
      Call ("frame", [ (Pos, Var win); (Pos, Int (Int, 5L)) ]));
  refused "a variable bound twice" ~why:"bound twice" (fun ~win ~buf:_ ->
      Let (win, Int (Int, 0L), Int (Int, 0L)));
  let i = Ir.var "i" (Rep Int) in
  let loop = fn "loop" [] ~requires:[ Decreases (i, Var i) ] (Int (Int, 0L)) in
  match Ir.wf { name = "m"; doc = ""; wide = false; items = [ loop ] } with
  | Error e when String.starts_with ~prefix:"loop: decreases i/" e -> ()
  | Error e -> Alcotest.failf "a measure of no loop: refused as %S" e
  | Ok () -> Alcotest.fail "a measure of no loop: accepted"

(* [opens] reads the two bytes at the position [p] of its buffer, which
   only its caller's test establishes; [caller] guards four bytes at [off]
   and calls it at [at off]. *)
let opens ?(tested = false) requires : Ir.item =
  let buf = Ir.var "buf" Window and p = Ir.var "p" (Rep Int) in
  let w = Ir.var "w" Window and k = Ir.var "k" Bool in
  let within : Ir.t =
    Within { win = w; of_ = Var buf; at = Var p; known = 2; in_ = load w }
  in
  if tested then
    fn "opens"
      [ (Pos, buf); (Pos, k); (Pos, p) ]
      (If (Var k, within, Int (Int, 0L)))
  else fn "opens" [ (Pos, buf); (Pos, p) ] ~requires:(requires w) within

let caller ~at : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let win = Ir.var "win" Window in
  fn "caller"
    [ (Pos, buf); (Pos, off) ]
    (Guard
       {
         win;
         of_ = Var buf;
         at = Var off;
         len = Int (Int, 4L);
         fails = Bool false;
         rest = None;
         ok = Call ("opens", [ (Pos, Var buf); (Pos, at off) ]);
         fail = Int (Int, -1L);
       })

(* [wf] accepts [items], or refuses them with an error that holds [why]. *)
let wf name ?why items =
  let rec mem why i s =
    i + String.length why <= String.length s
    && (String.sub s i (String.length why) = why || mem why (i + 1) s)
  in
  match (Ir.wf { name = "m"; doc = ""; wide = false; items }, why) with
  | Ok (), None -> ()
  | Ok (), Some _ -> Alcotest.failf "%s: accepted" name
  | Error e, Some why when mem why 0 e -> ()
  | Error e, _ -> Alcotest.failf "%s: refused as %S" name e

let test_within () =
  let plus k off : Ir.t = Op (Int, Add, Var off, Int (Int, k)) in
  let holds w = [ Ir.Holds (w, 2) ] in
  wf "a window at a position the caller gives, which no requires state"
    ~why:"opens: a window of 2 bytes at p/"
    [ opens (fun _ -> []) ];
  wf "the window its requires state, at a call that holds it"
    [ opens holds; caller ~at:(plus 2L) ];
  wf "a call that does not hold those bytes"
    ~why:"caller: the call of opens passes w/"
    [ opens holds; caller ~at:(plus 3L) ];
  wf "a window under a test of a bool parameter" [ opens ~tested:true holds ]

(* A guard of [k] bytes at [at] of [win], the bytes past [at] that [room]
   counts: [-1] where they leave it. *)
let guard ?(at : Ir.t = Int (Int, 0L)) ~room k win : Ir.t =
  let g = Ir.var "g" Window in
  Guard
    {
      win = g;
      of_ = Var win;
      at;
      len = Int (Int, Int64.of_int k);
      fails = Cmp (Int, Signed, Lt, room, Int (Int, Int64.of_int k));
      rest = None;
      ok = load g;
      fail = Int (Int, -1L);
    }

(* [cut buf off len] guards two bytes of the record at [off] of [buf] that
   [len] counts, the cut of a check out of its caller; [checks] guards [len]
   bytes there and calls it. [requires] is what the cut requires of its
   window. *)
let cut requires : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let len = Ir.var "len" (Rep Int) and r = Ir.var "r" Window in
  fn "cut"
    [ (Pos, buf); (Pos, off); (Pos, len) ]
    ~requires:(requires r len)
    (Within
       {
         win = r;
         of_ = Var buf;
         at = Var off;
         known = 0;
         in_ = guard ~room:(Var len) 2 r;
       })

let checks ?(passes = fun (len : Ir.var) : Ir.t -> Var len) () : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let len = Ir.var "len" (Rep Int) and r = Ir.var "r" Window in
  fn "checks"
    [ (Pos, buf); (Pos, off); (Pos, len) ]
    (Guard
       {
         win = r;
         of_ = Var buf;
         at = Var off;
         len = Var len;
         fails = Cmp (Int, Signed, Gt, Var len, Length buf);
         rest = None;
         ok = Call ("cut", [ (Pos, Var buf); (Pos, Var off); (Pos, passes len) ]);
         fail = Int (Int, -1L);
       })

(* [refused buf off] walks the record at [off] up to the end of [buf]: in a
   window of no stated extent where [guarded] is false, in the guard of the
   [room] bytes there otherwise. *)
let refused_walk ~guarded : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let length = Ir.var "length" (Rep Int) and room = Ir.var "room" (Rep Int) in
  let r = Ir.var "r" Window in
  let walk = guard ~room:(Var room) 2 r in
  let body : Ir.t =
    if guarded then
      Guard
        {
          win = r;
          of_ = Var buf;
          at = Var off;
          len = Var room;
          fails = Cmp (Int, Signed, Gt, Var off, Var length);
          rest = None;
          ok = walk;
          fail = Int (Int, -1L);
        }
    else Within { win = r; of_ = Var buf; at = Var off; known = 0; in_ = walk }
  in
  fn "refused"
    [ (Pos, buf); (Pos, off) ]
    (Let
       (length, Length buf, Let (room, Op (Int, Sub, Var length, Var off), body)))

(* [held buf off room] walks the record at [off] of [buf] in the [room]
   bytes after it, which its caller gives, in a guard that tests nothing:
   [requires] is what it requires of their window. *)
let held requires : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let room = Ir.var "room" (Rep Int) and r = Ir.var "r" Window in
  fn "held"
    [ (Pos, buf); (Pos, off); (Pos, room) ]
    ~requires:(requires r room)
    (Guard
       {
         win = r;
         of_ = Var buf;
         at = Var off;
         len = Var room;
         fails = Bool false;
         rest = None;
         ok = guard ~room:(Var room) 2 r;
         fail = Int (Int, -1L);
       })

(* [record buf at] reads past the [14] bytes at [at] its requires hold: a
   guard of the bytes after them, or a window of [14] bytes at [ihl] past a
   window of no stated extent. *)
let past_held ?(spans = false) ~nested () : Ir.item =
  let buf = Ir.var "buf" Window and at = Ir.var "at" (Rep Int) in
  let n = Ir.var "n" (Rep Int) and ihl = Ir.var "ihl" (Rep Int) in
  let r = Ir.var "r" Window and s = Ir.var "s" Window in
  let x = Ir.var "x" Window in
  let body : Ir.t =
    if nested then
      Within
        {
          win = r;
          of_ = Var buf;
          at = Var at;
          known = 14;
          in_ =
            Within
              {
                win = s;
                of_ = Var buf;
                at = Var at;
                known = 0;
                in_ =
                  Let
                    ( ihl,
                      load r,
                      Within
                        {
                          win = x;
                          of_ = Var s;
                          at = Var ihl;
                          known = 14;
                          in_ = load x;
                        } );
              };
        }
    else
      Within
        {
          win = r;
          of_ = Var buf;
          at = Var at;
          known = 14;
          in_ = guard ~at:(Int (Int, 14L)) ~room:(Var n) 20 r;
        }
  in
  fn "record"
    [ (Pos, buf); (Pos, at); (Pos, n) ]
    ~requires:(Holds (r, 14) :: (if spans then [ Spans (s, n) ] else []))
    body

(* [frame buf k base stop] guards a byte of the region at two bytes past the
   frame at [base], under the test of [k] its caller made of the frame's
   bytes: its extent is the caller's, as is that of the region in it. *)
let tested_frame : Ir.item =
  let buf = Ir.var "buf" Window and k = Ir.var "k" Bool in
  let base = Ir.var "base" (Rep Int) and stop = Ir.var "stop" (Rep Int) in
  let g = Ir.var "g" Window and r = Ir.var "r" Window in
  fn "frame"
    [ (Pos, buf); (Pos, k); (Pos, base); (Pos, stop) ]
    (If
       ( Var k,
         Within
           {
             win = g;
             of_ = Var buf;
             at = Var base;
             known = 2;
             in_ =
               Within
                 {
                   win = r;
                   of_ = Var g;
                   at = Int (Int, 2L);
                   known = 0;
                   in_ = guard ~room:(Var stop) 2 r;
                 };
           },
         Int (Int, -1L) ))

(* [region buf p] guards a byte of the window at the start of the two bytes
   at [p] its requires hold, of no stated extent. *)
let region_at_start : Ir.item =
  let buf = Ir.var "buf" Window and p = Ir.var "p" (Rep Int) in
  let n = Ir.var "n" (Rep Int) in
  let w = Ir.var "w" Window and r = Ir.var "r" Window in
  fn "region"
    [ (Pos, buf); (Pos, p); (Pos, n) ]
    ~requires:[ Holds (w, 2) ]
    (Within
       {
         win = w;
         of_ = Var buf;
         at = Var p;
         known = 2;
         in_ =
           Within
             {
               win = r;
               of_ = Var w;
               at = Int (Int, 0L);
               known = 0;
               in_ = guard ~room:(Var n) 2 r;
             };
       })

(* [step buf base stride], the cut of the walk of a frame of [stride] bytes
   at [base]: the frame [g] lies at the start of the four bytes [e] it opens
   first. [loop] calls it on the frame at the start of [buf], in the guard
   of the frame's bytes where [measured], in its first four bytes alone
   otherwise. *)
let step : Ir.item =
  let buf = Ir.var "buf" Window and base = Ir.var "base" (Rep Int) in
  let stride = Ir.var "stride" (Rep Int) in
  let e = Ir.var "e" Window and g = Ir.var "g" Window in
  fn "step"
    [ (Pos, buf); (Pos, base); (Pos, stride) ]
    ~requires:[ Holds (e, 4); Spans (g, stride) ]
    (Within
       {
         win = e;
         of_ = Var buf;
         at = Var base;
         known = 4;
         in_ =
           Within
             {
               win = g;
               of_ = Var e;
               at = Int (Int, 0L);
               known = 2;
               in_ = guard ~room:(Var stride) 2 g;
             };
       })

let loop ~measured : Ir.item =
  let buf = Ir.var "buf" Window and stride = Ir.var "stride" (Rep Int) in
  let fw = Ir.var "frame" Window and g = Ir.var "g" Window in
  let start : Ir.t = Int (Int, 0L) in
  let call of_ : Ir.t =
    Within
      {
        win = g;
        of_;
        at = start;
        known = 4;
        in_ = Call ("step", [ (Pos, Var buf); (Pos, start); (Pos, Var stride) ]);
      }
  in
  fn "loop"
    [ (Pos, buf); (Pos, stride) ]
    (if measured then
       Guard
         {
           win = fw;
           of_ = Var buf;
           at = start;
           len = Var stride;
           fails = Bool false;
           rest = None;
           ok = call (Var fw);
           fail = Int (Int, -1L);
         }
     else call (Var buf))

(* Each guard and each window of bytes past the bytes a function holds is
   justified by a guard around it or by what the function requires. *)
let test_extent () =
  wf "a cut that guards in a window of no stated extent"
    ~why:"cut: a guard in r/"
    [ cut (fun _ _ -> []); checks () ];
  wf "a cut that requires the extent of its window"
    [ cut (fun r len -> [ Spans (r, len) ]); checks () ];
  wf "a call that passes another extent"
    ~why:"checks: the call of cut passes r/"
    [
      cut (fun r len -> [ Spans (r, len) ]);
      checks ~passes:(fun len -> Op (Int, Sub, Var len, Int (Int, 1L))) ();
    ];
  wf "a walk to the end of the buffer in a window of no stated extent"
    ~why:"refused: a guard in r/"
    [ refused_walk ~guarded:false ];
  wf "a walk in the guard of the bytes to the end of the buffer"
    [ refused_walk ~guarded:true ];
  wf "a guard that tests nothing, of bytes its caller gives"
    ~why:"held: a guard that tests nothing of room/"
    [ held (fun _ _ -> []) ];
  wf "a guard that tests nothing, of bytes its requires span"
    [ held (fun r room -> [ Spans (r, room) ]) ];
  wf "a guard past the bytes its requires hold" ~why:"record: a guard in r/"
    [ past_held ~nested:false () ];
  wf "a window past the bytes its requires hold"
    ~why:"record: a window of 14 bytes at ihl/"
    [ past_held ~nested:true () ];
  wf "a window in one whose extent its requires state"
    [ past_held ~spans:true ~nested:true () ];
  wf "a region in a frame its caller's test holds" [ tested_frame ];
  wf "a guard at the start of a window of no stated extent"
    ~why:"region: a guard in r/" [ region_at_start ];
  wf "a cut whose frame lies at the start of its window, in the frame's guard"
    [ step; loop ~measured:true ];
  wf "a cut whose frame lies at the start of its window, in its bytes alone"
    ~why:"loop: the call of step passes g/"
    [ step; loop ~measured:false ]

(* [tail] takes the rest of its window [r], of [len] bytes, past [e]: it
   requires that [r] holds [e]. Its caller passes [e = 2 + n], where its test
   of [n] against [len - 2] fails, or with no test where not [tested]. *)
let reaching ~tested =
  let buf = Ir.var "buf" Window and len = Ir.var "len" (Rep Int) in
  let e = Ir.var "e" (Rep Int) and r = Ir.var "r" Window in
  let t = Ir.var "t" Window and n = Ir.var "n" (Rep Int) in
  let tail =
    fn "tail"
      [ (Pos, buf); (Pos, len); (Pos, e) ]
      ~requires:[ Spans (r, len); Reaches (r, [ e ], 0); Bounded (e, 0, 257) ]
      (Within
         {
           win = r;
           of_ = Var buf;
           at = Int (Int, 0L);
           known = 0;
           in_ =
             Within
               {
                 win = t;
                 of_ = Var r;
                 at = Var e;
                 known = 0;
                 in_ = Op (Int, Sub, Var len, Var e);
               };
         })
  in
  let buf = Ir.var "buf" Window and len = Ir.var "len" (Rep Int) in
  let r = Ir.var "r" Window and e = Ir.var "e" (Rep Int) in
  let call : Ir.t =
    Let
      ( e,
        Op (Int, Add, Int (Int, 2L), Var n),
        Call ("tail", [ (Pos, Var buf); (Pos, Var len); (Pos, Var e) ]) )
  in
  let caller =
    fn "caller"
      [ (Pos, buf); (Pos, len); (Pos, n) ]
      ~requires:[ Spans (r, len); Bounded (n, 0, 255) ]
      (Within
         {
           win = r;
           of_ = Var buf;
           at = Int (Int, 0L);
           known = 0;
           in_ =
             (if tested then
                If
                  ( Cmp
                      ( Int,
                        Signed,
                        Gt,
                        Var n,
                        Op (Int, Sub, Var len, Int (Int, 2L)) ),
                    Int (Int, -1L),
                    call )
              else call);
         })
  in
  [ tail; caller ]

(* A position past which a function takes the rest of its window is one
   its caller's test shows the window holds. *)
let test_reaches () =
  wf "a position the caller's test shows the window holds"
    (reaching ~tested:true);
  wf "a position no test bounds" ~why:"caller: the call of tail passes e/"
    (reaching ~tested:false)

(* [adds x y] is [x + 1], under a test of [x] where [tested]; its requires
   bound [y] to 0 and [x] to [bound]. *)
let adds ?bound ?(tested = false) () : Ir.item =
  let x = Ir.var "x" (Rep Int) and y = Ir.var "y" (Rep Int) in
  let sum : Ir.t = Op (Int, Add, Var x, Int (Int, 1L)) in
  let body : Ir.t =
    if tested then If (Cmp (Int, Signed, Lt, Var x, Int (Int, 10L)), sum, Var y)
    else sum
  in
  let bound =
    match bound with Some (lo, hi) -> [ Ir.Bounded (x, lo, hi) ] | None -> []
  in
  fn "adds" [ (Pos, x); (Pos, y) ] ~requires:(Bounded (y, 0, 0) :: bound) body

(* [calls buf off v] guards two bytes at [off] of [buf] and calls [adds]
   with [arg ~win ~off ~v], as [around v] runs it, in that guard, or in its
   failure where [outside]. *)
let calls ?(outside = false) ?(around = fun _ c -> c) arg : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let v = Ir.var "v" (Rep Int) and win = Ir.var "win" Window in
  let call : Ir.t =
    around v
      (Ir.Call ("adds", [ (Pos, arg ~win ~off ~v); (Pos, Int (Int, 0L)) ]))
  in
  fn "calls"
    [ (Pos, buf); (Pos, off); (Pos, v) ]
    (Guard
       {
         win;
         of_ = Var buf;
         at = Var off;
         len = Int (Int, 2L);
         fails = Bool false;
         rest = None;
         ok = (if outside then Int (Int, -1L) else call);
         fail = (if outside then call else Int (Int, -1L));
       })

let test_bounds () =
  let loaded ~win ~off:_ ~v:_ = load win in
  let three ~win:_ ~off:_ ~v:_ : Ir.t = Int (Int, 3L) in
  let placed ~win:_ ~off ~v:_ : Ir.t = Var off in
  let room = Sys.max_string_length - 2 in
  wf "a sum of a parameter that nothing bounds" ~why:"adds: (add int x/"
    [ adds (); calls loaded ];
  wf "a sum of a parameter its requires bound"
    [ adds ~bound:(0, 0xffff) (); calls loaded ];
  wf "a sum of a parameter a test bounds" [ adds ~tested:true (); calls loaded ];
  wf "a constant in the bounds" [ adds ~bound:(0, 10) (); calls three ];
  wf "a load that may leave the bounds" ~why:"calls: the call of adds passes x/"
    [ adds ~bound:(0, 10) (); calls loaded ];
  wf "a position its guard places" [ adds ~bound:(0, room) (); calls placed ];
  wf "a position outside its guard" ~why:"calls: the call of adds passes x/"
    [ adds ~bound:(0, room) (); calls ~outside:true placed ];
  let value ~win:_ ~off:_ ~v : Ir.t = Var v in
  let tests v c : Ir.t =
    If
      ( And
          ( Cmp (Int, Signed, Ge, Var v, Int (Int, 0L)),
            Cmp (Int, Signed, Le, Var v, Int (Int, 10L)) ),
        c,
        Int (Int, 0L) )
  in
  let checks v c : Ir.t =
    Seq
      [
        Rt
          ( "Errors.check_unsigned",
            [ (Lab "bits", Int (Int, 3L)); (Pos, Var v) ] );
        c;
      ]
  in
  wf "a value a test bounds"
    [ adds ~bound:(0, 10) (); calls ~around:tests value ];
  wf "a value a check of its width bounds"
    [ adds ~bound:(0, 7) (); calls ~around:checks value ];
  wf "a value nothing bounds" ~why:"calls: the call of adds passes x/"
    [ adds ~bound:(0, 7) (); calls value ];
  wf "an empty range" ~why:"bounded by an empty range"
    [ adds ~bound:(10, 0) () ];
  let x = Ir.var "x" (Rep Int) in
  wf "a bound on a variable it does not bind" ~why:"which it does not bind"
    [ fn "f" [] ~requires:[ Bounded (x, 0, 1) ] (Int (Int, 0L)) ];
  let k = Ir.var "k" Bool in
  wf "what a loop keeps of the variables it assigns"
    [
      fn "f" []
        ~requires:[ Bounded (x, 0, 1); Under (k, [ Var x ]) ]
        (Mut (x, Int (Int, 0L), Mut (k, Bool true, Var x)));
    ];
  (* A [U64] read as an [int] in a sum, the difference a test bounds. *)
  let wide bound =
    let x = Ir.var "x" (Rep U64) and y = Ir.var "y" (Rep Int) in
    let at : Ir.t = Conv { from = U64; into = Int; sign = Signed; e = Var x } in
    fn "wide"
      [ (Pos, x); (Pos, y) ]
      ~requires:(Bounded (y, 0, 0) :: bound x)
      (Op (Int, Add, Var y, at))
  in
  let calls_wide v : Ir.item =
    let w = Ir.var "w" (Rep U64) and n = Ir.var "n" (Rep U64) in
    let two : Ir.t = Int (U64, 2L) in
    fn "calls_wide"
      [ (Pos, w) ]
      (Let
         ( n,
           Op (U64, Sub, Op (U64, Shr, Var w, Int (U64, 56L)), two),
           If
             ( Cmp (U64, Signed, Lt, Var n, Int (U64, 0L)),
               Int (Int, 0L),
               Call ("wide", [ (Pos, v n); (Pos, Int (Int, 0L)) ]) ) ))
  in
  wf "a uint64 that nothing bounds" ~why:"wide: (add int y/"
    [ wide (fun _ -> []); calls_wide (fun n -> Var n) ];
  wf "a uint64 a shift and a test bound"
    [
      wide (fun x -> [ Bounded (x, 2, 255) ]);
      calls_wide (fun n -> Op (U64, Add, Int (U64, 2L), Var n));
    ];
  wf "a uint64 that may fall below its bound"
    ~why:"calls_wide: the call of wide passes x/"
    [
      wide (fun x -> [ Bounded (x, 0, 253) ]);
      calls_wide (fun n -> Op (U64, Sub, Var n, Int (U64, 2L)));
    ]

(* [spans buf k base stop] reads two bytes of the frame at [base] where
   [k] holds, whose extent it requires to be [stop] there. *)
let spans : Ir.item =
  let buf = Ir.var "buf" Window and k = Ir.var "k" Bool in
  let base = Ir.var "base" (Rep Int) and stop = Ir.var "stop" (Rep Int) in
  let g = Ir.var "g" Window in
  fn "spans"
    [ (Pos, buf); (Pos, k); (Pos, base); (Pos, stop) ]
    ~requires:[ Spans (g, stop) ]
    (If
       ( Var k,
         Within
           { win = g; of_ = Var buf; at = Var base; known = 2; in_ = load g },
         Int (Int, -1L) ))

(* [frames buf base stop b] calls [spans] with what [k] makes of [b], in a
   guard that tests the [stop] bytes at [base] where [guarded]: a guard
   that tests nothing of bytes its caller gives holds none. *)
let frames ~guarded k : Ir.item =
  let buf = Ir.var "buf" Window and base = Ir.var "base" (Rep Int) in
  let stop = Ir.var "stop" (Rep Int) and b = Ir.var "b" Bool in
  let call : Ir.t =
    Call
      ("spans", [ (Pos, Var buf); (Pos, k b); (Pos, Var base); (Pos, Var stop) ])
  in
  let body : Ir.t =
    if guarded then
      Guard
        {
          win = Ir.var "frame" Window;
          of_ = Var buf;
          at = Var base;
          len = Var stop;
          fails =
            Cmp (Int, Signed, Gt, Var base, Op (Int, Sub, Length buf, Var stop));
          rest = None;
          ok = call;
          fail = Int (Int, -1L);
        }
    else call
  in
  fn "frames" [ (Pos, buf); (Pos, base); (Pos, stop); (Pos, b) ] body

let test_guarded () =
  let yes _ : Ir.t = Bool true and tested (b : Ir.var) : Ir.t = Var b in
  wf "a frame its caller's test holds" [ spans; frames ~guarded:false tested ];
  wf "a frame a guard of its bytes holds" [ spans; frames ~guarded:true yes ];
  wf "a frame nothing holds" ~why:"frames: the call of spans passes g/"
    [ spans; frames ~guarded:false yes ]

(* [ahead buf k p] is the field at [p] of [buf] where [k] holds, [0]
   otherwise; [pair] is it twice. *)
let ahead ~pair : Ir.item =
  let buf = Ir.var "buf" Window and k = Ir.var "k" Bool in
  let p = Ir.var "p" (Rep Int) and a = Ir.var "a" Window in
  let value : Ir.t = if pair then Tuple [ load a; load a ] else load a in
  let zero : Ir.t =
    if pair then Tuple [ Int (Int, 0L); Int (Int, 0L) ] else Int (Int, 0L)
  in
  Fn
    {
      name = "ahead";
      params = [ (Pos, buf); (Pos, k); (Pos, p) ];
      requires = [];
      ret = (if pair then Tuple [ Rep Int; Rep Int ] else Rep Int);
      attrs = [];
      body =
        If
          ( Var k,
            Within
              { win = a; of_ = Var buf; at = Var p; known = 2; in_ = value },
            zero );
      doc = None;
    }

(* [loops buf k p] passes [adds] what [arg] makes of a call of [ahead]. *)
let loops arg : Ir.item =
  let buf = Ir.var "buf" Window and k = Ir.var "k" Bool in
  let p = Ir.var "p" (Rep Int) in
  let call : Ir.t =
    Call ("ahead", [ (Pos, Var buf); (Pos, Var k); (Pos, Var p) ])
  in
  let adds v : Ir.t = Call ("adds", [ (Pos, v); (Pos, Int (Int, 0L)) ]) in
  fn "loops" [ (Pos, buf); (Pos, k); (Pos, p) ] (arg ~call ~adds)

let test_values () =
  let let_ ~call ~adds =
    let x = Ir.var "x" (Rep Int) in
    Ir.Let (x, call, adds (Ir.Var x))
  in
  let tuple ~call ~adds =
    let x = Ir.var "x" (Rep Int) and y = Ir.var "y" (Rep Int) in
    Ir.Let_tuple ([ x; y ], call, adds (Ir.Var y))
  in
  (* [c] starts at 0 and takes each value [set] makes of a call of
     [ahead] and of [c], read after [adds] reads [c] where [test] holds. *)
  let mut ?(test = fun _ c -> c) set ~call ~adds =
    let c = Ir.var "c" (Rep Int) and x = Ir.var "x" (Rep Int) in
    Ir.Mut
      ( c,
        Int (Int, 0L),
        While
          ( Bool true,
            Let (x, call, Seq [ test x (adds (Ir.Var c)); Set (c, set ~x ~c) ])
          ) )
  in
  let field ~x ~c:_ = Ir.Var x in
  let wide ~x:_ ~c:_ = Ir.Int (Int, 0x10000L) in
  let counts ~x:_ ~c = Ir.Op (Int, Add, Var c, Int (Int, 1L)) in
  let small x c : Ir.t =
    If (Cmp (Int, Signed, Le, Var x, Int (Int, 10L)), c, Int (Int, 0L))
  in
  let bounded = adds ~bound:(0, 0xffff) () in
  wf "the value of a call" [ bounded; ahead ~pair:false; loops let_ ];
  wf "a value past what a call answers" ~why:"loops: the call of adds passes x/"
    [ adds ~bound:(0, 10) (); ahead ~pair:false; loops let_ ];
  wf "a part of a call's tuple" [ bounded; ahead ~pair:true; loops tuple ];
  wf "each value of a mutable variable"
    [ bounded; ahead ~pair:false; loops (mut field) ];
  wf "a mutable variable assigned past the bound"
    ~why:"loops: the call of adds passes x/"
    [ bounded; ahead ~pair:false; loops (mut wide) ];
  wf "a mutable variable each value of which reads it"
    ~why:"loops: the call of adds passes x/"
    [ bounded; ahead ~pair:false; loops (mut counts) ];
  wf "a fact of the value read, not the one assigned before"
    ~why:"loops: the call of adds passes x/"
    [ adds ~bound:(0, 10) (); ahead ~pair:false; loops (mut ~test:small field) ]

(* [answers buf off] answers [Ok (off + 1)], the end of a record at [off],
   in [0, 10], of [buf], and [ensures buf off] of it; [ret] is what it
   answers. *)
let answers ?(ret : Ir.ty = Result (Rep Int, Err)) ensures : Ir.fn =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  {
    name = "answers";
    params = [ (Pos, buf); (Pos, off) ];
    requires = Bounded (off, 0, 10) :: ensures buf off;
    ret;
    attrs = [];
    body = Make ("Ok", [ Op (Int, Add, Var off, Int (Int, 1L)) ]);
    doc = None;
  }

(* [ends buf off] calls [callee] on the record at [off], which a test puts
   in [0, 10], and passes [adds] where the record ends past [off]. *)
let ends callee : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let q = Ir.var "q" (Rep Int) and x = Ir.var "x" Err in
  let call : Ir.t =
    Match
      ( Call (callee, [ (Pos, Var buf); (Pos, Var off) ]),
        [
          ( "Ok",
            [ q ],
            Call
              ( "adds",
                [ (Pos, Op (Int, Sub, Var q, Var off)); (Pos, Int (Int, 0L)) ]
              ) );
          ("Error", [ x ], Int (Int, -1L));
        ] )
  in
  fn "ends"
    [ (Pos, buf); (Pos, off) ]
    (If
       ( And
           ( Cmp (Int, Signed, Ge, Var off, Int (Int, 0L)),
             Cmp (Int, Signed, Le, Var off, Int (Int, 10L)) ),
         call,
         Int (Int, 0L) ))

let test_ensures () =
  let max = Sys.max_string_length in
  let in_buf buf _ = [ Ir.Ensures (Int (Int, 0L), Length buf) ] in
  wf "the end a callee ensures"
    [ Fn (answers in_buf); adds ~bound:(-10, max) (); ends "answers" ];
  wf "the end of a callee that ensures nothing"
    ~why:"ends: the call of adds passes x/"
    [ Fn (answers (fun _ _ -> [])); adds ~bound:(-10, max) (); ends "answers" ];
  wf "a range narrower than its callee ensures"
    ~why:"ends: the call of adds passes x/"
    [ Fn (answers in_buf); adds ~bound:(0, max) (); ends "answers" ];
  wf "the end a callee of a submodule ensures"
    [
      Sub ("M", [ Fn (answers in_buf) ]);
      adds ~bound:(-10, max) ();
      ends "M.answers";
    ];
  wf "a call of a function of a submodule by its name alone"
    ~why:"ends: calls answers, a function the module does not define"
    [
      Sub ("M", [ Fn (answers in_buf) ]);
      adds ~bound:(-10, max) ();
      ends "answers";
    ];
  wf "an ensures of an answer that is an integer"
    [ Fn (answers ~ret:(Rep Int) in_buf) ];
  wf "an ensures of an answer that is no integer"
    ~why:"answers: ensures the range of an answer that is no integer"
    [ Fn (answers ~ret:Bool in_buf) ];
  let y = Ir.var "y" (Rep Int) in
  wf "an ensures over a variable that is not a parameter"
    ~why:"answers: ensures a range over y/"
    [ Fn (answers (fun _ _ -> [ Ensures (Int (Int, 0L), Var y) ])) ]

(* [left x n] is the [n - x] it requires not to be negative. *)
let left : Ir.item =
  let x = Ir.var "x" (Rep Int) and n = Ir.var "n" (Rep Int) in
  let rest : Ir.t = Op (Int, Sub, Var n, Var x) in
  fn "left" [ (Pos, x); (Pos, n) ] ~requires:[ Nat rest ] rest

(* [takes x n] calls [left] as [call x n] does, [x] and [n] in [0, 1000]. *)
let takes call : Ir.item =
  let x = Ir.var "x" (Rep Int) and n = Ir.var "n" (Rep Int) in
  fn "takes"
    [ (Pos, x); (Pos, n) ]
    ~requires:[ Bounded (x, 0, 1000); Bounded (n, 0, 1000) ]
    (call x n)

(* [within buf off] calls [answers] on the record at [off], in [0, 10], and
   passes [left] its end and [stop off]. *)
let within stop : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let q = Ir.var "q" (Rep Int) and x = Ir.var "x" Err in
  fn "within"
    [ (Pos, buf); (Pos, off) ]
    ~requires:[ Bounded (off, 0, 10) ]
    (Match
       ( Call ("answers", [ (Pos, Var buf); (Pos, Var off) ]),
         [
           ("Ok", [ q ], Call ("left", [ (Pos, Var q); (Pos, stop off) ]));
           ("Error", [ x ], Int (Int, -1L));
         ] ))

(* A sum a function requires not to be negative is one its caller's test,
   the raise of Invalid_argument it passed, or a rounding down shows so. *)
let test_nat () =
  let call x n : Ir.t = Call ("left", [ (Pos, x); (Pos, Var n) ]) in
  let past x n : Ir.t = Cmp (Int, Signed, Gt, Var x, Var n) in
  let why = "takes: the call of left may make" in
  wf "a sum the caller's test shows not negative"
    [ left; takes (fun x n -> If (past x n, Int (Int, -1L), call (Var x) n)) ];
  wf "a sum no test bounds" ~why [ left; takes (fun x n -> call (Var x) n) ];
  wf "a sum past the raise of Invalid_argument that tests it"
    [
      left;
      takes (fun x n ->
          Seq [ If (past x n, Invalid_arg "takes", Seq []); call (Var x) n ]);
    ];
  let w = Ir.var "w" (Rep Int) in
  let round (n : Ir.var) k : Ir.t =
    Op (Int, Mul, Op (Int, Div, Var n, Int (Int, 4L)), Int (Int, k))
  in
  wf "a sum of a value rounded down to a multiple"
    [ left; takes (fun _ n -> Let (w, round n 4L, call (Var w) n)) ];
  let next (off : Ir.var) : Ir.t = Op (Int, Add, Var off, Int (Int, 1L)) in
  let to_next _ off = [ Ir.Ensures (Var off, next off) ] in
  wf "a sum of the end a callee ensures"
    [ Fn (answers to_next); left; within next ];
  wf "a sum past the end a callee ensures"
    ~why:"within: the call of left may make"
    [ Fn (answers to_next); left; within (fun off -> Var off) ];
  let w = Ir.var "w" (Rep Int) in
  wf "a sum of a value scaled past it" ~why
    [ left; takes (fun _ n -> Let (w, round n 5L, call (Var w) n)) ];
  (* An option tested where it is matched, then matched again. *)
  let o = Ir.var "o" (Option (Rep Int)) in
  let twice ~tested : Ir.item =
    let x = Ir.var "x" (Rep Int) and y = Ir.var "y" (Rep Int) in
    let zero : Ir.t = Int (Int, 0L) and one : Ir.t = Int (Int, 1L) in
    let test : Ir.t =
      if tested then
        If (Cmp (Int, Signed, Le, Var x, zero), Invalid_arg "takes", Seq [])
      else Seq []
    in
    fn "takes"
      [ (Pos, o) ]
      (Seq
         [
           Match (Var o, [ ("Some", [ x ], test); ("None", [], Seq []) ]);
           Match (Var o, [ ("Some", [ y ], call one y); ("None", [], zero) ]);
         ])
  in
  wf "a sum of an option tested in an earlier match"
    [ left; twice ~tested:true ];
  wf "a sum of an option no match tests" ~why [ left; twice ~tested:false ]

(* [M.refused buf off room] walks the window of the [room] bytes at [off] of
   [buf], whose extent its requires state. *)
let sub_refused : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let room = Ir.var "room" (Rep Int) and r = Ir.var "r" Window in
  Sub
    ( "M",
      [
        fn "refused"
          [ (Pos, buf); (Pos, off); (Pos, room) ]
          ~requires:[ Spans (r, room) ]
          (Within
             { win = r; of_ = Var buf; at = Var off; known = 0; in_ = Var room });
      ] )

(* [top buf off] guards the [room] bytes from [off] to the end of [buf],
   then the first [k] of them, and passes [M.refused] what [at] and [count]
   make of [off] and [room]: the bytes past the first [k] are [off + k] and
   [room - k]. *)
let top ~k ~at ~count : Ir.item =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let length = Ir.var "length" (Rep Int) and room = Ir.var "room" (Rep Int) in
  let r = Ir.var "r" Window and g = Ir.var "g" Window in
  let int n : Ir.t = Int (Int, Int64.of_int n) in
  fn "top"
    [ (Pos, buf); (Pos, off) ]
    (Let
       ( length,
         Length buf,
         If
           ( Or
               ( Cmp (Int, Signed, Lt, Var off, int 0),
                 Cmp (Int, Signed, Gt, Var off, Var length) ),
             int (-1),
             Let
               ( room,
                 Op (Int, Sub, Var length, Var off),
                 Guard
                   {
                     win = r;
                     of_ = Var buf;
                     at = Var off;
                     len = Var room;
                     fails = Bool false;
                     rest = None;
                     ok =
                       Guard
                         {
                           win = g;
                           of_ = Var r;
                           at = int 0;
                           len = int k;
                           fails = Cmp (Int, Signed, Lt, Var room, int k);
                           rest = None;
                           ok =
                             Call
                               ( "M.refused",
                                 [
                                   (Pos, Var buf);
                                   (Pos, at off);
                                   (Pos, count room);
                                 ] );
                           fail = int (-1);
                         };
                     fail = int (-1);
                   } ) ) ))

(* A call of a function of a submodule meets the window its requires span,
   as a call of the module's own does. *)
let test_submodule () =
  let plus k (x : Ir.var) : Ir.t = Op (Int, Add, Var x, Int (Int, k)) in
  let minus k (x : Ir.var) : Ir.t = Op (Int, Sub, Var x, Int (Int, k)) in
  wf "the bytes past a field, passed to a function of a submodule"
    [ sub_refused; top ~k:14 ~at:(plus 14L) ~count:(minus 14L) ];
  wf "a window past the end of the caller's, passed to a submodule"
    ~why:"top: the call of M.refused passes r/"
    [ sub_refused; top ~k:14 ~at:(plus 14L) ~count:(minus 13L) ];
  wf "the caller's extent at another position, passed to a submodule"
    ~why:"top: the call of M.refused passes r/"
    [ sub_refused; top ~k:14 ~at:(plus 14L) ~count:(fun x -> Var x) ];
  wf "a window before the caller's, passed to a submodule"
    ~why:"top: the call of M.refused passes r/"
    [ sub_refused; top ~k:14 ~at:(minus 1L) ~count:(plus 1L) ]

let suite =
  ( "ir",
    [
      Alcotest.test_case "fresh variables" `Quick test_fresh;
      Alcotest.test_case "pp" `Quick test_pp;
      Alcotest.test_case "wf" `Quick test_wf;
      Alcotest.test_case "wf: a window the caller gives" `Quick test_within;
      Alcotest.test_case "wf: the extent of a window" `Quick test_extent;
      Alcotest.test_case "wf: a position a window holds" `Quick test_reaches;
      Alcotest.test_case "wf: bounded integer parameters" `Quick test_bounds;
      Alcotest.test_case "wf: a frame its caller's test holds" `Quick
        test_guarded;
      Alcotest.test_case "wf: the values a variable takes" `Quick test_values;
      Alcotest.test_case "wf: the range a function ensures" `Quick test_ensures;
      Alcotest.test_case "wf: a sum that is not negative" `Quick test_nat;
      Alcotest.test_case "wf: a call of a function of a submodule" `Quick
        test_submodule;
    ] )
