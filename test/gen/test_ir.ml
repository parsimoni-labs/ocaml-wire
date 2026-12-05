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
      Call ("sized", [ (Lab "buf", Var buf); (Lab "length", Length buf) ]);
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
      Call ("sized", [ (Lab "buf", Var buf); (Lab "length", Int (Int, 4L)) ]));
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

let test_within () =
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
  in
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

let suite =
  ( "ir",
    [
      Alcotest.test_case "fresh variables" `Quick test_fresh;
      Alcotest.test_case "pp" `Quick test_pp;
      Alcotest.test_case "wf" `Quick test_wf;
      Alcotest.test_case "wf: a window the caller gives" `Quick test_within;
    ] )
