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

(* [read] needs a window of two bytes, [sized] the buffer's length; [check]
   guards four bytes at [off] and calls both. [body] is [check]'s guarded
   code, over its window and its buffer. *)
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
    items = [ read; Sub ("S", [ sized ]); check ];
  }

let ok ~win ~buf : Ir.t =
  Seq
    [
      load ~at:2 win;
      Call ("read", [ (Pos, Var win) ]);
      Call ("sized", [ (Lab "buf", Var buf); (Lab "length", Length buf) ]);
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
  refused "a variable bound twice" ~why:"bound twice" (fun ~win ~buf:_ ->
      Let (win, Int (Int, 0L), Int (Int, 0L)))

let suite =
  ( "ir",
    [
      Alcotest.test_case "fresh variables" `Quick test_fresh;
      Alcotest.test_case "pp" `Quick test_pp;
      Alcotest.test_case "wf" `Quick test_wf;
    ] )
