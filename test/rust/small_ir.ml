(* A record of two 16-bit fields as a code tree, as lowering writes one. *)

open Wire_gen.Ir

let int n : t = Int (Int, Int64.of_int n)
let none : t = Make ("None", [])

let load win at : t =
  Load { win; at; width = W16; endian = Big; sign = Unsigned; into = Int }

let u16 win at : t = Wrap (U16, load win at)

(* [ok] where the 4 bytes at [at] of [of_] are there as [win]. *)
let four ?rest ~of_ ~at ~ok ~fail () =
  let win = var "w" Window in
  Guard
    { win; of_; at; len = int 4; fails = Bool false; rest; ok = ok win; fail }

let check =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let ok w : t =
    If
      ( Cmp (Int, Unsigned, Le, load w 0, int 1500),
        Make ("Some", [ Make ("view", [ Var buf; Var off ]) ]),
        Return none )
  in
  {
    name = "check";
    params = [ (Pos, buf); (Pos, off) ];
    requires = [];
    ret = Option (Named "view");
    attrs = [ Inline ];
    body = four ~of_:(Var buf) ~at:(Var off) ~ok ~fail:(Return none) ();
    doc = Some "The view of the record at [off] in [buf]: [a] is at most 1500.";
  }

let accessor name at =
  let v = var "v" (Named "view") and w = var "w" Window in
  {
    name;
    params = [ (Pos, v) ];
    requires = [ Holds (w, 4) ];
    ret = Carrier U16;
    attrs = [ Inline_always; Method ];
    body =
      Within
        {
          win = w;
          of_ = Get (Var v, "buf");
          at = Get (Var v, "off");
          known = 4;
          in_ = u16 w at;
        };
    doc = Some ("The field [" ^ name ^ "].");
  }

let decode =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let eof : t =
    Err
      {
        at = Var off;
        field = [ "a" ];
        error =
          Eof { expected = int 4; got = Op (Int, Sub, Length buf, Var off) };
      }
  in
  {
    name = "decode";
    params = [ (Pos, buf); (Pos, off) ];
    requires = [];
    ret = Result (Named "record", Named "error");
    attrs = [ Inline ];
    body =
      four ~of_:(Var buf) ~at:(Var off)
        ~ok:(fun w -> Make ("Ok", [ Make ("record", [ u16 w 0; u16 w 2 ]) ]))
        ~fail:(Fail eof) ();
    doc = Some "The record at [off] in [buf], or the codec's error.";
  }

let fold =
  let buf = var "buf" Window and records = var "records" (Named "records") in
  let init = var "init" (Poly "a") in
  let f = var "f" (Fun ([ (Pos, Poly "a"); (Pos, Carrier U16) ], Poly "a")) in
  let acc = var "acc" (Poly "a") in
  let step w : t =
    Set (acc, Apply (Var f, [ (Pos, Var acc); (Pos, u16 w 0) ]))
  in
  let skip : t = Seq [] in
  let back =
    let p = var "p" (Rep Int) in
    Mut
      ( p,
        int 0,
        While
          ( Cmp (Int, Signed, Lt, Var p, Length buf),
            four ~of_:(Var buf) ~at:(Var p)
              ~ok:(fun w ->
                Seq [ step w; Set (p, Op (Int, Add, Var p, int 4)) ])
              ~fail:(Return (Var acc)) () ) )
  in
  let stride = var "stride" (Rep Int) and frame = var "frame" Window in
  let slots : t =
    Each
      {
        vars = [ frame ];
        over = Chunks (buf, Var stride);
        collect = false;
        body =
          four ~rest:(var "r" Window) ~of_:(Var frame) ~at:(int 0) ~ok:step
            ~fail:skip ();
      }
  in
  let offs = var "offs" (Array (Rep Int))
  and lens = var "lens" (Array (Rep Int)) in
  let o = var "off" (Rep Int) and l = var "len" (Rep Int) in
  let fr = var "frame" Window in
  let frames : t =
    Each
      {
        vars = [ o; l ];
        over = Pairs (offs, lens);
        collect = false;
        body =
          Guard
            {
              win = fr;
              of_ = Var buf;
              at = Var o;
              len = Var l;
              fails = Bool false;
              rest = None;
              ok = four ~of_:(Var fr) ~at:(int 0) ~ok:step ~fail:skip ();
              fail = skip;
            };
      }
  in
  {
    name = "fold";
    params = [ (Pos, buf); (Pos, records); (Pos, init); (Pos, f) ];
    requires = [];
    ret = Poly "a";
    attrs = [ Inline ];
    body =
      Mut
        ( acc,
          Var init,
          Seq
            [
              Match
                ( Var records,
                  [
                    ("BackToBack", [], back);
                    ("Slots", [ stride ], slots);
                    ("Frames", [ offs; lens ], frames);
                  ] );
              Var acc;
            ] );
    doc = Some "Folds [f] over the field [a] of each record of [buf].";
  }

let small =
  {
    name = "small";
    doc = "A record of two 16-bit fields.";
    wide = false;
    items =
      [
        Record
          {
            name = "record";
            fields = [ ("a", Carrier U16); ("b", Carrier U16) ];
            pp = true;
            abstract = false;
            mutable_ = [];
            same = None;
            doc = "The record's values.";
          };
        Record
          {
            name = "view";
            fields = [ ("buf", Window); ("off", Rep Int) ];
            pp = false;
            abstract = true;
            mutable_ = [];
            same = None;
            doc = "A record that passed its check.";
          };
        Fn check;
        Fn (accessor "a" 0);
        Fn (accessor "b" 2);
        Fn decode;
        Fn fold;
      ];
  }

(* {1 The other nodes}

   A function for each node the small module has not, so rustc checks every
   spelling the printer writes. Each function binds variables of its own. *)

let fn ?(ret = Unit) name params body =
  {
    name;
    params = List.map (fun v -> (Pos, v)) params;
    requires = [];
    ret;
    attrs = [];
    body;
    doc = Some name;
  }

let error = Named "error"
let err ?(field = [ "a" ]) at error : t = Err { at; field; error }

let arith () =
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  let w = var "w" (Rep I64)
  and u = var "u" (Rep U64)
  and h = var "h" (Rep I32) in
  fn "arith" [ x; y; w; u; h ] ~ret:(Rep Int)
    (Let
       ( var "a" (Rep Int),
         Op (Int, Shl, Var x, Var y),
         Seq
           [
             Op (Int, Shr, Var x, Var y);
             Op (Int, Sar, Var x, int 2);
             Op (Int, Min, Var x, Var y);
             Op (I64, Shl, Var w, int 3);
             Op (I64, Shr, Var w, Var y);
             Op (U64, Sar, Var u, int 1);
             Op (I32, Shr, Var h, int 1);
             Conv { from = I32; into = Int; sign = Unsigned; e = Var h };
             Conv { from = Int; into = U64; sign = Unsigned; e = Var x };
             Conv { from = U64; into = Int; sign = Signed; e = Var u };
             If
               ( And
                   ( Cmp (Int, Unsigned, Lt, Var x, Var y),
                     Or
                       ( Not (Bool false),
                         Cmp (U64, Unsigned, Ge, Var u, Int (U64, 3L)) ) ),
                 Var x,
                 Op (Int, Xor, Var x, int (-1)) );
           ] ))

let checked () =
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  let c o d : t = Checked (Int, o, Var x, Var y, d) in
  fn "checked" [ x; y ] ~ret:(Option (Rep Int))
    (Make
       ( "Some",
         [
           Op
             ( Int,
               Add,
               c Add (Return none),
               Op
                 ( Int,
                   Add,
                   c Div (int 0),
                   c Sub (Return (Make ("Some", [ int 0 ]))) ) );
         ] ))

let carriers () =
  let f = var "f" (Carrier F64) and g = var "g" (Carrier F32) in
  let x = var "x" (Rep Int) in
  fn "carriers" [ f; g ] ~ret:(Carrier F64)
    (Let
       ( x,
         Op
           ( Int,
             Add,
             Unwrap (F64, Var f),
             Conv
               {
                 from = I32;
                 into = Int;
                 sign = Signed;
                 e = Unwrap (F32, Var g);
               } ),
         Seq [ Wrap (F32, Var x); Wrap (U8, Var x); Wrap (F64, Var x) ] ))

let arrays () =
  let offs = var "offs" (Array (Rep Int)) and x = var "x" (Rep Int) in
  fn "arrays" [ offs; x ] ~ret:(Rep Int)
    (Op (Int, Add, Length offs, Index (offs, Var x)))

(* Bytes written in place, split with [_mut]. *)
let store_head () =
  let buf = var "buf" Window and w = var "w" Window and x = var "x" (Rep Int) in
  let st width at value =
    Store { win = w; at; width; endian = Little; value }
  in
  fn "store_head" [ buf; x ] ~ret:(Option Unit)
    (Guard
       {
         win = w;
         of_ = Var buf;
         at = int 0;
         len = int 8;
         fails = Bool false;
         rest = Some (var "r" Window);
         ok =
           Seq
             [
               st W8 0 (Var x);
               st W16 1 (Var x);
               st W32 3 (Var x);
               Make ("Some", [ Tuple [] ]);
             ];
         fail = Return none;
       })

(* Bytes written through [put], where a check outside proved them. *)
let set_a () =
  let buf = var "buf" Window and w = var "w" Window in
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  fn "set_a" [ buf; x; y ]
    (Within
       {
         win = w;
         of_ = Var buf;
         at = Var x;
         known = 4;
         in_ =
           Store { win = w; at = 2; width = W16; endian = Big; value = Var y };
       })

(* Sizes computed: at the start of the window, and at an offset. *)
let sized () =
  let buf = var "buf" Window and a = var "a" Window and r = var "r" Window in
  let b = var "b" Window in
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  fn "sized" [ buf; x; y ] ~ret:(Rep Int)
    (Guard
       {
         win = a;
         of_ = Var buf;
         at = int 0;
         len = Var x;
         fails = Bool false;
         rest = Some r;
         ok =
           Guard
             {
               win = b;
               of_ = Var r;
               at = Var y;
               len = Var x;
               fails = Bool false;
               rest = None;
               ok = Op (Int, Add, Length a, Length b);
               fail = int 0;
             };
         fail = int (-1);
       })

let control () =
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  let a = var "a" (Rep Int) and b = var "b" (Rep Int) in
  fn "control" [ x ] ~ret:(Rep Int)
    (Mut
       ( y,
         int 0,
         Seq
           [
             While
               ( Cmp (Int, Signed, Lt, Var y, Var x),
                 Set (y, Op (Int, Add, Var y, int 1)) );
             Let_tuple
               ( [ a; b ],
                 Tuple [ Var y; Var x ],
                 Switch (Var a, [ (0, Var b); (1, int 2) ], Var y) );
           ] ))

let join () =
  let x = var "x" (Rep Int) and y = var "y" (Rep Int) in
  fn "join" [ x ] ~ret:(Rep Int)
    (Join
       {
         name = "j";
         params = [ y ];
         body = Op (Int, Mul, Var y, int 2);
         in_ =
           If
             ( Cmp (Int, Signed, Eq, Var x, int 0),
               Jump ("j", [ int 1 ]),
               Jump ("j", [ Var x ]) );
       })

let collect () =
  let buf = var "buf" Window and frame = var "frame" Window in
  let i = var "i" (Rep Int) in
  fn "collect" [ buf ] ~ret:(List (Rep Int))
    (Each
       {
         vars = [ i; frame ];
         over = Chunks (buf, int 2);
         body = Op (Int, Add, Var i, load frame 0);
         collect = true;
       })

let step () =
  let next = var "next" (Ref (Rep Int)) in
  fn "step" [ next ] (Set (next, Op (Int, Add, Var next, int 1)))

let apply () =
  let f = var "f" (Fun ([ (Pos, Rep Int) ], Unit)) and x = var "x" (Rep Int) in
  fn "apply" [ f; x ] (Apply (Var f, [ (Pos, Var x) ]))

(* A mutable local passed by [&mut], a closure, a runtime function. *)
let caller () =
  let x = var "x" (Rep Int)
  and y = var "y" (Rep Int)
  and a = var "a" (Rep Int) in
  fn "caller" [ x ] ~ret:(Rep Int)
    (Mut
       ( y,
         Var x,
         Seq
           [
             Call ("step", [ (Pos, Var y) ]);
             Call
               ("apply", [ (Pos, Lambda ([ (Pos, a) ], Seq [])); (Pos, Var y) ]);
             Rt ("Errors.pos", [ (Pos, Var y) ]);
             Var y;
           ] ))

let errors () =
  let x = var "x" (Rep Int) in
  let e = err (Var x) in
  fn "errors" [ x ] ~ret:error
    (Switch
       ( Var x,
         [
           (0, e (Eof { expected = int 4; got = Var x }));
           (1, e (Enum (Var x, [ 1; 2 ])));
           (2, e (Tag (Var x)));
           (3, e (Range (Var x)));
           (4, e (Constraint (Field, Some (Var x))));
           ( 5,
             err ~field:[] (Var x)
               (Static (Invalid_enum { value = 3; valid = [ 1 ] })) );
           (6, e (Static (Value_out_of_range { value = 9L })));
         ],
         e (Static Non_zero_padding) ))

(* A failure caught where it is the end of input, given back otherwise. *)
let catch () =
  let buf = var "buf" Window and w = var "w" Window and e = var "e" error in
  let x = var "x" (Rep Int) in
  let body : t =
    Guard
      {
        win = w;
        of_ = Var buf;
        at = int 0;
        len = int 2;
        fails = Bool false;
        rest = None;
        ok = load w 0;
        fail = Fail (err (Var x) (Eof { expected = int 2; got = Length buf }));
      }
  in
  fn "catch" [ buf; x ]
    ~ret:(Result (Rep Int, error))
    (Make ("Ok", [ Catch { body; err = e; eof = true; handler = int 0 } ]))

(* The fold's [invalid], matched through [as_mut] in a loop over slots. *)
let skip () =
  let buf = var "buf" Window and records = var "records" (Named "records") in
  let a = Poly "a" in
  let invalid = var "invalid" (Option (Fun ([ (Pos, a) ], a))) in
  let g = var "g" (Fun ([ (Pos, a) ], a)) and acc = var "acc" a in
  let stride = var "stride" (Rep Int) and frame = var "frame" Window in
  let i = var "i" (Rep Int) in
  let each : t =
    Each
      {
        vars = [ i; frame ];
        over = Chunks (buf, Var stride);
        collect = false;
        body =
          Match
            ( Var invalid,
              [
                ("Some", [ g ], Set (acc, Apply (Var g, [ (Pos, Var acc) ])));
                ("None", [], Fail (err (Var i) (Tag (Var i))));
              ] );
      }
  in
  let frames = [ var "offs" (Array (Rep Int)); var "lens" (Array (Rep Int)) ] in
  {
    (fn "skip"
       [ buf; records; acc; invalid ]
       ~ret:(Result (a, error))
       (Seq
          [
            Match
              ( Var records,
                [
                  ( "Slots",
                    [ stride ],
                    If
                      ( Cmp (Int, Signed, Le, Var stride, int 0),
                        Invalid_arg "fold: a stride of 0",
                        each ) );
                  ("BackToBack", [], Seq []);
                  ("Frames", frames, Seq []);
                ] );
            Make ("Ok", [ Var acc ]);
          ]))
    with
    doc = None;
  }

let nodes =
  {
    name = "nodes";
    doc = "";
    wide = false;
    items =
      [
        Type { name = "size"; def = Rep Int; abstract = true; doc = "A size." };
        Record
          {
            name = "values";
            fields =
              [ ("xs", List (Carrier F32)); ("raw", Slice); ("type", Bool) ];
            pp = true;
            abstract = false;
            mutable_ = [];
            same = None;
            doc = "Values.";
          };
        Fn (arith ());
        Fn (checked ());
        Fn (carriers ());
        Fn (arrays ());
        Fn (store_head ());
        Fn (set_a ());
        Fn (sized ());
        Fn (control ());
        Fn (join ());
        Fn (collect ());
        Rec [ step (); apply () ];
        Fn (caller ());
        Fn (errors ());
        Fn (catch ());
        Sub ("inner", [ Fn (skip ()) ]);
      ];
  }
