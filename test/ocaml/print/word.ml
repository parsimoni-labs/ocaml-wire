(* A record of 4 bytes written by hand as the code tree Lower writes: a
   big-endian 16-bit tag and a big-endian 16-bit length. *)

module Ir = Wire_gen.Ir

let var = Ir.var
let int n = Ir.Int (Int, Int64.of_int n)
let min_size = 4

let load win at : Ir.t =
  Load { win; at; width = W16; endian = Big; sign = Unsigned; into = Int }

let fn ?(attrs = []) ?doc name params ret body =
  Ir.Fn { name; params; requires = []; ret; attrs; body; doc }

(* [off lor (length - 4) lor (length - 4 - off) < 0]: the one test of a
   frame. *)
let frame_fails ~length ~off : Ir.t =
  let room = Ir.Op (Int, Sub, Var length, int min_size) in
  Cmp
    ( Int,
      Signed,
      Lt,
      Op (Int, Or, Op (Int, Or, Var off, room), Op (Int, Sub, room, Var off)),
      int 0 )

let refused =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let got : Ir.t =
    If
      ( Cmp (Int, Signed, Lt, Var off, int 0),
        int 0,
        Op (Int, Max, Op (Int, Sub, Length buf, Var off), int 0) )
  in
  fn ~attrs:[ Inline_never ] "refused"
    [ (Pos, buf); (Pos, off) ]
    Err
    (Err
       {
         at = Var off;
         field = [];
         error = Eof { expected = int min_size; got };
       })

let view =
  Ir.Record
    {
      name = "t";
      fields = [ ("buf", Window); ("off", Rep Int) ];
      pp = false;
      abstract = true;
      mutable_ = [];
      same = None;
      doc = "The views of the records that passed their check.";
    }

let record =
  Ir.Record
    {
      name = "record";
      fields = [ ("tag", Carrier U16); ("len", Rep Int) ];
      pp = true;
      abstract = false;
      mutable_ = [];
      same = None;
      doc = "The records, decoded.";
    }

let checked name ~doc ok =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let length = var "length" (Rep Int) and w = var "w" Window in
  fn ~attrs:[ Inline ] ~doc name
    [ (Pos, buf); (Lab "off", off) ]
    (Result ((match name with "check" -> Named "t" | _ -> Named "record"), Err))
    (Let
       ( length,
         Length buf,
         Guard
           {
             win = w;
             of_ = Var buf;
             at = Var off;
             len = int min_size;
             fails = frame_fails ~length ~off;
             rest = None;
             ok = Make ("Ok", [ ok ~buf ~off ~w ]);
             fail =
               Make
                 ( "Error",
                   [ Call ("refused", [ (Pos, Var buf); (Pos, Var off) ]) ] );
           } ))

let check =
  checked "check"
    ~doc:"[check buf ~off] is the view of the record at [off], or the error."
    (fun ~buf ~off ~w:_ -> Make ("t", [ Var buf; Var off ]))

let decode =
  checked "decode"
    ~doc:"[decode buf ~off] is the record at [off], or the error."
    (fun ~buf:_ ~off:_ ~w ->
      Make ("record", [ Wrap (U16, load w 0); load w 2 ]))

(* An accessor: one load at a constant offset of the view's window. *)
let accessor name ret at wrap =
  let v = var "v" (Named "t") and w = var "w" Window in
  fn
    ~attrs:[ Inline_always; Zero_alloc; Local v ]
    ~doc:(Fmt.str "[%s v] is the field [%s] of [v]." name name)
    name
    [ (Pos, v) ]
    ret
    (Within
       {
         win = w;
         of_ = Get (Var v, "buf");
         at = Get (Var v, "off");
         known = min_size;
         in_ = wrap (load w at);
       })

let tag = accessor "tag" (Carrier U16) 0 (fun e -> Ir.Wrap (U16, e))
let len = accessor "len" (Rep Int) 2 Fun.id

let set_len =
  let v = var "v" (Named "t") and x = var "x" (Rep Int) in
  let w = var "w" Window in
  fn ~attrs:[ Inline; Local v ]
    ~doc:"[set_len v x] writes [x] as the field [len] of [v]." "set_len"
    [ (Pos, v); (Pos, x) ]
    Unit
    (Within
       {
         win = w;
         of_ = Get (Var v, "buf");
         at = Get (Var v, "off");
         known = min_size;
         in_ =
           Store
             {
               win = w;
               at = 2;
               width = W16;
               endian = Big;
               value = Op (Int, And, Var x, int 0xffff);
             };
       })

(* The fold over records back to back: [f] of each record's fields, from
   [init]. *)
let fold =
  let buf = var "buf" Window and init = var "init" (Poly "a") in
  let f =
    var "f"
      (Fun
         ( [ (Pos, Poly "a"); (Lab "tag", Carrier U16); (Lab "len", Rep Int) ],
           Poly "a" ))
  in
  let acc = var "acc" (Poly "a") and frame = var "frame" Window in
  fn ~attrs:[ Inline; Local buf ]
    ~doc:"[fold buf ~init ~f] folds [f] over the records of [buf]." "fold"
    [ (Pos, buf); (Lab "init", init); (Lab "f", f) ]
    (Poly "a")
    (Mut
       ( acc,
         Var init,
         Seq
           [
             Each
               {
                 vars = [ frame ];
                 over = Chunks (buf, int min_size);
                 body =
                   Set
                     ( acc,
                       Apply
                         ( Var f,
                           [
                             (Pos, Var acc);
                             (Lab "tag", Wrap (U16, load frame 0));
                             (Lab "len", load frame 2);
                           ] ) );
                 collect = false;
               };
             Var acc;
           ] ))

let modl : Ir.modl =
  {
    name = "Word";
    doc = "Word records: a 16-bit tag and a 16-bit length.";
    wide = false;
    items =
      [
        fn ~doc:"[min_size] is the size of a record in bytes." "min_size" []
          (Rep Int) (int min_size);
        record;
        view;
        refused;
        check;
        decode;
        tag;
        len;
        set_len;
        fold;
      ];
  }
