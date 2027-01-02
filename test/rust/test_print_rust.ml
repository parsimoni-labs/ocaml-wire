(* The Rust the printer writes of code trees built by hand: each node, and
   the Rust idioms it writes them in. *)

open Wire_gen.Ir

let print items = Wire_rust.print { name = "t"; doc = ""; wide = false; items }

let index_from s i sub =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then Alcotest.failf "no %S in the output" sub
    else if String.sub s i n = sub then i
    else go (i + 1)
  in
  go i

let after s i = String.sub s i (String.length s - i)

(* The items of a module, after its prelude: the shifts, then [Records]
   where the module names it. *)
let items_text src =
  let i = index_from src 0 "\nfn lsr(" in
  let rest = after src (index_from src i "\n}\n" + 3) in
  let rest =
    if String.starts_with ~prefix:"\n/// Where the records" rest then
      after rest (index_from rest 0 "\n}\n" + 3)
    else rest
  in
  String.trim rest

let fn ?(name = "f") ?(params = []) ?(ret = Unit) ?(attrs = []) ?doc body =
  { name; params; requires = []; ret; attrs; body; doc }

let pos vs = List.map (fun v -> (Pos, v)) vs

(* The statements of a function of [params] answering [ret] whose body is
   [e], each line without the body's indentation. *)
let body ?(params = []) ?(ret = Unit) e =
  let s = items_text (print [ Fn (fn ~params:(pos params) ~ret e) ]) in
  match String.split_on_char '\n' s with
  | _ :: lines ->
      List.filteri (fun i _ -> i < List.length lines - 1) lines
      |> List.map (fun l ->
          if String.starts_with ~prefix:"    " l then after l 4 else l)
      |> String.concat "\n"
  | [] -> Alcotest.fail "no function"

let check = Alcotest.(check string)

let refused msg f =
  Alcotest.check_raises msg
    (Invalid_argument ("Print_rust.rs: " ^ msg))
    (fun () -> ignore (f ()))

let int n : t = Int (Int, Int64.of_int n)
let none : t = Make ("None", [])
let int_ = Rep Int
let x = var "x" int_
let y = var "y" int_

let load ?(width = W16) ?(sign = Unsigned) ?(into : rep = Int) win at : t =
  Load { win; at; width; endian = Big; sign; into }

let guard ?rest ?(at = int 0) ~of_ ~len ~ok ~fail win : t =
  Guard { win; of_; at; len; fails = Bool false; rest; ok; fail }

(* {1 Values and arithmetic} *)

let test_scalars () =
  check "var" "x" (body ~params:[ x ] ~ret:int_ (Var x));
  check "int" "(-3i64)" (body ~ret:int_ (int (-3)));
  check "u64" "18446744073709551615u64" (body ~ret:(Rep U64) (Int (U64, -1L)));
  check "i32" "7i32" (body ~ret:(Rep I32) (Int (I32, 7L)));
  check "bool" "true" (body ~ret:Bool (Bool true));
  check "not and or" "(!(x && (y || false)))"
    (body ~params:[ x; y ] ~ret:Bool
       (Not (And (Var x, Or (Var y, Bool false)))))

let op o a b = body ~params:[ x; y ] ~ret:int_ (Op (Int, o, a, b))

let test_op () =
  check "add" "(x + 1i64)" (op Add (Var x) (int 1));
  check "rem" "(x % y)" (op Rem (Var x) (Var y));
  check "xor" "(x ^ y)" (op Xor (Var x) (Var y));
  check "min" "x.min(y)" (op Min (Var x) (Var y));
  (* OCaml's shifts on the 63-bit int. *)
  check "lsl" "lsl(x, y)" (op Shl (Var x) (Var y));
  check "lsr" "lsr(x, 3i64)" (op Shr (Var x) (int 3));
  check "asr" "(x >> 3)" (op Sar (Var x) (int 3));
  let w o a b = body ~params:[ x; y ] ~ret:(Rep I64) (Op (I64, o, a, b)) in
  check "shl i64" "(x << 3)" (w Shl (Var x) (int 3));
  check "shl i64 by a value" "x.wrapping_shl(y as u32)" (w Shl (Var x) (Var y));
  check "lsr i64" "(((x as u64) >> 3) as i64)" (w Shr (Var x) (int 3));
  check "shl past the width" "x.wrapping_shl(64i64 as u32)"
    (w Shl (Var x) (int 64))

(* A divisor no range proves positive answers 0 where it is zero; an offset
   and a length that overflow reject. *)
let test_checked () =
  let c o d =
    body ~params:[ x; y ] ~ret:(Option int_) (Checked (Int, o, Var x, Var y, d))
  in
  check "div" "x.checked_div(y).unwrap_or(0i64)" (c Div (int 0));
  check "add rejects" "x.checked_add(y)?" (c Add (Return none));
  check "fail rejects" "x.checked_mul(y)?"
    (c Mul (Fail (Err { at = int 0; field = []; error = Static Zero_divisor })));
  check "otherwise"
    "match x.checked_sub(y) { Some(x_1) => x_1, None => { return Some(0i64) } }"
    (c Sub (Return (Make ("Some", [ int 0 ]))));
  check "and cannot leave" "(x & y)" (c And (int 0));
  refused "Checked <<: Rust's checked shifts test the count, not the value"
    (fun () -> c Shl (int 0))

let test_cmp () =
  let c rep sign k =
    body ~params:[ x; y ] ~ret:Bool (Cmp (rep, sign, k, Var x, Var y))
  in
  check "signed" "(x < y)" (c Int Signed Lt);
  check "unsigned" "((x as u64) >= (y as u64))" (c Int Unsigned Ge);
  check "u32" "((x as u32) != (y as u32))" (c I32 Unsigned Ne);
  check "u64" "(x == y)" (c U64 Unsigned Eq);
  (* A value outside a constant range is one unsigned comparison. *)
  let outside lo hi =
    body ~params:[ x ] ~ret:Bool
      (Or
         ( Cmp (Int, Signed, Lt, Var x, int lo),
           Cmp (Int, Signed, Gt, Var x, int hi) ))
  in
  check "outside a range" "((x.wrapping_sub(69i64) as u64) > 10u64)"
    (outside 69 79);
  check "outside an empty range" "((x < 79i64) || (x > 69i64))" (outside 79 69)

let test_conv () =
  let c from into sign =
    body ~params:[ x ] (Conv { from; into; sign; e = Var x })
  in
  check "same" "x" (c Int Int Signed);
  check "i32 unsigned" "((x as u32) as i64)" (c I32 Int Unsigned);
  check "i32 signed" "(x as i64)" (c I32 I64 Signed);
  check "to int keeps 63 bits" "(((x as i64) << 1) >> 1)" (c I64 Int Signed);
  check "int unsigned" "(((x as u64) & 0x7fff_ffff_ffff_ffff) as u64)"
    (c Int U64 Unsigned);
  check "narrow" "(x as i32)" (c Int I32 Signed)

(* A float is read from its bits. *)
let test_carriers () =
  let w c = body ~params:[ x ] (Wrap (c, Var x)) in
  check "u16" "(x as u16)" (w U16);
  check "f32" "f32::from_bits(x as u32)" (w F32);
  check "f64" "f64::from_bits(x as u64)" (w F64);
  let f = var "f" (Carrier F64) and u = var "u" (Carrier U8) in
  check "unwrap float" "(f.to_bits() as i64)"
    (body ~params:[ f ] (Unwrap (F64, Var f)));
  check "unwrap int" "(u as i64)" (body ~params:[ u ] (Unwrap (U8, Var u)))

(* A signed field is loaded as its signed type, and [as i64] extends its
   sign; a field read in its carrier is that load, not widened and narrowed
   back. *)
let test_signed () =
  let buf = var "buf" Window in
  let signed c width =
    body ~params:[ buf ] ~ret:(Carrier c)
      (Wrap (c, load ~width ~sign:Signed buf 0))
  in
  let widened width = body ~params:[ buf ] (load ~width ~sign:Signed buf 0) in
  check "s8" "(buf[0] as i8)" (signed S8 W8);
  check "s16" "i16::from_be_bytes([buf[0], buf[1]])" (signed S16 W16);
  check "s32" "i32::from_be_bytes([buf[0], buf[1], buf[2], buf[3]])"
    (signed S32 W32);
  check "s8 widened" "((buf[0] as i8) as i64)" (widened W8);
  check "s16 widened" "(i16::from_be_bytes([buf[0], buf[1]]) as i64)"
    (widened W16);
  check "s32 widened"
    "(i32::from_be_bytes([buf[0], buf[1], buf[2], buf[3]]) as i64)"
    (widened W32);
  check "u16 in a wider carrier"
    "((u16::from_be_bytes([buf[0], buf[1]]) as i64) as u32)"
    (body ~params:[ buf ] ~ret:(Carrier U32) (Wrap (U32, load buf 0)));
  let s = var "s" (Carrier S16) in
  check "unwrap signed" "(s as i64)"
    (body ~params:[ s ] ~ret:int_ (Unwrap (S16, Var s)))

let test_arrays () =
  let buf = var "buf" Window and offs = var "offs" (Array int_) in
  check "length" "(buf.len() as i64)" (body ~params:[ buf ] (Length buf));
  check "index" "(offs[x as usize] as i64)"
    (body ~params:[ offs; x ] (Index (offs, Var x)))

(* {1 Windows} *)

(* The prefix and the rest of a frame, and the load of an array's bytes at a
   constant offset. *)
let test_guard () =
  let frame = var "frame" Window
  and a = var "a1" Window
  and r = var "r2" Window in
  let ok : t = Make ("Some", [ load ~width:W8 a 13 ]) in
  check "split_first_chunk"
    "let Some((a1, r2)) = frame.split_first_chunk::<14>() else { return None };\n\
     Some((a1[13] as i64))"
    (body ~params:[ frame ] ~ret:(Option int_)
       (guard ~rest:r ~of_:(Var frame) ~len:(int 14) ~ok ~fail:(Return none) a));
  check "first_chunk, with a value where it fails"
    "match frame.first_chunk::<2>() {\n\
    \    Some(a1) => { (u16::from_be_bytes([a1[0], a1[1]]) as i64) },\n\
    \    _ => { 0i64 },\n\
     }"
    (body ~params:[ frame ] ~ret:int_
       (guard ~of_:(Var frame) ~len:(int 2) ~ok:(load a 0) ~fail:(int 0) a));
  check "at an offset"
    "let Some(a1) = get::<4>(frame, x) else { return None };\n\
     Some((i32::from_le_bytes([a1[0], a1[1], a1[2], a1[3]]) as i64))"
    (body ~params:[ frame; x ] ~ret:(Option int_)
       (guard ~at:(Var x) ~of_:(Var frame) ~len:(int 4)
          ~ok:
            (Make
               ( "Some",
                 [
                   Load
                     {
                       win = a;
                       at = 0;
                       width = W32;
                       endian = Little;
                       sign = Signed;
                       into = Int;
                     };
                 ] ))
          ~fail:(Return none) a));
  (* A size is compared as [u64] with the slice's length. *)
  check "a size"
    "let n: i64 = x;\n\
     if (n as u64) > (frame.len() as u64) { return None }\n\
     let (a1, r2) = frame.split_at(n as usize);\n\
     Some((r2.len() as i64))"
    (body ~params:[ frame; x ] ~ret:(Option int_)
       (guard ~rest:r ~of_:(Var frame) ~len:(Var x)
          ~ok:(Make ("Some", [ Length r ]))
          ~fail:(Return none) a));
  check "a size at an offset"
    "let n: i64 = y;\n\
     let Some((a1, _)) = (match usize::try_from(x) { Ok(k) => frame.get(k..), \
     Err(_) => None }).and_then(|s| match usize::try_from(n) { Ok(u) => \
     s.split_at_checked(u), Err(_) => None }) else { return None };\n\
     Some((a1.len() as i64))"
    (body ~params:[ frame; x; y ] ~ret:(Option int_)
       (guard ~at:(Var x) ~of_:(Var frame) ~len:(Var y)
          ~ok:(Make ("Some", [ Length a ]))
          ~fail:(Return none) a))

(* A window written is split with [_mut], its buffer [&mut]. *)
let test_store () =
  let buf = var "buf" Window and a = var "a" Window in
  let src =
    items_text
      (print
         [
           Fn
             (fn
                ~params:(pos [ buf; x ])
                (guard ~of_:(Var buf) ~len:(int 4)
                   ~ok:
                     (Seq
                        [
                          Store
                            {
                              win = a;
                              at = 0;
                              width = W8;
                              endian = Big;
                              value = Var x;
                            };
                          Store
                            {
                              win = a;
                              at = 1;
                              width = W16;
                              endian = Little;
                              value = Var x;
                            };
                        ])
                   ~fail:(Invalid_arg "short") a));
         ])
  in
  check "store"
    "pub(crate) fn f(buf: &mut [u8], x: i64) {\n\
    \    let Some(a) = buf.first_chunk_mut::<4>() else { panic!(\"{}\", \
     \"short\") };\n\
    \    a[0] = x as u8;\n\
    \    a[1..3].copy_from_slice(&(x as u16).to_le_bytes())\n\
     }"
    src

(* Bytes a check proved are [rd]'s; a window written is [put]'s buffer and
   offset. *)
let test_within () =
  let buf = var "buf" Window and w = var "w" Window in
  check "read"
    "let w: [u8; 6] = rd::<6>(buf, x);\n\
     (u32::from_be_bytes([w[2], w[3], w[4], w[5]]) as i64)"
    (body ~params:[ buf; x ] ~ret:int_
       (Within
          {
            win = w;
            of_ = Var buf;
            at = Var x;
            known = 6;
            in_ = load ~width:W32 w 2;
          }));
  check "write"
    "let w_at: i64 = x;\nput(buf, w_at + 4, &(y as u16).to_be_bytes())"
    (body ~params:[ buf; x; y ]
       (Within
          {
            win = w;
            of_ = Var buf;
            at = Var x;
            known = 6;
            in_ =
              Store
                { win = w; at = 4; width = W16; endian = Big; value = Var y };
          }))

(* {1 Bindings and control} *)

(* A mutable local is [let mut], an [i64] where it is an int. *)
let test_bindings () =
  check "let mut" "let mut x: i64 = 0i64;\nx = (x + 1i64);\nx"
    (body ~ret:int_
       (Mut (x, int 0, Seq [ Set (x, Op (Int, Add, Var x, int 1)); Var x ])));
  check "let" "let x: i64 = 1i64;\nlet y: i64 = x;\ny"
    (body ~ret:int_ (Let (x, int 1, Let (y, Var x, Var y))));
  check "two of a name" "let x: i64 = 1i64;\nlet x_1: i64 = x;\nx_1"
    (let x' = var "x" int_ in
     body ~ret:int_ (Let (x, int 1, Let (x', Var x, Var x'))));
  (* The walk answers its outputs and the size as a tuple. *)
  let t = var "t" (Tuple [ int_; int_ ]) and size = var "size" int_ in
  check "tuple" "let (x, size) = t;\n(size, x)"
    (body ~params:[ t ]
       (Let_tuple ([ x; size ], Var t, Tuple [ Var size; Var x ])));
  check "seq" "x = 1i64;\nx"
    (body ~params:[ x ] ~ret:int_ (Seq [ Set (x, int 1); Var x ]))

let test_control () =
  check "if" "if (x < y) { x } else { y }"
    (body ~params:[ x; y ] ~ret:int_
       (If (Cmp (Int, Signed, Lt, Var x, Var y), Var x, Var y)));
  check "switch"
    "match x {\n    0 => { 1i64 },\n    8 => { 2i64 },\n    _ => { 3i64 },\n}"
    (body ~params:[ x ] ~ret:int_
       (Switch (Var x, [ (0, int 1); (8, int 2) ], int 3)));
  check "while" "while (x < 4i64) {\n    x = (x + 1i64);\n}"
    (body ~params:[ x ]
       (While
          ( Cmp (Int, Signed, Lt, Var x, int 4),
            Set (x, Op (Int, Add, Var x, int 1)) )));
  check "return" "return x" (body ~params:[ x ] ~ret:int_ (Return (Var x)));
  check "invalid_arg" "panic!(\"{}\", \"fold: a stride of 0\")"
    (body (Invalid_arg "fold: a stride of 0"))

(* [invalid] is matched through [as_mut], and the positions of [Records] are
   [usize]s made the walk's ints. *)
let test_match () =
  let records = var "records" (Named "records")
  and stride = var "stride" int_ in
  let offs = var "offs" (Array int_) and lens = var "lens" (Array int_) in
  check "records"
    "match records {\n\
    \    Records::BackToBack => { 0i64 },\n\
    \    Records::Slots(stride_u) => {\n\
    \        let stride: i64 = stride_u as i64;\n\
    \        stride\n\
    \    },\n\
    \    Records::Frames(offs, lens) => { (offs.len() as i64) },\n\
     }"
    (body ~params:[ records ] ~ret:int_
       (Match
          ( Var records,
            [
              ("BackToBack", [], int 0);
              ("Slots", [ stride ], Var stride);
              ("Frames", [ offs; lens ], Length offs);
            ] )));
  let a = Poly "a" in
  let invalid = var "invalid" (Option (Fun ([ (Pos, a) ], a))) in
  let g = var "g" (Fun ([ (Pos, a) ], a)) and acc = var "acc" a in
  check "invalid"
    "match invalid.as_mut() {\n\
    \    Some(g) => { g(acc) },\n\
    \    None => { acc },\n\
     }"
    (body ~params:[ invalid; acc ] ~ret:a
       (Match
          ( Var invalid,
            [
              ("Some", [ g ], Apply (Var g, [ (Pos, Var acc) ]));
              ("None", [], Var acc);
            ] )))

(* Slots are [chunks_exact] of the stride, frames the [zip] of their offsets
   and lengths. *)
let test_each () =
  let buf = var "buf" Window
  and frame = var "frame" Window
  and i = var "i" int_ in
  check "slots"
    "for (i_u, frame) in buf.chunks_exact((x as usize)).enumerate() {\n\
    \    let i: i64 = i_u as i64;\n\
    \    let _ = i;\n\
     }"
    (body ~params:[ buf; x ]
       (Each
          {
            vars = [ i; frame ];
            over = Chunks (buf, Var x);
            body = Var i;
            collect = false;
          }));
  let offs = var "offs" (Array int_) and lens = var "lens" (Array int_) in
  check "frames"
    "for (&x_u, &y_u) in offs.iter().zip(lens.iter()) {\n\
    \    let x: i64 = x_u as i64;\n\
    \    let y: i64 = y_u as i64;\n\
    \    let _ = (x + y);\n\
     }"
    (body ~params:[ offs; lens ]
       (Each
          {
            vars = [ x; y ];
            over = Pairs (offs, lens);
            body = Op (Int, Add, Var x, Var y);
            collect = false;
          }));
  check "collect"
    "{\n\
    \    let mut out = Vec::new();\n\
    \    for frame in buf.chunks_exact(4) {\n\
    \        out.push((frame[0] as i64));\n\
    \    }\n\
    \    out\n\
     }"
    (body ~params:[ buf ] ~ret:(List int_)
       (Each
          {
            vars = [ frame ];
            over = Chunks (buf, int 4);
            body = load ~width:W8 frame 0;
            collect = true;
          }));
  refused "Each over pairs binds an offset and a length" (fun () ->
      body ~params:[ offs; lens ]
        (Each
           {
             vars = [ x ];
             over = Pairs (offs, lens);
             body = Var x;
             collect = false;
           }))

let test_join () =
  check "join" "let mut j = |y: i64| { (y + 1i64) };\nj(x)"
    (body ~params:[ x ] ~ret:int_
       (Join
          {
            name = "j";
            params = [ y ];
            body = Op (Int, Add, Var y, int 1);
            in_ = Jump ("j", [ Var x ]);
          }));
  refused "the join go jumps to itself: a Rust closure cannot call itself"
    (fun () ->
      body ~params:[ x ]
        (Join
           {
             name = "go";
             params = [ y ];
             body = Jump ("go", [ Var y ]);
             in_ = Jump ("go", [ Var x ]);
           }));
  (* A join the code after it reaches only from an exit is that code bound
     to its parameters, each other exit returning. *)
  check "join at the tail"
    "let y: i64 = { if (x < 0i64) { return None } else { x } };\nSome(y)"
    (body ~params:[ x ] ~ret:(Option int_)
       (Join
          {
            name = "j";
            params = [ y ];
            body = Make ("Some", [ Var y ]);
            in_ =
              If
                ( Cmp (Int, Signed, Lt, Var x, int 0),
                  Make ("None", []),
                  Jump ("j", [ Var x ]) );
          }));
  let z = var "z" (Option int_) in
  refused "Fail inside the join j" (fun () ->
      body ~params:[ x ] ~ret:(Option int_)
        (Join
           {
             name = "j";
             params = [ y ];
             body =
               Fail
                 (Err { at = int 0; field = []; error = Static Zero_divisor });
             in_ = Let (z, Jump ("j", [ Var x ]), Var z);
           }))

let test_lambda () =
  let a = var "a" int_ in
  check "lambda"
    "let mut x: i64 = 0i64;\n\
     let y: i64 = 1i64;\n\
     g(&mut |a: i64| { x = (-1i64) }, y)"
    (let g =
       fn ~name:"g"
         ~params:(pos [ var "f" (Fun ([ (Pos, int_) ], Unit)); var "n" int_ ])
         (Seq [])
     in
     let f =
       fn ~params:[]
         (Mut
            ( x,
              int 0,
              Let
                ( y,
                  int 1,
                  Call
                    ( "g",
                      [
                        (Pos, Lambda ([ (Pos, a) ], Set (x, int (-1))));
                        (Pos, Var y);
                      ] ) ) ))
     in
     let s = items_text (print [ Fn g; Fn f ]) in
     let i = index_from s 0 "pub(crate) fn f()" in
     let lines = String.split_on_char '\n' (after s i) in
     List.filteri (fun i _ -> i > 0 && i < List.length lines - 1) lines
     |> List.map (fun l -> after l 4)
     |> String.concat "\n")

(* A function's [Ref] parameter takes a mutable local as [&mut], and a
   method is called on its receiver. *)
let test_call () =
  let next = var "next" (Ref int_) in
  let step = fn ~name:"step" ~params:(pos [ next ]) (Set (next, int 0)) in
  let v = var "v" (Named "view") in
  let get =
    fn ~name:"get" ~params:(pos [ v ]) ~ret:int_ ~attrs:[ Method ]
      (Get (Var v, "off"))
  in
  let caller =
    fn ~name:"caller" ~params:(pos [ v ]) ~ret:int_
      (Mut
         ( x,
           int 1,
           Seq
             [ Call ("step", [ (Pos, Var x) ]); Call ("get", [ (Pos, Var v) ]) ]
         ))
  in
  let s =
    items_text
      (print
         [
           Record
             {
               name = "view";
               fields = [ ("off", int_) ];
               pp = false;
               abstract = false;
               mutable_ = [];
               same = None;
               doc = "";
             };
           Fn step;
           Fn get;
           Fn caller;
         ])
  in
  check "call"
    "#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]\n\
     pub struct View {\n\
    \    pub off: i64,\n\
     }\n\n\
     pub(crate) fn step(next: &mut i64) {\n\
    \    *next = 0i64\n\
     }\n\n\
     impl View {\n\
    \    pub(crate) fn get(&self) -> i64 {\n\
    \        (*self).off\n\
    \    }\n\
     }\n\n\
     pub(crate) fn caller(v: View) -> i64 {\n\
    \    let mut x: i64 = 1i64;\n\
    \    step(&mut x);\n\
    \    v.get()\n\
     }"
    s;
  check "runtime" "sat(x)"
    (body ~params:[ x ] (Rt ("Errors.sat", [ (Pos, Var x) ])));
  refused
    "the runtime function Errors.check_unsigned, which the Rust prelude has not"
    (fun () -> body (Rt ("Errors.check_unsigned", [])));
  refused "the extern map Schemas.map: Rust cannot call OCaml" (fun () ->
      body (Apply (Extern "Schemas.map", [])))

let test_make () =
  check "some" "Some(x)"
    (body ~params:[ x ] ~ret:(Option int_) (Make ("Some", [ Var x ])));
  check "none" "None" (body ~ret:(Option int_) none);
  check "ok" "Ok(x)" (body ~params:[ x ] (Make ("Ok", [ Var x ])));
  let s =
    items_text
      (print
         [
           Record
             {
               name = "pair";
               fields = [ ("a", int_); ("type", Bool) ];
               pp = true;
               abstract = false;
               mutable_ = [];
               same = None;
               doc = "";
             };
           Fn
             (fn ~params:(pos [ x ]) ~ret:(Named "pair")
                (Make ("pair", [ Var x; Bool true ])));
         ])
  in
  check "record"
    "pub(crate) fn f(x: i64) -> Pair {\n    Pair { a: x, type_: true }\n}"
    (after s (index_from s 0 "pub(crate) fn f"));
  let v = var "v" (Named "pair") in
  check "get" "v.type_" (body ~params:[ v ] ~ret:Bool (Get (Var v, "type")))

(* {1 Errors}

   The module's [Error], [fail] at the field's path of [Path::push], and why
   as a [Kind]. *)

let err ?(field = [ "ipv4"; "ihl" ]) error : t =
  Err { at = Var x; field; error }

let test_err () =
  let e error = body ~params:[ x ] ~ret:(Named "error") (err error) in
  check "eof"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), Kind::UnexpectedEof { \
     expected: pos(20i64), got: pos(x) })"
    (e (Eof { expected = int 20; got = Var x }));
  check "enum"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), Kind::InvalidEnum { \
     value: x, valid: &[1i64, (-2i64)] })"
    (e (Enum (Var x, [ 1; -2 ])));
  check "tag"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), Kind::InvalidTag(x))"
    (e (Tag (Var x)));
  check "range"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), Kind::ValueOutOfRange { \
     value: x })"
    (e (Range (Var x)));
  check "trailing"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), \
     Kind::TrailingBytes(pos(x)))"
    (e (Trailing (Var x)));
  check "constraint"
    "fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), Kind::ConstraintFailed { \
     which: Predicate::PerByte, value: Some(x) })"
    (e (Constraint (Per_byte, Some (Var x))));
  check "static"
    "fail(x, Path::ROOT, Kind::ConstraintFailed { which: Predicate::Where, \
     value: None })"
    (body ~params:[ x ] ~ret:(Named "error")
       (err ~field:[]
          (Static (Constraint_failed { which = Where; value = None }))));
  check "static eof"
    "fail(x, Path::ROOT, Kind::UnexpectedEof { expected: 4, got: 1 })"
    (body ~params:[ x ] ~ret:(Named "error")
       (err ~field:[] (Static (Unexpected_eof { expected = 4; got = 1 }))));
  refused "the encoding rule \"der\": Rust's Kind has none" (fun () ->
      e (Static (Encoding_rule "der")))

let test_fail () =
  let f = Fail (err (Tag (Var x))) in
  check "result"
    "return Err(fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), \
     Kind::InvalidTag(x)))"
    (body ~params:[ x ] ~ret:(Result (Unit, Named "error")) f);
  check "option" "return None" (body ~params:[ x ] ~ret:(Option Unit) f);
  refused "Fail inside f, which answers neither an option nor a result"
    (fun () -> body ~params:[ x ] ~ret:int_ f)

let test_catch () =
  let e = var "e" (Named "error") in
  let c eof =
    body ~params:[ x ]
      ~ret:(Result (int_, Named "error"))
      (Catch
         {
           body = Seq [ Fail (err (Tag (Var x))); Var x ];
           err = e;
           eof;
           handler = int 0;
         })
  in
  check "catch"
    "let r = 'catch: { Ok::<_, Error>({\n\
    \    break 'catch Err(fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), \
     Kind::InvalidTag(x)));\n\
    \    x\n\
     }) };\n\
     match r {\n\
    \    Ok(x_1) => x_1,\n\
    \    Err(e) => { 0i64 },\n\
     }"
    (c false);
  check "end of input"
    "let r = 'catch: { Ok::<_, Error>({\n\
    \    break 'catch Err(fail(x, Path::ROOT.push(\"ipv4\").push(\"ihl\"), \
     Kind::InvalidTag(x)));\n\
    \    x\n\
     }) };\n\
     match r {\n\
    \    Ok(x_1) => x_1,\n\
    \    Err(e) if matches!(e.kind, Kind::UnexpectedEof { .. }) => { 0i64 },\n\
    \    Err(e) => return Err(e),\n\
     }"
    (c true)

let test_lanes () =
  refused "a lane operation: Rust has no SIMD lanes" (fun () ->
      body (Lane (Sum, [])));
  refused "a type of 4 lanes: Rust has no SIMD lanes" (fun () ->
      body ~params:[ var "l" (Lanes (4, W32)) ] (Seq []))

(* {1 Items}

   An abstract record's fields are [pub(crate)]; the codec's error is the
   module's [Error]. *)

let test_items () =
  let e = var "e" Err in
  let s =
    items_text
      (print
         [
           Type { name = "size"; def = int_; abstract = true; doc = "A size." };
           Record
             {
               name = "values";
               fields = [ ("xs", List (Carrier F32)); ("raw", Slice) ];
               pp = true;
               abstract = false;
               mutable_ = [];
               same = None;
               doc = "Values.";
             };
           Record
             {
               name = "view";
               fields = [ ("off", int_) ];
               pp = false;
               abstract = true;
               mutable_ = [];
               same = None;
               doc = "A view.";
             };
           Fn (fn ~name:"why" ~params:(pos [ e ]) ~ret:Err (Var e));
           Sub
             ( "Inner",
               [
                 Fn
                   (fn ~name:"one" ~ret:int_
                      ~attrs:[ Inline_never; Zero_alloc ]
                      ~doc:"One." (int 1));
               ] );
         ])
  in
  check "items"
    "/// A size.\n\
     pub type Size = i64;\n\n\
     /// Values.\n\
     #[derive(Clone, Debug, PartialEq)]\n\
     pub struct Values<'a> {\n\
    \    pub xs: Vec<f32>,\n\
    \    pub raw: &'a [u8],\n\
     }\n\n\
     /// A view.\n\
     #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]\n\
     pub struct View {\n\
    \    pub(crate) off: i64,\n\
     }\n\n\
     pub(crate) fn why(e: Error) -> Error {\n\
    \    e\n\
     }\n\n\
     pub mod inner {\n\
    \    use super::*;\n\n\
    \    /// One.\n\
    \    #[inline(never)]\n\
    \    pub fn one() -> i64 {\n\
    \        1i64\n\
    \    }\n\n\
     }"
    s

(* The header allows a walk's [let mut], names [DEPTH] the longest path and
   brings [Vec] where a list is built. *)
let test_header () =
  let src =
    Wire_rust.print
      {
        name = "Hdr";
        doc = "A header.";
        wide = false;
        items =
          [
            Fn
              (fn ~params:(pos [ x ]) ~ret:(Option (List int_))
                 (Mut
                    ( y,
                      Var x,
                      Seq [ Fail (err ~field:[ "a"; "b"; "c" ] (Tag (Var y))) ]
                    )));
          ];
      }
  in
  let has s = ignore (index_from src 0 s) in
  has "//! A header.\n//!\n//! Generated by Wire_rust from the codec Hdr.";
  has "#![allow(unused_assignments, unused_mut)]";
  has "use alloc::vec::Vec;";
  has "const DEPTH: usize = 3;"

(* The hand-built module of a record of two 16-bit fields, which test/rust
   compiles with rustc: its check, its view's accessors and its fold. *)
let test_small () =
  let s = items_text (Wire_rust.print Small_ir.small) in
  let has what sub =
    Alcotest.(check bool)
      what true
      (ignore (index_from s 0 sub);
       true)
  in
  has "check" "pub fn check(buf: &[u8], off: usize) -> Option<View<'_>> {";
  has "accessor"
    "impl<'a> View<'a> {\n\
    \    /// The field [a].\n\
    \    #[inline(always)]\n\
    \    pub fn a(&self) -> u16 {";
  has "fold"
    "pub fn fold<A, F>(\n\
    \    buf: &[u8],\n\
    \    records: Records<'_>,\n\
    \    init: A,\n\
    \    mut f: F,\n\
     ) -> A\n\
     where\n\
    \    F: FnMut(A, u16) -> A,\n\
     {";
  has "slots" "for frame in buf.chunks_exact((stride as usize)) {"

let suite =
  ( "print_rust",
    [
      Alcotest.test_case "scalars" `Quick test_scalars;
      Alcotest.test_case "operations" `Quick test_op;
      Alcotest.test_case "checked" `Quick test_checked;
      Alcotest.test_case "comparisons" `Quick test_cmp;
      Alcotest.test_case "conversions" `Quick test_conv;
      Alcotest.test_case "carriers" `Quick test_carriers;
      Alcotest.test_case "signed carriers" `Quick test_signed;
      Alcotest.test_case "arrays" `Quick test_arrays;
      Alcotest.test_case "guard" `Quick test_guard;
      Alcotest.test_case "store" `Quick test_store;
      Alcotest.test_case "within" `Quick test_within;
      Alcotest.test_case "bindings" `Quick test_bindings;
      Alcotest.test_case "control" `Quick test_control;
      Alcotest.test_case "match" `Quick test_match;
      Alcotest.test_case "each" `Quick test_each;
      Alcotest.test_case "join" `Quick test_join;
      Alcotest.test_case "lambda" `Quick test_lambda;
      Alcotest.test_case "calls" `Quick test_call;
      Alcotest.test_case "make" `Quick test_make;
      Alcotest.test_case "errors" `Quick test_err;
      Alcotest.test_case "fail" `Quick test_fail;
      Alcotest.test_case "catch" `Quick test_catch;
      Alcotest.test_case "lanes" `Quick test_lanes;
      Alcotest.test_case "items" `Quick test_items;
      Alcotest.test_case "header" `Quick test_header;
      Alcotest.test_case "small module" `Quick test_small;
    ] )
