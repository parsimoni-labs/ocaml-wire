(* The generated modules against the codecs they come from: on random buffers
   and offsets, decode and check give the same value or raise the same
   error, and write stores the same bytes or raises the same error. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

(* A result's value, its error raised as a getter raises it, so that the
   two compare the same. *)
let ok = function Ok v -> v | Error e -> Wire_runtime.Errors.fail e

let outcome f =
  match f () with
  | s -> "ok " ^ s
  | exception exn when Wire.Private.Types.is_parse_error exn ->
      let e = Wire.Private.Types.parse_error_of exn in
      Fmt.str "parse error %a" Error.pp e
  | exception Invalid_argument m -> "invalid " ^ m

(* The module of [c] and its interface, for the OCaml target unless [target]
   says otherwise; [scanner] declares a fold of the fields [fields] (default:
   every integer field, {!paths}). *)
let ml ?(target = `OCaml) ?simd ?maps c =
  Wire_ocaml.(to_ml (v ~target ?simd ?maps c))

let mli ?(target = `OCaml) c = Wire_ocaml.(to_mli (v ~target c))

(* The path of every integer field of [c], as a fold names it. *)
let paths c =
  let rec go prefix (view : Wire_ocaml.Views.t) =
    List.concat_map
      (function
        | Wire_ocaml.Views.Int { name; _ } | Num { name; _ } ->
            [ prefix ^ name ]
        | Record { name; view; _ } -> go (prefix ^ name ^ ".") view
        | Bytes _ | Uint _ | Elements _ | Cases _ -> [])
      view.members
  in
  go "" (Wire_ocaml.Views.v c)

let scanner ?(target = `OCaml) ?fields c =
  let fold = match fields with Some f -> f | None -> paths c in
  Wire_ocaml.to_ml (Wire_ocaml.v ~target ~folds:[ Wire_gen.fold_paths fold ] c)

let rand = Random.State.make [| 7 |]
let byte () = Char.chr (Random.State.int rand 256)

(* A buffer around a record, often shaped by [fix] so the record passes its
   constraints, and an offset that is mostly in range. *)
let input ~size ~fix =
  let len = Random.State.int rand (size + 6) in
  let buf = Bytes.init len (fun _ -> byte ()) in
  let off =
    match Random.State.int rand 8 with
    | 0 -> -1 - Random.State.int rand 3
    | 1 -> len - size + 1 + Random.State.int rand 2
    | _ -> if len >= size then Random.State.int rand (len - size + 1) else 0
  in
  if Random.State.bool rand && off >= 0 && off + size <= len then fix buf off;
  (buf, off)

(* The bytes [encode] writes for the record [decode] reads: a generated
   module's record, whose type is its own, compared with the codec's through
   them. *)
let encoded size encode decode buf ~off =
  let r = ok (decode buf ~off) in
  let out = Bytes.make size '\000' in
  encode r out ~off:0;
  Bytes.to_string out

let reads ?(fix = fun _ _ -> ()) codec ~decode ~check =
  let size = Codec.min_size codec in
  let enc v = Codec.to_string codec v in
  for _ = 1 to 3000 do
    let buf, off = input ~size ~fix in
    Alcotest.(check string)
      "decode"
      (outcome (fun () -> enc (ok (Codec.decode codec buf ~off))))
      (outcome (fun () -> decode buf ~off));
    Alcotest.(check string)
      "check"
      (outcome (fun () ->
           ignore (ok (View.check codec buf ~off));
           ""))
      (outcome (fun () ->
           ignore (ok (check buf ~off));
           ""))
  done

(* [write v] builds the field carriers of [v], then writes them. A value a
   carrier refuses is one the codec refuses, with the same error, where the
   record fits; any other writes what the codec writes, or raises what it
   raises. *)
let writes codec ~write values =
  let size = Codec.min_size codec in
  List.iter
    (fun v ->
      let len = size + Random.State.int rand 3 in
      let off = Random.State.int rand (len + 2) - 1 in
      let run f =
        outcome (fun () ->
            let buf = Bytes.make len '\xaa' in
            f buf off;
            Bytes.to_string buf)
      in
      match write v with
      | exception Invalid_argument m ->
          Alcotest.(check string)
            "refused"
            (outcome (fun () ->
                 Codec.encode codec v (Bytes.make size '\xaa') ~off:0;
                 ""))
            ("invalid " ^ m)
      | w ->
          Alcotest.(check string)
            "write"
            (run (fun buf off -> Codec.encode codec v buf ~off))
            (run w))
    values

(* Values that decode, from random buffers. *)
let decoded ?(fix = fun _ _ -> ()) codec n =
  let size = Codec.min_size codec in
  List.filter_map
    (fun _ ->
      let buf = Bytes.init size (fun _ -> byte ()) in
      if Random.State.bool rand then fix buf 0;
      Result.to_option (Codec.decode codec buf ~off:0))
    (List.init n Fun.id)

let fix_checked buf off =
  Bytes.set_uint8 buf off 0x45;
  Bytes.set_uint8 buf (off + 3) (1 + Random.State.int rand 255);
  Bytes.set_uint8 buf (off + 4)
    (List.nth [ 1; 6; 17 ] (Random.State.int rand 3))

let test_ipv4 () =
  reads Schemas.ipv4
    ~decode:(encoded G_ipv4.fixed_size G_ipv4.encode G_ipv4.decode)
    ~check:G_ipv4.check;
  writes Schemas.ipv4
    ~write:(fun (a, b, c, d, e, f, g, h, i, j) buf off ->
      G_ipv4.encode
        {
          G_ipv4.versionihl = a;
          tos = b;
          length = c;
          id = d;
          frag = e;
          ttl = f;
          proto = g;
          sum = h;
          src = i;
          dst = j;
        }
        buf ~off)
    (decoded Schemas.ipv4 200)

let test_ipv4_record () =
  let size = Codec.min_size Schemas.ipv4 in
  for _ = 1 to 1000 do
    let buf, off = input ~size ~fix:(fun _ _ -> ()) in
    let via_gen () =
      let r = ok (G_ipv4_record.decode buf ~off) in
      let out = Bytes.create size in
      G_ipv4_record.encode r out ~off:0;
      Bytes.to_string out
    in
    Alcotest.(check string)
      "record"
      (outcome (fun () ->
           Codec.to_string Schemas.ipv4
             (ok (Codec.decode Schemas.ipv4 buf ~off))))
      (outcome via_gen)
  done

let test_checked () =
  reads ~fix:fix_checked Schemas.checked
    ~decode:(encoded G_checked.fixed_size G_checked.encode G_checked.decode)
    ~check:G_checked.check;
  let wild () =
    ( Random.State.int rand 20,
      Random.State.int rand 20,
      UInt16.v (Random.State.int rand 80),
      UInt8.v (Random.State.int rand 3),
      UInt8.v (List.nth [ 1; 6; 17; 9 ] (Random.State.int rand 4)) )
  in
  writes Schemas.checked
    ~write:(fun (a, b, c, d, e) buf off ->
      G_checked.encode
        { G_checked.version = a; ihl = b; length = c; ttl = d; proto = e }
        buf ~off)
    (decoded ~fix:fix_checked Schemas.checked 200
    @ List.init 300 (fun _ -> wild ()))

let test_mixed () =
  reads Schemas.mixed
    ~decode:(encoded G_mixed.fixed_size G_mixed.encode G_mixed.decode)
    ~check:G_mixed.check;
  let wild () =
    let a, b, c, d, e, f, _, _ =
      List.hd (decoded Schemas.mixed 1 @ decoded Schemas.mixed 5)
    in
    (a, b, c, d, e, f, Random.State.int rand 40, Random.State.int rand 3000)
  in
  writes Schemas.mixed
    ~write:(fun (a, b, c, d, e, f, g, h) buf off ->
      G_mixed.encode { G_mixed.a; b; c; d; e; f; g; h } buf ~off)
    (decoded Schemas.mixed 200 @ List.init 200 (fun _ -> wild ()))

let test_small () =
  reads Schemas.small
    ~decode:(encoded G_small.fixed_size G_small.encode G_small.decode)
    ~check:G_small.check;
  writes Schemas.small
    ~write:(fun (a, b) buf off ->
      G_small.encode { G_small.type_ = a; local__ = b } buf ~off)
    (decoded Schemas.small 100)

let test_eth () =
  reads Schemas.eth
    ~decode:(encoded G_eth.fixed_size G_eth.encode G_eth.decode)
    ~check:G_eth.check;
  let str n = String.init n (fun _ -> byte ()) in
  writes Schemas.eth
    ~write:(fun (a, b, c) buf off ->
      G_eth.encode { G_eth.dst = a; src = b; type_ = c } buf ~off)
    (decoded Schemas.eth 100
    @ List.init 100 (fun _ ->
        ( str (4 + Random.State.int rand 4),
          str (5 + Random.State.int rand 3),
          UInt16.v (Random.State.int rand 0x10000) )))

(* [write] takes the values a record holds: on any, after converting each
   integer to its field's type in field order, it stores what encoding would
   store, or raises what that raises. *)
let test_write_values () =
  let wild k = Random.State.int rand (k + 40) - 20 in
  let size = Codec.min_size Schemas.checked in
  for _ = 1 to 2000 do
    let a = wild 16 and b = wild 16 and c = wild 0x10000 and d = wild 256 in
    let e = List.nth [ 1; 6; 17; 9; 300 ] (Random.State.int rand 5) in
    let len = size + Random.State.int rand 3 in
    let off = Random.State.int rand (len + 2) - 1 in
    let run f =
      outcome (fun () ->
          let buf = Bytes.make len '\xaa' in
          f buf off;
          Bytes.to_string buf)
    in
    let typed buf off =
      let c = UInt16.v c in
      let d = UInt8.v d in
      let e = UInt8.v e in
      Codec.encode Schemas.checked (a, b, c, d, e) buf ~off
    in
    Alcotest.(check string)
      "checked" (run typed)
      (run (fun buf off ->
           let c = UInt16.v c in
           let d = UInt8.v d in
           let e = UInt8.v e in
           G_checked.encode
             { G_checked.version = a; ihl = b; length = c; ttl = d; proto = e }
             buf ~off))
  done;
  let size = Codec.min_size Schemas.mixed in
  for _ = 1 to 2000 do
    let a = wild 0x10000 and b = wild 0x10000 - 0x8000 in
    let c = wild 256 - 128 and d = wild 0x10000 - 0x8000 in
    let e = Random.State.int32 rand Int32.max_int in
    let f = Int32.neg (Random.State.int32 rand Int32.max_int) in
    let g = wild 32 and h = wild 2048 in
    let len = size + Random.State.int rand 3 in
    let off = Random.State.int rand (len + 2) - 1 in
    let run fn =
      outcome (fun () ->
          let buf = Bytes.make len '\xaa' in
          fn buf off;
          Bytes.to_string buf)
    in
    let typed buf off =
      let a = UInt16.v a in
      let b = SInt16.v b in
      let c = SInt8.v c in
      let d = SInt16.v d in
      let e = UInt32.of_int32 e in
      let f = SInt32.of_int32 f in
      Codec.encode Schemas.mixed (a, b, c, d, e, f, g, h) buf ~off
    in
    Alcotest.(check string)
      "mixed" (run typed)
      (run (fun buf off ->
           let a = UInt16.v a in
           let b = SInt16.v b in
           let c = SInt8.v c in
           let d = SInt16.v d in
           let e = UInt32.of_int32 e in
           let f = SInt32.of_int32 f in
           G_mixed.encode { G_mixed.a; b; c; d; e; f; g; h } buf ~off))
  done

let test_wide () =
  reads Schemas.wide
    ~decode:(encoded G_wide.fixed_size G_wide.encode G_wide.decode)
    ~check:G_wide.check;
  let wild () =
    let w k = Random.State.full_int rand ((1 lsl k) + 4) in
    (w 1, w 8, w 23, w 3, w 29, w 31)
  in
  writes Schemas.wide
    ~write:(fun (a, b, c, d, e, f) buf off ->
      G_wide.encode { G_wide.a; b; c; d; e; f } buf ~off)
    (decoded Schemas.wide 200 @ List.init 300 (fun _ -> wild ()))

(* The digest a generated module checks at load time changes with anything its
   code relies on: a field's sign, an enum's cases, a bitfield's layout. *)
let test_digest () =
  let differ msg a b = Alcotest.(check bool) msg false (String.equal a b) in
  let signed_vs_unsigned =
    let u = Codec.v "D" (fun x -> x) Codec.[ Field.v "x" uint16 $ Fun.id ] in
    let i = Codec.v "D" (fun x -> x) Codec.[ Field.v "x" int16 $ Fun.id ] in
    (Wire.Private.Gen.digest u, Wire.Private.Gen.digest i)
  in
  differ "signed and unsigned" (fst signed_vs_unsigned) (snd signed_vs_unsigned);
  let enum cases =
    Wire.Private.Gen.digest
      (Codec.v "D" Fun.id Codec.[ Field.v "x" (enum "E" cases uint8) $ Fun.id ])
  in
  differ "enum cases"
    (enum [ ("a", 1); ("b", 2) ])
    (enum [ ("a", 1); ("b", 3) ]);
  let bits order =
    Wire.Private.Gen.digest
      (Codec.v "D" Fun.id
         Codec.[ Field.v "x" (bits ~bit_order:order ~width:3 U8) $ Fun.id ])
  in
  differ "bit order" (bits Msb_first) (bits Lsb_first);
  (* Operators and references the 3D printer spells alike. *)
  let two x y where =
    let x = Field.v "x" x in
    let y = Field.v "y" y ~where:(fun y -> where x y) in
    Wire.Private.Gen.digest
      (Codec.v "D" (fun a b -> (a, b)) Codec.[ x $ fst; y $ snd ])
  in
  differ "lsr and lsr64"
    (two uint64 uint64 (fun x y ->
         Expr.(Field.ref x lsr int 1 = Field.ref y lsr int 1)))
    (two uint64 uint64 (fun x y ->
         Expr.(lsr64 (Field.int64 x) (int 1) = lsr64 (Field.int64 y) (int 1))));
  differ "a reference as an int and as an int64"
    (two uint64 uint64 (fun x y -> Expr.(Field.ref x = Field.ref y)))
    (two uint64 uint64 (fun x y -> Expr.(Field.int64 x = Field.int64 y)))

(* A signed field refined against a negative literal projects to 3D, so the
   generator specialises it. *)
let test_signed () =
  ignore (Wire.Everparse.project Schemas.signed : Wire.Everparse.t);
  reads Schemas.signed
    ~decode:(encoded G_signed.fixed_size G_signed.encode G_signed.decode)
    ~check:G_signed.check;
  writes Schemas.signed
    ~write:(fun (a, b) buf off ->
      G_signed.encode { G_signed.s = a; t = b } buf ~off)
    (decoded Schemas.signed 200)

(* [packed]'s fields store as a few wide words: each value, a negative one
   among them, lands in its own bytes, and a plain value out of its field's
   range raises what converting it raises. *)
let test_packed () =
  let open Schemas in
  reads packed
    ~decode:(encoded G_packed.fixed_size G_packed.encode G_packed.decode)
    ~check:G_packed.check;
  writes packed
    ~write:(fun r buf off ->
      G_packed.encode
        {
          G_packed.a = r.a;
          b = r.b;
          c = r.c;
          d = r.d;
          e = r.e;
          f = r.f;
          g = r.g;
          h = r.h;
          i = r.i;
          j = r.j;
          k = r.k;
          l = r.l;
        }
        buf ~off)
    (decoded packed 300);
  let wild k = Random.State.int rand (k + 40) - 20 in
  let size = Codec.min_size packed in
  for _ = 1 to 2000 do
    let a = wild 256 - 128 and b = wild 256 and c = wild 0x10000 - 0x8000 in
    let d = wild 0x10000 and e = wild 512 in
    let f = Int32.sub (Random.State.int32 rand Int32.max_int) 0x40000000l in
    let g = wild 256 - 128 and h = wild 256 and i = wild 0x10000 - 0x8000 in
    let j = wild 0x10000 and k = wild 256 - 128 and l = wild 256 in
    let len = size + Random.State.int rand 3 in
    let off = Random.State.int rand (len + 2) - 1 in
    let run fn =
      outcome (fun () ->
          let buf = Bytes.make len '\xaa' in
          fn buf off;
          Bytes.to_string buf)
    in
    let typed buf off =
      let a = SInt8.v a in
      let b = UInt8.v b in
      let c = SInt16.v c in
      let d = UInt16.v d in
      let f = SInt32.of_int32 f in
      let g = SInt8.v g in
      let h = UInt8.v h in
      let i = SInt16.v i in
      let j = UInt16.v j in
      let k = SInt8.v k in
      let l = UInt8.v l in
      Codec.encode packed (packed_make a b c d e f g h i j k l) buf ~off
    in
    Alcotest.(check string)
      "packed" (run typed)
      (run (fun buf off ->
           let a = SInt8.v a in
           let b = UInt8.v b in
           let c = SInt16.v c in
           let d = UInt16.v d in
           let f = SInt32.of_int32 f in
           let g = SInt8.v g in
           let h = UInt8.v h in
           let i = SInt16.v i in
           let j = UInt16.v j in
           let k = SInt8.v k in
           let l = UInt8.v l in
           G_packed.encode
             { G_packed.a; b; c; d; e; f; g; h; i; j; k; l }
             buf ~off))
  done

(* Values that make each check of [refined] pass or fail, often several at
   once, so the generated code must report the one the codec reports. *)
let fix_refined buf off =
  let pick l = List.nth l (Random.State.int rand (List.length l)) in
  Bytes.set_uint8 buf off ((Random.State.int rand 16 lsl 4) lor pick [ 0; 3 ]);
  Bytes.set_uint8 buf (off + 1) (pick [ 0; 1; 2; 5; 7 ]);
  Bytes.set_uint8 buf (off + 2) (pick [ 5; 10; 20; 30; 40 ])

let test_refined () =
  reads ~fix:fix_refined Schemas.refined
    ~decode:(encoded G_refined.fixed_size G_refined.encode G_refined.decode)
    ~check:G_refined.check;
  let wild () =
    ( Random.State.int rand 18,
      Random.State.int rand 18,
      UInt8.v (List.nth [ 0; 1; 2; 5; 7 ] (Random.State.int rand 5)),
      UInt8.v (List.nth [ 5; 10; 20; 40 ] (Random.State.int rand 4)) )
  in
  writes Schemas.refined
    ~write:(fun (a, b, c, d) buf off ->
      G_refined.encode { G_refined.hi = a; lo = b; kind = c; code = d } buf ~off)
    (decoded ~fix:fix_refined Schemas.refined 200
    @ List.init 300 (fun _ -> wild ()))

(* Arithmetic near the top of the native int reads and writes as the codec
   does. *)
let test_overflow () =
  let fix buf off =
    Bytes.set_int32_be buf off (Int32.of_int (Random.State.int rand 8));
    Bytes.set_uint8 buf (off + 4) (Random.State.int rand 8);
    if Random.State.bool rand then Bytes.set_uint16_be buf (off + 5) 0
  in
  reads ~fix Schemas.overflow
    ~decode:(encoded G_overflow.fixed_size G_overflow.encode G_overflow.decode)
    ~check:G_overflow.check;
  let u32 = UInt32.of_int32 in
  writes Schemas.overflow
    ~write:(fun (a, hi, lo, b, c) buf off ->
      G_overflow.encode { G_overflow.a; hi; lo; b; c } buf ~off)
    (decoded ~fix Schemas.overflow 200
    @ [
        (u32 9l, 0, 0, u32 1l, u32 1l);
        (u32 1l, 0, 9, u32 1l, u32 1l);
        (u32 1l, 0, 0, u32 Int32.min_int, u32 Int32.min_int);
      ])

(* A remainder by a constant is the codec's, narrow or past the native int,
   where a check fails and where it holds. *)
let test_remainder () =
  let fix buf off =
    Bytes.set_uint8 buf (off + 1) (2 * Random.State.int rand 128)
  in
  reads ~fix Schemas.remainder
    ~decode:
      (encoded G_remainder.fixed_size G_remainder.encode G_remainder.decode)
    ~check:G_remainder.check;
  let u16 = UInt16.v and u32 = UInt32.of_int32 in
  writes Schemas.remainder
    ~write:(fun (even, word, lo, hi) buf off ->
      G_remainder.encode { G_remainder.even; word; lo; hi } buf ~off)
    (decoded ~fix Schemas.remainder 200
    @ [
        (u16 1, u32 0l, 0, 0);
        (u16 0, u32 5l, 0, 0);
        (u16 0, u32 (-1l), 0, 0);
        (u16 2, u32 0l, 1, 1);
        (u16 2, u32 0l, 1, 0);
      ])

(* A codec the generator cannot specialise is refused when the code is
   generated, naming the field and why, rather than given a module with fewer
   functions. *)
let test_refused () =
  (* A codec of variable size is written through the walk, its field of
     bytes an accessor; a field no part of the module can read is refused,
     naming it. *)
  let src = ml Schemas.variable in
  Alcotest.(check bool)
    "a variable-size codec: its field of bytes" true
    (contains src "let[@inline] rest ");
  let n = Field.v "n" uint8 in
  let decorated name field =
    let c =
      Codec.v "Decorated" (fun n x -> (n, x)) Codec.[ n $ fst; field $ snd ]
    in
    match scanner c with
    | _ -> Alcotest.failf "%s: generated" name
    | exception Invalid_argument m ->
        Alcotest.(check bool)
          (name ^ ": names the field")
          true (contains m "xs")
  in
  decorated "a repeat of elements of variable size"
    (Field.repeat "xs" ~size:(Field.ref n) zeroterm);
  (* An element that holds a repeat its own field sizes has no constant
     size, which the slots of its elements need. *)
  let k = Field.v "k" uint8 in
  let row =
    Codec.v "Row"
      (fun k ys -> (k, ys))
      Codec.[ k $ fst; Field.repeat "ys" ~size:(Field.ref k) uint8 $ snd ]
  in
  decorated "a repeat of records that hold a repeat of their own size"
    (Field.repeat "xs" ~size:(Field.ref n) (codec row))

(* A 64-bit integer, a float and an integer of [n] bytes are read in the
   carrier the codec decodes them to, which [wire.runtime] holds: one load for
   a field of 8 bytes, the loads of 4, 2 and 1 bytes that make an integer of
   [n] bytes. A constraint over a field of 64 bits is tested on its 64 bits,
   unsigned. *)
let test_numbers () =
  let one : type a. string -> a typ -> string * string =
   fun name typ ->
    let c =
      Codec.v name
        (fun n x -> (n, x))
        Codec.[ Field.v "n" uint8 $ fst; Field.v "x" typ $ snd ]
    in
    (ml c, mli c)
  in
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let accessor what typ carrier load =
    let src, intf = one what typ in
    has (what ^ ": the record") src (Fmt.str "x : %s;" carrier);
    has (what ^ ": the accessor") intf (Fmt.str "val x : t -> %s" carrier);
    has (what ^ ": the setter") intf
      (Fmt.str "val set_x : t -> %s -> unit" carrier);
    has (what ^ ": the load") src load
  in
  accessor "uint64be" uint64be "Wire_runtime.UInt64.t"
    "(Wire_runtime.UInt64.of_int64 (Wire_runtime.Unchecked.i64be buf (w + 1)))";
  accessor "int64" int64 "int64" "(Wire_runtime.Unchecked.i64le buf (w + 1))";
  accessor "float64be" float64be "float"
    "(Int64.float_of_bits (Wire_runtime.Unchecked.i64be buf (w + 1)))";
  accessor "float32" float32 "float"
    "(Wire_runtime.Float32.of_bits (Wire_runtime.Unchecked.i32le buf (w + 1)))";
  accessor "uint 3" (uint 3) "Wire_runtime.UInt63.t"
    "(Wire_runtime.UInt63.of_int (((Wire_runtime.Unchecked.u16be buf (w + 1)) \
     lsl 8) lor (Wire_runtime.Unchecked.u8 buf (w + 3))))";
  accessor "uint 7, little-endian" (uint ~endian:Little 7)
    "Wire_runtime.UInt63.t"
    "(Wire_runtime.UInt63.of_int (((Int32.to_int (Wire_runtime.Unchecked.i32le \
     buf (w + 1)) land mask32) lor ((Wire_runtime.Unchecked.u16le buf (w + 5)) \
     lsl 32)) lor ((Wire_runtime.Unchecked.u8 buf (w + 7)) lsl 48)))";
  let bounded =
    Codec.v "Bounded"
      (fun x -> x)
      Codec.
        [
          ( Field.v "x" uint64be ~where:(fun x -> Expr.(Field.ref x <= int 1000))
          $ fun x -> x );
        ]
  in
  has "a constraint over 64 bits" (ml bounded)
    "(Int64.unsigned_compare f1_x 1000L <= 0)";
  let sized =
    Codec.v "Sized"
      (fun n x -> (n, x))
      Codec.
        [
          Field.v "n" uint8 $ fst;
          Field.v "x" (uint_var (Field.ref (Field.v "n" uint8))) $ snd;
        ]
  in
  has "a uint_var sized by a field" (mli sized)
    "val x : t -> Wire_runtime.UInt63.t"

(* A byte array whose bytes have a condition is a loop over its bytes in
   the check, and its accessor answers a copy of them, [""] where one breaks
   the condition. An element that holds it tests that loop for each element.
*)
let test_bytes_where () =
  let c =
    Codec.v "Printable"
      (fun n x -> (n, x))
      Codec.
        [
          Field.v "n" uint8 $ fst;
          Field.v "x"
            (byte_array_where ~size:(int 3) ~per_byte:(fun b ->
                 Expr.(b >= int 32 && b <= int 126)))
          $ snd;
        ]
  in
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  has "the accessor" (mli c) "val x : t -> string";
  has "the loop" (ml c) "(while (!ok && ((!i : int) <";
  has "the codec's error" (ml c) "Per_byte";
  let xs = Field.v "xs" (array ~len:(int 2) (codec c)) in
  let xs = Codec.v "Xs" Fun.id Codec.[ xs $ Fun.id ] in
  has "the elements' accessor" (mli xs) "val xs : t -> Printable.t list";
  has "the element's loop" (ml xs) "Per_byte"

(* A division and a remainder divide as written by a divisor the ranges prove
   positive. By any other, which the codec accepts under a guard, the code
   tests the divisor, so that bytes changed after their check divide nothing
   by zero; [sizeof] is the constant of its struct. *)
let test_quotients () =
  let n = Field.v "n" uint8 in
  let src x =
    ml (Codec.v "Quotient" (fun n x -> (n, x)) Codec.[ n $ fst; x $ snd ])
  in
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let field c = Field.v "x" uint8 ~where:(fun x -> c (Field.ref x)) in
  has "a quotient by a positive divisor"
    (src (field (fun x -> Expr.(x / (Field.ref n + int 1) = int 0))))
    "(f2_x / (f1_n + 1))";
  let guarded =
    src
      (field (fun x -> Expr.(Field.ref n >= int 1 && x mod Field.ref n = int 0)))
  in
  has "a remainder by a field" guarded
    "(let x_2 = f2_x and y = f1_n in if ((y : int) = 0) then 0 else (x_2 mod \
     y))";
  has "sizeof"
    (src (field (fun x -> Expr.(x = sizeof_this + sizeof uint16be))))
    "((f2_x : int) = (2 + 2))"

(* The walk of a record no check rejects never calls [invalid], so the loop
   of its fold over slots, which rejects no frame either, does not name it:
   an unused variable would not compile under the warnings of dune's dev
   profile. *)
let test_fold_rejects_nothing () =
  let c =
    Codec.v "Nothing" Fun.id
      Codec.[ Field.v "x" (byte_array ~size:(int 0)) $ Fun.id ]
  in
  let src =
    Wire_ocaml.(to_ml (v ~target:`OCaml ~folds:[ Wire_gen.fold_paths [] ] c))
  in
  let needle =
    "fold_step_frames (type a) (buf : bytes) (off : int) (len : int) ~(stride \
     : int) ~(init : a) ~f ~invalid:(_invalid : (a -> a)) : a ="
  in
  if not (contains src needle) then
    Alcotest.failf "%S is not in the module" needle

(* A field that takes the rest of its bytes checks no bound: the walk scans
   what its window has left, for a byte that is not zero or for the first
   that is, and a field of at most [n] bytes scans a region of [n]. Its
   accessor answers a string. A view of such a record holds the end of its
   window, and the view of a record it holds ends where the region around
   that record does; a view of any other record holds none. *)
let test_tails () =
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let src = ml Schemas.tails in
  has "a string a zero byte ends" src "(Wire_runtime.Unchecked.nul_end buf ";
  has "zeros to the end" src "(Wire_runtime.Unchecked.zeros buf ";
  has "a record in its region" src
    "(Some { Tails_body.buf = buf; off = (v.off + e); stop = ((v.off + e) + \
     (e_2 - e)) })";
  has "the end of a view's window" src "let limit = (v.stop - v.off) in";
  has "a view of its window" src
    "type t = {\n  buf : bytes;\n  off : int;\n  stop : int;\n}";
  has "a view of a record of constant size" (ml Schemas.ipv4)
    "type t = {\n  buf : bytes;\n  off : int;\n}";
  let intf = mli Schemas.tails in
  has "name" intf "val name : t -> string";
  has "pad" intf "val pad : t -> string";
  has "rest" intf "val rest : t -> string";
  let ox = ml ~target:`OxCaml Schemas.tails in
  has "OxCaml: a string a zero byte ends" ox "(L.nul_end buf (B.offset ";
  has "OxCaml: zeros to the end" ox "(L.zeros buf (B.offset "

(* Field names that spell one OCaml name once lower-cased or made an
   identifier are labelled apart, the later one taking [_2]; an accessor
   takes a trailing ['_'] where it would be a name the generated module uses
   for itself: a later definition would silently shadow the first. *)
let test_clash () =
  let pair n1 t1 n2 t2 =
    Codec.v "C"
      (fun a b -> (a, b))
      Codec.[ Field.v n1 t1 $ fst; Field.v n2 t2 $ snd ]
  in
  let apart what c l1 l2 =
    let src = ml c and intf = mli c in
    List.iter
      (fun needle ->
        Alcotest.(check bool)
          (Fmt.str "%s: %s" what needle)
          true
          (contains src needle || contains intf needle))
      [
        Fmt.str "  %s :" l1;
        Fmt.str "  %s :" l2;
        Fmt.str "val %s :" l2;
        Fmt.str "val set_%s :" l2;
      ]
  in
  (* A module with no walk, one with a field under a map, has an accessor per
     field, named apart from the module's own values. *)
  let m = map ~decode:UInt8.to_int ~encode:UInt8.v uint8 in
  let maps = [ Wire_gen.map "M" ~typ:"int" m ] in
  let mapped = Codec.(Field.v "m" m $ fun () -> 0) in
  let one n =
    Codec.v "C"
      (fun _ _ -> ())
      Codec.[ (Field.v n (bits ~width:8 U8) $ fun () -> 0); mapped ]
  in
  apart "X and x" (pair "X" uint8 "x" uint8) "x" "x_2";
  apart "a-b and a_b" (pair "a-b" uint8 "a_b" uint8) "a_b" "a_b_2";
  apart "1 and f_1" (pair "1" uint8 "f_1" uint8) "f_1" "f_1_2";
  (* The view of a record a field [x] holds is [sub_x], which a field of that
     name would define twice. *)
  let inner = Codec.v "Inner" Fun.id Codec.[ Field.v "a" uint8 $ Fun.id ] in
  (match ml (pair "x" (codec inner) "sub_x" uint8) with
  | _ -> Alcotest.fail "x and sub_x: generated"
  | exception Invalid_argument m ->
      Alcotest.(check bool) "x and sub_x: names sub_x" true (contains m "sub_x"));
  (* The keyword escape is injective: a keyword next to its escape is two
     labels. *)
  let src = ml (pair "end" uint8 "end_" uint8) in
  Alcotest.(check bool)
    "end and end_ apart" true
    (contains src "  end_ :" && contains src "  end__ :");
  (* An accessor takes a trailing ['_'] where it would shadow a helper or a
     value of the module. *)
  Alcotest.(check bool)
    "cast accessor" true
    (contains (ml ~maps (one "cast")) "let[@inline always] cast_ ");
  Alcotest.(check bool)
    "size accessor" true
    (contains (ml ~maps (one "size")) "let[@inline always] size_ ");
  (* An OxCaml keyword is escaped for the default target too, so its code
     compiles on an OxCaml compiler. *)
  let c = Codec.v "C" Fun.id Codec.[ Field.v "local_" uint8 $ Fun.id ] in
  Alcotest.(check bool)
    "default-target label" true
    (contains (ml c) "  local__ :");
  Alcotest.(check bool)
    "OxCaml label" true
    (contains (ml ~target:`OxCaml c) "  local__ :")

(* The integer literals of OCaml source, outside strings and comments: a
   token that starts with a digit and is not an [int32], [int64] or
   [nativeint] literal. *)
let int_literals src =
  let n = String.length src in
  let is_tok c =
    match c with
    | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
    | _ -> false
  in
  let rec go i depth acc =
    if i >= n then List.rev acc
    else
      match src.[i] with
      | '(' when i + 1 < n && src.[i + 1] = '*' -> go (i + 2) (depth + 1) acc
      | '*' when depth > 0 && i + 1 < n && src.[i + 1] = ')' ->
          go (i + 2) (depth - 1) acc
      | _ when depth > 0 -> go (i + 1) depth acc
      | '"' ->
          let rec close j =
            if j >= n then j
            else if src.[j] = '\\' then close (j + 2)
            else if src.[j] = '"' then j + 1
            else close (j + 1)
          in
          go (close (i + 1)) depth acc
      | '0' .. '9' when i = 0 || not (is_tok src.[i - 1]) ->
          let j = ref i in
          while !j < n && is_tok src.[!j] do
            incr j
          done;
          let tok = String.sub src i (!j - i) in
          let acc =
            match tok.[String.length tok - 1] with
            | 'l' | 'L' | 'n' -> acc
            | _ -> tok :: acc
          in
          go !j depth acc
      | _ -> go (i + 1) depth acc
  in
  go 0 0 []

(* js_of_ocaml has 32-bit ints and wasm_of_ocaml 31-bit ones, and the code is
   compiled for its target, not on the host that generates it: no literal
   may need more than 31 bits, and code that reads a 32-bit field into an
   [int] refuses to load on such a target. *)
let test_narrow_ints () =
  let max31 = (1 lsl 30) - 1 in
  List.iter
    (fun (name, src) ->
      List.iter
        (fun tok ->
          match int_of_string_opt tok with
          | Some v when abs v <= max31 -> ()
          | _ ->
              Alcotest.failf "%s: the literal %s needs more than 31 bits" name
                tok)
        (int_literals src);
      Alcotest.(check bool)
        (name ^ ": checks the int size")
        true
        (contains src "Sys.int_size"))
    [
      ("ipv4", ml Schemas.ipv4);
      ("mixed", ml Schemas.mixed);
      ("wide", ml Schemas.wide);
      ("wide OxCaml", ml ~target:`OxCaml Schemas.wide);
    ]

(* Every field under a map: over 16- and 32-bit integers, a lookup whose index
   bound check checks, and a bitfield. *)
let test_mapped () =
  reads Schemas.mapped
    ~decode:(encoded G_mapped.fixed_size G_mapped.encode G_mapped.decode)
    ~check:G_mapped.check;
  writes Schemas.mapped
    ~write:(fun (a, b, c, d, e) buf off ->
      G_mapped.encode
        { G_mapped.len = a; addr = b; proto = c; flag = d; rest = e }
        buf ~off)
    (decoded Schemas.mapped 300);
  let lookalike = map ~decode:UInt16.to_int ~encode:UInt16.v uint16be in
  Wire.Private.Gen.check_map Schemas.mapped "Len" Schemas.u16be_int;
  match Wire.Private.Gen.check_map Schemas.mapped "Len" lookalike with
  | () -> Alcotest.fail "a different map of the same shape was accepted"
  | exception Invalid_argument _ -> ()

(* [check buf ~off] answers a view exactly when [View.check] accepts the
   record at [off], and the codec's error otherwise, and each accessor
   [<field> v] of the view then reads what [Codec.decode] reads at [off]: in
   a module with views and in one with fields under maps, which has no
   walk. *)
let viewed ?(fix = fun _ _ -> ()) codec ~expect ~check =
  let size = Codec.min_size codec in
  for _ = 1 to 2000 do
    let len = size + Random.State.int rand 8 in
    let buf = Bytes.init len (fun _ -> byte ()) in
    let off = Random.State.int rand (len - size + 3) - 1 in
    if Random.State.bool rand && off >= 0 && off + size <= len then fix buf off;
    let expected =
      outcome (fun () ->
          ignore (ok (View.check codec buf ~off));
          expect (ok (Codec.decode codec buf ~off)))
    in
    let got =
      outcome (fun () ->
          match check buf off with
          | Ok s -> s
          | Error at -> (
              match View.check codec buf ~off with
              | Ok _ -> "accepted by the codec"
              | Error e when e.at = at -> Wire_runtime.Errors.fail e
              | Error e -> Fmt.str "refused at %d, the codec %a" at Error.pp e))
    in
    Alcotest.(check string) "view" expected got
  done

let test_view () =
  let u16 v = string_of_int (UInt16.to_int v) in
  let i32 v = string_of_int (SInt32.to_int v) in
  viewed Schemas.ipv4
    ~expect:(fun (_, _, _, _, frag, _, _, _, src, _) ->
      u16 frag ^ "," ^ i32 src)
    ~check:(fun buf off ->
      match G_ipv4.check buf ~off with
      | Ok v -> Ok (u16 (G_ipv4.frag v) ^ "," ^ i32 (G_ipv4.src v))
      | Error e -> Error e.at);
  viewed ~fix:fix_checked Schemas.checked
    ~expect:(fun (_, _, _, _, proto) -> string_of_int (UInt8.to_int proto))
    ~check:(fun buf off ->
      match G_checked.check buf ~off with
      | Ok v -> Ok (string_of_int (UInt8.to_int (G_checked.proto v)))
      | Error e -> Error e.at);
  let proto = function `Icmp -> "icmp" | `Tcp -> "tcp" | `Udp -> "udp" in
  viewed Schemas.mapped
    ~expect:(fun (len, addr, p, flag, rest) ->
      Fmt.str "%d %ld %s %b %d" len addr (proto p) flag rest)
    ~check:(fun buf off ->
      match G_mapped.check buf ~off with
      | Ok v ->
          Fmt.kstr Result.ok "%d %ld %s %b %d" (G_mapped.len v)
            (G_mapped.addr v)
            (proto (G_mapped.proto v))
            (G_mapped.flag v) (G_mapped.rest v)
      | Error e -> Error e.at)

(* A check that fails gives no view but the codec's error, and never
   raises: a negative offset or a record past the buffer is the end of input
   at that offset. *)
let test_failed_views () =
  let eof = function
    | Ok _ -> None
    | Error (e : Error.t) -> (
        match e.kind with Unexpected_eof _ -> Some e.at | _ -> Some (-2))
  in
  let short = Bytes.make 3 '\xff' in
  Alcotest.(check (option int))
    "short" (Some 0)
    (eof (G_ipv4.check short ~off:0));
  let off_end = Bytes.make 40 '\x45' in
  Alcotest.(check (option int))
    "negative offset" (Some (-1))
    (eof (G_ipv4.check off_end ~off:(-1)));
  Alcotest.(check (option int))
    "past the end" (Some 21)
    (eof (G_ipv4.check off_end ~off:21));
  (* A record with no check of its own (Eth, 14 bytes) tests no sign of its
     own: its answer to a negative offset is refused all the same. *)
  List.iter
    (fun (off, ok) ->
      Alcotest.(check bool)
        (Fmt.str "no check, at %d" off)
        ok
        (match G_eth.check off_end ~off with Ok _ -> true | Error _ -> false))
    [
      (min_int, false);
      (-14, false);
      (-1, false);
      (0, true);
      (26, true);
      (27, false);
      (max_int, false);
    ];
  (* An [off] near [max_int] in a buffer shorter than the record, where the
     room after the record wraps to a positive number, is refused. *)
  let refused name ok =
    List.iter (fun (len, off) ->
        Alcotest.(check bool)
          (Fmt.str "%s, %d at %d" name len off)
          false
          (ok (Bytes.make len '\x45') ~off))
  in
  refused "no check"
    (fun b ~off -> Result.is_ok (G_eth.check b ~off))
    [ (0, max_int); (0, max_int - 1); (0, max_int - 12); (12, max_int) ];
  refused "CLCW"
    (fun b ~off -> Result.is_ok (Clcw.check b ~off))
    [ (0, max_int); (0, max_int - 2); (2, max_int) ];
  (* Its check builds the end of input in place: the bytes the record takes
     and those the buffer holds from a non-negative offset on, none before
     the buffer or past its end. *)
  List.iter
    (fun (off, got) ->
      match G_eth.check off_end ~off with
      | Ok _ -> Alcotest.failf "no check, at %d: accepted" off
      | Error e ->
          Alcotest.(check string)
            (Fmt.str "no check, error at %d" off)
            (Fmt.str "@%d: unexpected EOF: expected 14 bytes, got %d" off got)
            (Fmt.str "%a" Error.pp e))
    [ (min_int, 0); (-1, 0); (27, 13); (39, 1); (40, 0); (41, 0); (max_int, 0) ]

(* Every reader of a generated module answers a negative offset with the
   error its check answers, the end of input at that offset, and never
   raises: the decoder of a record of constant size and of one of variable
   size, the fold, the iteration and the reduction of a frame placed there. *)
let test_negative_offsets () =
  let error = function
    | Ok _ -> "ok"
    | Error (e : Error.t) -> Fmt.str "%a" Error.pp e
  in
  let buf = Bytes.make 64 '\x45' in
  List.iter
    (fun off ->
      let same name check decode =
        Alcotest.(check string)
          (Fmt.str "%s decode at %d" name off)
          (error (check ()))
          (error (decode ()))
      in
      same "constant size"
        (fun () -> G_checked.check buf ~off)
        (fun () -> G_checked.decode buf ~off);
      same "variable size"
        (fun () -> S_sized.check buf ~off)
        (fun () -> S_sized.decode buf ~off);
      Alcotest.(check string)
        (Fmt.str "codec decode at %d" off)
        (error (View.check Schemas.checked buf ~off))
        (error (Codec.decode Schemas.checked buf ~off));
      let offs = [| off |] and lens = [| 20 |] in
      let at = function
        | Ok _ -> None
        | Error ((e : Error.t), _) -> (
            match e.kind with Unexpected_eof _ -> Some e.at | _ -> None)
      in
      Alcotest.(check (option int))
        (Fmt.str "fold at %d" off) (Some off)
        (at
           (G_checked.fold buf ~offs ~lens ~init:()
              ~f:(fun () ~version:_ ~ihl:_ ~length:_ ~ttl:_ ~proto:_ -> ())));
      Alcotest.(check (option int))
        (Fmt.str "iter at %d" off) (Some off)
        (at
           (Result.map_error
              (fun e -> (e, ()))
              (G_checked.iter buf ~offs ~lens
                 ~f:(fun ~version:_ ~ihl:_ ~length:_ ~ttl:_ ~proto:_ -> ()))));
      Alcotest.(check (option int))
        (Fmt.str "reduction at %d" off)
        (Some off)
        (at (G_checked.stats buf ~offs ~lens)))
    [ min_int; -20; -1 ]

(* A record that does not fit reports the first field in order that fails a
   check where it fits, before the end of input, as the validator 3d.exe
   generates does: the constraint of [Checked]'s [Length], which reads [IHL],
   is checked with [Length]. The generated module answers what the codec does. *)
let test_short_faults () =
  let error = function
    | Ok _ -> "ok"
    | Error (e : Error.t) -> Fmt.str "%a" Error.pp e
  in
  List.iter
    (fun (s, expected) ->
      let buf = Bytes.of_string s in
      let check name got =
        Alcotest.(check string) (Fmt.str "%s %S" name s) expected got
      in
      check "codec decode" (error (Codec.decode Schemas.checked buf ~off:0));
      check "codec check" (error (View.check Schemas.checked buf ~off:0));
      check "generated decode" (error (G_checked.decode buf ~off:0));
      check "generated check" (error (G_checked.check buf ~off:0)))
    [
      ("\x55", "Version@0: field constraint violated (value 5)");
      ("\x45\x00\x00\x00", "Length@1: field constraint violated (value 0)");
      ("\x45\x00\x50\x00", "TTL@3: field constraint violated (value 0)");
      ("\x45\x00\x50\x01", "@0: unexpected EOF: expected 5 bytes, got 4");
      ("\x45\x00\x00\x00\x00", "Length@1: field constraint violated (value 0)");
    ]

(* The constraint of a bitfield is checked with it, before the constraint of a
   later bitfield of the same word, whether the record fits or not. *)
let test_where_bits () =
  let error = function
    | Ok _ -> "ok"
    | Error (e : Error.t) -> Fmt.str "%a" Error.pp e
  in
  List.iter
    (fun (s, expected) ->
      let buf = Bytes.of_string s in
      let check name got =
        Alcotest.(check string) (Fmt.str "%s %S" name s) expected got
      in
      check "codec decode" (error (Codec.decode Schemas.where_bits buf ~off:0));
      check "codec check" (error (View.check Schemas.where_bits buf ~off:0));
      check "generated decode" (error (G_where_bits.decode buf ~off:0));
      check "generated check" (error (G_where_bits.check buf ~off:0)))
    [
      ("\xff", "A@0: field constraint violated (value 15)");
      ("\xff\x00\x00", "A@0: field constraint violated (value 15)");
      ("\x0f", "B@0: field constraint violated (value 15)");
      ("\x0f\x00\x00", "B@0: field constraint violated (value 15)");
    ]

(* A record cut short reports a check that fails on a field it holds where
   that field fits, as 3D checks a struct field by field, whether the record
   follows a span or fills a region; an optional record of fixed size is an
   array of its size to 3D, which reports the end of input first. *)
let test_cut_subs () =
  let error = function
    | Ok _ -> "ok"
    | Error (e : Error.t) -> Fmt.str "%a" Error.pp e
  in
  let run name codec decode check cases =
    List.iter
      (fun (s, expected) ->
        let buf = Bytes.of_string s in
        let same what got =
          Alcotest.(check string) (Fmt.str "%s %s %S" name what s) expected got
        in
        same "codec decode" (error (Codec.decode codec buf ~off:0));
        same "codec check" (error (View.check codec buf ~off:0));
        same "generated decode" (error (decode buf ~off:0));
        same "generated check" (error (check buf ~off:0)))
      cases
  in
  let bad = "\x00\x00\x01\x00\x07" and good = "\x00\x00\x01\x00\x08" in
  run "plain" Schemas.cut_plain G_cut_plain.decode
    (fun b ~off -> G_cut_plain.check b ~off)
    [
      (bad, "X.B@3: field constraint violated (value 7)");
      (good, "@0: unexpected EOF: expected 7 bytes, got 5");
    ];
  run "gated" Schemas.cut_gated G_cut_gated.decode
    (fun b ~off -> G_cut_gated.check b ~off)
    [
      (bad, "X@1: unexpected EOF: expected 6 bytes, got 4");
      (good, "X@1: unexpected EOF: expected 6 bytes, got 4");
    ];
  run "region" Schemas.cut_region G_cut_region.decode
    (fun b ~off -> G_cut_region.check b ~off)
    [
      (bad, "X.B@3: field constraint violated (value 7)");
      (good, "X@1: unexpected EOF: expected 6 bytes, got 4");
    ]

(* A frame of 4 bytes holding [n], then [rest]. *)
let frame n rest =
  let b = Bytes.create (4 + String.length rest) in
  Bytes.set_int32_be b 0 n;
  Bytes.blit_string rest 0 b 4 (String.length rest);
  b

(* The fold of a generated module, [fold b ~off ~len], against the codec on
   every window of [buf] from offset 0: it passes iff [Codec.decode] accepts
   the window, and hands [f] what [project] reads of the record decoded. *)
let check_fold codec ~project ~fold buf =
  for len = 0 to Bytes.length buf do
    let want =
      match Codec.decode codec (Bytes.sub buf 0 len) ~off:0 with
      | Ok r -> Some (project r)
      | Error _ -> None
    in
    Alcotest.(check (option (list int)))
      (Fmt.str "%S, window %d" (Bytes.to_string buf) len)
      want (fold buf ~off:0 ~len)
  done

(* The one answer of a fold on the frame of [len] bytes at [off], whose [f]
   conses [Some] of the fields and [invalid] [None]. *)
let one fold buf ~off ~len =
  match
    fold buf ~offs:[| off |] ~lens:[| len |] ~invalid:(fun acc -> None :: acc)
  with
  | Ok [ answer ] -> answer
  | Ok answers ->
      Alcotest.failf "%d answers for one record" (List.length answers)
  | Error (e, _) -> Alcotest.failf "an error with invalid: %a" Error.pp e

let u32 = UInt32.to_int
let u8 = UInt8.to_int
let opt = Option.fold ~none:(-1) ~some:u8

(* The scanner accepts what the codec accepts when a condition, size or check
   computes near the top of its type. *)
let test_scan_overflow () =
  let sized =
    one (fun buf ~offs ~lens ~invalid ->
        S_sized.fold buf ~offs ~lens ~invalid ~init:[] ~f:(fun acc ~n ~tail ->
            Some [ u32 n; u8 tail ] :: acc))
  and overflow =
    one (fun buf ~offs ~lens ~invalid ->
        S_overflow.fold buf ~offs ~lens ~invalid ~init:[]
          ~f:(fun acc ~a ~hi ~lo ~b ~c ->
            Some [ u32 a; hi; lo; u32 b; u32 c ] :: acc))
  in
  List.iter
    (fun n ->
      List.iter
        (fun rest ->
          check_fold Schemas.sized
            ~project:(fun (n, _, tail) -> [ u32 n; u8 tail ])
            ~fold:sized (frame n rest);
          check_fold Schemas.overflow
            ~project:(fun (a, hi, lo, b, c) -> [ u32 a; hi; lo; u32 b; u32 c ])
            ~fold:overflow (frame n rest))
        [ ""; "\001"; "\001\002"; "abcdefghij"; String.make 40 '\255' ])
    [ 0l; 1l; 2l; 3l; 6l; 46341l; 0x5a827999l; 0x7fffffffl; -1l ]

(* A condition that facts decide is still evaluated where the codec
   evaluates it: when [x = 4] holds, [n * n > max_int && x = 3] is false. *)
let test_scan_skipped () =
  let skipped =
    one (fun buf ~offs ~lens ~invalid ->
        S_skipped.fold buf ~offs ~lens ~invalid ~init:[]
          ~f:(fun acc ~n ~x ~a ~b -> Some [ u32 n; u8 x; opt a; opt b ] :: acc))
  in
  List.iter
    (fun n ->
      List.iter
        (fun x ->
          List.iter
            (fun rest ->
              check_fold Schemas.skipped
                ~project:(fun (n, x, a, b) -> [ u32 n; u8 x; opt a; opt b ])
                ~fold:skipped
                (frame n (String.make 1 (Char.chr x) ^ rest)))
            [ ""; "\007"; "\007\008" ])
        [ 3; 4; 5 ])
    [ 0l; 1l; 46341l; 0x5a827999l; 0x7fffffffl; -1l ]

(* A fold over a record whose elements hold a byte_array_where accepts what
   the codec accepts: each byte of each element passes its condition, and
   the elements fill their bytes. *)
let test_scan_elems_where () =
  let fold =
    one (fun buf ~offs ~lens ~invalid ->
        S_elems_where.fold buf ~offs ~lens ~invalid ~init:[]
          ~f:(fun acc ~named ~closing -> Some [ u8 named; u8 closing ] :: acc))
  in
  List.iter
    (fun s ->
      check_fold Schemas.elems_where
        ~project:(fun (r : Schemas.elems_where) -> [ u8 r.named; u8 r.closing ])
        ~fold (Bytes.of_string s))
    [
      "\008abc\001xyz\002ABC\003 ~!\004\x55";
      "\008abc\001x\x7fz\002ABC\003 ~!\004\x55";
      "\008abc\001xyz\002A\x1fC\003 ~!\004\x55";
      "\004abc\001xyz\002ABC\003\x55";
      "\006abc\001xyz\002ABC\003 ~\x55";
      "\000\000bc\001xyz\002\x55";
    ]

(* A fold over a record whose elements hold arrays accepts what the codec
   accepts: each element of each array an element holds passes its checks,
   and the elements fill their bytes. *)
let test_scan_elems_nested () =
  let fold =
    one (fun buf ~offs ~lens ~invalid ->
        S_elems_nested.fold buf ~offs ~lens ~invalid ~init:[]
          ~f:(fun acc ~rowed ~final -> Some [ u8 rowed; u8 final ] :: acc))
  in
  let row1 = "\001\x0a\x64\001\002\005\x00\x07"
  and row2 = "\002\x20\x30\003\001\006\x03\xe7"
  and row3 = "\003\x11\x12\002\002\009\x00\x01" in
  List.iter
    (fun s ->
      check_fold Schemas.elems_nested
        ~project:(fun (r : Schemas.elems_nested) -> [ u8 r.rowed; u8 r.final ])
        ~fold (Bytes.of_string s))
    [
      "\008" ^ row1 ^ row2 ^ row3 ^ "\x55";
      "\000" ^ row1 ^ row2 ^ "\x55";
      "\016" ^ row1 ^ row2 ^ row3 ^ row1 ^ "\x55";
      "\008" ^ row1 ^ "\002\x09" ^ String.sub row2 2 6 ^ row3 ^ "\x55";
      "\008" ^ row1 ^ row2 ^ "\003\x11\x12\002\004" ^ String.sub row3 5 3
      ^ "\x55";
      "\008" ^ row1 ^ row2 ^ "\003\x11\x12\002\002\009\x04\x00\x55";
      "\004" ^ row1 ^ row2 ^ "\x55\x55\x55\x55\x55";
      "\008" ^ row1 ^ row2 ^ "\003";
    ]

(* Generating code for a prefix takes time in its number of fields, whatever
   its size in bytes. *)
let test_huge_prefix () =
  let array =
    Codec.v "HugeArray"
      (fun flag _ tail -> (flag, tail))
      Codec.
        [
          Field.v "Flag" uint8 $ fst;
          ( Field.v "Body" (byte_array ~size:(int (0xFFFF_FFFF - 8))) $ fun _ ->
            "" );
          Field.v "Tail" uint8 $ snd;
        ]
  in
  ignore (ml array : string);
  let huge =
    one (fun buf ~offs ~lens ~invalid ->
        S_huge.fold buf ~offs ~lens ~invalid ~init:[] ~f:(fun acc ~flag ~tail ->
            Some [ u8 flag; u8 tail ] :: acc))
  in
  List.iter
    (fun s ->
      check_fold Schemas.huge
        ~project:(fun (flag, _, tail) -> [ u8 flag; u8 tail ])
        ~fold:huge (Bytes.of_string s))
    [ ""; "\001"; "\001\002"; String.make 64 '\001' ]

(* A codec whose constant offsets overflow the native int holds more than any
   buffer: it is refused when built, by the codec and so by the generator. *)
let test_scan_deep () =
  List.iter
    (fun (depth, big) ->
      match scanner (Schemas.deep depth big) with
      | _ -> Alcotest.failf "deep %d %d: scanner generated" depth big
      | exception Invalid_argument _ -> ())
    [ (32, Sys.max_string_length - 1); (3, Sys.max_string_length / 2) ]

(* Optional fields are written once each: the code after one is joined, or
   copied into its branches only while it is short, holds no optional field
   and the copies on a path stay few, and an output under more than
   [Plan.slot_depth] of them is bound once, so the code grows linearly with
   the number of optional fields, in a run or nested, whatever it hands out.
   The test codecs nest a record per field and their output names lengthen:
   lines and words, not bytes, measure the code, a word being a run of
   letters, digits and underscores, which a long line cannot hide. The fold
   writes three walks, of a record, of a frame of [fold_frames] and of a frame
   of [fold_index], each cut into a function where a record starts, and
   inside a record at places that move by a few lines as it grows. *)
let lines s = List.length (String.split_on_char '\n' s)

let words s =
  let word = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let n = ref 0 and inside = ref false in
  String.iter
    (fun c ->
      if word c && not !inside then incr n;
      inside := word c)
    s;
  !n

(* [n] optional fields nested inside each other, a fold of every field.
   Each target writes the walks of [fold_step], [fold_step_frames] and
   [fold_step_index], whose loops walk a frame through functions cut out of
   it, [fold_step_seq], which walks the records back to back, and [fold],
   which places the records. Past the first four levels, whose outputs are
   immutable, a level costs a walk about 15 lines: its three slots, the bound
   checks and reads of its two prefixes, its presence, its join and the jumps
   to it, or the short code after it copied into its branches; and the four
   walks about 750 words on OCaml, 930 on OxCaml, whose arithmetic is spelled
   as calls: each call of [f] gives each field in its carrier, labelled, an
   option under a layer, and [iter] passes it on. [pp] prints the three
   outputs of a level on three lines. *)
let nested_budget target n =
  match target with
  | `OCaml -> ((60 * n) + 160, (750 * n) + 740)
  | `OxCaml -> ((132 * n) + 72, (1386 * n) + 290)

(* The fold of [fields] over [c], the text [scanner] adds after the module
   [Wire_ocaml] writes of [c] without a fold, and that module, its views. A
   level of [gated] or [nested] costs the views a module of some 133 lines
   and 860 words, on either target: its type, an accessor per field, each of
   which tests the presence again and places the field after the optional
   one, a setter per field at a constant offset, the function that finds where
   the record ends, and its values: the record type and its printer,
   [of_view], [encode_at], [size], and the checks and the walk that find the
   codec's error, some 70 lines and 420 words of these. *)
let scan_and_views ~target ?fields c =
  let views = ml ~target c and src = scanner ~target ?fields c in
  if not (String.starts_with ~prefix:views src) then
    Alcotest.failf "a fold changes the views it is written after";
  let n = String.length views in
  (String.sub src n (String.length src - n), views)

let views_budget n = ((140 * n) + 120, (900 * n) + 400)

let test_size () =
  List.iter
    (fun (name, codec, fields) ->
      List.iter
        (fun target ->
          let size n =
            let scan, views = scan_and_views ~target ?fields (codec n) in
            let max_lines, max_words = views_budget n in
            if lines views > max_lines || words views > max_words then
              Alcotest.failf
                "%s: the views of %d optional fields: %d lines and %d words, \
                 over %d and %d"
                name n (lines views) (words views) max_lines max_words;
            lines scan
          in
          let s8 = size 8 and s16 = size 16 and s32 = size 32 in
          if s32 - s16 > (2 * (s16 - s8)) + 6 then
            Alcotest.failf
              "%s, %s: 8, 16 and 32 optional fields: %d, %d and %d lines" name
              (if target = `OCaml then "OCaml" else "OxCaml")
              s8 s16 s32;
          if s32 > 160 * 32 then
            Alcotest.failf "%s: 32 optional fields: %d lines" name s32)
        [ `OCaml; `OxCaml ])
    [
      ("in a run", Schemas.gated, None);
      ("in a run, checks only", Schemas.gated, Some []);
      ("nested, checks only", Schemas.nested, Some []);
      ("nested", Schemas.nested, None);
    ];
  List.iter
    (fun (target, name) ->
      List.iter
        (fun n ->
          let src, _ = scan_and_views ~target (Schemas.nested n) in
          let max_lines, max_words = nested_budget target n in
          if lines src > max_lines || words src > max_words then
            Alcotest.failf
              "%s: %d nested optional fields, every output: %d lines and %d \
               words, over %d and %d"
              name n (lines src) (words src) max_lines max_words)
        [ 8; 16; 32; 64 ])
    [ (`OCaml, "OCaml"); (`OxCaml, "OxCaml") ]

(* The fold of nested optional fields, each field under a layer an option:
   on one frame, in slots and in frames of an index, it gives the same sums,
   a frame with no optional field zeros and one with all twelve levels a one
   for each of its 24 fields. A refused frame stops the fold where it is not
   given [invalid], with the error of its window, and offsets and lengths of
   two lengths are refused. *)
let test_nested_fold () =
  let stride = 32 and frames = 4096 in
  let len = stride * frames in
  let buf =
    Bytes.init len (fun i ->
        if i < stride then '\000'
        else if i < 2 * stride then '\001'
        else Char.chr (Random.State.int rand 2))
  in
  let v x = UInt8.to_int x in
  let o = function Some x -> v x | None -> 0 in
  let f acc ~tag:t0 ~inner_tag:t1 ~inner_inner_tag:t2 ~inner_inner_inner_tag:t3
      ~inner_inner_inner_inner_tag:t4 ~inner_inner_inner_inner_inner_tag:t5
      ~inner_inner_inner_inner_inner_inner_tag:t6
      ~inner_inner_inner_inner_inner_inner_inner_tag:t7
      ~inner_inner_inner_inner_inner_inner_inner_inner_tag:t8
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_tag:t9
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_tag:t10
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_tag:t11
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_after:
        a11
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_inner_after:a10
      ~inner_inner_inner_inner_inner_inner_inner_inner_inner_after:a9
      ~inner_inner_inner_inner_inner_inner_inner_inner_after:a8
      ~inner_inner_inner_inner_inner_inner_inner_after:a7
      ~inner_inner_inner_inner_inner_inner_after:a6
      ~inner_inner_inner_inner_inner_after:a5 ~inner_inner_inner_inner_after:a4
      ~inner_inner_inner_after:a3 ~inner_inner_after:a2 ~inner_after:a1
      ~after:a0 =
    acc + v t0 + o t1 + o t2 + o t3 + o t4 + o t5 + o t6 + o t7 + o t8 + o t9
    + o t10 + o t11 + o a11 + o a10 + o a9 + o a8 + o a7 + o a6 + o a5 + o a4
    + o a3 + o a2 + o a1 + v a0
  in
  let invalid acc = acc - 1 in
  let ok = function
    | Ok n -> n
    | Error (e, _) -> Alcotest.failf "fold: %a" Error.pp e
  in
  let one off =
    ok
      (S_nested.fold buf ~offs:[| off |] ~lens:[| stride |] ~invalid ~init:0 ~f)
  in
  Alcotest.(check int) "no optional field" 0 (one 0);
  Alcotest.(check int) "every optional field" 24 (one stride);
  let each =
    let acc = ref 0 in
    for i = 0 to frames - 1 do
      acc := !acc + one (i * stride)
    done;
    !acc
  in
  Alcotest.(check int)
    "one by one and in slots" each
    (ok (S_nested.fold buf ~stride ~invalid ~init:0 ~f));
  let offs = Array.init frames (fun i -> i * stride)
  and lens = Array.make frames stride in
  Alcotest.(check int)
    "one by one and in an index" each
    (ok (S_nested.fold buf ~offs ~lens ~invalid ~init:0 ~f));
  (match S_nested.fold buf ~offs ~lens:[| stride |] ~invalid ~init:0 ~f with
  | _ -> Alcotest.fail "offs and lens of different lengths"
  | exception Invalid_argument _ -> ());
  let short = Bytes.make 1 '\001' in
  match S_nested.fold short ~init:0 ~f with
  | Error (e, 0) ->
      Alcotest.(check bool)
        "the error of the window" true
        (Error.equal e (Result.get_error (S_nested.check short ~off:0)))
  | _ -> Alcotest.fail "a refused record stops the fold back to back"

(* A fold over fields that are no option allocates nothing, beyond the floats
   of the measure, on frames in slots and in an index. Dune's dev profile
   compiles wire.runtime [-opaque], so its 64-bit load returns a boxed
   [int64]: there only the answers are checked. *)
let test_fold_no_alloc () =
  let size = Codec.min_size Schemas.checked and frames = 4096 in
  let buf = Bytes.make (size * frames) '\000' in
  for i = 0 to frames - 1 do
    fix_checked buf (i * size);
    Bytes.set_uint16_be buf ((i * size) + 1) 20
  done;
  let f acc ~version ~ihl ~length ~ttl ~proto =
    acc + version + ihl + UInt16.to_int length + UInt8.to_int ttl
    + UInt8.to_int proto
  in
  let measured what g =
    let before = Gc.minor_words () in
    let v = Sys.opaque_identity (g ()) in
    let words = Gc.minor_words () -. before in
    if words >= 64. && not Boxed_loads.v then
      Alcotest.failf "%s: %.0f words allocated over %d frames" what words frames;
    v
  in
  let offs = Array.init frames (fun i -> i * size)
  and lens = Array.make frames size in
  let invalid acc = acc in
  let slots = measured "slots" (fun () -> G_checked.fold buf ~init:0 ~f) in
  let index =
    measured "index" (fun () ->
        G_checked.fold buf ~offs ~lens ~invalid ~init:0 ~f)
  in
  match (slots, index) with
  | Ok a, Ok b ->
      Alcotest.(check int) "back to back and in an index" a b;
      if a <= 0 then Alcotest.fail "no record passed"
  | _ -> Alcotest.fail "a refused record"

let refused what generate =
  match generate () with
  | _ -> Alcotest.failf "%s: generated" what
  | exception Invalid_argument _ -> ()

let test_scanner_refusals () =
  let pair n1 n2 =
    Codec.v "Pair"
      (fun a b -> (a, b))
      Codec.[ Field.v n1 uint8 $ fst; Field.v n2 uint8 $ snd ]
  in
  (* A fold names each field by its path: one that names no field, a field
     no fold reads or goes through a field that holds no record is refused,
     naming the path, and so are two paths [f] would take under one label. *)
  let refused_path what make needle =
    match make () with
    | _ -> Alcotest.failf "%s: written" what
    | exception Invalid_argument msg ->
        Alcotest.(check bool) (what ^ ": " ^ msg) true (contains msg needle)
  in
  let fold c paths () = Wire_ocaml.(v ~folds:[ Wire_gen.fold_paths paths ] c) in
  refused_path "an unknown field" (fold (pair "a" "b") [ "c" ]) "\"c\"";
  refused_path "through a byte" (fold (pair "a" "b") [ "a.b" ]) "\"a.b\"";
  refused_path "an empty path" (fold (pair "a" "b") [ "" ]) "\"\"";
  refused_path "a field of bytes"
    (fold Packet_stack.capture [ "dst" ])
    "\"dst\"";
  refused_path "a field holding a record"
    (fold Packet_stack.capture [ "ipv4.tcp" ])
    "\"ipv4.tcp\"";
  refused_path "two paths of one label" (fold (pair "a" "b") [ "a"; "a" ]) "~a";
  (* A fold's fields are those [Codec.View.fold] takes: one of another
     codec, of bytes or holding a record is refused when the module is
     declared, naming the field, and so are two that give one label. *)
  let a = Field.v "a" uint8 and b = Field.v "b" uint8 in
  let a_f = Codec.(a $ fst) and b_f = Codec.(b $ snd) in
  let ab = Codec.v "Pair" (fun a b -> (a, b)) Codec.[ a_f; b_f ] in
  let typed c fields () = Wire_ocaml.(v ~folds:[ Wire_gen.fold fields ] c) in
  refused_path "a field of another codec"
    (typed (pair "a" "b") Codec.[ a_f ])
    "does not belong";
  refused_path "two fields of one label" (typed ab Codec.[ a_f; a_f ]) "~a";
  let bytes_f = Codec.(Field.v "raw" (byte_array ~size:(int 2)) $ snd) in
  let with_bytes =
    Codec.v "Raw" (fun a r -> (a, r)) Codec.[ Codec.(a $ fst); bytes_f ]
  in
  refused_path "a field of bytes" (typed with_bytes Codec.[ bytes_f ]) "\"raw\"";
  refused_path "a field holding a record"
    (typed Packet_stack.capture Codec.[ Packet_stack.capture_ipv4 ])
    "\"ipv4\"";
  (* Each fold has a name of its own, a value name the module does not
     define. *)
  let named folds () = Wire_ocaml.(v ~folds ab) in
  let f = Codec.[ a_f ] in
  refused_path "two folds of one name"
    (named Wire_gen.[ fold f; fold f ])
    "\"fold\"";
  refused_path "a fold named as a value of the module"
    (named Wire_gen.[ fold ~name:"check" f ])
    "\"check\"";
  refused_path "a fold named as a keyword"
    (named Wire_gen.[ fold ~name:"method" f ])
    "\"method\"";
  refused_path "a fold named as no value"
    (named Wire_gen.[ fold ~name:"Fold" f ])
    "\"Fold\"";
  refused_path "a fold named as the walk of another"
    (named Wire_gen.[ fold ~name:"count" f; fold ~name:"count_step" f ])
    "count_step";
  let src =
    Wire_ocaml.(to_ml (v ~folds:Wire_gen.[ fold f; fold ~name:"count" f ] ab))
  in
  List.iter
    (fun (what, needle) ->
      Alcotest.(check bool) what true (contains src needle))
    [
      ("the fold", "let[@inline] fold (type a) ");
      ("the fold count", "let[@inline] count (type a) ");
      ("the walk of count", "count_step");
    ];
  Alcotest.(check bool)
    "a fold of no field" true
    (contains (scanner ~fields:[] (pair "a" "b")) "let[@inline] fold ");
  Alcotest.(check bool)
    "a fold calls f" true
    (contains (scanner (pair "a" "b")) "f init");
  Alcotest.(check bool)
    "no fold by default" false
    (contains (ml Schemas.sized) "~init");
  Alcotest.(check (list (pair string bool)))
    "outputs"
    [ ("n", false); ("body_present", true); ("tail", false) ]
    (Wire_ocaml.outputs Schemas.sized)

(* Every output is named by the labels on its path, never by a variable of
   the plan. A codec's fields are all named; the anonymous fields of a 3D
   struct reach a codec only inside a struct type, which the scanner
   refuses. *)
let test_scanner_outputs () =
  let inner =
    Codec.v "Inner"
      (fun a b -> (a, b))
      Codec.[ Field.v "a" uint8 $ fst; Field.v "b" uint8 $ snd ]
  in
  let tag = Field.v "tag" uint8 in
  let outer =
    Codec.v "Outer"
      (fun t x y -> (t, x, y))
      Codec.
        [
          (tag $ fun (t, _, _) -> t);
          ( Field.optional "x"
              ~present:Expr.(Field.ref tag = int 1)
              (codec inner)
          $ fun (_, x, _) -> x );
          ( Field.v "y" (nested_at_most ~size:(int 4) (codec inner))
          $ fun (_, _, y) -> y );
        ]
  in
  Alcotest.(check (list (pair string bool)))
    "outputs"
    [
      ("tag", false);
      ("x_present", true);
      ("x_a", false);
      ("x_b", false);
      ("y_a", false);
      ("y_b", false);
    ]
    (Wire_ocaml.outputs outer);
  (* A field under a layer is an option, whether the layer is optional or
     not, as [Codec.( / )] types it. *)
  let intf =
    Wire_ocaml.(
      to_mli (v ~folds:[ Wire_gen.fold_paths [ "tag"; "x.a"; "y.b" ] ] outer))
  in
  Alcotest.(check bool)
    "f takes the fields labelled by their paths" true
    (contains intf
       "f:('a -> tag:Wire_runtime.UInt8.t -> x_a:Wire_runtime.UInt8.t option \
        -> y_b:Wire_runtime.UInt8.t option -> 'a)");
  let padded =
    Wire.Private.Everparse.Raw.(
      struct_ "Padded" [ anon_field uint8; field "z" uint8 ])
  in
  let holder =
    Codec.v "Holder" Fun.id
      Codec.
        [ Field.v "h" (Wire.Private.Everparse.Raw.struct_typ padded) $ Fun.id ]
  in
  refused "an anonymous field in a struct type" (fun () ->
      Wire_ocaml.outputs holder);
  refused "an anonymous field in a struct type, scanner" (fun () ->
      scanner holder)

(* Code whose values all fit 31 bits loads on every target; code holding a
   wider one checks the int size when it loads. *)
let test_portable () =
  let one t =
    Codec.v "One" Fun.id
      Codec.
        [
          Field.v "x" t ~where:(fun x ->
              Expr.(Field.ref x + int 0x3FFF_FF00 >= int 0))
          $ Fun.id;
        ]
  in
  let guarded src = contains src "Sys.int_size <= 32" in
  Alcotest.(check bool) "u8 plus 2^30 - 256" false (guarded (ml (one uint8)));
  Alcotest.(check bool) "u16 plus 2^30 - 256" true (guarded (ml (one uint16be)));
  Alcotest.(check bool) "u8 scanner" false (guarded (scanner (one uint8)));
  Alcotest.(check bool) "u16 scanner" true (guarded (scanner (one uint16be)))

(* The decisions the scanner of [Packet_stack.codec] takes, on each target,
   read in the code it writes: the IPv4 header's two bitfields tested as one
   range of their byte, the IPv4 options' bound left to the check of the bytes
   after them, the payload's bound checked once before the dispatch on the
   protocol and hoisted in each case, the frame loop's shape, in the step
   functions the words the Ethernet and IPv4 headers share, and the TCP
   header's base. Writing it twice writes the same scanner. *)
let test_decisions () =
  let c = Packet_stack.codec in
  let src = scanner c and ox = scanner ~target:`OxCaml c in
  Alcotest.(check string) "the scanner is unchanged" src (scanner c);
  let has src what needle =
    Alcotest.(check bool) what true (contains src needle)
  and lacks src what needle =
    Alcotest.(check bool) what false (contains src needle)
  in
  has src "fold holds int64s" "(f3_ether_type : int64)";
  has src "Ethernet tested" "if ((len : int) < 14) then (invalid init) else";
  (* A frame of the loop is a window of [stride] bytes, which holds the
     Ethernet header: its walk, that of a frame known to hold it, reads it
     with no length to test it against. *)
  has src "Ethernet known in the frame loop"
    "if known then (let w12 = (Wire_runtime.Unchecked.i64be buf (base + 12)) in";
  has src "version and IHL as one range"
    "if (((bw : int64) < 69L) || ((bw : int64) > 79L)) then (invalid init)";
  has src "IPv4 options left to the next check"
    "let e = (34 + (Int64.to_int n_2)) in\nlet f17_ipv4_dst = ";
  (* The IPv4 destination, which both the dispatch and the code after it
     read, is loaded past the payload's check, with the fields the cases of
     the dispatch share; the end of the payload, which none reads, is not
     computed. *)
  has src "the payload checked once, before the dispatch"
    "if ((f9_ipv4_total_length : int64) > (Int64.sub (Int64.of_int len) 14L)) \
     then (invalid init) else\n\
     let f17_ipv4_dst = (Int64.logand (Int64.of_int32 \
     (Wire_runtime.Unchecked.i32be buf (off + 30))) 0xffffffffL) in\n";
  lacks src "the end of the payload not computed" "let _e_";
  has src "the payload's bound hoisted in a case"
    "let r_2 = (off + (Int64.to_int (Int64.shift_left f6_ipv4_ihl 2))) in\n\
     let n_2 = (Int64.sub f9_ipv4_total_length (Int64.shift_left f6_ipv4_ihl \
     2)) in\n\
     if ((n_2 : int64) < 20L) then (invalid init) else";
  has src "four frames an iteration"
    "(acc := (fold_step_index_frame buf ~length:length_2 ~known:true \
     ~base:base_3 ~stop:stride ~current:!acc \
     ~f14_ipv4_protocol:f14_ipv4_protocol_3";
  has src "their dispatch fields read ahead"
    "let f14_ipv4_protocol_3 = (Int64.of_int (Wire_runtime.Unchecked.u8 buf \
     (base_3 + 23))) in";
  has src "the short frames apart"
    "(acc := (fold_step_frames_short buf ~stride ~last ~off";
  has ox "four frames an iteration on OxCaml"
    "(acc <- (fold_step_index_frame buf ~length:length_2 ~known:true \
     ~base:base_3 ~stop:stride_word ~current:acc \
     ~f14_ipv4_protocol:f14_ipv4_protocol_3";
  has ox "their dispatch fields read ahead on OxCaml"
    "let f14_ipv4_protocol_0 = (U.shift_right_logical (U.of_int (L.u16le_at \
     buf (U.add base_0 #22L))) 8) in";
  has ox "the short frames inline on OxCaml"
    "if ((stride : int) < 34) then (while";
  lacks ox "no function of the short frames on OxCaml" "fold_step_frames_short";
  has src "the IPv4 header reads the word the Ethernet type is in"
    "let w12 = (Wire_runtime.Unchecked.i64be buf (base + 12)) in\n\
     let f3_ether_type = (Int64.shift_right_logical w12 48) in";
  has src "the IPv4 total length from that word"
    "let f9_ipv4_total_length = (Int64.logand (Int64.shift_right_logical w12 \
     16) 0xffffL) in";
  has src "the IPv4 header cut into a function of its own"
    "let[@inline always] step_ipv4 (type a) (buf : bytes) (off : int) (len : \
     int)";
  has src
    "the index loop, pipelined, the next frame's dispatch bytes read ahead"
    "let f14_ipv4_protocol_1_2 = (fold_step_index_ahead buf ~known:known_1_2 \
     base_1_2) in";
  has src "the index loop reads the protocol alone ahead"
    "if known then (Int64.of_int (Wire_runtime.Unchecked.u8 buf (base + 23))) \
     else";
  (* A known frame tests its Ethernet type on the bytes and reads it only
     where it is not IPv4: the index loop reads the protocol alone ahead. *)
  has ox "the index loop on OxCaml reads the protocol alone ahead"
    "let f14_ipv4_protocol_0 = (fold_step_index_ahead buf ~known:known_0 \
     base_0) in";
  lacks ox "the Ethernet type not read ahead" "#(f3_ether_type_0,";
  (* The TCP header starts at [ihl * 4 - 20] bytes from 34: its base is the
     term and the constant is in each load. *)
  has src "the TCP header's base" "i64be buf (r + 14)";
  has ox "the TCP header's base on OxCaml" "(L.i64be_at buf (U.add r #14L))";
  (* A codec the generator refuses has no scanner either. *)
  match scanner (Schemas.deep 32 (Sys.max_string_length - 1)) with
  | _ -> Alcotest.fail "the scanner of a refused codec"
  | exception Invalid_argument _ -> ()

(* The entry of a fold tests [len < 0] only when the walk does not start with
   the bound check of a prefix, which rejects a negative [len]. Neither it
   nor a frame loop tests [off] past the buffer: with [len] not negative,
   [len > length - off] rejects it. On OxCaml the entry tests the bounds as
   the sign of one [logor]. *)
let test_entry_bounds () =
  let entry ~len =
    if len then
      "if ((((off : int) < 0) || ((len : int) < 0)) || ((len : int) > (length \
       - off))) then"
    else "if (((off : int) < 0) || ((len : int) > (length_2 - off))) then"
  in
  let entries ~len = [ (`OCaml, entry ~len); (`OxCaml, entry ~len) ] in
  let pasts = [ "off > length ||"; "off > Bytes.length buf ||" ] in
  let bounds what c ~len =
    List.iter
      (fun (target, entry) ->
        let src = scanner ~target c in
        let what = what ^ if target = `OCaml then "" else " on OxCaml" in
        Alcotest.(check bool) (what ^ ": the entry") true (contains src entry);
        let other = List.assoc target (entries ~len:(not len)) in
        Alcotest.(check bool)
          (what ^ ": not the other entry")
          false (contains src other);
        List.iter
          (fun past ->
            Alcotest.(check bool)
              (what ^ ": no test of off past the buffer")
              false (contains src past))
          pasts)
      (entries ~len)
  in
  bounds "a walk that starts with a prefix" Packet_stack.codec ~len:false;
  let region =
    Codec.v "Region" Fun.id
      Codec.[ Field.v "a" (nested ~size:(int 4) uint32be) $ Fun.id ]
  in
  bounds "a walk that starts with a region" region ~len:true

(* A region's window holds the bytes the range of its size proves: in a region
   of constant size, the record it holds checks no bound and its exact end is
   not tested, while a region whose size a field gives checks both. *)
let test_constant_region () =
  let leaf = Codec.v "Leaf" Fun.id Codec.[ Field.v "v" uint32be $ Fun.id ] in
  let n = Field.v "n" uint8 in
  let constant =
    Codec.v "Constant"
      (fun t a -> (t, a))
      Codec.
        [
          Field.v "t" uint8 $ fst;
          Field.v "a" (nested ~size:(int 4) (codec leaf)) $ snd;
        ]
  in
  let sized =
    Codec.v "Sized"
      (fun t a -> (t, a))
      Codec.
        [ n $ fst; Field.v "a" (nested ~size:(Field.ref n) (codec leaf)) $ snd ]
  in
  (* The leaf takes 4 bytes of the region: a test of them is a test that the
     region's size is under 4. *)
  let leaf_tested = "if ((n_2 : int64) < 4L) then (invalid current) else" in
  Alcotest.(check bool)
    "the record in a constant region is known" false
    (contains (scanner constant) "< 4L) then");
  Alcotest.(check bool)
    "the record in a sized region is tested" true
    (contains (scanner sized) leaf_tested);
  Alcotest.(check bool)
    "a constant region's end is not tested" false
    (contains (scanner constant) "<> n) then (-1)");
  Alcotest.(check bool)
    "a sized region's end is tested" true
    (contains (scanner sized) "<> n_2) then (-1)")

(* A region whose contents load no byte leaves its bound to the check after
   it, which covers its bytes; one whose contents are read checks its own. *)
let test_region_left_to_next () =
  let size_f = Field.v "size" uint8 in
  let c =
    Codec.v "Exact"
      (fun size_f value tail -> (size_f, value, tail))
      Codec.
        [
          (size_f $ fun (x, _, _) -> x);
          ( Field.v "value" (nested ~size:(Field.ref size_f) uint16be)
          $ fun (_, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, x) -> x);
        ]
  in
  let checked = "if ((n : int64) > (Int64.of_int (len - 1))) then" in
  Alcotest.(check bool)
    "left to the next check when its contents are not read" true
    (contains
       (scanner ~fields:[ "tail" ] c)
       "(invalid current) else\n\
        let e = (1 + (Int64.to_int n)) in\n\
        if (((stop - e) : int) < 1)");
  Alcotest.(check bool)
    "checked when its contents are read" true
    (contains (scanner c) ("let n = f1_size in\n" ^ checked))

(* A backend sizes its ports from the plan's outputs: a signed field keeps its
   width on the wire and says it is signed, so a negative value survives. *)
let test_plan_signed_output () =
  let open Wire in
  let negative =
    Field.v "negative" int8 ~where:(fun x -> Expr.(Field.ref x < int 0))
  in
  let codec = Codec.v "NegativeOutput" Fun.id Codec.[ negative $ Fun.id ] in
  let output =
    match (Wire_ocaml.Plan.v codec).outputs with
    | [ output ] -> output
    | outputs -> Alcotest.failf "%d outputs, expected 1" (List.length outputs)
  in
  Alcotest.(check int) "wire width" 8 output.wire_width;
  Alcotest.(check bool) "signed" true output.signed;
  List.iter
    (fun value ->
      let bytes = Bytes.make 1 (Char.chr (value land 255)) in
      Alcotest.(check bool)
        (Fmt.str "%d accepted" value)
        true
        (Result.is_ok (Codec.decode codec bytes ~off:0)))
    [ -128; -1 ]

let suite =
  ( "wire_ocaml",
    [
      Alcotest.test_case "faults before the end of input" `Quick
        test_short_faults;
      Alcotest.test_case "where over a bitfield" `Quick test_where_bits;
      Alcotest.test_case "a record cut short" `Quick test_cut_subs;
      Alcotest.test_case "scanned arithmetic past the native int" `Quick
        test_scan_overflow;
      Alcotest.test_case "wide arithmetic in a condition the facts decide"
        `Quick test_scan_skipped;
      Alcotest.test_case "a fold over elements that hold a byte_array_where"
        `Quick test_scan_elems_where;
      Alcotest.test_case "a fold over elements that hold arrays" `Quick
        test_scan_elems_nested;
      Alcotest.test_case "offsets past the largest buffer" `Quick test_scan_deep;
      Alcotest.test_case "prefix of a huge fixed slice" `Quick test_huge_prefix;
      Alcotest.test_case "code size of optional fields" `Quick test_size;
      Alcotest.test_case "nested optional fields in a fold" `Quick
        test_nested_fold;
      Alcotest.test_case "a fold of plain fields allocates nothing" `Quick
        test_fold_no_alloc;
      Alcotest.test_case "scanner refusals" `Quick test_scanner_refusals;
      Alcotest.test_case "plan signed output" `Quick test_plan_signed_output;
      Alcotest.test_case "scanner outputs are label paths" `Quick
        test_scanner_outputs;
      Alcotest.test_case "portable when values fit 31 bits" `Quick test_portable;
      Alcotest.test_case "the scanner's decisions" `Quick test_decisions;
      Alcotest.test_case "the entry's bounds" `Quick test_entry_bounds;
      Alcotest.test_case "a region of constant size" `Quick test_constant_region;
      Alcotest.test_case "a region left to the next check" `Quick
        test_region_left_to_next;
      Alcotest.test_case "ipv4" `Quick test_ipv4;
      Alcotest.test_case "ipv4 record" `Quick test_ipv4_record;
      Alcotest.test_case "constraints, enum, where" `Quick test_checked;
      Alcotest.test_case "little-endian, signed, bitfields" `Quick test_mixed;
      Alcotest.test_case "under one word" `Quick test_small;
      Alcotest.test_case "byte arrays" `Quick test_eth;
      Alcotest.test_case "32-bit bitfields" `Quick test_wide;
      Alcotest.test_case "maps" `Quick test_mapped;
      Alcotest.test_case "write from the values" `Quick test_write_values;
      Alcotest.test_case "the digest sees sign, cases and layout" `Quick
        test_digest;
      Alcotest.test_case "negative literals" `Quick test_signed;
      Alcotest.test_case "adjacent fields" `Quick test_packed;
      Alcotest.test_case "errors in the codec's order" `Quick test_refined;
      Alcotest.test_case "overflowing arithmetic" `Quick test_overflow;
      Alcotest.test_case "remainders" `Quick test_remainder;
      Alcotest.test_case "bytes that each pass a condition" `Quick
        test_bytes_where;
      Alcotest.test_case "numbers" `Quick test_numbers;
      Alcotest.test_case "quotients and sizeof" `Quick test_quotients;
      Alcotest.test_case "a fold that rejects no record" `Quick
        test_fold_rejects_nothing;
      Alcotest.test_case "fields to the end and to a zero byte" `Quick
        test_tails;
      Alcotest.test_case "unsupported codecs are refused" `Quick test_refused;
      Alcotest.test_case "clashing names are labelled apart" `Quick test_clash;
      Alcotest.test_case "no literal needs more than 31 bits" `Quick
        test_narrow_ints;
      Alcotest.test_case "view at an offset" `Quick test_view;
      Alcotest.test_case "failed views share nothing" `Quick test_failed_views;
      Alcotest.test_case "negative offsets are the end of input" `Quick
        test_negative_offsets;
    ] )
