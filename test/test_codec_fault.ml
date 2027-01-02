(* EverParse checks a record field by field: each field must fit, then meet
   its refinement, before the next one is read. The first field that fails
   names the error, even when a later field runs past the end of the input,
   as the validators 3d.exe generates from these codecs answer. *)

open Wire

let summary (e : Error.t) =
  let where = Fmt.str "%s@%d" (String.concat "." e.field) e.at in
  match e.kind with
  | Unexpected_eof _ -> "eof"
  | Constraint_failed { which = Field; _ } -> where ^ " field"
  | Constraint_failed { which = Where; _ } -> where ^ " where"
  | Constraint_failed { which = Action | Per_byte; _ } -> where ^ " other"
  | Invalid_enum _ -> where ^ " enum"
  | kind -> Fmt.str "%s %a" where Error.pp_kind kind

let result = function Ok _ -> "ok" | Error e -> summary e

let check ?env codec bytes expected =
  let buf = Bytes.of_string bytes in
  let name = Fmt.str "%S" bytes in
  Alcotest.(check string)
    (name ^ " decode") expected
    (result (Codec.decode ?env codec buf ~off:0));
  Alcotest.(check string)
    (name ^ " validate") expected
    (result (View.check ?env codec buf ~off:0))

let le10 s = Expr.(s <= int 10)

let first =
  Codec.make "First"
    (fun x y z -> (x, y, z))
    Codec.
      [
        ( Field.make "x" ~where:(fun f -> le10 (Field.ref f)) uint8
        $ fun (x, _, _) -> x );
        (Field.make "y" uint8 $ fun (_, y, _) -> y);
        (Field.make "z" uint16be $ fun (_, _, z) -> z);
      ]

let test_first_field () =
  check first "\x0b" "x@0 field";
  check first "\x0b\x00\x00" "x@0 field";
  check first "\x0b\x00\x00\x00" "x@0 field";
  check first "\x01\x00" "eof"

let middle =
  Codec.make "Middle"
    (fun y x w -> (y, x, w))
    Codec.
      [
        (Field.make "y" uint16be $ fun (y, _, _) -> y);
        ( Field.make "x" ~where:(fun f -> le10 (Field.ref f)) uint8
        $ fun (_, x, _) -> x );
        (Field.make "w" uint32be $ fun (_, _, w) -> w);
      ]

let test_middle_field () =
  check middle "\x00\x00\x0b" "x@2 field";
  check middle "\x00\x00\x0b\x00" "x@2 field";
  check middle "\x00" "eof";
  check middle "\x00\x00" "eof"

let f_a = Field.make "a" uint8

let dependent =
  Codec.make "Dependent"
    (fun a b c -> (a, b, c))
    Codec.
      [
        (f_a $ fun (a, _, _) -> a);
        ( Field.make "b"
            ~where:(fun s -> Expr.(Field.ref s <= Field.ref f_a))
            uint8
        $ fun (_, b, _) -> b );
        (Field.make "c" uint32be $ fun (_, _, c) -> c);
      ]

let test_dependent () = check dependent "\x01\x05" "b@1 field"

let bitfields =
  Codec.make "Bitfields"
    (fun a b c -> (a, b, c))
    Codec.
      [
        ( Field.make "a"
            ~where:(fun s -> Expr.(Field.ref s <= int 3))
            (bits ~width:4 U8)
        $ fun (a, _, _) -> a );
        (Field.make "b" (bits ~width:4 U8) $ fun (_, b, _) -> b);
        (Field.make "c" uint16be $ fun (_, _, c) -> c);
      ]

let test_bitfield () =
  check bitfields "\xf0" "a@0 field";
  check bitfields "\x0f" "eof"

let outer =
  Codec.make "Outer"
    (fun h t -> (h, t))
    Codec.[ Field.make "h" (codec first) $ fst; Field.make "t" uint8 $ snd ]

let test_sub_codec () =
  check outer "\x0b" "h.x@0 field";
  check outer "\x0b\x00\x00\x00" "h.x@0 field";
  check outer "\x01\x00\x00\x00" "eof"

let f_len = Field.make "len" uint8

let before_span =
  Codec.make "BeforeSpan"
    (fun l x b -> (l, x, b))
    Codec.
      [
        (f_len $ fun (l, _, _) -> l);
        ( Field.make "x" ~where:(fun f -> le10 (Field.ref f)) uint8
        $ fun (_, x, _) -> x );
        ( Field.make "b" (byte_array ~size:(Field.ref f_len)) $ fun (_, _, b) ->
          b );
      ]

let test_before_span () =
  check before_span "\x05\x0b" "x@1 field";
  check before_span "\x05\x0b\x00" "x@1 field";
  check before_span "\x05\x01\x00" "eof"

let f_size = Field.make "len" ~where:(fun f -> le10 (Field.ref f)) uint8

let sized =
  Codec.make "Sized"
    (fun l b -> (l, b))
    Codec.
      [
        f_size $ fst; Field.make "b" (byte_array ~size:(Field.ref f_size)) $ snd;
      ]

let test_size_field () =
  check sized "\xff\x00\x00\x00" "len@0 field";
  check sized "\x0b" "len@0 field";
  check sized "\x05\x00" "eof"

let enum_first =
  Codec.make "EnumFirst"
    (fun k v -> (k, v))
    Codec.
      [
        Field.make "k" (enum "K" [ ("A", 1); ("B", 2) ] uint8) $ fst;
        Field.make "v" uint32be $ snd;
      ]

let test_enum () =
  check enum_first "\x07" "k@0 enum";
  check enum_first "\x07\x00\x00" "k@0 enum"

let f_flag = Field.make "flag" uint8

let gated =
  Codec.make "Gated"
    (fun f o t -> (f, o, t))
    Codec.
      [
        (f_flag $ fun (f, _, _) -> f);
        ( Field.optional "o"
            ~present:Expr.(Field.ref f_flag <> int 0)
            (codec first)
        $ fun (_, o, _) -> o );
        (Field.make "t" uint8 $ fun (_, _, t) -> t);
      ]

(* 3D sizes the optional record's region first, so a region that does not fit
   is the error, whatever the bytes in it. *)
let test_optional () =
  check gated "\x01\x0b" "eof";
  check gated "\x01\x0b\x00\x00\x00" "o.x@1 field"

let f_w = Field.make "w" ~where:(fun w -> le10 (Field.ref w)) uint8

let where_field =
  Codec.make "WhereField"
    (fun w y -> (w, y))
    Codec.[ f_w $ fst; Field.make "y" uint32be $ snd ]

(* A predicate over fields is the refinement of the last field it reads. *)
let test_where_field () =
  check where_field "\x0b" "w@0 field";
  check where_field "\x0b\x00" "w@0 field";
  check where_field "\x01\x00" "eof"

(* The predicate is the refinement of [w], so a later field's own constraint
   is not reached when it fails, whatever the length of the input. *)
let where_then_field =
  Codec.make "WhereThenField"
    (fun w x y -> (w, x, y))
    Codec.
      [
        (f_w $ fun (w, _, _) -> w);
        ( Field.make "x" ~where:(fun f -> le10 (Field.ref f)) uint8
        $ fun (_, x, _) -> x );
        (Field.make "y" uint32be $ fun (_, _, y) -> y);
      ]

let test_where_then_field () =
  check where_then_field "\x0b\x0b\x00\x00\x00" "w@0 field";
  check where_then_field "\x0b\x0b\x00\x00\x00\x00" "w@0 field";
  check where_then_field "\x01\x0b\x00\x00\x00\x00" "x@1 field"

let f_wa =
  Field.make "a"
    ~where:(fun a -> Expr.(Field.ref a <= int 3))
    (bits ~width:4 U8)

(* The refinement of a bitfield comes before the constraint of a later
   bitfield of the same word. *)
let where_bits =
  Codec.make "WhereBits"
    (fun a b c -> (a, b, c))
    Codec.
      [
        (f_wa $ fun (a, _, _) -> a);
        ( Field.make "b"
            ~where:(fun s -> Expr.(Field.ref s <= int 3))
            (bits ~width:4 U8)
        $ fun (_, b, _) -> b );
        (Field.make "c" uint16be $ fun (_, _, c) -> c);
      ]

let test_where_bits () =
  check where_bits "\xff" "a@0 field";
  check where_bits "\xff\x00\x00" "a@0 field";
  check where_bits "\x0f\x00\x00" "b@0 field"

let p_on = Param.input "on" uint8

let where_param =
  Codec.make "WhereParam"
    (fun x -> x)
    Codec.
      [
        ( Field.make "x"
            ~where:(fun _ -> Expr.(Param.expr p_on <> int 0))
            uint32be
        $ fun x -> x );
      ]

(* A predicate over parameters only is the refinement of the first field: the
   field must fit before it is checked. *)
let test_where_param () =
  let env = Codec.env where_param |> Param.bind p_on (UInt8.of_int 0) in
  check ~env where_param "" "eof";
  check ~env where_param "\x00\x00" "eof";
  check ~env where_param "\x00\x00\x00\x00" "x@0 field";
  let env = Codec.env where_param |> Param.bind p_on (UInt8.of_int 1) in
  check ~env where_param "\x00\x00" "eof"

let f_rlen = Field.make "len" uint8

let region =
  Codec.make "Region"
    (fun l o -> (l, o))
    Codec.
      [
        f_rlen $ fst;
        Field.make "o" (nested ~size:(Field.ref f_rlen) (codec first)) $ snd;
      ]

(* The record in a region is checked in the bytes of the region: a field that
   fails there is the error, even when the record does not fit. *)
let test_region () =
  check region "\x01\x0b" "o.x@1 field";
  check region "\x02\x01\x00\x00\x00" "eof";
  check region "\x04\x0b" "eof";
  check region "\x04\x0b\x00\x00\x00" "o.x@1 field"

(* A field after a variable-size one sits at an offset read from the input. Its
   error names that offset, as a field at a fixed offset does, whichever check
   refuses it. *)
let f_sa = Field.make "a" ~where:(fun s -> Expr.(Field.ref s = int 1)) uint8
let f_slen = Field.make "len" uint8

let after_span =
  Codec.make "AfterSpan"
    (fun a l d t -> (a, l, d, t))
    Codec.
      [
        (f_sa $ fun (a, _, _, _) -> a);
        (f_slen $ fun (_, l, _, _) -> l);
        ( Field.make "data" (byte_slice ~size:(Field.ref f_slen))
        $ fun (_, _, d, _) -> d );
        ( Field.make "t" ~where:(fun s -> Expr.(Field.ref s = int 2)) uint8
        $ fun (_, _, _, t) -> t );
      ]

let span_then field =
  Codec.make "SpanThen"
    (fun l d x -> (l, d, x))
    Codec.
      [
        (f_slen $ fun (l, _, _) -> l);
        ( Field.make "data" (byte_slice ~size:(Field.ref f_slen))
        $ fun (_, d, _) -> d );
        (field $ fun (_, _, x) -> x);
      ]

let test_after_span () =
  check after_span "\001\001a\003" "t@3 field";
  check after_span "\001\002ab\003" "t@4 field";
  check after_span "\002\001a\002" "a@0 field";
  let k = Field.make "k" (enum "K" [ ("A", 1); ("B", 2) ] uint8) in
  check (span_then k) "\001a\007" "k@2 enum";
  check (span_then k) "\002ab\007" "k@3 enum";
  let v = Field.make "v" (variants "V" [ ("A", `A) ] uint8) in
  check (span_then v) "\001a\007" "v@2 enum";
  let l = Field.make "l" (lookup [ `A; `B ] uint8) in
  check (span_then l) "\001a\007" "l@2 invalid tag: 7";
  let w = Field.make "w" ~where:(fun _ -> Expr.bool false) uint16be in
  check (span_then w) "\001a\000\000" "w@2 field";
  let c =
    Field.make "c" ~where:(fun _ -> Expr.(Field.ref f_slen = int 5)) uint8
  in
  check (span_then c) "\001a\000" "c@2 field";
  let u =
    Field.make "u" ~where:(fun s -> Expr.(Field.int64 s = int64 5L)) uint64
  in
  check (span_then u) "\001a\000\000\000\000\000\000\000\000" "u@2 field";
  let x = Field.make "x" ~action:(Action.on_success [ Action.abort ]) uint8 in
  check (span_then x) "\001a\000" "x@2 other"

(* [at] is absolute: a record decoded at offset 2 reports its field at 2 more. *)
let test_after_span_base () =
  let buf = Bytes.of_string "\255\255\001\001a\003" in
  Alcotest.(check string)
    "decode" "t@5 field"
    (result (Codec.decode after_span buf ~off:2));
  Alcotest.(check string)
    "validate" "t@5 field"
    (result (View.check after_span buf ~off:2))

let suite =
  ( "codec_fault",
    [
      Alcotest.test_case "first field" `Quick test_first_field;
      Alcotest.test_case "middle field" `Quick test_middle_field;
      Alcotest.test_case "dependent" `Quick test_dependent;
      Alcotest.test_case "bitfield" `Quick test_bitfield;
      Alcotest.test_case "sub-codec" `Quick test_sub_codec;
      Alcotest.test_case "before a span" `Quick test_before_span;
      Alcotest.test_case "size field" `Quick test_size_field;
      Alcotest.test_case "enum" `Quick test_enum;
      Alcotest.test_case "optional" `Quick test_optional;
      Alcotest.test_case "where over a field" `Quick test_where_field;
      Alcotest.test_case "where over a param" `Quick test_where_param;
      Alcotest.test_case "where before a later field" `Quick
        test_where_then_field;
      Alcotest.test_case "where before a later bitfield" `Quick test_where_bits;
      Alcotest.test_case "region" `Quick test_region;
      Alcotest.test_case "after a span" `Quick test_after_span;
      Alcotest.test_case "after a span, at an offset" `Quick
        test_after_span_base;
    ] )
