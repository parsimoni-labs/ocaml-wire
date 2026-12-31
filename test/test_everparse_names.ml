open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

(* Every 3D reference to a name resolves to the first declaration under it, so
   two different declarations under one name in one schema are refused. *)
let test_duplicate_declaration_names_rejected () =
  let two name a b =
    Codec.make name
      (fun x y -> (x, y))
      Codec.[ Field.make "x" a $ fst; Field.make "y" b $ snd ]
  in
  let refuses what c =
    match
      to_3d ~enum_as_type:true
        (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
    with
    | _ -> Alcotest.failf "%s: expected the collision to be refused" what
    | exception Invalid_argument msg ->
        Alcotest.(check bool)
          (what ^ ": names the colliding declaration")
          true
          (contains ~sub:"named" msg)
  in
  refuses "sub-codecs"
    (two "Clash"
       (codec (two "Dk" uint8 uint8))
       (codec (two "Dk" uint16 uint16)));
  refuses "enums"
    (Codec.make "EClash"
       (fun x y -> (x, y))
       Codec.
         [
           Field.make "x" (enum "Dup" [ ("A", 1) ] uint8) $ fst;
           Field.make "y" (enum "Dup" [ ("B", 9) ] uint8) $ snd;
         ])

(* Two different casetypes under one name are refused as two sub-codecs are.
   The same casetype reached twice is one declaration. *)
let body second =
  casetype "Body" uint8
    [
      case ~index:(UInt8.of_int 1) uint8
        ~inject:(fun v -> `A v)
        ~project:(function `A v -> Some v | `B _ -> None);
      case ~index:(UInt8.of_int 2) second
        ~inject:(fun v -> `B v)
        ~project:(function `B v -> Some v | `A _ -> None);
    ]

let two_bodies name b1 b2 =
  Codec.make name
    (fun x y -> (x, y))
    Codec.[ Field.make "x" b1 $ fst; Field.make "y" b2 $ snd ]

let test_3d_casetype_name_collision () =
  (match
     Everparse.project ~mode:`Ffi
       (two_bodies "TwoBodies" (body uint8) (body uint16be))
   with
  | _ -> Alcotest.fail "two different casetypes named Body were projected"
  | exception Invalid_argument _ -> ());
  let b = body uint8 in
  let out =
    to_3d
      (Wire.Private.Everparse.module_
         (Everparse.project ~mode:`Ffi (two_bodies "SameBody" b b)))
  in
  let count sub = List.length (Re.all (Re.compile (Re.str sub)) out) in
  Alcotest.(check int) "one dispatch" 1 (count "casetype _Body_Body");
  Alcotest.(check int) "one wrapper" 1 (count "typedef struct WireBody")

let test_reserved_word_escaping () =
  let f_type = field "type" uint8 in
  let f_case = field "case" uint16be in
  let m =
    module_
      [
        typedef ~entrypoint:true
          (param_struct "Reserved"
             [ param "return" uint8 ]
             [
               field "type" uint8;
               field "case"
                 ~constraint_:
                   Expr.(field_ref f_type + field_ref f_case <= int 10)
                 uint16be;
             ]);
      ]
  in
  let output = to_3d m in
  Alcotest.(check bool) "type escaped" true (contains ~sub:"UINT8 type_" output);
  Alcotest.(check bool)
    "case escaped" true
    (contains ~sub:"UINT16BE case_" output);
  Alcotest.(check bool)
    "return escaped in param" true
    (contains ~sub:"UINT8 return_" output);
  Alcotest.(check bool)
    "type_ in constraint" true
    (contains ~sub:"type_" output);
  Alcotest.(check bool)
    "no bare reserved word as field" false
    (contains ~sub:"UINT8 type;" output)

(* Keywords of 3D or of the F* that EverParse writes from it: a field so named
   fails the 3D parser or, once a constraint reads it, the F* one. *)
let reserved_3d_or_fstar =
  [
    "end";
    "in";
    "of";
    "opaque";
    "quote";
    "unfoldable";
    "aligned";
    "all_bytes";
    "all_zeros";
    "field_pos";
    "field_ptr";
    "field_ptr_after";
    "is_range_okay";
    "pointer";
    "probe";
    "refining";
    "specialize";
    "string";
    "UINT8BE";
  ]

let test_reserved_word_escaping_fstar () =
  List.iter
    (fun name ->
      let f = field name uint8 in
      let s =
        struct_ "Kw"
          [ f; field "y" ~constraint_:Expr.(field_ref f <= int 10) uint8 ]
      in
      let out = to_3d (module_ [ typedef ~entrypoint:true s ]) in
      Alcotest.(check bool)
        (Fmt.str "%s escaped" name)
        true
        (contains ~sub:(Fmt.str "UINT8 %s_;" name) out);
      Alcotest.(check bool)
        (Fmt.str "%s escaped where read" name)
        true
        (contains ~sub:(Fmt.str "(%s_ <= 10)" name) out))
    reserved_3d_or_fstar

let invalid_arg_mentions what subs f =
  match f () with
  | _ -> Alcotest.failf "%s: accepted" what
  | exception Invalid_argument msg ->
      List.iter
        (fun sub ->
          if not (contains ~sub msg) then
            Alcotest.failf "%s: %S does not mention %S" what msg sub)
        subs

(* A keyword followed by underscores takes one more, so [end] and [end_] are
   [end_] and [end__]. A struct's parameters share its fields' scope, so a
   parameter, or the FFI [ctx], clashes with a field of the same name. *)
let test_3d_escape_is_injective () =
  let module_of s = module_ [ typedef ~entrypoint:true s ] in
  let out =
    to_3d (module_of (struct_ "Kw" [ field "end" uint8; field "end_" uint8 ]))
  in
  Alcotest.(check bool)
    "end_ and end__" true
    (contains ~sub:"UINT8 end_;" out && contains ~sub:"UINT8 end__;" out);
  let out =
    to_3d (module_of (struct_ "Kw" [ field "type_" uint8; field "type" uint8 ]))
  in
  Alcotest.(check bool)
    "type__ and type_" true
    (contains ~sub:"UINT8 type__;" out && contains ~sub:"UINT8 type_;" out);
  invalid_arg_mentions "param and field" [ "\"n\"" ] (fun () ->
      to_3d
        (module_of (param_struct "Kw" [ param "n" uint8 ] [ field "n" uint8 ])));
  invalid_arg_mentions "field ctx in FFI" [ "\"ctx\"" ] (fun () ->
      Private.Everparse.Raw.project_struct ~mode:`Ffi
        (struct_ "Kw" [ field "ctx" uint8 ])
      |> fun s -> to_3d (Wire.Private.Everparse.module_ s));
  let out =
    to_3d (module_of (struct_ "Kw" [ field "end" uint8; field "end2" uint8 ]))
  in
  Alcotest.(check bool)
    "end_ and end2" true
    (contains ~sub:"UINT8 end_;" out && contains ~sub:"UINT8 end2;" out)

(* A name that is not an identifier has no 3D spelling. *)
let test_3d_names_are_identifiers () =
  let module_of s = module_ [ typedef ~entrypoint:true s ] in
  List.iter
    (fun name ->
      invalid_arg_mentions name
        [ Fmt.str "%S" name; "identifier" ]
        (fun () -> to_3d (module_of (struct_ "Kw" [ field name uint8 ])));
      invalid_arg_mentions (name ^ " (parameter)")
        [ Fmt.str "%S" name; "identifier" ]
        (fun () ->
          to_3d
            (module_of
               (param_struct "Kw" [ param name uint8 ] [ field "x" uint8 ]))))
    [ "a-b"; "a b"; "a.b"; "1a"; ""; "é" ];
  let out =
    to_3d (module_of (struct_ "Kw" [ field "_a1" uint8; field "A_b" uint8 ]))
  in
  Alcotest.(check bool)
    "identifiers project" true
    (contains ~sub:"UINT8 _a1;" out && contains ~sub:"UINT8 A_b;" out)

(* EverParse's C names a local after the 3D field name less any trailing
   underscore, so an underscore escape of [typeof] would reach C as GNU C's
   keyword. [typeof] and [typeof_] take a [3d] suffix instead. *)
let test_3d_typeof_reaches_c_escaped () =
  let module_of s = module_ [ typedef ~entrypoint:true s ] in
  let f = field "typeof" uint8 in
  let s =
    struct_ "T" [ f; field "y" ~constraint_:Expr.(field_ref f <= int 3) uint8 ]
  in
  let out = to_3d (module_of s) in
  Alcotest.(check bool)
    "typeof escaped" true
    (contains ~sub:"UINT8 typeof3d;" out);
  Alcotest.(check bool) "escape read" true (contains ~sub:"(typeof3d <= 3)" out);
  let out =
    to_3d
      (module_of
         (struct_ "T"
            [
              field "typeof" uint8;
              field "typeof_" uint8;
              field "typeof3d" uint8;
            ]))
  in
  Alcotest.(check bool)
    "typeof, typeof_ and typeof3d apart" true
    (contains ~sub:"UINT8 typeof3d;" out
    && contains ~sub:"UINT8 typeof_3d;" out
    && contains ~sub:"UINT8 typeof3d3d;" out)

(* [codec_3d c] is the 3D of [c] with its enums declared as types. *)
let codec_3d c =
  to_3d ~enum_as_type:true
    (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))

let one_field_codec name typ =
  let f = Field.make "k" typ in
  Codec.make name Fun.id Codec.[ f $ Fun.id ]

(* An enum's name and constants are escaped as a field's are, and each
   constant is prefixed by its enum's name. *)
let test_3d_enum_keyword_names () =
  let out =
    codec_3d (one_field_codec "Kw" (enum "end" [ ("in", 1); ("of", 2) ] uint8))
  in
  Alcotest.(check bool) "type escaped" true (contains ~sub:"enum end_ {" out);
  Alcotest.(check bool)
    "constants qualified" true
    (contains ~sub:"end_in = 1" out && contains ~sub:"end_of = 2" out);
  Alcotest.(check bool)
    "field typed as escape" true
    (contains ~sub:"end_ k;" out);
  let kw = enum "end" [ ("in", 1) ] uint8 in
  let out = codec_3d (one_field_codec "Arr" (array ~len:(int 2) kw)) in
  Alcotest.(check bool)
    "array names the escape" true
    (contains ~sub:"end_ k[" out)

(* Enum constants share the module's namespace with its types, each prefixed
   by its enum's name, so a struct named as a prefixed constant is refused. *)
let test_3d_enum_constants () =
  let out =
    codec_3d (one_field_codec "Cl" (enum "E" [ ("end", 1); ("end_", 2) ] uint8))
  in
  Alcotest.(check bool)
    "end and end_" true
    (contains ~sub:"E_end = 1" out && contains ~sub:"E_end_ = 2" out);
  let a = Field.make "a" (enum "Color" [ ("Red", 1) ] uint8) in
  let b = Field.make "b" (enum "Fruit" [ ("Red", 3) ] uint8) in
  let out =
    codec_3d (Codec.make "Two" (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ])
  in
  Alcotest.(check bool)
    "Red in two enums" true
    (contains ~sub:"Color_Red = 1" out && contains ~sub:"Fruit_Red = 3" out);
  let out =
    codec_3d (one_field_codec "Two" (enum "Kind" [ ("Two", 1) ] uint8))
  in
  Alcotest.(check bool)
    "case named as the struct" true
    (contains ~sub:"Kind_Two = 1" out);
  let out = codec_3d (one_field_codec "Kw" (enum "end" [ ("end", 1) ] uint8)) in
  Alcotest.(check bool)
    "case named as its enum" true
    (contains ~sub:"end_end = 1" out);
  invalid_arg_mentions "struct named as a constant" [ "\"Kind_Two\"" ]
    (fun () ->
      codec_3d (one_field_codec "Kind_Two" (enum "Kind" [ ("Two", 1) ] uint8)))

(* An enum used only inside a sub-codec is declared, and its constants share
   the module's namespace with the entrypoint's. *)
let test_3d_nested_enum_declared () =
  let inner = one_field_codec "Inner" (enum "Color" [ ("Red", 1) ] uint8) in
  let f = Field.make "i" (codec inner) in
  let out = codec_3d (Codec.make "Outer" Fun.id Codec.[ f $ Fun.id ]) in
  Alcotest.(check bool) "enum declared" true (contains ~sub:"enum Color {" out);
  let a = Field.make "a" (enum "Color" [ ("Red", 1) ] uint8) in
  let other = one_field_codec "Other" (enum "Fruit" [ ("Red", 3) ] uint8) in
  let b = Field.make "b" (codec other) in
  let out =
    codec_3d (Codec.make "Mix" (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ])
  in
  Alcotest.(check bool)
    "Red in an enum and a sub-codec's enum" true
    (contains ~sub:"Color_Red = 1" out && contains ~sub:"Fruit_Red = 3" out);
  (* 3D has no refined enum base, so a refined enum field declares the bare
     base and keeps the refinement on the field. *)
  let kind = enum "Kind" [ ("A", 1) ] uint8 in
  let inner =
    Codec.make "InnerW" Fun.id
      Codec.
        [ Field.make "k" ~where:(fun _ -> Expr.(int 0 = int 0)) kind $ Fun.id ]
  in
  let f = Field.make "i" (codec inner) in
  let out = codec_3d (Codec.make "OuterW" Fun.id Codec.[ f $ Fun.id ]) in
  Alcotest.(check bool)
    "bare base declared" true
    (contains ~sub:"UINT8 enum Kind {" out);
  Alcotest.(check bool) "where on the field" true (contains ~sub:"(0 == 0)" out)

(* Two different enums cannot share a name across a record and its sub-codecs.
   The same enum used twice is declared once. *)
let test_3d_nested_enum_mismatch () =
  let sub name e = Field.make name (codec (one_field_codec ("In_" ^ name) e)) in
  let pair name a b =
    Codec.make name (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ]
  in
  let red = enum "Color" [ ("Red", 1) ] uint8 in
  let refused what other =
    invalid_arg_mentions what [ "two different enums"; "\"Color\"" ] (fun () ->
        codec_3d (pair "Mix" (Field.make "a" red) (sub "b" other)));
    invalid_arg_mentions (what ^ ", both in sub-codecs")
      [ "two different enums"; "\"Color\"" ] (fun () ->
        codec_3d (pair "Subs" (sub "a" red) (sub "b" other)))
  in
  refused "other cases" (enum "Color" [ ("Green", 2) ] uint8);
  refused "another value" (enum "Color" [ ("Red", 2) ] uint8);
  refused "another base" (enum "Color" [ ("Red", 1) ] uint16);
  let out = codec_3d (pair "Same" (Field.make "a" red) (sub "b" red)) in
  Alcotest.(check int)
    "declared once" 1
    (List.length (Re.all (Re.compile (Re.str "enum Color {")) out))

(* The anonymous padding of a reversed bit group takes a name no field has. *)
let test_3d_padding_name_is_fresh () =
  let a = Field.make "_anon_0" uint8 in
  let b = Field.make "b" (bits ~width:3 U8) in
  let out =
    codec_3d (Codec.make "Pad" (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ])
  in
  Alcotest.(check bool) "field kept" true (contains ~sub:"UINT8 _anon_0;" out);
  Alcotest.(check bool)
    "padding named apart" false
    (contains ~sub:"_anon_0 :" out)

let suite =
  ( "everparse_names",
    [
      Alcotest.test_case "3d: casetype name collision" `Quick
        test_3d_casetype_name_collision;
      Alcotest.test_case "3d: reserved word escaping" `Quick
        test_reserved_word_escaping;
      Alcotest.test_case "3d: duplicate declaration names rejected" `Quick
        test_duplicate_declaration_names_rejected;
      Alcotest.test_case "3d: F* and 3D keywords are escaped" `Quick
        test_reserved_word_escaping_fstar;
      Alcotest.test_case "3d: the escape is injective" `Quick
        test_3d_escape_is_injective;
      Alcotest.test_case "3d: names are identifiers" `Quick
        test_3d_names_are_identifiers;
      Alcotest.test_case "3d: typeof reaches C escaped" `Quick
        test_3d_typeof_reaches_c_escaped;
      Alcotest.test_case "3d: enum keywords are escaped" `Quick
        test_3d_enum_keyword_names;
      Alcotest.test_case "3d: enum constants carry their enum's name" `Quick
        test_3d_enum_constants;
      Alcotest.test_case "3d: padding takes a fresh name" `Quick
        test_3d_padding_name_is_fresh;
      Alcotest.test_case "3d: an enum in a sub-codec is declared" `Quick
        test_3d_nested_enum_declared;
      Alcotest.test_case "3d: enums that differ cannot share a name" `Quick
        test_3d_nested_enum_mismatch;
    ] )
