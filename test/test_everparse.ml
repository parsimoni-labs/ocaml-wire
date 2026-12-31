open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

let test_bitfields () =
  let f_y = field "y" (bits ~width:10 U32) in
  let f_z = field "z" (bits ~width:16 U32) in
  let bf =
    struct_ "BF"
      [
        field "x" (bits ~width:6 U32);
        field "y"
          ~constraint_:Expr.(field_ref f_y <= int 900)
          (bits ~width:10 U32);
        field "z"
          ~constraint_:Expr.(field_ref f_y + field_ref f_z <= int 60000)
          (bits ~width:16 U32);
      ]
  in
  let m = module_ [ typedef bf ] in
  let output = to_3d m in
  Alcotest.(check bool) "non-empty output" true (String.length output > 0);
  Alcotest.(check bool) "contains UINT32" true (contains ~sub:"UINT32" output);
  Alcotest.(check bool) "contains BF" true (contains ~sub:"BF" output)

let test_enumerations () =
  let m =
    module_
      [
        enum_decl "Enum8"
          [ ("Enum8_1", 0); ("Enum8_2", 1); ("Enum8_3", 2) ]
          uint8;
      ]
  in
  let output = to_3d m in
  Alcotest.(check bool) "non-empty output" true (String.length output > 0);
  Alcotest.(check bool) "contains enum" true (contains ~sub:"enum" output);
  Alcotest.(check bool) "contains Enum8_1" true (contains ~sub:"Enum8_1" output)

(* EverParse types enum constants at the native width, so an enum over a
   big-endian base projects as its base scalar with a membership refinement,
   while a uint8 enum keeps its enum declaration. *)
let test_enum_big_endian_projection () =
  let be =
    enum "WideCode" [ ("Zero", 0); ("One", 1); ("High", 0xBEEF) ] uint16be
  in
  let out =
    to_3d ~enum_as_type:true
      (module_ [ typedef (struct_ "BeEnum" [ field "v" be ]) ])
  in
  Alcotest.(check bool)
    "no enum decl for BE base" false
    (contains ~sub:"enum WideCode" out);
  Alcotest.(check bool)
    "BE enum field carries membership refinement" true
    (contains ~sub:"48879" out);
  let le = enum "Color" [ ("Red", 1); ("Green", 2) ] uint8 in
  let out_le =
    to_3d ~enum_as_type:true
      (module_ [ typedef (struct_ "LeEnum" [ field "v" le ]) ])
  in
  Alcotest.(check bool)
    "uint8 enum keeps enum decl" true
    (contains ~sub:"enum Color" out_le)

let test_field_dependence () =
  let t_struct = param_struct "t" [ param "a" uint32 ] [ field "x" uint32 ] in
  let f_a = field "a" uint32 in
  let s_struct =
    struct_ "s"
      [ field "a" uint32; field "b" (apply (type_ref "t") [ field_ref f_a ]) ]
  in
  let m = module_ [ typedef t_struct; typedef s_struct ] in
  let output = to_3d m in
  Alcotest.(check bool) "non-empty output" true (String.length output > 0);
  Alcotest.(check bool) "contains param" true (contains ~sub:"UINT32 a" output)

let test_casetype () =
  let d_casetype =
    casetype_decl "_D"
      [ param "key" uint32 ]
      uint32
      [ decl_case 1 uint16; decl_case 2 uint32 ]
  in
  let m = module_ [ d_casetype ] in
  let output = to_3d m in
  Alcotest.(check bool) "non-empty output" true (String.length output > 0);
  Alcotest.(check bool)
    "contains casetype" true
    (contains ~sub:"casetype" output);
  Alcotest.(check bool)
    "contains switch" true
    (contains ~sub:"switch (key)" output);
  Alcotest.(check bool) "public name is D" true (contains ~sub:"} D;" output)

(* The wrapper of a single-element array over [D] names [D], so it comes after
   the declaration of [D] in the module, not at its top: 3D resolves a name
   only after its declaration. *)
let test_helper_after_what_it_names () =
  let d_casetype =
    casetype_decl "_D"
      [ param "key" uint32 ]
      uint32
      [ decl_case 1 uint16; decl_case 2 uint32 ]
  in
  let f_length = field "length" uint32 and f_key = field "key" uint32 in
  let s =
    struct_ "S"
      [
        f_length;
        f_key;
        field "pl"
          (nested ~size:(field_ref f_length)
             (apply (type_ref "D") [ field_ref f_key ]));
      ]
  in
  let output = to_3d (module_ [ d_casetype; typedef ~entrypoint:true s ]) in
  let at sub =
    fst (Re.Group.offset (Re.exec (Re.compile (Re.str sub)) output) 0)
  in
  Alcotest.(check bool)
    "the wrapper follows D" true
    (at "} D;" < at "typedef struct WireSe_apD_key")

let test_casetype_enum_tag_labels () =
  (* On an enum tag, EverParse requires each case label to be the enum constant
     name, not the raw integer. *)
  let kind = enum "PageKind" [ ("LeafIndex", 0); ("InteriorIndex", 2) ] uint8 in
  let d =
    casetype_decl "_PageBody"
      [ param "tag" kind ]
      kind
      [ decl_case 0 uint32; decl_case 2 uint16 ]
  in
  (* Constant names are used only where the module declares the enum: a
     codec's projection renders the tag as its base scalar. *)
  let m =
    module_
      [
        enum_decl "PageKind" [ ("LeafIndex", 0); ("InteriorIndex", 2) ] uint8; d;
      ]
  in
  let output = to_3d ~enum_as_type:true m in
  Alcotest.(check bool)
    "low case uses the enum constant name" true
    (contains ~sub:"case PageKind_LeafIndex:" output);
  Alcotest.(check bool)
    "high case uses the enum constant name" true
    (contains ~sub:"case PageKind_InteriorIndex:" output);
  Alcotest.(check bool)
    "no raw-integer case label" false
    (contains ~sub:"case 2:" output);
  Alcotest.(check bool)
    "the enum it names is declared" true
    (contains ~sub:"enum PageKind" output)

let test_casetype_wide_index_error () =
  let high = Wire.Private.UInt32.be (Bytes.of_string "\x80\x00\x00\x00") 0 in
  let body =
    casetype "WideIndex" uint32
      [ case ~index:high empty ~inject:Fun.id ~project:Option.some ]
  in
  let render () =
    to_3d
      (module_ [ typedef (struct_ "WideIndexRecord" [ field "body" body ]) ])
  in
  if Sys.int_size > 32 then
    Alcotest.(check bool)
      "wide case index rendered" true
      (contains ~sub:"2147483648" (render ()))
  else
    match render () with
    | _ -> Alcotest.fail "expected an unfittable case-index error"
    | exception Invalid_argument msg ->
        Alcotest.(check bool)
          "names the case index" true
          (contains ~sub:"case index" msg)

(* A [uint64] case index the native int does not hold labels its case with
   the unsigned literal 3D's [UINT64] switch compares. *)
let test_casetype_uint64_index_label () =
  let body =
    casetype "WideLabel" uint64
      [
        case
          ~index:(UInt64.of_int64 0x8000_0000_0000_0001L)
          empty ~inject:Fun.id ~project:Option.some;
      ]
  in
  let output =
    to_3d
      (module_ [ typedef (struct_ "WideLabelRecord" [ field "body" body ]) ])
  in
  Alcotest.(check bool)
    "unsigned literal" true
    (contains ~sub:"case 9223372036854775809uL:" output)

let test_pretty_print () =
  let simple =
    struct_ "Simple" [ field "a" uint8; field "b" uint16be; field "c" uint32 ]
  in
  let m = module_ [ typedef simple ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains typedef" true (String.length output > 0);
  Alcotest.(check bool) "contains UINT8" true (contains ~sub:"UINT8" output);
  Alcotest.(check bool)
    "contains UINT16BE" true
    (contains ~sub:"UINT16BE" output)

let test_3d_signed_float_setters () =
  (* Signed-int and float fields each get a setter typed at their width: the
     single value type of SetBytes cannot hold two fields of different
     widths. *)
  let c =
    Codec.make "Mix"
      (fun a b c d -> (a, b, c, d))
      Codec.
        [
          (Field.make "a" float32be $ fun (a, _, _, _) -> a);
          (Field.make "b" float64be $ fun (_, b, _, _) -> b);
          (Field.make "c" int8 $ fun (_, _, c, _) -> c);
          (Field.make "d" int32be $ fun (_, _, _, d) -> d);
        ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "float32be routes to SetU32BE" true
    (contains ~sub:"SetU32BE" output);
  Alcotest.(check bool)
    "float64be routes to SetU64BE" true
    (contains ~sub:"SetU64BE" output);
  Alcotest.(check bool)
    "int8 routes to SetU8" true
    (contains ~sub:"SetU8" output);
  Alcotest.(check bool)
    "no scalar falls through to SetBytes" false
    (contains ~sub:"SetBytes" output)

let test_3d_arith_constraint_widens () =
  (* EverParse refuses a sum that can overflow its operands' width, so each
     operand is cast to the narrowest type that holds the sum, which then
     matches the decoder's exact sum. *)
  let f_a = Field.make "a" uint8 in
  let f_b =
    Field.make "b" uint8 ~where:(fun b ->
        Expr.(Field.ref f_a + Field.ref b <= int 10))
  in
  let c =
    Codec.make "Arith" (fun a b -> (a, b)) Codec.[ f_a $ fst; f_b $ snd ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "both Add operands widened to UINT16" true
    (contains ~sub:"((UINT16) a) + ((UINT16) b)" output);
  Alcotest.(check bool)
    "no un-widened narrow sum" false
    (contains ~sub:"(a + b)" output)

let test_3d_array_enum_element_decl () =
  (* An enum used only as an array element has its declaration emitted. *)
  let e = enum "Color" [ ("Red", 1); ("Green", 2); ("Blue", 3) ] uint8 in
  let c =
    Codec.make "ArrE"
      (fun v -> v)
      Codec.[ (Field.make "v" (array ~len:(int 4) e) $ fun v -> v) ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "enum declaration emitted" true
    (contains ~sub:"enum Color" output);
  Alcotest.(check bool)
    "array element references the enum" true
    (contains ~sub:"Color v[" output)

let test_3d_array_open_enum_element () =
  (* An open enum admits any value, so as an array element it projects as its
     base scalar: the named enum type would make the C validator reject codes
     the OCaml decoder accepts. *)
  let e = enum_open "Code" [ ("A", 1); ("B", 2); ("C", 3) ] uint8 in
  let c =
    Codec.make "ArrOpenE"
      (fun v -> v)
      Codec.[ (Field.make "v" (array ~len:(int 4) e) $ fun v -> v) ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "open-enum array element renders as its base scalar" true
    (contains ~sub:"UINT8 v[" output);
  Alcotest.(check bool)
    "open-enum array element does not enforce membership via the enum type"
    false
    (contains ~sub:"Code v[" output)

let test_3d_enum_membership () =
  (* The C validator checks enum membership as [Codec.decode] does, on a
     scalar field and inside a sub-codec. *)
  let e = enum "Color" [ ("Red", 1); ("Green", 2); ("Blue", 3) ] uint8 in
  let scalar =
    Codec.make "ES" (fun v -> v) Codec.[ (Field.make "v" e $ fun v -> v) ]
  in
  Alcotest.(check bool)
    "scalar enum bounds its value" true
    (contains ~sub:"(v == 1)"
       (to_3d
          (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi scalar))));
  let rec_ =
    Codec.make "Rec"
      (fun a b -> (a, b))
      Codec.
        [
          (Field.make "e" e $ fun (a, _) -> a);
          (Field.make "u" uint64be $ fun (_, b) -> b);
        ]
  in
  let arr =
    Codec.make "ArrRec"
      (fun v -> v)
      Codec.[ (Field.make "v" (array ~len:(int 4) (codec rec_)) $ fun v -> v) ]
  in
  Alcotest.(check bool)
    "enum nested in a sub-codec bounds its value" true
    (contains ~sub:"(e == 1)"
       (to_3d
          (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi arr))))

(* A closed enum as a wide array element, a repeat element or an optional inner
   projects through a refined-element struct [_EnumElt_<Name>] that checks
   membership, as [Codec.decode] does. *)
let test_3d_enum_membership_list_elements () =
  let e16 = enum "Wide" [ ("Lo", 1); ("Hi", 0xBEEF) ] uint16 in
  let arr =
    Codec.make "ArrWideEnum"
      (fun v -> v)
      Codec.[ (Field.make "v" (array ~len:(int 3) e16) $ fun v -> v) ]
  in
  let out_arr =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi arr))
  in
  Alcotest.(check bool)
    "wide-enum array element goes through a refined struct" true
    (contains ~sub:"_EnumElt_Wide" out_arr);
  Alcotest.(check bool)
    "wide-enum array element carries membership" true
    (contains ~sub:"48879" out_arr);
  (* A repeat element is never rendered as the enum type, so even a uint8 enum
     repeat goes through the refined struct. *)
  let e8 = enum "Small" [ ("A", 1); ("B", 2) ] uint8 in
  let rep =
    Codec.make "RepEnum"
      (fun v -> v)
      Codec.[ (Field.repeat "v" ~size:(int 3) e8 $ fun v -> v) ]
  in
  let out_rep =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi rep))
  in
  Alcotest.(check bool)
    "repeat enum element goes through a refined struct" true
    (contains ~sub:"_EnumElt_Small" out_rep);
  Alcotest.(check bool)
    "repeat enum membership refinement present" true
    (contains ~sub:"(v == 1)" out_rep);
  let f_g = Field.make "g" uint8 in
  let opt =
    Codec.make "OptEnum"
      (fun a b -> (a, b))
      Codec.
        [
          (f_g $ fun (a, _) -> a);
          ( Field.optional "v" ~present:Expr.(Field.ref f_g = int 1) e16
          $ fun (_, b) -> b );
        ]
  in
  let out_opt =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi opt))
  in
  Alcotest.(check bool)
    "optional enum inner goes through a refined struct" true
    (contains ~sub:"_EnumElt_Wide" out_opt)

let test_enum_open_accepts_and_no_refinement () =
  (* An open enum accepts any value: the projection checks no membership but
     still declares the named codes. *)
  let e = enum_open "Kind" [ ("A", 0); ("B", 2) ] uint8 in
  let c =
    Codec.make "OpenK" (fun v -> v) Codec.[ (Field.make "k" e $ fun v -> v) ]
  in
  let buf = Bytes.make 1 '\x05' in
  (match Codec.decode c buf ~off:0 with
  | Ok v ->
      Alcotest.(check int) "open accepts unlisted value" 5 (UInt8.to_int v)
  | Error _ -> Alcotest.fail "open enum wrongly rejected an unlisted value");
  let out =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "no membership refinement" false (contains ~sub:"== 0" out);
  Alcotest.(check bool)
    "projects as base scalar" true
    (contains ~sub:"UINT8 k" out);
  Alcotest.(check bool)
    "names survive as a 3D enum declaration" true
    (contains ~sub:"enum Kind" out)

(* A struct's formal takes part in size arithmetic, where EverParse requires an
   integer type, so an enum formal renders as its base. A case label names an
   enum constant only where the enum is declared, which an enum over a bitfield
   base never is. *)
let test_formal_and_label_positions () =
  let p = Param.input "pn" (enum "PKind" [ ("PA", 1) ] uint8) in
  let param_codec =
    Codec.make "PEnum"
      (fun v -> v)
      Codec.[ (Field.make "d" (byte_array ~size:(Param.expr p)) $ fun v -> v) ]
  in
  let bits_tag =
    Codec.make "BTag"
      (fun h b -> (h, b))
      Codec.
        [
          Field.make "hi" (bits ~width:4 U8) $ fst;
          Field.make "b"
            (casetype "QBody"
               (enum "BKind" [ ("BA", 1) ] (bits ~width:4 U8))
               [ case ~index:1 uint8 ~inject:Fun.id ~project:Option.some ])
          $ snd;
        ]
  in
  let doc c =
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "a struct formal renders as its integer base" true
    (contains ~sub:"(UINT8 pn)" (doc param_codec));
  Alcotest.(check bool)
    "a bitfield-based enum tag labels by value, not by a name it never declares"
    false
    (contains ~sub:"case BA:" (doc bits_tag))

let test_casetype_case_bodies_keep_refinements () =
  let c =
    Codec.make "CaseRef"
      (fun v -> v)
      Codec.
        [
          ( Field.make "b"
              (casetype "CBody" uint8
                 [
                   case ~index:(UInt8.of_int 1)
                     (enum "RCode" [ ("C7", 7); ("C9", 9) ] uint8)
                     ~inject:(fun v -> `E v)
                     ~project:(function `E v -> Some v | _ -> None);
                   case ~index:(UInt8.of_int 2)
                     (lookup [ 0; 1; 2 ] uint8)
                     ~inject:(fun v -> `L v)
                     ~project:(function `L v -> Some v | _ -> None);
                 ])
          $ fun v -> v );
        ]
  in
  let out =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "the enum body keeps its membership" true
    (contains ~sub:"{ ((v0 == 7) || (v0 == 9)) }" out);
  Alcotest.(check bool)
    "the lookup body keeps its index bound" true
    (contains ~sub:"{ (v1 < 3) }" out);
  (* The codec rejects a body the unrefined validator would have accepted. *)
  match Codec.decode c (Bytes.of_string "\x01\x05") ~off:0 with
  | Ok _ -> Alcotest.fail "expected the enum body to be refused"
  | Error _ -> ()

(* An integer tag projects to a switch that checks each case body. *)
let test_casetype_integer_tags_dispatch () =
  let dispatches name tag lift =
    let body = name ^ "Body" in
    let c =
      Codec.make name
        (fun v -> v)
        Codec.
          [
            ( Field.make "b"
                (casetype body tag
                   [
                     case ~index:(lift 0) uint8 ~inject:Fun.id
                       ~project:Option.some;
                   ])
            $ fun v -> v );
          ]
    in
    let out =
      to_3d ~enum_as_type:true
        (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
    in
    Alcotest.(check bool)
      (name ^ ": dispatches on the tag")
      true
      (contains ~sub:"switch (tag)" out);
    Alcotest.(check bool)
      (name ^ ": does not swallow the body as bytes")
      false
      (contains ~sub:"all_bytes" out)
  in
  dispatches "Lk" (lookup [ 0; 1 ] uint8) Fun.id;
  dispatches "U6" uint64 UInt64.of_int

(* 3D has no signed type: a signed tag is read as its unsigned bit pattern,
   so each case is labelled with the bit pattern of its index in the tag's
   width, and the tag passes to the dispatch as that pattern. *)
let test_casetype_signed_tags () =
  let projected label tag a b =
    let c =
      Codec.make label
        (fun v -> v)
        Codec.
          [
            ( Field.make "b"
                (casetype (label ^ "Body") tag
                   [
                     case ~index:a uint8
                       ~inject:(fun v -> `A v)
                       ~project:(function `A v -> Some v | _ -> None);
                     case ~index:b uint16
                       ~inject:(fun v -> `B v)
                       ~project:(function `B v -> Some v | _ -> None);
                   ])
            $ fun v -> v );
          ]
    in
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  let labels name out want =
    List.iter
      (fun l ->
        Alcotest.(check bool)
          (Fmt.str "%s: %s" name l) true
          (contains ~sub:(Fmt.str "case %s:" l) out))
      want
  in
  labels "int8"
    (projected "I8" int8 (SInt8.of_int (-1)) (SInt8.of_int 7))
    [ "255"; "7" ];
  labels "int16"
    (projected "I16" int16be (SInt16.of_int (-32768)) (SInt16.of_int 1))
    [ "32768"; "1" ];
  (* A 32-bit pattern the native int of a narrow target does not hold is
     refused there, as an index of a [uint32] tag is. *)
  if Sys.int_size > 32 then
    labels "int32"
      (projected "I32" int32 (SInt32.of_int32 (-2l)) (SInt32.of_int32 5l))
      [ "4294967294"; "5" ];
  labels "int64"
    (projected "I64" int64be Int64.min_int (-1L))
    [ "9223372036854775808uL"; "18446744073709551615uL" ]

(* 3D reads an enum over a signed base as its unsigned bit pattern, as it reads
   a signed casetype tag: each constant is the bit pattern of its value in the
   base's width, as a field and as a casetype tag. *)
let test_signed_enums () =
  let module_of c =
    Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c)
  in
  let field name base cases =
    let e = enum (name ^ "E") cases base in
    to_3d
      (module_of (Codec.make name Fun.id Codec.[ Field.make "e" e $ Fun.id ]))
  in
  let tagged ~enum_as_type name base a b =
    let tag = enum (name ^ "E") [ ("A", -1); ("B", 1) ] base in
    let body =
      casetype (name ^ "Body") tag
        [
          case ~index:a uint8
            ~inject:(fun v -> `A v)
            ~project:(function `A v -> Some v | _ -> None);
          case ~index:b uint16
            ~inject:(fun v -> `B v)
            ~project:(function `B v -> Some v | _ -> None);
        ]
    in
    to_3d ~enum_as_type
      (module_of
         (Codec.make name Fun.id Codec.[ Field.make "b" body $ Fun.id ]))
  in
  let has what sub out =
    Alcotest.(check bool) (Fmt.str "%s: %s" what sub) true (contains ~sub out)
  in
  has "int8 field" "S8E_A = 255" (field "S8" int8 [ ("A", -1); ("B", 1) ]);
  has "int16 field" "S16E_A = 32768"
    (field "S16" int16 [ ("A", -32768); ("B", 1) ]);
  if Sys.int_size > 32 then
    has "int32 field" "S32E_A = 4294967294"
      (field "S32" int32 [ ("A", -2); ("B", 1) ]);
  let i8 =
    tagged ~enum_as_type:false "T8" int8 (SInt8.of_int (-1)) (SInt8.of_int 1)
  in
  has "int8 tag" "case 255:" i8;
  has "int8 tag" "T8E_A = 255" i8;
  has "int8 tag as enum" "case T8E_A:"
    (tagged ~enum_as_type:true "T8" int8 (SInt8.of_int (-1)) (SInt8.of_int 1));
  has "int16 tag" "case 65535:"
    (tagged ~enum_as_type:false "T16" int16 (SInt16.of_int (-1))
       (SInt16.of_int 1))

(* An enum tag over a [lookup] or a 64-bit base still names one integer per
   case, so it projects to a switch on the enum constant. *)
let test_3d_casetype_tag_int_carriers () =
  let dispatch label tag index =
    Codec.make label
      (fun v -> v)
      Codec.
        [
          ( Field.make "u"
              (casetype ("Sel" ^ label) tag
                 [ case ~index uint8 ~inject:Fun.id ~project:Option.some ])
          $ fun v -> v );
        ]
  in
  let dir = Filename.get_temp_dir_name () in
  (* [write] merges in the declarations a synthesised wrapper depends on, here
     the tag's enum, so the test reads its output. *)
  let projects what ~enum c =
    let name = "wire_casetype_tag_" ^ String.lowercase_ascii what in
    Everparse.write ~layout:(`Merged name) ~outdir:dir
      [ Everparse.project ~mode:`Standalone c ];
    let path = Filename.concat dir (String.capitalize_ascii name ^ ".3d") in
    let out = In_channel.with_open_text path In_channel.input_all in
    Sys.remove path;
    Alcotest.(check bool)
      (what ^ ": switch names the enum constant")
      true
      (contains ~sub:("case " ^ enum ^ "_A:") out);
    Alcotest.(check bool)
      (what ^ ": the tag's enum is declared")
      true
      (contains ~sub:"enum E" out)
  in
  projects "lookup" ~enum:"EMap"
    (dispatch "Map" (enum "EMap" [ ("A", 0) ] (lookup [ 0; 1 ] uint8)) 0);
  projects "uint64" ~enum:"EU64"
    (dispatch "U64" (enum "EU64" [ ("A", 0) ] uint64) (UInt64.of_int 0))

(* A casetype's tag sits at the start of the field and takes one of the case
   indices, so the field gets a seed even though it is not an integer. *)
let test_casetype_tag_field_seed () =
  let body =
    casetype "Body" uint32be
      [
        case
          ~index:(UInt32.of_int32 0x4c454146l)
          uint8
          ~inject:(fun v -> `Leaf v)
          ~project:(function `Leaf v -> Some v | _ -> None);
        case
          ~index:(UInt32.of_int32 0x4e4f4445l)
          uint16
          ~inject:(fun v -> `Node v)
          ~project:(function `Node v -> Some v | _ -> None);
      ]
  in
  let c =
    Codec.make "Page"
      (fun v -> v)
      Codec.[ (Field.make "body" body $ fun v -> v) ]
  in
  match field_seeds (struct_of_codec c) with
  | [ seed ] ->
      Alcotest.(check string) "names the casetype field" "body" seed.field;
      Alcotest.(check int) "slot is the tag's width" 4 seed.slot.width;
      Alcotest.(check (list int64))
        "values are the case indices"
        [ 0x4c454146L; 0x4e4f4445L ]
        seed.values
  | seeds ->
      Alcotest.failf "expected one seed for the casetype tag, got %d"
        (List.length seeds)

(* A refinement carried by one field and comparing another seeds the field it
   compares. *)
let test_seeds_follow_the_compared_field () =
  let f_len = Field.make "len" uint8 in
  let carried =
    Codec.make "Carried"
      (fun l d -> (l, d))
      Codec.
        [
          (f_len $ fun (l, _) -> l);
          ( Field.make "d" ~where:(fun _ -> Expr.(Field.ref f_len < int 2)) uint8
          $ fun (_, d) -> d );
        ]
  in
  let f_v = Field.make "v" uint8 ~where:(fun v -> Expr.(Field.ref v < int 4)) in
  let record_where =
    Codec.make "RecordWhere" (fun v -> v) Codec.[ (f_v $ fun v -> v) ]
  in
  let named c =
    List.map
      (fun (s : field_seed) -> (s.field, s.values))
      (field_seeds (struct_of_codec c))
  in
  Alcotest.(check (list (pair string (list int64))))
    "the value belongs to the field the refinement compares"
    [ ("len", [ 1L; 2L; 3L ]) ]
    (named carried);
  Alcotest.(check (list (pair string (list int64))))
    "a field's own constraint is read on that field"
    [ ("v", [ 3L; 4L; 5L ]) ]
    (named record_where)

(* A [lookup] admits only the indices into its table, so its field is seeded
   with them. *)
let test_lookup_field_seed () =
  let c =
    Codec.make "Picked"
      (fun v -> v)
      Codec.[ (Field.make "k" (lookup [ `A; `B; `C ] uint8) $ fun v -> v) ]
  in
  match field_seeds (struct_of_codec c) with
  | [ seed ] ->
      Alcotest.(check string) "names the field" "k" seed.field;
      Alcotest.(check (list int64))
        "names both ends of the table" [ 0L; 2L ] seed.values
  | seeds ->
      Alcotest.failf "expected one seed for the lookup, got %d"
        (List.length seeds)

let test_3d_nested_byte_array_where () =
  (* A byte_array_where inside a nested region has its refined-byte typedef
     emitted before the wrapper that names it. *)
  let inner =
    byte_array_where ~size:(int 4) ~per_byte:(fun b -> Expr.(b < int 10))
  in
  let c =
    Codec.make "NBW"
      (fun v -> v)
      Codec.[ (Field.make "n" (nested ~size:(int 4) inner) $ fun v -> v) ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "refined-byte typedef is defined, not just referenced" true
    (contains ~sub:"} _RefByte_" output)

let test_3d_sub_codec_declaration_order () =
  (* 3D resolves a type name against what is already declared, so a sub-codec's
     typedef follows every typedef its fields name. Two levels would pass in
     either order, so the test nests three. *)
  let leaf =
    Codec.make "OrdLeaf"
      (fun a b -> (a, b))
      Codec.
        [
          (Field.make "a" uint8 $ fun (a, _) -> a);
          (Field.make "b" uint16be $ fun (_, b) -> b);
        ]
  in
  let middle =
    Codec.make "OrdMiddle"
      (fun a b -> (a, b))
      Codec.
        [
          (Field.make "l" (codec leaf) $ fun (a, _) -> a);
          (Field.make "c" uint8 $ fun (_, b) -> b);
        ]
  in
  let top =
    Codec.make "OrdTop"
      (fun a b -> (a, b))
      Codec.
        [
          (Field.make "m" (codec middle) $ fun (a, _) -> a);
          (Field.make "z" uint8 $ fun (_, b) -> b);
        ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi top))
  in
  let leaf_decl = index_of ~sub:"} OrdLeaf;" output in
  let middle_decl = index_of ~sub:"} OrdMiddle;" output in
  Alcotest.(check bool) "OrdLeaf declared" true (leaf_decl >= 0);
  Alcotest.(check bool) "OrdMiddle declared" true (middle_decl >= 0);
  Alcotest.(check bool)
    "OrdLeaf declared before the OrdMiddle whose field names it" true
    (leaf_decl < middle_decl)

let test_3d_sub_codec_refined_byte_typedef () =
  (* A refined span reached only through a sub-codec in an array has its
     typedef defined before the sub-codec that names it. *)
  let span =
    byte_array_where ~size:(int 3) ~per_byte:(fun b -> Expr.(b < int 128))
  in
  let inner =
    Codec.make "RefInner"
      (fun a b -> (a, b))
      Codec.
        [
          (Field.make "s" span $ fun (a, _) -> a);
          (Field.make "n" uint16be $ fun (_, b) -> b);
        ]
  in
  let top =
    Codec.make "RefTop"
      (fun v -> v)
      Codec.
        [ (Field.make "xs" (array ~len:(int 2) (codec inner)) $ fun v -> v) ]
  in
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi top))
  in
  let synth_decl = index_of ~sub:"} _RefByte_" output in
  let inner_decl = index_of ~sub:"} RefInner;" output in
  Alcotest.(check bool)
    "refined-byte typedef is defined, not just referenced" true (synth_decl >= 0);
  Alcotest.(check bool) "RefInner declared" true (inner_decl >= 0);
  Alcotest.(check bool)
    "the refined-byte typedef precedes the sub-codec naming it" true
    (synth_decl < inner_decl)

let test_3d_static_optional_transparent () =
  (* A statically-present optional projects as its inner: a byte-span inner
     keeps its position setter, and a byte_array_where inner emits its refined
     typedef. *)
  let opt inner =
    Codec.make "Opt"
      (fun v -> v)
      Codec.
        [ (Field.optional "o" ~present:(Expr.bool true) inner $ fun v -> v) ]
  in
  let out_ba =
    to_3d
      (Wire.Private.Everparse.module_
         (Everparse.project ~mode:`Ffi (opt (byte_array ~size:(int 4)))))
  in
  Alcotest.(check bool)
    "byte-span optional uses a position setter" true
    (contains ~sub:"OptSetBytes(ctx, (UINT32) 0, pos)" out_ba);
  let baw =
    byte_array_where ~size:(int 4) ~per_byte:(fun b -> Expr.(b < int 10))
  in
  let out_baw =
    to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi (opt baw)))
  in
  Alcotest.(check bool)
    "byte_array_where optional emits its refined typedef" true
    (contains ~sub:"} _RefByte_" out_baw)

let test_3d_absent_optional_projects_to_unit () =
  (* A statically-absent optional projects as a [unit] field, since EverParse
     refuses a zero-length byte-size suffix. *)
  let c inner =
    Codec.make "AbsentOpt"
      (fun v -> v)
      Codec.
        [ (Field.optional "o" ~present:(Expr.bool false) inner $ fun v -> v) ]
  in
  let out =
    to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi (c uint8)))
  in
  Alcotest.(check bool)
    "absent optional projects as unit" true
    (contains ~sub:"unit o" out);
  Alcotest.(check bool)
    "absent optional has no zero-length byte-size suffix" false
    (contains ~sub:"[:byte-size 0]" out)

(* An [optional] dispatches through a synthesised gate casetype, a 3D scope of
   its own, so a parametric sub-codec inside it needs the casetype to declare
   its formals and the use site to pass them on. *)
let test_3d_optional_over_param_codec () =
  let p_n = Param.input "n" uint8 in
  let sub =
    Codec.make "OptPSub"
      (fun d -> d)
      Codec.
        [ (Field.make "d" (byte_array ~size:(Param.expr p_n)) $ fun v -> v) ]
  in
  let f_g = Field.make "g" uint8 in
  let c =
    Codec.make "OptParam"
      (fun g v -> (g, v))
      Codec.
        [
          (Field.make "g" uint8 $ fun (g, _) -> g);
          ( Field.optional "o" ~present:Expr.(Field.ref f_g = int 1) (codec sub)
          $ fun (_, v) -> v );
        ]
  in
  (* The FFI projection flattens the sub-codec into the visitor, so its struct
     also takes [ctx], after its own formal. *)
  let check mode ~formals ~args =
    let out =
      flatten
        (to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode c)))
    in
    Alcotest.(check bool)
      "gate casetype declares the sub-codec formal" true
      (contains ~sub:("_Opt_OptPSub(UINT8 present, " ^ formals ^ ")") out);
    Alcotest.(check bool)
      "use site passes the formal to the gate casetype" true
      (contains ~sub:(", " ^ args ^ ") o") out)
  in
  check `Ffi ~formals:"UINT8 n, mutable WireCtx *ctx" ~args:"n, ctx";
  check `Standalone ~formals:"UINT8 n" ~args:"n"

(* A three-layer stack whose layers reuse field names: [src] at the top and in
   the middle layer, [port] in both transport layers. One transport is a fixed
   sub-codec under an optional, the other a sized region under one. *)
let nested_stack () =
  let t =
    Codec.make "NestT"
      (fun port seq off rest -> (port, seq, off, rest))
      Codec.
        [
          (Field.make "port" uint16be $ fun (p, _, _, _) -> p);
          (Field.make "seq" uint32be $ fun (_, s, _, _) -> s);
          (Field.make "off" (bits ~width:4 U8) $ fun (_, _, o, _) -> o);
          (Field.make "rest" (bits ~width:4 U8) $ fun (_, _, _, r) -> r);
        ]
  in
  let u =
    Codec.make "NestU"
      (fun port len -> (port, len))
      Codec.
        [ Field.make "port" uint16be $ fst; Field.make "len" uint16be $ snd ]
  in
  let f_proto = Field.make "proto" uint8 in
  let ip =
    Codec.make "NestIp"
      (fun src proto tcp udp pad -> (src, proto, tcp, udp, pad))
      Codec.
        [
          (Field.make "src" uint32be $ fun (s, _, _, _, _) -> s);
          (f_proto $ fun (_, p, _, _, _) -> p);
          ( Field.optional "tcp"
              ~present:Expr.(Field.ref f_proto = int 6)
              (codec t)
          $ fun (_, _, t, _, _) -> t );
          ( Field.optional "udp"
              ~present:Expr.(Field.ref f_proto = int 17)
              (nested_at_most ~size:(int 8) (codec u))
          $ fun (_, _, _, u, _) -> u );
          ( Field.optional "pad"
              ~present:Expr.(Field.ref f_proto = int 1)
              (byte_array ~size:(int 2))
          $ fun (_, _, _, _, p) -> p );
        ]
  in
  let f_kind = Field.make "kind" uint16be in
  Codec.make "NestTop"
    (fun src kind ip -> (src, kind, ip))
    Codec.
      [
        (Field.make "src" (byte_array ~size:(int 6)) $ fun (s, _, _) -> s);
        (f_kind $ fun (_, k, _) -> k);
        ( Field.optional "ip"
            ~present:Expr.(Field.ref f_kind = int 0x800)
            (codec ip)
        $ fun (_, _, i) -> i );
      ]

let visitor_names s =
  List.map
    (fun f -> f.Wire.Private.Everparse.name)
    (Private.Everparse.visitor_fields s)

let test_ffi_nested_visitor_paths () =
  let s = Everparse.project ~mode:`Ffi (nested_stack ()) in
  Alcotest.(check (list string))
    "one member per scalar, named by path, and a flag per optional"
    [
      "src";
      "kind";
      "ip";
      "ip_present";
      "ip_src";
      "ip_proto";
      "ip_tcp_present";
      "ip_tcp_port";
      "ip_tcp_seq";
      "ip_tcp_off";
      "ip_tcp_rest";
      "ip_udp_present";
      "ip_udp_port";
      "ip_udp_len";
      "ip_pad";
      "ip_pad_present";
    ]
    (visitor_names s);
  let fields = Private.Everparse.visitor_fields s in
  Alcotest.(check (list int))
    "indices follow declaration order"
    (List.init (List.length fields) Fun.id)
    (List.map (fun f -> f.Wire.Private.Everparse.idx) fields);
  let c_type name =
    (List.find (fun f -> f.Wire.Private.Everparse.name = name) fields)
      .Wire.Private.Everparse.c_type
  in
  Alcotest.(check string)
    "the optional keeps its offset" "uint32_t" (c_type "ip");
  Alcotest.(check string) "a presence flag" "uint8_t" (c_type "ip_present");
  Alcotest.(check string) "a nested scalar" "uint32_t" (c_type "ip_src");
  Alcotest.(check string) "a nested bitfield" "uint8_t" (c_type "ip_tcp_off");
  let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains ~sub out))
    [
      "typedef struct WireNestIp(mutable WireCtx *ctx)";
      "typedef struct WireNestT(mutable WireCtx *ctx)";
      "typedef struct WireNestU(mutable WireCtx *ctx)";
      "NestTopSetU32BE(ctx, (UINT32) 4, src)";
      "NestTopSetU16BE(ctx, (UINT32) 7, port)";
      "NestTopSetU16BE(ctx, (UINT32) 12, port)";
      "NestTopSetU8(ctx, (UINT32) 9, off)";
      "NestTopSetU8(ctx, (UINT32) 3, ((";
      "NestTopSetU8(ctx, (UINT32) 15, ((";
      "default: NestIp(ctx) v1;";
    ];
  Alcotest.(check bool)
    "the setters are declared before the structs that call them" true
    (index_of ~sub:"extern unit NestTopSetU8" out
    < index_of ~sub:"typedef struct WireNestT" out)

(* A member holds what its setter is passed: an integer under [map] keeps its
   width, at the top and nested, and a field handed out as an offset keeps a
   32-bit one. *)
let test_ffi_member_widths () =
  let wide = map ~decode:Fun.id ~encode:Fun.id uint64be in
  let inner =
    Codec.make "WideIn"
      (fun w g -> (w, g))
      Codec.[ Field.make "w" wide $ fst; Field.make "g" uint8 $ snd ]
  in
  let f_t = Field.make "t" uint8 in
  let c =
    Codec.make "WideTop"
      (fun t w o i -> (t, w, o, i))
      Codec.
        [
          (f_t $ fun (t, _, _, _) -> t);
          (Field.make "w" wide $ fun (_, w, _, _) -> w);
          ( Field.optional "o" ~present:Expr.(Field.ref f_t = int 1) uint8
          $ fun (_, _, o, _) -> o );
          (Field.make "i" (codec inner) $ fun (_, _, _, i) -> i);
        ]
  in
  Alcotest.(check (list (triple string string string)))
    "member, its type, its setter's value type"
    [
      ("t", "uint8_t", "uint8_t");
      ("w", "uint64_t", "uint64_t");
      ("o", "uint32_t", "uint32_t");
      ("o_present", "uint8_t", "uint8_t");
      ("i", "uint32_t", "uint32_t");
      ("i_w", "uint64_t", "uint64_t");
      ("i_g", "uint8_t", "uint8_t");
    ]
    (List.map
       (fun (f : Private.Everparse.visitor_field) ->
         (f.name, f.c_type, f.val_c_type))
       (Private.Everparse.visitor_fields (Everparse.project ~mode:`Ffi c)))

(* An optional scalar of an embedded codec has a member after its flag, set
   by a codec of that one field that the optional's region parses. *)
let test_ffi_nested_optional_scalar () =
  let f_k = Field.make "k" uint8 in
  let present = Expr.(Field.ref f_k = int 1) in
  let inner =
    Codec.make "OptIn"
      (fun k o -> (k, o))
      Codec.[ f_k $ fst; Field.optional "o" ~present uint16be $ snd ]
  in
  let c =
    Codec.make "OptTop"
      (fun t i -> (t, i))
      Codec.[ Field.make "t" uint8 $ fst; Field.make "i" (codec inner) $ snd ]
  in
  let s = Everparse.project ~mode:`Ffi c in
  Alcotest.(check (list string))
    "members"
    [ "t"; "i"; "i_k"; "i_o_present"; "i_o" ]
    (visitor_names s);
  let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains ~sub out))
    [
      "UINT16BE v {:on-success OptTopSetU16BE(ctx, (UINT32) 4, v);";
      "Some_i_o(ctx) o[:byte-size";
    ]

(* A byte span of an embedded codec has a member, as one of the entrypoint has,
   and its setter is passed the span's position. *)
let test_ffi_nested_byte_span () =
  let f_len = Field.make "len" uint16be in
  let inner =
    Codec.make "SpanIn"
      (fun hi lo len key -> (hi, lo, len, key))
      Codec.
        [
          (Field.make "hi" (bits ~width:4 U8) $ fun (h, _, _, _) -> h);
          (Field.make "lo" (bits ~width:4 U8) $ fun (_, l, _, _) -> l);
          (f_len $ fun (_, _, l, _) -> l);
          ( Field.make "key" (byte_array ~size:(Field.ref f_len))
          $ fun (_, _, _, k) -> k );
        ]
  in
  let c =
    Codec.make "SpanTop"
      (fun t i -> (t, i))
      Codec.[ Field.make "t" uint8 $ fst; Field.make "i" (codec inner) $ snd ]
  in
  let s = Everparse.project ~mode:`Ffi c in
  Alcotest.(check (list string))
    "members"
    [ "t"; "i"; "i_hi"; "i_lo"; "i_len"; "i_key" ]
    (visitor_names s);
  let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
  let sub =
    "UINT8 key[:byte-size len] {:on-success var pos = field_pos_32; \
     SpanTopSetBytes(ctx, (UINT32) 5, pos); return true; };"
  in
  Alcotest.(check bool) sub true (contains ~sub out)

(* A byte span after a field of variable size has no static offset: its setter
   is passed the position 3D reads it at, through a variable no field of the
   struct names. *)
let test_ffi_byte_span_position () =
  let f_n = Field.make "n" uint8 in
  let c =
    Codec.make "SpanPos"
      (fun n pos d -> (n, pos, d))
      Codec.
        [
          (f_n $ fun (n, _, _) -> n);
          ( Field.make "pos" (byte_array ~size:(Field.ref f_n))
          $ fun (_, p, _) -> p );
          (Field.make "d" (byte_array ~size:(int 2)) $ fun (_, _, d) -> d);
        ]
  in
  let out =
    flatten
      (to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c)))
  in
  let sub =
    "UINT8 d[:byte-size 2] {:on-success var pos_ = field_pos_32; \
     SpanPosSetBytes(ctx, (UINT32) 2, pos_); return true; };"
  in
  Alcotest.(check bool) sub true (contains ~sub out);
  Alcotest.(check bool)
    "no byte span is handed a constant offset" false
    (contains ~sub:"SetBytes(ctx, (UINT32) 2, (UINT32)" out)

(* A path can spell a field's own name: [ip.src] flattens to [ip_src], as the
   field [ip_src] is named. The later member takes [ip_src_2], whichever of
   the two comes first, and each setter call writes its own member. *)
let test_ffi_nested_name_apart () =
  let inner =
    Codec.make "ApartIn"
      (fun a b -> (a, b))
      Codec.[ Field.make "src" uint8 $ fst; Field.make "dst" uint8 $ snd ]
  in
  let check what c members fields setters =
    let s = Everparse.project ~mode:`Ffi c in
    Alcotest.(check (list string))
      (what ^ ": members") members (visitor_names s);
    Alcotest.(check (list (pair string string)))
      (what ^ ": the member of each field")
      fields
      Private.Everparse.Raw.(members (struct_of_codec c));
    let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
    List.iter
      (fun sub ->
        Alcotest.(check bool) (what ^ ": " ^ sub) true (contains ~sub out))
      setters
  in
  check "ip_src first"
    (Codec.make "ApartTop"
       (fun a b -> (a, b))
       Codec.
         [
           Field.make "ip_src" uint8 $ fst; Field.make "ip" (codec inner) $ snd;
         ])
    [ "ip_src"; "ip"; "ip_src_2"; "ip_dst" ]
    [ ("ip_src", "ip_src"); ("ip", "ip") ]
    [
      "ApartTopSetU8(ctx, (UINT32) 0, ip_src)";
      "ApartTopSetU8(ctx, (UINT32) 2, src)";
    ];
  check "ip first"
    (Codec.make "ApartIp"
       (fun a b -> (a, b))
       Codec.
         [
           Field.make "ip" (codec inner) $ fst; Field.make "ip_src" uint8 $ snd;
         ])
    [ "ip"; "ip_src"; "ip_dst"; "ip_src_2" ]
    [ ("ip", "ip"); ("ip_src", "ip_src_2") ]
    [
      "ApartIpSetU8(ctx, (UINT32) 1, src)";
      "ApartIpSetU8(ctx, (UINT32) 3, ip_src)";
    ]

let test_ffi_nested_shared_codec () =
  (* One sub-codec at two paths calls the setters with two sets of indices, so
     each path gets a struct of its own. *)
  let leaf =
    Codec.make "Leaf2"
      (fun x y -> (x, y))
      Codec.[ Field.make "x" uint16be $ fst; Field.make "y" uint8 $ snd ]
  in
  let c =
    Codec.make "Twice"
      (fun a b -> (a, b))
      Codec.
        [ Field.make "a" (codec leaf) $ fst; Field.make "b" (codec leaf) $ snd ]
  in
  let s = Everparse.project ~mode:`Ffi c in
  Alcotest.(check (list string))
    "members"
    [ "a"; "a_x"; "a_y"; "b"; "b_x"; "b_y" ]
    (visitor_names s);
  let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains ~sub out))
    [
      "} Leaf2_a;";
      "} Leaf2_b;";
      "TwiceSetU16BE(ctx, (UINT32) 1, x)";
      "TwiceSetU16BE(ctx, (UINT32) 4, x)";
      "Leaf2_a(ctx) a";
      "Leaf2_b(ctx) b";
    ]

let test_ffi_single_field_codec () =
  (* EverParse reads a one-field struct as its field and refuses a setter on
     both, so such a codec directly in an entrypoint field (which has its own
     setter) is not flattened; under an optional it is. *)
  let one =
    Codec.make "OneF" Fun.id Codec.[ Field.make "x" uint16be $ Fun.id ]
  in
  let f_g = Field.make "g" uint8 in
  let c =
    Codec.make "OneTop"
      (fun g a b -> (g, a, b))
      Codec.
        [
          (f_g $ fun (g, _, _) -> g);
          (Field.make "a" (codec one) $ fun (_, a, _) -> a);
          ( Field.optional "b" ~present:Expr.(Field.ref f_g = int 1) (codec one)
          $ fun (_, _, b) -> b );
        ]
  in
  let s = Everparse.project ~mode:`Ffi c in
  Alcotest.(check (list string))
    "members"
    [ "g"; "a"; "b"; "b_present"; "b_x" ]
    (visitor_names s);
  let out = flatten (to_3d (Wire.Private.Everparse.module_ s)) in
  List.iter
    (fun sub -> Alcotest.(check bool) sub true (contains ~sub out))
    [ "} OneF;"; "} OneF_b;"; "OneF a"; "OneF_b(ctx) b[:byte-size" ]

let test_ffi_unflattened_shapes () =
  (* Without an embedded codec the visitor is the entrypoint's fields, and an
     optional has no flag. A codec inside an array is validated, not flattened:
     it keeps its own scope. *)
  let f_g = Field.make "g" uint8 in
  let flat =
    Codec.make "FlatOpt"
      (fun g a -> (g, a))
      Codec.
        [
          f_g $ fst;
          Field.optional "a" ~present:Expr.(Field.ref f_g <> int 0) uint8 $ snd;
        ]
  in
  Alcotest.(check (list string))
    "no flag without nesting" [ "g"; "a" ]
    (visitor_names (Everparse.project ~mode:`Ffi flat));
  let inner =
    Codec.make "ArrIn" Fun.id Codec.[ Field.make "x" uint8 $ Fun.id ]
  in
  let arr =
    Codec.make "ArrTop" Fun.id
      Codec.[ Field.make "xs" (array ~len:(int 2) (codec inner)) $ Fun.id ]
  in
  let s = Everparse.project ~mode:`Ffi arr in
  Alcotest.(check (list string)) "array elements" [ "xs" ] (visitor_names s);
  Alcotest.(check bool)
    "the element struct takes no ctx" true
    (contains ~sub:"typedef struct WireArrIn\n{"
       (to_3d (Wire.Private.Everparse.module_ s)))

let test_3d_span_guard_once () =
  (* A span sized [length - 8] puts [length >= 8] on [length]. When the field
     already states it, or two spans need it, it is written once. *)
  let render c =
    flatten
      (to_3d
         (Wire.Private.Everparse.module_
            (Everparse.project ~mode:`Standalone c)))
  in
  let checked =
    Field.make "length" uint16be ~where:(fun x -> Expr.(Field.ref x >= int 8))
  in
  let c =
    Codec.make "GuardOnce"
      (fun l p -> (l, p))
      Codec.
        [
          checked $ fst;
          Field.make "p" (byte_slice ~size:Expr.(Field.ref checked - int 8))
          $ snd;
        ]
  in
  let out = render c in
  Alcotest.(check bool)
    "the stated guard is kept" true
    (contains ~sub:"length { (length >= 8) }" out);
  Alcotest.(check bool)
    "and not repeated" false
    (contains ~sub:"&& (length >= 8)" out);
  let plain = Field.make "n" uint8 in
  let twice =
    Codec.make "GuardTwice"
      (fun n a b -> (n, a, b))
      Codec.
        [
          (plain $ fun (n, _, _) -> n);
          ( Field.make "a" (byte_slice ~size:Expr.(Field.ref plain - int 2))
          $ fun (_, a, _) -> a );
          ( Field.make "b" (byte_slice ~size:Expr.(Field.ref plain - int 2))
          $ fun (_, _, b) -> b );
        ]
  in
  Alcotest.(check bool)
    "two spans give one guard" true
    (contains ~sub:"UINT8 n { (n >= 2) };" (render twice))

let test_3d_on_act_drops_bool_return () =
  (* An [:act] block is unit in 3D, so the trailing [return_bool] of an
     [on_act] body, a no-op success in OCaml, is dropped. *)
  let out = Param.output "out" uint8 in
  let f_v = Field.make "v" uint8 in
  let f =
    Field.make "v" uint8
      ~action:
        (Action.on_act
           [
             Action.assign out (Field.ref f_v);
             Action.return_bool (Expr.bool true);
           ])
  in
  let codec = Codec.make "ActOnAct" (fun v -> v) Codec.[ (f $ fun v -> v) ] in
  let out3d =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool) "emits an :act block" true (contains ~sub:":act" out3d);
  Alcotest.(check bool)
    "the :act block has no bool return" false
    (contains ~sub:"return" out3d);
  let standalone =
    to_3d
      (Wire.Private.Everparse.module_
         (Everparse.project ~mode:`Standalone codec))
  in
  Alcotest.(check bool)
    "standalone: an :act block" true
    (contains ~sub:":act" standalone);
  Alcotest.(check bool)
    "standalone: no bool return" false
    (contains ~sub:"return" standalone)

let test_3d_on_success_conditional_return () =
  (* 3D rejects a bare [if] that returns Bool and any statement after it, so
     the setter moves before the [if] and an [else { return true }] is
     added. *)
  let out = Param.output "out" uint8 in
  let f_v = Field.make "v" uint8 in
  let f =
    Field.make "v" uint8
      ~action:
        (Action.on_success
           [
             Action.assign out (Field.ref f_v);
             Action.if_ (Expr.bool true) [ Action.return_bool (Expr.bool true) ];
           ])
  in
  let codec = Codec.make "ActIf" (fun v -> v) Codec.[ (f $ fun v -> v) ] in
  let out3d =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool) "if is present" true (contains ~sub:"if (" out3d);
  Alcotest.(check bool)
    "an else branch is synthesised" true
    (contains ~sub:"else {" out3d);
  Alcotest.(check bool)
    "the field setter runs before the if" true
    (contains ~sub:"ActIfSetU8" out3d)

(* Whether building the codec [mk] makes, or projecting it, raises. *)
let projects_or_raises mk =
  match
    to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi (mk ())))
  with
  | (_ : string) -> false
  | exception Invalid_argument _ -> true

let test_3d_negative_literal_rejected () =
  (* 3D has no negative integer literals, so a codec with one is refused when
     it is built, not emitted as C EverParse cannot parse. *)
  let codec () =
    let f =
      Field.make "a" uint8 ~where:(fun f -> Expr.(Field.ref f <> int (-1)))
    in
    Codec.make "NegLit" (fun a -> a) Codec.[ (f $ fun a -> a) ]
  in
  Alcotest.(check bool)
    "negative literal refused" true (projects_or_raises codec)

let test_3d_constant_arith_projects () =
  (* A [Sub] / [Mul] of constants folds, so the constraint projects. *)
  let constc =
    Codec.make "ConstC"
      (fun a -> a)
      Codec.
        [
          Field.make "a" uint8 ~where:(fun a ->
              Expr.(Field.ref a < int 10 * int 5))
          $ Fun.id;
        ]
  in
  Alcotest.(check bool)
    "constant arithmetic still projects" false
    (projects_or_raises (fun () -> constc))

let test_3d_byte_size_mul_bound_rejected () =
  let construct ~bound ~coeff =
    let f_count =
      Field.make "count" uint32 ~where:(fun count ->
          Expr.(Field.ref count <= int bound))
    in
    Codec.make "SizedProduct"
      (fun count data -> (count, data))
      Codec.
        [
          f_count $ fst;
          Field.make "data"
            (byte_array ~size:Expr.(Field.ref f_count * int coeff))
          $ snd;
        ]
  in
  let rejected =
    match construct ~bound:536_870_912 ~coeff:8 with
    | _ -> false
    | exception Invalid_argument msg ->
        contains ~sub:"32-bit" msg && contains ~sub:"data" msg
  in
  Alcotest.(check bool) "2^32 maximum rejected clearly" true rejected;
  Alcotest.(check bool)
    "maximum below 2^32 remains projectable" false
    (projects_or_raises (fun () -> construct ~bound:536_870_911 ~coeff:8));
  let f_count = Field.make "count" uint32 in
  let unbounded () =
    Codec.make "UnboundedProduct"
      (fun count data -> (count, data))
      Codec.
        [
          f_count $ fst;
          Field.make "data"
            (byte_array ~size:Expr.(int max_int * Field.ref f_count))
          $ snd;
        ]
  in
  Alcotest.(check bool)
    "an unbounded product refused" true
    (projects_or_raises unbounded)

let test_schema_authoritative () =
  (* A non-projectable constraint is refused when the codec is built, so
     every codec [Everparse.project] receives projects. *)
  let f = Field.make "a" uint8 in
  let bad () =
    Codec.make "SchemaNeg"
      (fun a b -> (a, b))
      Codec.
        [
          f $ fst;
          Field.make "b" uint8 ~where:(fun b ->
              Expr.(Field.ref f + Field.ref b <> int (-1)))
          $ snd;
        ]
  in
  Alcotest.(check bool)
    "schema rejects a non-projectable codec" true
    (try
       ignore (Everparse.project ~mode:`Ffi (bad ()) : Everparse.t);
       false
     with Invalid_argument _ -> true);
  (* A projectable codec still produces a schema. *)
  let ok =
    Codec.make "SchemaOk" Fun.id Codec.[ Field.make "x" uint8 $ Fun.id ]
  in
  Alcotest.(check bool)
    "schema accepts a projectable codec" false
    (try
       ignore (Everparse.project ~mode:`Ffi ok : Everparse.t);
       false
     with Invalid_argument _ -> true)

let test_signed_constraint_twos_complement () =
  (* A signed field projects to an unsigned UINT, so an ordering constraint is
     rewritten to compare the byte with its sign bit flipped. *)
  let f =
    Field.make "x" int8 ~where:(fun self -> Expr.(Field.ref self < int 100))
  in
  let codec = Codec.make "Signed" (fun v -> v) Codec.[ (f $ fun v -> v) ] in
  let out =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool)
    "two's-complement refinement emitted" true
    (contains ~sub:"(x ^ 128) < 228" out);
  Alcotest.(check bool)
    "raw unsigned comparison not emitted" false
    (contains ~sub:"(x < 100)" out)

let test_signed_equality_twos_complement () =
  (* A signed equality compares the two's-complement byte the projected UINT
     holds, and folds to a constant when the target is outside the signed
     range. *)
  let proj name k =
    to_3d
      (Wire.Private.Everparse.module_
         (Everparse.project ~mode:`Ffi
            (Codec.make name
               (fun v -> v)
               Codec.
                 [
                   ( Field.make "v" int8 ~where:(fun f -> k (Field.ref f))
                   $ fun v -> v );
                 ])))
  in
  let eq_oor = proj "EqOOR" (fun s -> Expr.(s = int 200)) in
  Alcotest.(check bool)
    "out-of-range equality folds to false" true
    (contains ~sub:"v { false }" eq_oor);
  Alcotest.(check bool)
    "out-of-range equality drops the raw constant" false
    (contains ~sub:"200" eq_oor);
  let eq_inr = proj "EqInR" (fun s -> Expr.(s = int (-1))) in
  Alcotest.(check bool)
    "in-range equality uses the two's-complement byte" true
    (contains ~sub:"(v == 255)" eq_inr);
  let ne_oor = proj "NeOOR" (fun s -> Expr.(s <> int 200)) in
  Alcotest.(check bool)
    "out-of-range inequality folds to true" true
    (contains ~sub:"v { true }" ne_oor)

let test_float_ordering_rejected () =
  (* IEEE bit patterns do not order as unsigned integers, so an ordering
     constraint on a float field is refused when the codec is built. *)
  let f =
    Field.make "f" float32 ~where:(fun self -> Expr.(Field.ref self < int 100))
  in
  Alcotest.(check bool)
    "float ordering rejected at build" true
    (raises_invalid (fun () ->
         Codec.make "Flt" (fun v -> v) Codec.[ (f $ fun v -> v) ]))

let test_if_then_else_projects () =
  (* A size where a 0 field means the maximum. *)
  let f_n = Field.make "N" uint16be in
  let span =
    Expr.if_then_else Expr.(Field.ref f_n = int 0) (int 65536) (Field.ref f_n)
  in
  let c =
    Codec.make "Pg"
      (fun n d -> (n, d))
      Codec.
        [
          (f_n $ fun (n, _) -> n);
          (Field.make "Data" (byte_array ~size:span) $ fun (_, d) -> d);
        ]
  in
  let out =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "renders the conditional" true
    (contains ~sub:"? 65536 : N" out)

let test_3d_int64_literal_uses_unsigned_decimal () =
  let f =
    Field.make "a" uint64be ~where:(fun self ->
        Expr.(Field.int64 self > int64 Int64.min_int))
  in
  let codec = Codec.make "I64Lit" Fun.id Codec.[ f $ Fun.id ] in
  let out3d =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool)
    "high-bit int64 literal prints unsigned" true
    (contains ~sub:"9223372036854775808uL" out3d)

let test_3d_int64_mask_projects () =
  (* A sign-magnitude bound on a mapped uint64 masks the sign bit with an int64
     AND, which projects as an [&] refinement. *)
  let f =
    Field.make "Seek" (map ~decode:Fun.id ~encode:Fun.id uint64be)
      ~where:(fun self ->
        Expr.(
          land64 (Field.int64 self) (int64 0x7FFF_FFFF_FFFF_FFFFL)
          <= int64 (Int64.of_int max_int)))
  in
  let codec = Codec.make "MaskSeek" Fun.id Codec.[ f $ Fun.id ] in
  let out =
    to_3d
      (Wire.Private.Everparse.module_
         (Everparse.project ~mode:`Standalone codec))
  in
  Alcotest.(check bool)
    "int64 mask renders as &" true
    (contains ~sub:"(Seek & 9223372036854775807uL)" out)

let test_3d_field_pos_rejected () =
  (* EverParse has no [field_pos] keyword, so a codec using it is refused when
     it is built, not emitted as an undefined identifier. *)
  let codec () =
    let f =
      Field.make "a" uint8 ~where:(fun _ ->
          Expr.(Wire.Private.(of_expr Types.field_pos) = int 0))
    in
    Codec.make "FieldPos" (fun a -> a) Codec.[ (f $ fun a -> a) ]
  in
  Alcotest.(check bool) "field_pos refused" true (projects_or_raises codec)

let suite =
  ( "everparse",
    [
      Alcotest.test_case "generation: bitfields" `Quick test_bitfields;
      Alcotest.test_case "generation: enumerations" `Quick test_enumerations;
      Alcotest.test_case "generation: big-endian enum projection" `Quick
        test_enum_big_endian_projection;
      Alcotest.test_case "generation: field dependence" `Quick
        test_field_dependence;
      Alcotest.test_case "generation: casetype" `Quick test_casetype;
      Alcotest.test_case "generation: a helper follows what it names" `Quick
        test_helper_after_what_it_names;
      Alcotest.test_case "generation: casetype enum-tag labels" `Quick
        test_casetype_enum_tag_labels;
      Alcotest.test_case "generation: wide casetype index error" `Quick
        test_casetype_wide_index_error;
      Alcotest.test_case "generation: uint64 casetype index label" `Quick
        test_casetype_uint64_index_label;
      Alcotest.test_case "generation: if_then_else projects" `Quick
        test_if_then_else_projects;
      Alcotest.test_case "generation: pretty print" `Quick test_pretty_print;
      Alcotest.test_case "3d: signed and float setters" `Quick
        test_3d_signed_float_setters;
      Alcotest.test_case "3d: arithmetic constraint widens operands" `Quick
        test_3d_arith_constraint_widens;
      Alcotest.test_case "3d: constant sub/mul constraint projects" `Quick
        test_3d_constant_arith_projects;
      Alcotest.test_case "3d: certain byte-size multiplication overflow" `Quick
        test_3d_byte_size_mul_bound_rejected;
      Alcotest.test_case "3d: only a codec that projects builds" `Quick
        test_schema_authoritative;
      Alcotest.test_case "3d: array enum element decl" `Quick
        test_3d_array_enum_element_decl;
      Alcotest.test_case "3d: array open enum element renders base" `Quick
        test_3d_array_open_enum_element;
      Alcotest.test_case "generation: open enum accepts and has no refinement"
        `Quick test_enum_open_accepts_and_no_refinement;
      Alcotest.test_case "3d: enum membership refinement" `Quick
        test_3d_enum_membership;
      Alcotest.test_case "3d: enum membership on list elements" `Quick
        test_3d_enum_membership_list_elements;
      Alcotest.test_case "3d: formal and label positions" `Quick
        test_formal_and_label_positions;
      Alcotest.test_case "3d: casetype case bodies keep refinements" `Quick
        test_casetype_case_bodies_keep_refinements;
      Alcotest.test_case "3d: integer casetype tags dispatch" `Quick
        test_casetype_integer_tags_dispatch;
      Alcotest.test_case "3d: signed casetype tags as bit patterns" `Quick
        test_casetype_signed_tags;
      Alcotest.test_case "3d: signed enums as bit patterns" `Quick
        test_signed_enums;
      Alcotest.test_case "3d: casetype tag over map/where/uint64 bases" `Quick
        test_3d_casetype_tag_int_carriers;
      Alcotest.test_case "seeds: follow the compared field" `Quick
        test_seeds_follow_the_compared_field;
      Alcotest.test_case "seeds: lookup names its table indices" `Quick
        test_lookup_field_seed;
      Alcotest.test_case "seeds: casetype tag names its case indices" `Quick
        test_casetype_tag_field_seed;
      Alcotest.test_case "3d: nested byte_array_where refined typedef" `Quick
        test_3d_nested_byte_array_where;
      Alcotest.test_case "3d: sub-codec declaration order" `Quick
        test_3d_sub_codec_declaration_order;
      Alcotest.test_case "3d: sub-codec refined-byte typedef" `Quick
        test_3d_sub_codec_refined_byte_typedef;
      Alcotest.test_case "3d: static optional transparent projection" `Quick
        test_3d_static_optional_transparent;
      Alcotest.test_case "3d: absent optional projects to unit" `Quick
        test_3d_absent_optional_projects_to_unit;
      Alcotest.test_case "3d: optional over a parametric sub-codec" `Quick
        test_3d_optional_over_param_codec;
      Alcotest.test_case "ffi: nested visitor paths" `Quick
        test_ffi_nested_visitor_paths;
      Alcotest.test_case "ffi: a member is as wide as its setter's value" `Quick
        test_ffi_member_widths;
      Alcotest.test_case "ffi: an optional scalar of an embedded codec" `Quick
        test_ffi_nested_optional_scalar;
      Alcotest.test_case "ffi: a byte span of an embedded codec" `Quick
        test_ffi_nested_byte_span;
      Alcotest.test_case "ffi: a byte span after a variable-size field" `Quick
        test_ffi_byte_span_position;
      Alcotest.test_case "ffi: a path that spells a field's name" `Quick
        test_ffi_nested_name_apart;
      Alcotest.test_case "ffi: nested shared codec" `Quick
        test_ffi_nested_shared_codec;
      Alcotest.test_case "ffi: single-field codec" `Quick
        test_ffi_single_field_codec;
      Alcotest.test_case "3d: span guard written once" `Quick
        test_3d_span_guard_once;
      Alcotest.test_case "ffi: unflattened shapes" `Quick
        test_ffi_unflattened_shapes;
      Alcotest.test_case "3d: on_act drops the trailing bool return" `Quick
        test_3d_on_act_drops_bool_return;
      Alcotest.test_case "3d: on_success conditional return to if/else" `Quick
        test_3d_on_success_conditional_return;
      Alcotest.test_case "3d: negative literal refused when built" `Quick
        test_3d_negative_literal_rejected;
      Alcotest.test_case "3d: signed constraint two's-complement" `Quick
        test_signed_constraint_twos_complement;
      Alcotest.test_case "3d: signed equality two's-complement" `Quick
        test_signed_equality_twos_complement;
      Alcotest.test_case "3d: float ordering rejected" `Quick
        test_float_ordering_rejected;
      Alcotest.test_case "3d: int64 literal unsigned decimal" `Quick
        test_3d_int64_literal_uses_unsigned_decimal;
      Alcotest.test_case "3d: int64 mask projects to refinement" `Quick
        test_3d_int64_mask_projects;
      Alcotest.test_case "3d: field_pos refused when built" `Quick
        test_3d_field_pos_rejected;
    ] )
