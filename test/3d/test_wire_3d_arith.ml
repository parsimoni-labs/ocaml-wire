(* Tests for the arithmetic of a projection: what [Codec.make] accepts, 3d.exe
   verifies, and the generated C computes as the codec does. *)

open Wire

(* Values stored into outputs of each width: a [uint16] that an earlier
   refinement bounds below 256 narrowed into a [uint8], an increment guarded by
   an [if], [sizeof this] into a [uint32] and a [uint8] widened into a
   [uint16]. *)
let assign_codec =
  let small = Param.output "small" uint8 in
  let next = Param.output "next" uint8 in
  let size_p = Param.output "size" uint32be in
  let wide = Param.output "wide" uint16be in
  let x =
    Field.make "x" uint16be ~where:(fun x -> Expr.(Field.ref x <= int 200))
  in
  let y = Field.make "y" uint8 in
  Codec.make "AssignNarrow"
    (fun x y -> (x, y))
    Codec.
      [
        x $ fst;
        Field.make "y" uint8
          ~action:
            (Action.on_success
               [
                 Action.assign small (Field.ref x);
                 Action.assign size_p sizeof_this;
                 Action.assign wide (Field.ref y);
                 Action.if_
                   Expr.(Field.ref y < int 255)
                   [ Action.assign next Expr.(Field.ref y + int 1) ];
               ])
        $ snd;
      ]

let test_assignments () =
  Gate.needs_3d_exe ();
  let line = Agree.corpus_line "AssignNarrow" assign_codec in
  Agree.differential_ok ~name:"assignspec" ~package:"assign-doc"
    ~corpus:
      (`Lines
         [
           line "000000" true;
           line "00c8ff" true;
           line "00c9ff" false;
           line "ffff00" false;
         ])
    [ Wire_3d.pack assign_codec ]

(* The values [agree] printed for the inputs it accepted, as [(hex, values)]. *)
let printed_outputs name output =
  String.split_on_char '\n' output
  |> List.filter_map (fun line ->
      match String.split_on_char ' ' line with
      | [ "out"; n; hex; values ] when String.equal n name -> Some (hex, values)
      | _ -> None)

(* The validators of [codecs] give each input of [lines] the codec's verdict
   and, to each one accepted, the output values [expected] gives it. *)
let outputs_agree ~name ~package codecs lines expected =
  Agree.with_agree ~name ~package codecs (fun run ->
      match run (`Lines (List.map snd lines)) with
      | Unix.WEXITED 0, output ->
          List.iter
            (fun (codec, hex) ->
              let got =
                List.assoc_opt hex (printed_outputs codec output)
                |> Option.value ~default:"none"
              in
              Alcotest.(check string)
                (Fmt.str "%s %s outputs" codec hex)
                (expected codec hex) got)
            (List.map fst lines)
      | _, output -> Alcotest.failf "agree %s failed:\n%s" name output)

let hex_bytes hex =
  Bytes.init
    (String.length hex / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

(* A 64-bit field stored into a 64-bit output, which the C holds whole: the
   codec accepts the values past the native int and its outputs read as the
   C's. *)
let out64 = Param.output "out64" uint64be
let outs64 = Param.output "outs64" int64be

let out64_codec =
  let x = Field.make "x" uint64be in
  Codec.make "Out64" Fun.id
    Codec.
      [
        Field.make "x" uint64be
          ~action:
            (Action.on_success
               [
                 Action.assign out64 (Field.ref x);
                 Action.assign outs64 (Field.ref x);
               ])
        $ Fun.id;
      ]

let test_wide_outputs () =
  Gate.needs_3d_exe ();
  let inputs =
    [
      "0000000000000005";
      "3fffffffffffffff";
      "4000000000000000";
      "8000000000000001";
      "ffffffffffffffff";
    ]
  in
  let line = Agree.corpus_line "Out64" out64_codec in
  let expected _ hex =
    let env = Codec.env out64_codec in
    match Codec.decode ~env out64_codec (hex_bytes hex) ~off:0 with
    | Error _ -> "none"
    | Ok _ ->
        Fmt.str "%Lu,%Lu"
          (UInt64.to_int64 (Param.get env out64))
          (Param.get env outs64)
  in
  outputs_agree ~name:"out64spec" ~package:"out64-doc"
    [ Wire_3d.pack out64_codec ]
    (List.map (fun hex -> (("Out64", hex), line hex true)) inputs)
    expected

(* [sizeof this] stored into a [uint8] output, narrowed with the cast 3d.exe
   verifies on the constant it knows, and read by a per-byte condition, where
   it is the one-byte element struct's size. *)
let this8 = Param.output "this8" uint8

let sizeof_codec =
  Codec.make "SizeofThis"
    (fun a d -> (a, d))
    Codec.
      [
        Field.make "a" uint16be
          ~action:(Action.on_success [ Action.assign this8 sizeof_this ])
        $ fst;
        Field.make "d"
          (byte_array_where ~size:(int 2)
             ~per_byte:Expr.(fun b -> b <= sizeof_this))
        $ snd;
      ]

let test_sizeof_this () =
  Gate.needs_3d_exe ();
  let line = Agree.corpus_line "SizeofThis" sizeof_codec in
  let expected _ hex =
    let env = Codec.env sizeof_codec in
    match Codec.decode ~env sizeof_codec (hex_bytes hex) ~off:0 with
    | Error _ -> "none"
    | Ok _ -> Fmt.str "%d" (UInt8.to_int (Param.get env this8))
  in
  outputs_agree ~name:"sizeofspec" ~package:"sizeof-doc"
    [ Wire_3d.pack sizeof_codec ]
    (List.map
       (fun (hex, ok) -> (("SizeofThis", hex), line hex ok))
       [
         ("00000000", true);
         ("00000101", true);
         ("00000201", false);
         ("ffff0100", true);
       ])
    expected

(* An [if] storing into an output in the [:act] blocks of two bitfields of one
   word: the C stores what the codec does. 3D declares [b] before [a], so
   [b]'s action does not read [a]. *)
let bit_act = Param.output "bit_act" uint8
let bit_ok = Param.output "bit_ok" uint8

let bits_act_codec =
  let a = Field.make "a" (bits ~width:4 U8) in
  let b = Field.make "b" (bits ~width:4 U8) in
  Codec.make "BitsAct"
    (fun a b -> (a, b))
    Codec.
      [
        Field.make "a" (bits ~width:4 U8)
          ~action:
            (Action.on_act
               [
                 Action.if_
                   Expr.(Field.ref a > int 3)
                   [ Action.assign bit_act (Field.ref a) ];
               ])
        $ fst;
        Field.make "b" (bits ~width:4 U8)
          ~action:
            (Action.on_act
               [
                 Action.if_
                   Expr.(Field.ref b < int 8)
                   [ Action.assign bit_ok (Field.ref b) ]
                   ~else_:[ Action.assign bit_ok (int 15) ];
               ])
        $ snd;
      ]

let test_bits_act () =
  Gate.needs_3d_exe ();
  let line = Agree.corpus_line "BitsAct" bits_act_codec in
  let expected _ hex =
    let env = Codec.env bits_act_codec in
    match Codec.decode ~env bits_act_codec (hex_bytes hex) ~off:0 with
    | Error _ -> "none"
    | Ok _ ->
        Fmt.str "%d,%d"
          (UInt8.to_int (Param.get env bit_act))
          (UInt8.to_int (Param.get env bit_ok))
  in
  outputs_agree ~name:"bitsactspec" ~package:"bits-act-doc"
    [ Wire_3d.pack bits_act_codec ]
    (List.map
       (fun hex -> (("BitsAct", hex), line hex true))
       [ "00"; "31"; "42"; "57"; "f0"; "ff" ])
    expected

(* A per-byte condition past the native int, which 3D computes at its [UINT64]
   and the codec on 64 bits: [b + k] reaches [max_int] at [b = 5] only. *)
let per_byte_codec =
  Codec.make "PerByteWide" Fun.id
    Codec.
      [
        Field.make "d"
          (byte_array_where ~size:(int 4)
             ~per_byte:
               Expr.(fun b -> b + int Stdlib.(max_int - 5) <> int max_int))
        $ Fun.id;
      ]

let test_per_byte () =
  Gate.needs_3d_exe ();
  let line = Agree.corpus_line "PerByteWide" per_byte_codec in
  Agree.differential_ok ~name:"perbytespec" ~package:"per-byte-doc"
    ~corpus:
      (`Lines
         [
           line "04040404" true;
           line "05050505" false;
           line "06060606" true;
           line "ff04ff04" true;
           line "04050404" false;
         ])
    [ Wire_3d.pack per_byte_codec ]

(* An optional region sized by [a * 4] over a [uint8]: its declaration reads
   [a] as a [UINT32] and states the [a <= 255] the record proves. *)
let opt_region_codec =
  let inner =
    Codec.make "Word" Fun.id Codec.[ Field.make "x" uint32be $ Fun.id ]
  in
  let a = Field.make "a" uint8 in
  Codec.make "OptRegionMul"
    (fun a r -> (a, r))
    Codec.
      [
        a $ fst;
        Field.optional "r"
          ~present:Expr.(Field.ref a > int 0)
          (nested ~size:Expr.(Field.ref a * int 4) (codec inner))
        $ snd;
      ]

(* The same region under a [map]: the bound goes around the region, inside
   the map. *)
let opt_map_codec =
  let inner =
    Codec.make "Word2" Fun.id Codec.[ Field.make "x" uint32be $ Fun.id ]
  in
  let a = Field.make "a" uint8 in
  Codec.make "OptRegionMap"
    (fun a r -> (a, r))
    Codec.
      [
        a $ fst;
        Field.optional "r"
          ~present:Expr.(Field.ref a > int 0)
          (map ~decode:Fun.id ~encode:Fun.id
             (nested ~size:Expr.(Field.ref a * int 4) (codec inner)))
        $ snd;
      ]

let test_optional_region () =
  Gate.needs_3d_exe ();
  let line = Agree.corpus_line "OptRegionMul" opt_region_codec in
  let line_map = Agree.corpus_line "OptRegionMap" opt_map_codec in
  Agree.differential_ok ~name:"optregionspec" ~package:"opt-region-doc"
    ~corpus:
      (`Lines
         [
           line "00" true;
           line "0112345678" true;
           line "01123456" false;
           line "021234567812345678" false;
           line_map "00" true;
           line_map "0112345678" true;
           line_map "01123456" false;
         ])
    [ Wire_3d.pack opt_region_codec; Wire_3d.pack opt_map_codec ]

(* [sizeof_this] read by a [where] clause and by the gate of an optional field,
   fixed and sized: 3D resolves it to the bytes before the first field of
   variable size, 2 for [SzWhere] and 1 for the others, and the codec gives each
   input the C's verdict. An [optional_or] projects as a plain field, so its
   gate only picks the value and both verdicts are the plain field's. *)
let sz_a = Field.make "a" uint8

let sz_record name c =
  Codec.make name
    (fun a c d -> (a, c, d))
    Codec.
      [
        (sz_a $ fun (x, _, _) -> x);
        (c $ fun (_, x, _) -> x);
        (Field.make "d" uint8 $ fun (_, _, x) -> x);
      ]

let sz_present = Expr.(sizeof_this = Field.ref sz_a)

let test_sizeof_this_gates () =
  Gate.needs_3d_exe ();
  let where =
    let a =
      Field.make "a" uint8 ~where:(fun a -> Expr.(sizeof_this = Field.ref a))
    in
    Codec.make "SzWhere"
      (fun a b -> (a, b))
      Codec.[ a $ fst; Field.make "b" uint8 $ snd ]
  in
  let opt_fixed =
    sz_record "SzOptFixed" (Field.optional "c" ~present:sz_present uint8)
  in
  let opt_var =
    sz_record "SzOptVar"
      (Field.optional "c" ~present:sz_present
         (byte_array ~size:(Field.ref sz_a)))
  in
  let opt_or_fixed =
    sz_record "SzOptOrFixed"
      (Field.optional_or "c" ~present:sz_present ~default:UInt8.zero uint8)
  in
  let opt_or_var =
    sz_record "SzOptOrVar"
      (Field.optional_or "c" ~present:sz_present ~default:""
         (byte_array ~size:(Field.ref sz_a)))
  in
  let lines name c cases =
    List.map (fun (hex, ok) -> Agree.corpus_line name c hex ok) cases
  in
  Agree.differential_ok ~name:"sizeofgates" ~package:"sizeof-gates"
    ~corpus:
      (`Lines
         (lines "SzWhere" where
            [ ("0202", true); ("0302", false); ("0102", false) ]
         @ lines "SzOptFixed" opt_fixed
             [
               ("010709", true);
               ("0107", false);
               ("0007", true);
               ("000709", false);
             ]
         @ lines "SzOptVar" opt_var
             [ ("017809", true); ("0109", false); ("0009", true) ]
         @ lines "SzOptOrFixed" opt_or_fixed
             [ ("030709", true); ("000709", true) ]
         @ lines "SzOptOrVar" opt_or_var
             [ ("017809", true); ("02787909", true) ]))
    [
      Wire_3d.pack where;
      Wire_3d.pack opt_fixed;
      Wire_3d.pack opt_var;
      Wire_3d.pack opt_or_fixed;
      Wire_3d.pack opt_or_var;
    ]

(* A union whose tag is a 64-bit field: 3D's switch compares all 64 bits, so a
   tag the native int does not hold takes the default, or fails with none. *)
let union_tag64 name tag ~index ~default =
  let f_tag = Field.make "Tag" tag and casetype = name ^ "Body" in
  let explicit =
    case ~index uint8 ~inject:Either.left ~project:Either.find_left
  in
  let cases =
    if default then
      [
        explicit;
        Wire.default uint8
          ~inject:(fun t v -> Either.right (t, v))
          ~project:Either.find_right;
      ]
    else [ explicit ]
  in
  Codec.make name
    (fun tag body -> (tag, body))
    Codec.[ f_tag $ fst; Field.union "Body" ~on:f_tag ~casetype cases $ snd ]

let test_union_tag64 () =
  Gate.needs_3d_exe ();
  let u64 =
    union_tag64 "UnionTagU64" uint64be ~index:(UInt64.of_int64 5L) ~default:true
  and i64 = union_tag64 "UnionTagI64" int64be ~index:5L ~default:true
  and closed =
    union_tag64 "UnionTagClosed" uint64be ~index:(UInt64.of_int64 5L)
      ~default:false
  in
  let tags = [ "0000000000000005"; "8000000000000005"; "ffffffffffffffff" ] in
  let lines name c ~wide =
    List.map
      (fun t -> Agree.corpus_line name c (t ^ "07") (wide || t = List.hd tags))
      tags
  in
  Agree.differential_ok ~name:"uniontagspec" ~package:"union-tag-doc"
    ~corpus:
      (`Lines
         (lines "UnionTagU64" u64 ~wide:true
         @ lines "UnionTagI64" i64 ~wide:true
         @ lines "UnionTagClosed" closed ~wide:false))
    [ Wire_3d.pack u64; Wire_3d.pack i64; Wire_3d.pack closed ]

let suite =
  ( "wire_3d_arith",
    [
      Alcotest.test_case "assignments to outputs (needs 3d.exe)" `Quick
        test_assignments;
      Alcotest.test_case "outputs past the native int (needs 3d.exe)" `Quick
        test_wide_outputs;
      Alcotest.test_case "sizeof this into a narrow output (needs 3d.exe)"
        `Quick test_sizeof_this;
      Alcotest.test_case "sizeof this in a where and a gate (needs 3d.exe)"
        `Quick test_sizeof_this_gates;
      Alcotest.test_case "an if in a bitfield action (needs 3d.exe)" `Quick
        test_bits_act;
      Alcotest.test_case
        "per-byte conditions past the native int (needs 3d.exe)" `Quick
        test_per_byte;
      Alcotest.test_case "optional region sized by a product (needs 3d.exe)"
        `Quick test_optional_region;
      Alcotest.test_case "a union's tag past the native int (needs 3d.exe)"
        `Quick test_union_tag64;
    ] )
