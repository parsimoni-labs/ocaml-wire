open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

let test_doc_drops_ffi_scaffolding () =
  (* The standalone projection keeps the structure without the FFI
     callbacks. *)
  let c =
    Codec.make "Pkt" (fun v -> v) Codec.[ (Field.make "v" uint8 $ fun v -> v) ]
  in
  let schema =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  let doc =
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "schema has WireCtx" true
    (contains ~sub:"WireCtx" schema);
  Alcotest.(check bool) "doc has no WireCtx" false (contains ~sub:"WireCtx" doc);
  Alcotest.(check bool) "doc has no WireSet" false (contains ~sub:"WireSet" doc);
  Alcotest.(check bool) "doc keeps the field" true (contains ~sub:"UINT8 v" doc)

let test_doc_enum_as_type () =
  (* An enum field renders as its named 3D enum type, which checks
     membership. *)
  let e = enum "Color" [ ("Red", 0); ("Green", 1); ("Blue", 2) ] uint8 in
  let c =
    Codec.make "Pix" (fun v -> v) Codec.[ (Field.make "Hue" e $ fun v -> v) ]
  in
  let doc =
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "declares the enum" true
    (contains ~sub:"enum Color" doc);
  Alcotest.(check bool)
    "types the field as the enum" true
    (contains ~sub:"Color Hue" doc);
  Alcotest.(check bool)
    "drops the membership refinement" false (contains ~sub:"== 0" doc);
  Alcotest.(check bool)
    "codegen schema keeps membership" true
    (contains ~sub:"== 0"
       (to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))))

let test_doc_codec_citation () =
  (* [Codec.make ~doc] renders as a [/*++ ... --*/] comment on the typedef. *)
  let c =
    Codec.make "Pkt" ~doc:"RFC 9999 section 1"
      (fun v -> v)
      Codec.[ (Field.make "v" uint8 $ fun v -> v) ]
  in
  Alcotest.(check (option string))
    "codec exposes its doc" (Some "RFC 9999 section 1") (Codec.doc c);
  let out =
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "typedef carries the citation comment" true
    (contains ~sub:"/*++ RFC 9999 section 1 --*/" out)

let test_doc_comment_wraps_at_80 () =
  (* A long [?doc] note is wrapped within 80 columns. *)
  let long =
    "RFC 9999 section 4.2.1 the version field carries the protocol revision \
     and must equal the value negotiated during the handshake or the peer \
     rejects the frame as malformed and resets the connection immediately"
  in
  let c =
    Codec.make "Wrapped"
      (fun v -> v)
      Codec.[ (Field.make "v" uint8 ~doc:long $ fun v -> v) ]
  in
  let out =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  let longest =
    String.split_on_char '\n' out
    |> List.fold_left (fun m l -> max m (String.length l)) 0
  in
  Alcotest.(check bool)
    (Fmt.str "no generated line exceeds 80 columns (longest=%d)" longest)
    true (longest <= 80);
  Alcotest.(check bool)
    "the long doc is still a comment" true
    (contains ~sub:"/* RFC 9999 section 4.2.1" out)

let test_doc_merge_dedup () =
  (* [write] merges codecs into one module and declares a shared type once. *)
  let e = enum "Shared" [ ("A", 0); ("B", 1) ] uint8 in
  let c1 =
    Codec.make "One" (fun v -> v) Codec.[ (Field.make "x" e $ fun v -> v) ]
  in
  let c2 =
    Codec.make "Two" (fun v -> v) Codec.[ (Field.make "y" e $ fun v -> v) ]
  in
  let dir = Filename.get_temp_dir_name () in
  let name = "wire_doc_merge_test" in
  Everparse.write ~mode:(`Standalone name) ~outdir:dir
    [
      Everparse.project ~mode:`Standalone c1;
      Everparse.project ~mode:`Standalone c2;
    ];
  let path = Filename.concat dir (String.capitalize_ascii name ^ ".3d") in
  let content = In_channel.with_open_text path In_channel.input_all in
  Sys.remove path;
  let count sub = List.length (Re.all (Re.compile (Re.str sub)) content) in
  Alcotest.(check int) "shared enum declared once" 1 (count "enum Shared");
  Alcotest.(check bool)
    "first struct present" true
    (contains ~sub:"One" content);
  Alcotest.(check bool)
    "second struct present" true
    (contains ~sub:"Two" content)

let test_doc_merge_name_collision () =
  (* A merged spec has one declaration per name, so two codecs declaring
     different types under one name are refused. *)
  let one = enum "Shared" [ ("A", 0); ("B", 1) ] uint8 in
  let two = enum "Shared" [ ("X", 7); ("Y", 9) ] uint8 in
  let codec name e =
    Codec.make name (fun v -> v) Codec.[ (Field.make "x" e $ fun v -> v) ]
  in
  let dir = Filename.get_temp_dir_name () in
  let write name cs =
    Everparse.write ~mode:(`Standalone name) ~outdir:dir
      (List.map (Everparse.project ~mode:`Standalone) cs)
  in
  let msg =
    match
      write "wire_doc_merge_collision" [ codec "One" one; codec "Two" two ]
    with
    | () -> Alcotest.fail "expected a name-collision error"
    | exception Invalid_argument msg -> msg
  in
  Alcotest.(check bool)
    "names both schemas" true
    (contains ~sub:{|"One"|} msg && contains ~sub:{|"Two"|} msg);
  Alcotest.(check bool)
    "names the colliding declaration" true
    (contains ~sub:{|"Shared"|} msg);
  (* Two equal copies of a declaration are emitted once. *)
  let copy = enum "Shared" [ ("A", 0); ("B", 1) ] uint8 in
  let name = "wire_doc_merge_equal_copies" in
  write name [ codec "One" one; codec "Two" copy ];
  let path = Filename.concat dir (String.capitalize_ascii name ^ ".3d") in
  let content = In_channel.with_open_text path In_channel.input_all in
  Sys.remove path;
  Alcotest.(check int)
    "equal copies declared once" 1
    (List.length (Re.all (Re.compile (Re.str "enum Shared")) content))

(* A codec that is both an entrypoint and another codec's field projects twice,
   with and without [entrypoint] and its doc. The merge keeps one declaration,
   with the entrypoint and the doc, in either order. *)
let test_doc_merge_shared_sub_codec () =
  let shared =
    Codec.make "Chunk" ~doc:"The shared chunk header."
      (fun v -> v)
      Codec.[ (Field.make "len" uint8 $ fun v -> v) ]
  in
  let outer =
    Codec.make "Frame"
      (fun k c -> (k, c))
      Codec.
        [
          (Field.make "kind" uint8 $ fun (k, _) -> k);
          (Field.make "chunk" (codec shared) $ fun (_, c) -> c);
        ]
  in
  let dir = Filename.get_temp_dir_name () in
  let write name schemas =
    Everparse.write ~mode:(`Standalone name) ~outdir:dir schemas;
    let path = Filename.concat dir (String.capitalize_ascii name ^ ".3d") in
    let content = In_channel.with_open_text path In_channel.input_all in
    Sys.remove path;
    content
  in
  let sub = Everparse.project ~mode:`Standalone shared in
  let parent = Everparse.project ~mode:`Standalone outer in
  let check order content =
    Alcotest.(check int)
      (order ^ ": Chunk declared once")
      1
      (List.length (Re.all (Re.compile (Re.str "} Chunk;")) content));
    Alcotest.(check bool)
      (order ^ ": Chunk keeps its entrypoint")
      true
      (contains ~sub:"entrypoint\ntypedef struct WireChunk" content);
    Alcotest.(check bool)
      (order ^ ": Chunk keeps its doc")
      true
      (contains ~sub:"The shared chunk header." content)
  in
  check "sub first" (write "wire_doc_merge_shared_a" [ sub; parent ]);
  check "parent first" (write "wire_doc_merge_shared_b" [ parent; sub ])

let test_doc_field_citation () =
  (* [Field.make ~doc] renders as a plain [/* ... */] comment above the field,
     since 3d.exe rejects [/*++ --*/] there. *)
  let f = Field.make "Length" ~doc:"RFC 9999 section 4.2" uint16be in
  Alcotest.(check (option string))
    "field exposes its doc" (Some "RFC 9999 section 4.2") (Field.doc f);
  let c = Codec.make "Pkt" (fun v -> v) Codec.[ (f $ fun v -> v) ] in
  let out =
    to_3d ~enum_as_type:true
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "field carries the citation comment" true
    (contains ~sub:"/* RFC 9999 section 4.2 */" out)

let test_doc_bit_order_matches_schema () =
  (* The differential C tests check the bit order of the FFI projection only,
     so the standalone projection must order a bit group the same way. A, B and
     C share a [U8] word, which EverParse reads LSB-first, so their MSB-first
     declaration is reversed. *)
  let c =
    Codec.make "BitOrd"
      (fun a b c d -> (a, b, c, d))
      Codec.
        [
          (Field.make "A" (bits ~width:3 U8) $ fun (a, _, _, _) -> a);
          (Field.make "B" (bits ~width:1 U8) $ fun (_, b, _, _) -> b);
          (Field.make "C" (bits ~width:4 U8) $ fun (_, _, c, _) -> c);
          (Field.make "D" uint8 $ fun (_, _, _, d) -> d);
        ]
  in
  let bit_order_of schema =
    match Private.Everparse.entrypoint_struct schema with
    | None -> Alcotest.fail "schema has no entrypoint struct"
    | Some s ->
        List.map
          (fun (name, is_bitfield, _) -> (name, is_bitfield))
          (Private.Everparse.field_action_forms s)
  in
  Alcotest.(check (list (pair (option string) bool)))
    "doc reorders bitfields exactly as the schema projection does"
    (bit_order_of (Everparse.project ~mode:`Ffi c))
    (bit_order_of (Everparse.project ~mode:`Standalone c))

let suite =
  ( "everparse_doc",
    [
      Alcotest.test_case "doc: drops FFI scaffolding" `Quick
        test_doc_drops_ffi_scaffolding;
      Alcotest.test_case "doc: codec ~doc renders as citation comment" `Quick
        test_doc_codec_citation;
      Alcotest.test_case "doc: long doc comment wraps at 80 columns" `Quick
        test_doc_comment_wraps_at_80;
      Alcotest.test_case "doc: enum renders as named type" `Quick
        test_doc_enum_as_type;
      Alcotest.test_case "doc: merge dedups shared types" `Quick
        test_doc_merge_dedup;
      Alcotest.test_case "doc: merge rejects conflicting redeclaration" `Quick
        test_doc_merge_name_collision;
      Alcotest.test_case "doc: merge keeps a shared sub-codec's entrypoint"
        `Quick test_doc_merge_shared_sub_codec;
      Alcotest.test_case "doc: field ~doc renders as citation comment" `Quick
        test_doc_field_citation;
      Alcotest.test_case "doc: bit order matches schema projection" `Quick
        test_doc_bit_order_matches_schema;
    ] )
