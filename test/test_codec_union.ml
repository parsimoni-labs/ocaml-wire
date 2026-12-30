open Wire
open Test_helpers

(* A tag, a field that is not the union, the union, and a field after it that
   pins the offsets. *)

type payload =
  [ `Ping of UInt16.t | `Data of UInt32.t | `Other of UInt8.t * UInt8.t ]

type packet = {
  kind : UInt8.t;
  checksum : UInt32.t;
  body : payload;
  tail : UInt8.t;
}

let f_kind = Field.make "Kind" uint8

let payload_cases =
  [
    case ~index:(UInt8.of_int 1) uint16be
      ~inject:(fun v -> `Ping v)
      ~project:(function `Ping v -> Some v | _ -> None);
    case ~index:(UInt8.of_int 2) uint32be
      ~inject:(fun v -> `Data v)
      ~project:(function `Data v -> Some v | _ -> None);
    default uint8
      ~inject:(fun tag v -> `Other (tag, v))
      ~project:(function `Other (tag, v) -> Some (tag, v) | _ -> None);
  ]

let packet_codec =
  Codec.make "UnionPacket"
    (fun kind checksum body tail -> { kind; checksum; body; tail })
    Codec.
      [
        (f_kind $ fun p -> p.kind);
        (Field.make "Checksum" uint32be $ fun p -> p.checksum);
        ( Field.union "Body" ~on:f_kind ~casetype:"UnionBody" payload_cases
        $ fun p -> p.body );
        (Field.make "Tail" uint8 $ fun p -> p.tail);
      ]

let packet kind body =
  {
    kind = UInt8.of_int kind;
    checksum = UInt32.of_int32 0xdeadbeefl;
    body;
    tail = UInt8.of_int 0x7e;
  }

let encoded codec v =
  let buf = Bytes.create (Codec.size codec v) in
  Codec.encode codec v buf ~off:0;
  Bytes.to_string buf

let wire_of = encoded packet_codec

let test_decode () =
  let r =
    decode_ok
      (Codec.decode packet_codec
         (Bytes.of_string "\x02\xde\xad\xbe\xef\x00\x00\x01\x00\x7e")
         ~off:0)
  in
  Alcotest.(check bool) "data" true (r.body = `Data (UInt32.of_int 256));
  Alcotest.(check int) "tail" 0x7e (UInt8.to_int r.tail)

let test_roundtrip () =
  List.iter
    (fun (p, expected) ->
      let s = wire_of p in
      Alcotest.(check string) "bytes" expected s;
      let r =
        decode_ok (Codec.decode packet_codec (Bytes.of_string s) ~off:0)
      in
      Alcotest.(check bool) "value" true (r = p);
      decode_ok
        (Result.map ignore (View.check packet_codec (Bytes.of_string s) ~off:0)))
    [
      ( packet 1 (`Ping (UInt16.of_int 0x1234)),
        "\x01\xde\xad\xbe\xef\x12\x34\x7e" );
      ( packet 2 (`Data (UInt32.of_int 7)),
        "\x02\xde\xad\xbe\xef\x00\x00\x00\x07\x7e" );
      ( packet 9 (`Other (UInt8.of_int 9, UInt8.of_int 5)),
        "\x09\xde\xad\xbe\xef\x05\x7e" );
    ]

(* The value's case and the tag field are two fields of one record: writing a
   record where they disagree would not decode back to itself. *)
let test_encode_mismatch () =
  let p = packet 2 (`Ping (UInt16.of_int 1)) in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         Codec.encode packet_codec p (Bytes.create 16) ~off:0))

(* The default branch carries its tag, but not one a case claims: those bytes
   would decode as the case. *)
let test_encode_default_claimed () =
  let p = packet 1 (`Other (UInt8.of_int 1, UInt8.of_int 5)) in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         Codec.encode packet_codec p (Bytes.create 16) ~off:0))

let closed_codec =
  let f_tag = Field.make "Tag" uint8 in
  Codec.make "UnionClosed"
    (fun tag pad v -> (tag, pad, v))
    Codec.
      [
        (f_tag $ fun (t, _, _) -> t);
        (Field.make "Pad" uint8 $ fun (_, p, _) -> p);
        ( Field.union "V" ~on:f_tag ~casetype:"UnionClosedV"
            [
              case ~index:(UInt8.of_int 1) uint8 ~inject:Fun.id
                ~project:Option.some;
            ]
        $ fun (_, _, v) -> v );
      ]

let test_unknown_tag () =
  let buf = Bytes.of_string "\x63\x00\x00" in
  (match Codec.decode closed_codec buf ~off:0 with
  | Error { Error.kind = Invalid_tag n; field; at } ->
      Alcotest.(check int64) "tag" 99L n;
      Alcotest.(check int) "at the tag field" 0 at;
      Alcotest.(check (list string)) "field" [ "V" ] field
  | Error e -> Alcotest.failf "expected Invalid_tag, got %a" Error.pp e
  | Ok _ -> Alcotest.fail "decoded an unclaimed tag");
  match View.check closed_codec buf ~off:0 with
  | Error { Error.kind = Invalid_tag 99L; _ } -> ()
  | Error e -> Alcotest.failf "expected Invalid_tag, got %a" Error.pp e
  | Ok _ -> Alcotest.fail "validated an unclaimed tag"

let test_truncated () =
  expect_kind
    (function Unexpected_eof _ -> true | _ -> false)
    (Codec.decode packet_codec
       (Bytes.of_string "\x02\xde\xad\xbe\xef\x00")
       ~off:0)

(* Tags too large or too sparse for the lookup table take the comparing path;
   two unions may read the one tag. *)
let wide_codec =
  let f_ether = Field.make "EtherType" uint16be in
  let cases a b =
    [
      case ~index:(UInt16.of_int 0x0800) a ~inject:Either.left
        ~project:Either.find_left;
      case ~index:(UInt16.of_int 0x86dd) b ~inject:Either.right
        ~project:Either.find_right;
    ]
  in
  Codec.make "UnionWide"
    (fun ether first second -> (ether, first, second))
    Codec.
      [
        (f_ether $ fun (e, _, _) -> e);
        ( Field.union "First" ~on:f_ether ~casetype:"UnionWideFirst"
            (cases uint8 uint16be)
        $ fun (_, f, _) -> f );
        ( Field.union "Second" ~on:f_ether ~casetype:"UnionWideSecond"
            (cases uint16be uint8)
        $ fun (_, _, s) -> s );
      ]

let test_wide_tags () =
  let v4 =
    ( UInt16.of_int 0x0800,
      Either.Left (UInt8.of_int 4),
      Either.Left (UInt16.of_int 6) )
  in
  let v6 =
    ( UInt16.of_int 0x86dd,
      Either.Right (UInt16.of_int 4),
      Either.Right (UInt8.of_int 6) )
  in
  List.iter
    (fun (v, expected) ->
      let buf = Bytes.create (Codec.size wide_codec v) in
      Codec.encode wide_codec v buf ~off:0;
      Alcotest.(check string) "bytes" expected (Bytes.to_string buf);
      let back = decode_ok (Codec.decode wide_codec buf ~off:0) in
      Alcotest.(check string) "decoded" expected (encoded wide_codec back))
    [ (v4, "\x08\x00\x04\x00\x06"); (v6, "\x86\xdd\x00\x04\x06") ]

(* A bitfield tag shares its byte with another field. *)
let test_bitfield_tag () =
  let f_kind = Field.make "Kind" (bits ~width:4 U8) in
  let c =
    Codec.make "UnionBits"
      (fun kind flags v -> (kind, flags, v))
      Codec.
        [
          (f_kind $ fun (k, _, _) -> k);
          (Field.make "Flags" (bits ~width:4 U8) $ fun (_, f, _) -> f);
          ( Field.union "V" ~on:f_kind ~casetype:"UnionBitsV"
              [
                case ~index:3 uint16be ~inject:Either.left
                  ~project:Either.find_left;
                case ~index:5 uint8 ~inject:Either.right
                  ~project:Either.find_right;
              ]
          $ fun (_, _, v) -> v );
        ]
  in
  let v = (5, 0xa, Either.Right (UInt8.of_int 0x42)) in
  let buf = Bytes.create (Codec.size c v) in
  Codec.encode c v buf ~off:0;
  Alcotest.(check int) "size" 2 (Bytes.length buf);
  let back = decode_ok (Codec.decode c buf ~off:0) in
  Alcotest.(check string) "decoded" "\x5a\x42" (encoded c back)

let test_non_integer_tag_rejected () =
  let f_name = Field.make "Name" (byte_array ~size:(int 2)) in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         Field.union "V" ~on:f_name ~casetype:"UnionStr"
           [ case ~index:"ab" uint8 ~inject:Fun.id ~project:Option.some ]))

(* A union selects by the native int [on] evaluates to, which an index the
   native int does not hold never equals: refused when built. *)
let test_wide_index_rejected () =
  let f_tag = Field.make "Tag" uint64 in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         Field.union "V" ~on:f_tag ~casetype:"UnionWideIndex"
           [
             case
               ~index:(UInt64.of_int64 0x8000_0000_0000_0001L)
               uint8 ~inject:Fun.id ~project:Option.some;
           ]))

(* A tag the native int does not hold: no case claims it, as an index it does
   not hold is refused, so it takes the default, which carries it whole, as
   3D's switch takes the default of the tag's 64 bits. With no default it is
   an [Invalid_tag] at the tag. *)
let wide_tag_codec tag ~index ~default =
  let f_tag = Field.make "Tag" tag in
  let explicit =
    case ~index uint8
      ~inject:(fun v -> `Small v)
      ~project:(function `Small v -> Some v | _ -> None)
  in
  let cases =
    if default then
      [
        explicit;
        Wire.default uint8
          ~inject:(fun t v -> `Other (t, v))
          ~project:(function `Other (t, v) -> Some (t, v) | _ -> None);
      ]
    else [ explicit ]
  in
  Codec.make "UnionWideTag"
    (fun tag body -> (tag, body))
    Codec.
      [
        f_tag $ fst;
        Field.union "Body" ~on:f_tag ~casetype:"UnionWideTagBody" cases $ snd;
      ]

(* The eight bytes of [w], big-endian, then the body byte 7. *)
let wide_input w =
  let b = Bytes.create 9 in
  Bytes.set_int64_be b 0 w;
  Bytes.set_uint8 b 8 7;
  b

let wide_tag_default name tag ~index ~to_int64 =
  let c = wide_tag_codec tag ~index ~default:true in
  List.iter
    (fun w ->
      let buf = wide_input w in
      (match Codec.decode c buf ~off:0 with
      | Ok (_, `Other (t, v)) ->
          Alcotest.(check int64) (name ^ ": the tag read") w (to_int64 t);
          Alcotest.(check int) (name ^ ": the body") 7 (UInt8.to_int v);
          Alcotest.(check string)
            (name ^ ": encoded back") (Bytes.to_string buf)
            (encoded c (t, `Other (t, v)))
      | Ok (_, `Small _) -> Alcotest.failf "%s: %Lx took the case 5" name w
      | Error e -> Alcotest.failf "%s: %Lx: %a" name w Error.pp e);
      match View.check c buf ~off:0 with
      | Ok _ -> ()
      | Error e -> Alcotest.failf "%s: View.check %Lx: %a" name w Error.pp e)
    [ Int64.(add min_int 5L); -1L; Int64.(shift_left 1L 62) ];
  let buf = wide_input 5L in
  match Codec.decode c buf ~off:0 with
  | Ok (_, `Small v) ->
      Alcotest.(check int) (name ^ ": case 5") 7 (UInt8.to_int v)
  | Ok _ -> Alcotest.failf "%s: 5 took the default" name
  | Error e -> Alcotest.failf "%s: 5: %a" name Error.pp e

let test_wide_tag_value () =
  wide_tag_default "uint64be" uint64be ~index:(UInt64.of_int64 5L)
    ~to_int64:UInt64.to_int64;
  wide_tag_default "int64be" int64be ~index:5L ~to_int64:Fun.id;
  let c = wide_tag_codec uint64be ~index:(UInt64.of_int64 5L) ~default:false in
  let w = Int64.(add min_int 5L) in
  let buf = wide_input w in
  (match Codec.decode c buf ~off:0 with
  | Error { Error.kind = Invalid_tag n; at; _ } ->
      Alcotest.(check int64) "no default: the tag" w n;
      Alcotest.(check int) "no default: at the tag" 0 at
  | Error e ->
      Alcotest.failf "no default: expected Invalid_tag, got %a" Error.pp e
  | Ok _ -> Alcotest.fail "no default: decoded an unclaimed tag");
  match View.check c buf ~off:0 with
  | Error { Error.kind = Invalid_tag n; _ } ->
      Alcotest.(check int64) "no default: View.check" w n
  | Error e ->
      Alcotest.failf "no default: View.check: expected Invalid_tag, got %a"
        Error.pp e
  | Ok _ -> Alcotest.fail "no default: View.check accepts an unclaimed tag"

let test_projection () =
  let out = render_3d packet_codec in
  List.iter
    (fun sub ->
      if not (contains ~sub out) then
        Alcotest.failf "missing %S in:@.%s" sub out)
    [ "casetype _UnionBody"; "UINT8 tag"; "UnionBody(Kind) Body" ]

(* Case bodies sized by the field before the tag, as an ITCH message is by its
   length: the explicit case takes [Length] bytes, and the default takes
   [Length - 1], declared on its own under [Length >= 1]. *)
type sized = [ `Known of string | `Other of UInt8.t * string ]

let sized_codec ~length =
  let f_length = Field.make length uint8 in
  let f_kind = Field.make "Kind" uint8 in
  let len_of = function
    | `Known s -> UInt8.of_int (String.length s)
    | `Other (_, s) -> UInt8.of_int (String.length s + 1)
  in
  let kind_of = function `Known _ -> UInt8.of_int 1 | `Other (t, _) -> t in
  Codec.make "UnionSized"
    (fun _ _ (body : sized) tail -> (body, tail))
    Codec.
      [
        (f_length $ fun (b, _) -> len_of b);
        (f_kind $ fun (b, _) -> kind_of b);
        ( Field.union "Body" ~on:f_kind ~casetype:"UnionSizedBody"
            [
              case ~index:(UInt8.of_int 1)
                (byte_array ~size:(Field.ref f_length))
                ~inject:(fun v -> `Known v)
                ~project:(function `Known v -> Some v | _ -> None);
              default
                (byte_array ~size:Expr.(Field.ref f_length - int 1))
                ~inject:(fun tag v -> `Other (tag, v))
                ~project:(function
                  | `Other (tag, v) -> Some (tag, v) | _ -> None);
            ]
        $ fun (b, _) -> b );
        (Field.make "Tail" uint8 $ fun (_, t) -> t);
      ]

let test_sized_roundtrip () =
  let c = sized_codec ~length:"Length" in
  List.iter
    (fun ((body : sized), wire) ->
      let v = (body, UInt8.of_int 0x7e) in
      Alcotest.(check string) "bytes" wire (encoded c v);
      let back = decode_ok (Codec.decode c (Bytes.of_string wire) ~off:0) in
      Alcotest.(check bool) "value" true (back = v);
      decode_ok (Result.map ignore (View.check c (Bytes.of_string wire) ~off:0)))
    [
      (`Known "abc", "\x03\x01abc\x7e");
      (`Known "", "\x00\x01\x7e");
      (`Other (UInt8.of_int 9, "ab"), "\x03\x09ab\x7e");
      (`Other (UInt8.of_int 9, ""), "\x01\x09\x7e");
    ]

(* A length below the default's guard sizes its body below zero: the codec
   answers an error where the 3D validator fails the guard, and never raises. *)
let test_sized_negative () =
  let c = sized_codec ~length:"Length" in
  let buf = Bytes.of_string "\x00\x09\x7e" in
  (match Codec.decode c buf ~off:0 with
  | Ok _ -> Alcotest.fail "a body of -1 bytes decoded"
  | Error _ -> ());
  match View.check c buf ~off:0 with
  | Ok _ -> Alcotest.fail "a body of -1 bytes checked"
  | Error _ -> ()

let check_3d c subs =
  let out = render_3d c in
  List.iter
    (fun sub ->
      if not (contains ~sub out) then
        Alcotest.failf "missing %S in:@.%s" sub out)
    subs

let test_sized_projection () =
  check_3d
    (sized_codec ~length:"Length")
    [
      "casetype _UnionSizedBody(UINT8 tag,";
      "UINT32 Length)";
      "UINT8 v0[:byte-size Length];";
      "where ((Length >= 1))";
      "UINT8 v[:byte-size (Length - 1)];";
      "default: CaseBody_basub_Length_1(Length) v1;";
      "UnionSizedBody(Kind,";
    ];
  (* A body that reads a field named [tag] does not read the dispatch's own. *)
  check_3d (sized_codec ~length:"tag") [ "(UINT8 _tag,"; "switch (_tag)" ]

(* A casetype reads its tag inline; its bodies may read the fields before it
   all the same. *)
let test_inline_sized () =
  let f_n = Field.make "n" uint8 in
  let c =
    Codec.make "InlineSized"
      (fun _ body -> body)
      Codec.
        [
          ( f_n $ function
            | `A s -> UInt8.of_int (String.length s + 2)
            | `B _ -> UInt8.of_int 0 );
          Field.make "body"
            (casetype "InlineBody" uint8
               [
                 case ~index:(UInt8.of_int 1)
                   (byte_array ~size:Expr.(Field.ref f_n - int 2))
                   ~inject:(fun v -> `A v)
                   ~project:(function `A v -> Some v | _ -> None);
                 case ~index:(UInt8.of_int 2) uint16be
                   ~inject:(fun v -> `B v)
                   ~project:(function `B v -> Some v | _ -> None);
               ])
          $ Fun.id;
        ]
  in
  Alcotest.(check string) "bytes" "\x04\x01ab" (encoded c (`A "ab"));
  let back = decode_ok (Codec.decode c (Bytes.of_string "\x04\x01ab") ~off:0) in
  Alcotest.(check bool) "value" true (back = `A "ab");
  (match Codec.decode c (Bytes.of_string "\x01\x01") ~off:0 with
  | Ok _ -> Alcotest.fail "a body of -1 bytes decoded"
  | Error _ -> ());
  (* A buffer that stops before the tag is short, not out of bounds. *)
  (match View.check c (Bytes.of_string "\x04") ~off:0 with
  | Ok _ -> Alcotest.fail "a record with no tag checked"
  | Error _ -> ());
  check_3d c
    [
      "casetype _InlineBody_Body(UINT8 tag,";
      "typedef struct WireInlineBody(UINT32 n)";
      "InlineBody(n) body;";
    ]

(* A body reads the record's values only where its casetype or union is a
   field of the record: under an optional or inside another case body there is
   no record around it. *)
let test_sized_misplaced () =
  let f_n = Field.make "n" uint8 in
  let reads =
    casetype "Reads" uint8
      [
        case ~index:(UInt8.of_int 1)
          (byte_array ~size:(Field.ref f_n))
          ~inject:Fun.id ~project:Option.some;
      ]
  in
  let refused what field =
    match
      Codec.make "Misplaced"
        (fun _ x -> x)
        Codec.[ (f_n $ fun _ -> UInt8.of_int 0); field ]
    with
    | _ -> Alcotest.failf "%s: accepted" what
    | exception Invalid_argument msg ->
        if not (contains ~sub:"case bodies" msg) then
          Alcotest.failf "%s: refused for another reason: %s" what msg
  in
  refused "under an optional"
    Codec.(
      Field.optional "x" ~present:Expr.(Field.ref f_n > int 0) reads $ fun _ ->
      None);
  refused "inside a case body"
    Codec.(
      Field.make "x"
        (casetype "Outer" uint8
           [
             case ~index:(UInt8.of_int 1) reads ~inject:Fun.id
               ~project:Option.some;
           ])
      $ Fun.id);
  Alcotest.(check bool)
    "as a field" false
    (raises_invalid (fun () ->
         Codec.make "Placed"
           (fun _ x -> x)
           Codec.
             [ (f_n $ fun _ -> UInt8.of_int 0); Field.make "x" reads $ Fun.id ]))

(* Dispatch is a table lookup and a call: decoding the union allocates only
   what its value does, checking it only the view it answers. *)
let test_validate_no_alloc () =
  skip_unless_gc_counters ();
  let words c buf =
    ignore (decode_ok (View.check c buf ~off:0));
    let before = Gc.minor_words () in
    for _ = 1 to 1000 do
      ignore (decode_ok (View.check c buf ~off:0))
    done;
    Gc.minor_words () -. before
  in
  let one = Codec.make "One" Fun.id Codec.[ Field.make "x" uint8 $ Fun.id ] in
  let buf = Bytes.of_string "\x02\xde\xad\xbe\xef\x00\x00\x01\x00\x7e" in
  Alcotest.(check (float 0.)) "words" (words one buf) (words packet_codec buf)

let suite =
  ( "codec_union",
    [
      Alcotest.test_case "decode" `Quick test_decode;
      Alcotest.test_case "roundtrip" `Quick test_roundtrip;
      Alcotest.test_case "encode: value and tag disagree" `Quick
        test_encode_mismatch;
      Alcotest.test_case "encode: default with a claimed tag" `Quick
        test_encode_default_claimed;
      Alcotest.test_case "unknown tag is Invalid_tag" `Quick test_unknown_tag;
      Alcotest.test_case "truncated body" `Quick test_truncated;
      Alcotest.test_case "wide tags, two unions on one tag" `Quick
        test_wide_tags;
      Alcotest.test_case "bitfield tag" `Quick test_bitfield_tag;
      Alcotest.test_case "non-integer tag rejected" `Quick
        test_non_integer_tag_rejected;
      Alcotest.test_case "index the native int does not hold rejected" `Quick
        test_wide_index_rejected;
      Alcotest.test_case "a tag the native int does not hold" `Quick
        test_wide_tag_value;
      Alcotest.test_case "3d projection" `Quick test_projection;
      Alcotest.test_case "body sized by an earlier field: roundtrip" `Quick
        test_sized_roundtrip;
      Alcotest.test_case "body sized by an earlier field: below zero" `Quick
        test_sized_negative;
      Alcotest.test_case "body sized by an earlier field: 3d projection" `Quick
        test_sized_projection;
      Alcotest.test_case "casetype body sized by an earlier field" `Quick
        test_inline_sized;
      Alcotest.test_case "body sized by an earlier field: placement" `Quick
        test_sized_misplaced;
      Alcotest.test_case "validate does not allocate" `Quick
        test_validate_no_alloc;
    ] )
