open Wire
open Test_helpers

(* Casetype as a trailing variable-size codec field *)

type ev_payload =
  [ `Login of UInt16.t | `Logout of UInt32.t | `Other of UInt8.t ]

let casetype_field_event_typ : ev_payload Wire.typ =
  Wire.casetype "EvPayload" Wire.uint8
    [
      Wire.case ~index:(UInt8.of_int 1) Wire.uint16be
        ~inject:(fun v -> `Login v)
        ~project:(function `Login v -> Some v | _ -> None);
      Wire.case ~index:(UInt8.of_int 2) Wire.uint32be
        ~inject:(fun v -> `Logout v)
        ~project:(function `Logout v -> Some v | _ -> None);
      Wire.default Wire.uint8
        ~inject:(fun _tag v -> `Other v)
        ~project:(function
          | `Other v -> Some (UInt8.of_int 0xFF, v) | _ -> None);
    ]

type ev_event = { ts : int64; data : ev_payload }

let casetype_field_codec =
  Codec.make "CasetypeFieldEvt"
    (fun ts data -> { ts; data })
    Codec.
      [
        (Field.make "Timestamp" int64be $ fun e -> e.ts);
        (Field.make "Data" casetype_field_event_typ $ fun e -> e.data);
      ]

let test_casetype_field_login () =
  let buf = Bytes.create 11 in
  Bytes.set_int64_be buf 0 42L;
  Bytes.set_uint8 buf 8 1;
  Bytes.set_uint16_be buf 9 0x1234;
  let r = decode_ok (Codec.decode casetype_field_codec buf ~off:0) in
  Alcotest.(check int64) "ts" 42L r.ts;
  Alcotest.(check bool)
    "Login 0x1234" true
    (r.data = `Login (UInt16.of_int 0x1234))

let test_casetype_field_logout () =
  let buf = Bytes.create 13 in
  Bytes.set_int64_be buf 0 99L;
  Bytes.set_uint8 buf 8 2;
  Bytes.set_int32_be buf 9 0x55667788l;
  let r = decode_ok (Codec.decode casetype_field_codec buf ~off:0) in
  Alcotest.(check bool)
    "Logout" true
    (r.data = `Logout (UInt32.of_int32 0x55667788l))

let test_casetype_field_default () =
  let buf = Bytes.create 10 in
  Bytes.set_int64_be buf 0 0L;
  Bytes.set_uint8 buf 8 99;
  Bytes.set_uint8 buf 9 7;
  let r = decode_ok (Codec.decode casetype_field_codec buf ~off:0) in
  Alcotest.(check bool) "Other 7" true (r.data = `Other (UInt8.of_int 7))

(* A tag that matches no case fails with [Invalid_tag] carrying the tag. *)
let test_casetype_no_match_invalid_tag () =
  let typ =
    Wire.casetype "Closed" Wire.uint8
      [
        Wire.case ~index:(UInt8.of_int 1) Wire.uint8
          ~inject:(fun v -> `A v)
          ~project:(function `A v -> Some v | _ -> None);
        Wire.case ~index:(UInt8.of_int 2) Wire.uint8
          ~inject:(fun v -> `B v)
          ~project:(function `B v -> Some v | _ -> None);
      ]
  in
  let c = Codec.make "ClosedCt" Fun.id Codec.[ Field.make "d" typ $ Fun.id ] in
  match Codec.decode c (Bytes.of_string "\x63\x00") ~off:0 with
  | Error { Error.kind = Invalid_tag n; _ } ->
      Alcotest.(check int64) "unmatched tag" 99L n
  | Ok _ -> Alcotest.fail "decode accepted an unmatched casetype tag"
  | Error _ -> Alcotest.fail "wrong error for an unmatched casetype tag"

(* A casetype's size depends on its case, so the bounds pass reads the tag
   before any field reader runs; the [Invalid_tag] it returns still names the
   field. *)
let test_casetype_no_match_names_field () =
  let typ =
    Wire.casetype "Sized" Wire.uint8
      [
        Wire.case ~index:(UInt8.of_int 1) Wire.uint8
          ~inject:(fun v -> `A v)
          ~project:(function `A v -> Some v | _ -> None);
        Wire.case ~index:(UInt8.of_int 2) Wire.uint16
          ~inject:(fun v -> `B v)
          ~project:(function `B v -> Some v | _ -> None);
      ]
  in
  let c = Codec.make "Tagged" Fun.id Codec.[ Field.make "body" typ $ Fun.id ] in
  match Codec.decode c (Bytes.of_string "\x63\x00\x00") ~off:0 with
  | Error { Error.kind = Invalid_tag n; field; at } ->
      Alcotest.(check int64) "unmatched tag" 99L n;
      Alcotest.(check int) "at the casetype field" 0 at;
      Alcotest.(check (list string)) "names the field" [ "body" ] field
  | Ok _ -> Alcotest.fail "decode accepted an unmatched casetype tag"
  | Error _ -> Alcotest.fail "wrong error for an unmatched casetype tag"

(* The default branch recovers the matched tag and re-encodes it, so an
   arbitrary unclaimed tag round-trips (the DHCP / TCP-options shape). *)
type tlv = Known of UInt16.t | Unknown of (UInt8.t * string)

let tlv_typ : tlv Wire.typ =
  Wire.casetype "Tlv" Wire.uint8
    [
      Wire.case ~index:(UInt8.of_int 1) Wire.uint16be
        ~inject:(fun v -> Known v)
        ~project:(function Known v -> Some v | _ -> None);
      Wire.default
        (Wire.byte_array ~size:(int 2))
        ~inject:(fun tag body -> Unknown (tag, body))
        ~project:(function Unknown (t, b) -> Some (t, b) | _ -> None);
    ]

let tlv_codec =
  Codec.make "Tlv" (fun x -> x) Codec.[ (Field.make "v" tlv_typ $ fun x -> x) ]

let test_casetype_default_recovers_tag () =
  let v = Unknown (UInt8.of_int 0x42, "ab") in
  let buf = Bytes.create (Codec.size tlv_codec v) in
  Codec.encode tlv_codec v buf ~off:0;
  Alcotest.(check int)
    "encode writes the captured tag" 0x42 (Bytes.get_uint8 buf 0);
  match Codec.decode tlv_codec buf ~off:0 with
  | Ok (Unknown (t, b)) ->
      Alcotest.(check int) "decode recovers the tag" 0x42 (UInt8.to_int t);
      Alcotest.(check string) "decode body" "ab" b
  | Ok _ -> Alcotest.fail "expected Unknown"
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

let test_casetype_field_roundtrip () =
  let buf = Bytes.create 11 in
  let original = { ts = 123L; data = `Login (UInt16.of_int 0xabcd) } in
  Codec.encode casetype_field_codec original buf ~off:0;
  let decoded = decode_ok (Codec.decode casetype_field_codec buf ~off:0) in
  Alcotest.(check int64) "ts roundtrip" original.ts decoded.ts;
  Alcotest.(check bool) "data roundtrip" true (original.data = decoded.data)

(* [Codec.size] counts a casetype field's tag plus its matched-case
   body, so a buffer sized from it holds the whole encoding. *)
let test_casetype_size_of_value () =
  let original = { ts = 123L; data = `Login (UInt16.of_int 0xabcd) } in
  let n = Codec.size casetype_field_codec original in
  Alcotest.(check int) "size_of_value" 11 n;
  let buf = Bytes.create n in
  Codec.encode casetype_field_codec original buf ~off:0;
  let decoded = decode_ok (Codec.decode casetype_field_codec buf ~off:0) in
  Alcotest.(check int64) "ts" original.ts decoded.ts;
  Alcotest.(check bool) "data" true (original.data = decoded.data)

(* Length-prefixed casetype dispatch: [tag][length][body] where length
   bounds the inner casetype's tag + body. *)

type lp_event = { tag : UInt8.t; len : UInt16.t; data : ev_payload }

let lp_event_len = Field.make "Length" uint16be

let lp_event_codec =
  Codec.make "LpEvent"
    (fun tag len data -> { tag; len; data })
    Codec.
      [
        (Field.make "Tag" uint8 $ fun e -> e.tag);
        (lp_event_len $ fun e -> e.len);
        ( Field.make "Data"
            (Wire.nested ~size:(Field.ref lp_event_len) casetype_field_event_typ)
        $ fun e -> e.data );
      ]

let test_length_prefixed_casetype () =
  (* [len] counts the casetype's tag and its [uint16be] body. *)
  let buf = Bytes.create 6 in
  Bytes.set_uint8 buf 0 0xAA;
  Bytes.set_uint16_be buf 1 3;
  Bytes.set_uint8 buf 3 1;
  Bytes.set_uint16_be buf 4 0x4242;
  let r = decode_ok (Codec.decode lp_event_codec buf ~off:0) in
  Alcotest.(check int) "tag" 0xAA (UInt8.to_int r.tag);
  Alcotest.(check int) "len" 3 (UInt16.to_int r.len);
  Alcotest.(check bool) "data" true (r.data = `Login (UInt16.of_int 0x4242))

(* A [repeat] of a [casetype] whose cases differ in size. DHCP options: PAD (0)
   and END (255) are a bare tag, every other code has a length-prefixed body. *)
type dhcp_opt = Pad | End | Generic of string
type opt_body = { data : string }

let ob_len = Field.make "len" uint8
let ob_data = Field.make "data" (byte_array ~size:(Field.ref ob_len))

let opt_body_codec =
  Codec.make "OptBody"
    (fun _l d -> { data = d })
    Codec.
      [
        (ob_len $ fun b -> UInt8.of_int (String.length b.data));
        (ob_data $ fun b -> b.data);
      ]

let dhcp_opt_typ : dhcp_opt typ =
  casetype "DhcpOpt" uint8
    [
      case ~index:(UInt8.of_int 0) empty
        ~inject:(fun () -> Pad)
        ~project:(function Pad -> Some () | _ -> None);
      case ~index:(UInt8.of_int 255) empty
        ~inject:(fun () -> End)
        ~project:(function End -> Some () | _ -> None);
      case ~index:(UInt8.of_int 53) (codec opt_body_codec)
        ~inject:(fun b -> Generic b.data)
        ~project:(function Generic d -> Some { data = d } | _ -> None);
    ]

let dhcp_opt_size = function Pad | End -> 1 | Generic d -> 2 + String.length d

(* Trailing options region sized by a leading byte budget. *)
let dhcp_f_total = Field.make "total" uint8

let dhcp_f_opts =
  Field.repeat "opts" ~size:(Field.ref dhcp_f_total) dhcp_opt_typ

let dhcp_codec =
  Codec.make "DhcpOpts"
    (fun _t xs -> xs)
    Codec.
      [
        ( dhcp_f_total $ fun xs ->
          UInt8.of_int (List.fold_left (fun a o -> a + dhcp_opt_size o) 0 xs) );
        (dhcp_f_opts $ fun xs -> xs);
      ]

let test_repeat_casetype_decode () =
  (* total=10: 35 03 'abc' | 00 | 35 01 'z' | ff *)
  let buf = Bytes.of_string "\x0a\x35\x03abc\x00\x35\x01z\xff" in
  let opts = decode_ok (Codec.decode dhcp_codec buf ~off:0) in
  Alcotest.(check int) "count" 4 (List.length opts);
  match opts with
  | [ Generic "abc"; Pad; Generic "z"; End ] -> ()
  | _ -> Alcotest.fail "unexpected options"

let test_repeat_casetype_roundtrip () =
  let v = [ Generic "abc"; Pad; Generic "z"; End ] in
  let total = List.fold_left (fun a o -> a + dhcp_opt_size o) 0 v in
  let buf = Bytes.create (1 + total) in
  Codec.encode dhcp_codec v buf ~off:0;
  let decoded = decode_ok (Codec.decode dhcp_codec buf ~off:0) in
  Alcotest.(check bool) "roundtrip" true (decoded = v)

let test_repeat_casetype_empty () =
  let buf = Bytes.of_string "\x00" in
  let opts = decode_ok (Codec.decode dhcp_codec buf ~off:0) in
  Alcotest.(check int) "empty" 0 (List.length opts)

(* A [zeroterm_at_most] case body in a repeated casetype. *)
type zt_opt = Str of string | Num of UInt8.t

let zt_opt_typ : zt_opt typ =
  casetype "ZtOpt" uint8
    [
      case ~index:(UInt8.of_int 1)
        (zeroterm_at_most ~size:(int 6))
        ~inject:(fun s -> Str s)
        ~project:(function Str s -> Some s | _ -> None);
      case ~index:(UInt8.of_int 2) uint8
        ~inject:(fun n -> Num n)
        ~project:(function Num n -> Some n | _ -> None);
    ]

let zt_opt_size = function Str _ -> 1 + 6 | Num _ -> 1 + 1
let zt_f_total = Field.make "total" uint16be
let zt_f_opts = Field.repeat "opts" ~size:(Field.ref zt_f_total) zt_opt_typ

let zt_codec =
  Codec.make "ZtOpts"
    (fun _t xs -> xs)
    Codec.
      [
        ( zt_f_total $ fun xs ->
          UInt16.of_int (List.fold_left (fun a o -> a + zt_opt_size o) 0 xs) );
        (zt_f_opts $ fun xs -> xs);
      ]

let test_repeat_casetype_zeroterm_at_most () =
  let v = [ Str "hi"; Num (UInt8.of_int 7); Str "" ] in
  let buf = Bytes.create (Codec.size zt_codec v) in
  Codec.encode zt_codec v buf ~off:0;
  Alcotest.(check bool)
    "roundtrip" true
    (decode_ok (Codec.decode zt_codec buf ~off:0) = v)

(* A lone bitfield as the case body of a repeated casetype. It projects to 3D
   there, where a list of bare bitfields has no projection and is rejected. *)
type bf_opt = Bf of int | Raw of UInt8.t

let bf_opt_typ : bf_opt typ =
  casetype "BfOpt" uint8
    [
      case ~index:(UInt8.of_int 1) (bits ~width:3 U8)
        ~inject:(fun b -> Bf b)
        ~project:(function Bf b -> Some b | _ -> None);
      case ~index:(UInt8.of_int 2) uint8
        ~inject:(fun v -> Raw v)
        ~project:(function Raw v -> Some v | _ -> None);
    ]

let bf_f_total = Field.make "total" uint16be
let bf_f_opts = Field.repeat "opts" ~size:(Field.ref bf_f_total) bf_opt_typ

(* Each case is a 1-byte body after the 1-byte tag. *)
let bf_codec =
  Codec.make "BfOpts"
    (fun _t xs -> xs)
    Codec.
      [
        (bf_f_total $ fun xs -> UInt16.of_int (List.length xs * 2));
        (bf_f_opts $ fun xs -> xs);
      ]

let test_repeat_casetype_bits_case () =
  let v = [ Bf 5; Raw (UInt8.of_int 9); Bf 0 ] in
  let buf = Bytes.create (Codec.size bf_codec v) in
  Codec.encode bf_codec v buf ~off:0;
  Alcotest.(check bool)
    "roundtrip" true
    (decode_ok (Codec.decode bf_codec buf ~off:0) = v)

(* A nested region as a case body has no 3D projection inside a repeat, so the
   repeat is refused when it is built. *)
let test_repeat_casetype_unprojectable_case_rejected () =
  let nested_case =
    casetype "NestCaseOpt" uint8
      [
        case ~index:(UInt8.of_int 1)
          (nested ~size:(int 1) int8)
          ~inject:(fun v -> `N v)
          ~project:(function `N v -> Some v);
      ]
  in
  Alcotest.(check bool)
    "repeat over casetype with nested case body rejected" true
    (raises_invalid (fun () -> Field.repeat "opts" ~size:(int 4) nested_case))

(* A case body sized by a [sizeof] decodes, sizes and encodes as one sized by
   the same literal. *)
let test_casetype_sizeof_body () =
  let codec size =
    let body =
      casetype "SizeofBody" uint8
        [
          case ~index:(UInt8.of_int 1) (byte_array ~size)
            ~inject:(fun s -> `Known s)
            ~project:(function `Known s -> Some s | _ -> None);
          default
            (byte_array ~size:Expr.(size + int 1))
            ~inject:(fun t s -> `Other (t, s))
            ~project:(function `Other (t, s) -> Some (t, s) | _ -> None);
        ]
    in
    Codec.make "Sizeof"
      (fun body last -> (body, last))
      Codec.[ Field.make "body" body $ fst; Field.make "last" uint8 $ snd ]
  in
  let c = codec (sizeof uint16be) and literal = codec (int 2) in
  let show = function
    | Ok (`Known s, l) -> Fmt.str "known %s %a" s UInt8.pp l
    | Ok (`Other (t, s), l) -> Fmt.str "other %a %s %a" UInt8.pp t s UInt8.pp l
    | Error e -> Fmt.str "%a" Error.pp e
  in
  List.iter
    (fun frame ->
      for n = 0 to String.length frame do
        let buf = Bytes.of_string (String.sub frame 0 n) in
        Alcotest.(check string)
          (Fmt.str "%S: %d bytes" frame n)
          (show (Codec.decode literal buf ~off:0))
          (show (Codec.decode c buf ~off:0))
      done;
      let r = decode_ok (Codec.decode c (Bytes.of_string frame) ~off:0) in
      let out = Bytes.create (Codec.size c r) in
      Codec.encode c r out ~off:0;
      Alcotest.(check string) "encode" frame (Bytes.to_string out))
    [ "\001ab\007"; "\009abc\007" ]

(* A tag whose value on the wire the native int does not hold, a [uint64] of
   2^62 and over or a negative [int64], selects its case by that value as any
   other tag does, the default taking a tag no case claims; with no default
   the tag is an [Invalid_tag]. In a field and in the elements of a repeat,
   [View.check], [Codec.decode] and [Codec.encode] agree. *)
type wide = A of UInt8.t | B of UInt16.t | C of UInt8.t | Other of int64

let wide_cases tag ~a ~b ~c ~of_wire ~to_wire =
  [
    case ~index:a uint8
      ~inject:(fun v -> A v)
      ~project:(function A v -> Some v | _ -> None);
    case ~index:b uint16be
      ~inject:(fun v -> B v)
      ~project:(function B v -> Some v | _ -> None);
    case ~index:c uint8
      ~inject:(fun v -> C v)
      ~project:(function C v -> Some v | _ -> None);
  ]
  |> fun cases ->
  ( casetype "Closed" tag cases,
    casetype "Open" tag
      (cases
      @ [
          default empty
            ~inject:(fun t () -> Other (to_wire t))
            ~project:(function Other w -> Some (of_wire w, ()) | _ -> None);
        ]) )

let wide_check name ~closed ~opened ~values ~unclaimed =
  let field typ =
    Codec.make "WideField" Fun.id Codec.[ Field.make "d" typ $ Fun.id ]
  in
  let total = Field.make "total" uint8 in
  let elem_size = function A _ | C _ -> 9 | B _ -> 10 | Other _ -> 8 in
  let repeat typ =
    Codec.make "WideRepeat"
      (fun _ xs -> xs)
      Codec.
        [
          ( total $ fun xs ->
            UInt8.of_int (List.fold_left (fun n x -> n + elem_size x) 0 xs) );
          Field.repeat "xs" ~size:(Field.ref total) typ $ Fun.id;
        ]
  in
  let roundtrip what c v =
    let buf = Bytes.create (Codec.size c v) in
    Codec.encode c v buf ~off:0;
    (match View.check c buf ~off:0 with
    | Ok _ -> ()
    | Error e -> Alcotest.failf "%s %s: check: %a" name what Error.pp e);
    Alcotest.(check bool)
      (Fmt.str "%s %s: decode" name what)
      true
      (decode_ok (Codec.decode c buf ~off:0) = v)
  in
  let opened_values = values @ List.map (fun w -> Other w) unclaimed in
  List.iteri
    (fun i v -> roundtrip (Fmt.str "field %d" i) (field opened) v)
    opened_values;
  List.iteri
    (fun i v -> roundtrip (Fmt.str "field %d" i) (field closed) v)
    values;
  roundtrip "repeat" (repeat opened) opened_values;
  roundtrip "repeat" (repeat closed) values;
  (* An unclaimed tag, in the field and in a repeat, refused by both with the
     tag as read. *)
  List.iter
    (fun w ->
      let buf = Bytes.create 9 in
      Bytes.set_int64_be buf 0 w;
      Bytes.set_uint8 buf 8 0;
      let refused what = function
        | Error ({ Error.kind = Invalid_tag _; _ } as e) ->
            Alcotest.(check string)
              (Fmt.str "%s %s: the tag" name what)
              ("invalid tag: " ^ Int64.to_string w)
              (Fmt.str "%a" Error.pp_kind e.kind)
        | Ok _ -> Alcotest.failf "%s %s: %Lx accepted" name what w
        | Error e -> Alcotest.failf "%s %s: %a" name what Error.pp e
      in
      refused "check" (View.check (field closed) buf ~off:0);
      refused "decode" (Codec.decode (field closed) buf ~off:0);
      let rbuf = Bytes.create 10 in
      Bytes.set_uint8 rbuf 0 9;
      Bytes.blit buf 0 rbuf 1 9;
      refused "repeat check" (View.check (repeat closed) rbuf ~off:0);
      refused "repeat decode" (Codec.decode (repeat closed) rbuf ~off:0))
    unclaimed

let test_casetype_wide_uint64 () =
  let closed, opened =
    wide_cases uint64be
      ~a:(UInt64.of_int64 0x8000_0000_0000_0001L)
      ~b:(UInt64.of_int64 0x4000_0000_0000_0000L)
      ~c:(UInt64.of_int 7) ~of_wire:UInt64.of_int64 ~to_wire:UInt64.to_int64
  in
  wide_check "uint64" ~closed ~opened
    ~values:[ A (UInt8.of_int 5); B (UInt16.of_int 0x1234); C (UInt8.of_int 9) ]
    ~unclaimed:[ 0x8000_0000_0000_0002L; 0x4000_0000_0000_0001L; 8L; -1L ]

let test_casetype_wide_int64 () =
  let closed, opened =
    wide_cases int64be ~a:(-1L) ~b:Int64.min_int ~c:7L ~of_wire:Fun.id
      ~to_wire:Fun.id
  in
  wide_check "int64" ~closed ~opened
    ~values:[ A (UInt8.of_int 5); B (UInt16.of_int 0x1234); C (UInt8.of_int 9) ]
    ~unclaimed:[ -2L; Int64.max_int; 8L ]

(* A [uint32] tag under a map, whose wire labels a 31- or 32-bit int does not
   hold, selects by its value on the wire on every target. *)
let test_casetype_wide_uint32_map () =
  let tag = map ~decode:UInt32.to_int32 ~encode:UInt32.of_int32 uint32be in
  let typ =
    casetype "Wide32" tag
      [
        case ~index:0x4c45_4146l uint8
          ~inject:(fun v -> `Leaf v)
          ~project:(function `Leaf v -> Some v | _ -> None);
        case ~index:0x8000_0001l uint16be
          ~inject:(fun v -> `Node v)
          ~project:(function `Node v -> Some v | _ -> None);
      ]
  in
  let c = Codec.make "Wide32" Fun.id Codec.[ Field.make "d" typ $ Fun.id ] in
  let frame what s v =
    let buf = Bytes.of_string s in
    (match View.check c buf ~off:0 with
    | Ok _ -> ()
    | Error e -> Alcotest.failf "%s: check: %a" what Error.pp e);
    Alcotest.(check bool)
      (what ^ ": decode") true
      (decode_ok (Codec.decode c buf ~off:0) = v);
    let out = Bytes.create (Codec.size c v) in
    Codec.encode c v out ~off:0;
    Alcotest.(check string) (what ^ ": encode") s (Bytes.to_string out)
  in
  frame "leaf" "LEAF\x05" (`Leaf (UInt8.of_int 5));
  frame "node" "\x80\x00\x00\x01\x12\x34" (`Node (UInt16.of_int 0x1234));
  match Codec.decode c (Bytes.of_string "\x80\x00\x00\x02\x00\x00") ~off:0 with
  | Error { Error.kind = Invalid_tag _; _ } -> ()
  | Ok _ -> Alcotest.fail "an unclaimed tag accepted"
  | Error e -> Alcotest.failf "unclaimed tag: %a" Error.pp e

let suite =
  ( "codec_casetype",
    [
      Alcotest.test_case "casetype field: login" `Quick
        test_casetype_field_login;
      Alcotest.test_case "casetype field: logout" `Quick
        test_casetype_field_logout;
      Alcotest.test_case "casetype field: default" `Quick
        test_casetype_field_default;
      Alcotest.test_case "casetype field: no match names the field" `Quick
        test_casetype_no_match_names_field;
      Alcotest.test_case "casetype field: no match is Invalid_tag" `Quick
        test_casetype_no_match_invalid_tag;
      Alcotest.test_case "casetype default recovers matched tag" `Quick
        test_casetype_default_recovers_tag;
      Alcotest.test_case "casetype field: roundtrip" `Quick
        test_casetype_field_roundtrip;
      Alcotest.test_case "casetype field: size_of_value" `Quick
        test_casetype_size_of_value;
      Alcotest.test_case "casetype field: body of a sizeof" `Quick
        test_casetype_sizeof_body;
      Alcotest.test_case "casetype field: length-prefixed" `Quick
        test_length_prefixed_casetype;
      Alcotest.test_case "repeat: casetype TLV decode" `Quick
        test_repeat_casetype_decode;
      Alcotest.test_case "repeat: casetype TLV roundtrip" `Quick
        test_repeat_casetype_roundtrip;
      Alcotest.test_case "repeat: casetype TLV empty" `Quick
        test_repeat_casetype_empty;
      Alcotest.test_case "repeat: casetype with zeroterm_at_most case" `Quick
        test_repeat_casetype_zeroterm_at_most;
      Alcotest.test_case "repeat: casetype with bitfield case" `Quick
        test_repeat_casetype_bits_case;
      Alcotest.test_case "repeat: casetype with unprojectable case rejected"
        `Quick test_repeat_casetype_unprojectable_case_rejected;
      Alcotest.test_case "casetype: uint64 tag the native int does not hold"
        `Quick test_casetype_wide_uint64;
      Alcotest.test_case "casetype: int64 tag the native int does not hold"
        `Quick test_casetype_wide_int64;
      Alcotest.test_case "casetype: uint32 tag under a map" `Quick
        test_casetype_wide_uint32_map;
    ] )
