(* The casetypes and unions of a generated module, against the codec. A
   casetype or a union field answers a variant of the views of its cases, one
   constructor per case: the enum's case name where the tag is an enum,
   [Case_<tag>] otherwise, and [Default], which carries the tag, for the
   default case. *)

open Wire
module C = S_cases

(* An {!Schemas.cases} record: [kind], the body's tag and bytes, the mode's
   tag and bytes, the union's bytes and [0x55]. *)
let frame kind body mode extra =
  Bytes.of_string (String.concat "" [ kind; body; mode; extra; "\x55" ])

(* Short 0x1234, Off 7, Small 9. *)
let short () = frame "\001" "\001\x12\x34" "\000\007" "\009"

(* Point (7, 999), On 0x0102, Wide 0xbeef. *)
let point () = frame "\002" "\002\007\x03\xe7" "\001\001\002" "\xbe\xef"

(* Stop, Off 0, Unknown (9, 0xdeadbeef). *)
let stop () = frame "\009" "\003" "\000\000" "\xde\xad\xbe\xef"

(* Other (0x80, 5), On 3, Small 1. *)
let other () = frame "\001" "\x80\005" "\001\000\003" "\001"

let frames =
  [ ("short", short); ("point", point); ("stop", stop); ("other", other) ]

let u8 = UInt8.to_int
let u16 = UInt16.to_int

let show_body = function
  | Schemas.Short v -> Fmt.str "Case_1 %d" (u16 v)
  | Point (x, y) -> Fmt.str "Case_2 (%d, %d)" (u8 x) (u16 y)
  | Stop -> "Case_3"
  | Other (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)

let show_mode = function
  | Schemas.Off v -> Fmt.str "Off %d" (u8 v)
  | On v -> Fmt.str "On %d" (u16 v)

let show_extra = function
  | Schemas.Small v -> Fmt.str "Case_1 %d" (u8 v)
  | Wide v -> Fmt.str "Case_2 %d" (u16 v)
  | Unknown (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (UInt32.to_int v)

let view_body = function
  | Some (C.Body.Case_1 v) -> Fmt.str "Case_1 %d" (u16 v)
  | Some (Case_2 p) ->
      Fmt.str "Case_2 (%d, %d)"
        (u8 (C.Elems_point.x p))
        (u16 (C.Elems_point.y p))
  | Some Case_3 -> "Case_3"
  | Some (Default (t, v)) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)
  | None -> "none"

let view_mode = function
  | Some (C.Mode.Off v) -> Fmt.str "Off %d" (u8 v)
  | Some (On v) -> Fmt.str "On %d" (u16 v)
  | None -> "none"

let view_extra = function
  | Some (C.Extra.Case_1 v) -> Fmt.str "Case_1 %d" (u8 v)
  | Some (Case_2 v) -> Fmt.str "Case_2 %d" (u16 v)
  | Some (Default (t, v)) -> Fmt.str "Default (%d, %d)" (u8 t) (UInt32.to_int v)
  | None -> "none"

let record_body : C.Body.record -> string = function
  | Case_1 v -> Fmt.str "Case_1 %d" (u16 v)
  | Case_2 p -> Fmt.str "Case_2 (%d, %d)" (u8 p.x) (u16 p.y)
  | Case_3 -> "Case_3"
  | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)

let record_mode : C.Mode.record -> string = function
  | Off v -> Fmt.str "Off %d" (u8 v)
  | On v -> Fmt.str "On %d" (u16 v)

let record_extra : C.Extra.record -> string = function
  | Case_1 v -> Fmt.str "Case_1 %d" (u8 v)
  | Case_2 v -> Fmt.str "Case_2 %d" (u16 v)
  | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (UInt32.to_int v)

(* Each case reads the view of its body that [View.get] reads, the default
   with its tag. *)
let test_views () =
  List.iter
    (fun (what, frame) ->
      let buf = frame () in
      match (C.check buf ~off:0, View.check Schemas.cases buf ~off:0) with
      | Error e, _ | _, Error e ->
          Alcotest.failf "%s: refused: %a" what Error.pp e
      | Ok v, Ok i ->
          Alcotest.(check string)
            (what ^ ": body")
            (show_body (View.get i Schemas.cases_body))
            (view_body (C.body v));
          Alcotest.(check string)
            (what ^ ": mode")
            (show_mode (View.get i Schemas.cases_mode))
            (view_mode (C.mode v));
          Alcotest.(check string)
            (what ^ ": extra")
            (show_extra (View.get i Schemas.cases_extra))
            (view_extra (C.extra v)))
    frames

(* [decode] reads the case the codec decodes, and [encode] writes it back:
   the tag of a casetype from its constructor, or the default's own. A union
   value whose case is not the one its tag field selects is refused, as the
   codec refuses it, and so is a default whose tag a case claims. *)
let test_values () =
  List.iter
    (fun (what, frame) ->
      let buf = frame () in
      let want = Result.get_ok (Codec.decode Schemas.cases buf ~off:0) in
      match C.decode buf ~off:0 with
      | Error e -> Alcotest.failf "%s: refused: %a" what Error.pp e
      | Ok r ->
          Alcotest.(check string)
            (what ^ ": body") (show_body want.body) (record_body r.body);
          Alcotest.(check string)
            (what ^ ": mode") (show_mode want.mode) (record_mode r.mode);
          Alcotest.(check string)
            (what ^ ": extra") (show_extra want.extra) (record_extra r.extra);
          Alcotest.(check int) (what ^ ": size") (Bytes.length buf) (C.size r);
          let out = Bytes.make (Bytes.length buf) '\xaa' in
          C.encode r out ~off:0;
          Alcotest.(check string)
            (what ^ ": encode") (Bytes.to_string buf) (Bytes.to_string out))
    frames;
  let r = Result.get_ok (C.decode (short ()) ~off:0) in
  let refused what (r : C.record) =
    match C.encode r (Bytes.make 64 '\xaa') ~off:0 with
    | () -> Alcotest.failf "%s: encoded" what
    | exception Invalid_argument _ -> ()
  in
  refused "a case its tag field does not select"
    { r with extra = Case_2 (UInt16.v 1) };
  refused "a default whose tag a case claims"
    { r with extra = Default (UInt8.v 1, UInt32.v 1) };
  let other = { r with body = Default (UInt8.v 0x42, UInt8.v 7) } in
  let out = Bytes.make (C.size other) '\xaa' in
  C.encode other out ~off:0;
  Alcotest.(check string)
    "the default's tag" "\001\x42\007" (Bytes.sub_string out 0 3)

let show = function Ok _ -> "ok" | Error e -> Fmt.str "%a" Error.pp e

(* The check refuses what [View.check] refuses, with its error: a tag the
   enum has but no case, a tag the enum does not have, a body that breaks
   its own check, and bytes the record does not have. *)
let test_errors () =
  let changed frame at x =
    let b = frame () in
    Bytes.set_uint8 b at x;
    b
  in
  let prefixes =
    List.concat_map
      (fun (what, frame) ->
        let b = frame () in
        List.init (Bytes.length b) (fun n ->
            (Fmt.str "%s: %d bytes" what n, Bytes.sub b 0 n)))
      frames
  in
  List.iter
    (fun (what, buf) ->
      Alcotest.(check string)
        what
        (show (View.check Schemas.cases buf ~off:0))
        (show (C.check buf ~off:0));
      Alcotest.(check string)
        what
        (show (Codec.decode Schemas.cases buf ~off:0))
        (show (C.decode buf ~off:0)))
    ([
       ("a mode no case has", changed short 4 2);
       ("a mode the enum does not have", changed short 4 5);
       ("a point out of range", changed point 3 0xff);
     ]
    @ prefixes)

(* Bytes written after the check are read again: a tag no case has reads as
   no case. *)
let test_rewritten () =
  let buf = short () in
  match C.check buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v ->
      Bytes.set_uint8 buf 4 2;
      Alcotest.(check string) "a mode no case has" "none" (view_mode (C.mode v));
      Bytes.set_uint8 buf 1 0x80;
      Alcotest.(check string)
        "the default" "Default (128, 18)"
        (view_body (C.body v))

(* The fold hands the body of a case as an option, [None] where another case
   is the one its tag selects. *)
let test_fold () =
  let seen frame =
    match
      C.fold (frame ()) ~init:[] ~f:(fun acc ~kind:_ ~body_case_1 ~last:_ ->
          Option.map u16 body_case_1 :: acc)
    with
    | Ok l -> l
    | Error (e, _) -> Alcotest.failf "refused: %a" Error.pp e
  in
  Alcotest.(check (list (option int))) "short" [ Some 0x1234 ] (seen short);
  Alcotest.(check (list (option int))) "point" [ None ] (seen point)

(* The accessor of a case of a slice answers the buffer's own bytes, where the
   codec reads them. *)
let test_slice () =
  let buf = Bytes.of_string "\005\001abc\011" in
  let v = Result.get_ok (S_slices.check buf ~off:0) in
  match (S_slices.body v, Codec.decode Schemas.slices buf ~off:0) with
  | Some (S_slices.Body.Case_1 s), Ok { slice = Raw want; _ } ->
      let open Bytesrw.Bytes in
      Alcotest.(check string)
        "the bytes" (Slice.to_string want) (Slice.to_string s);
      Alcotest.(check bool) "no copy" true (Slice.bytes s == buf)
  | _ -> Alcotest.fail "no slice"

module L = S_literals

(* A {!Schemas.literals} record: its kind, the body, the pad's tag and bytes,
   and [0x55]. *)
let literals =
  List.map
    (fun (what, s) -> (what, Bytes.of_string s))
    [
      ("a copy, a slice", "\001abc\001wxyz\x55");
      ("a slice, a default", "\002de\009uv\x55");
      ("two defaults", "\007f\000uv\x55");
    ]

let slice s = Bytesrw.Bytes.Slice.to_string s

let show_literal = function
  | Schemas.Code s -> "Case_1 " ^ s
  | Ref s -> "Case_2 " ^ slice s
  | Fill (t, s) -> Fmt.str "Default %d %s" (u8 t) s

let show_pad = function
  | Schemas.Mark s -> "Case_1 " ^ slice s
  | Gap (t, s) -> Fmt.str "Default %d %s" (u8 t) s

let literal : L.Body.t -> string = function
  | Case_1 s -> "Case_1 " ^ s
  | Case_2 s -> "Case_2 " ^ slice s
  | Default (t, s) -> Fmt.str "Default %d %s" (u8 t) s

let pad : L.Pad.t -> string = function
  | Case_1 s -> "Case_1 " ^ slice s
  | Default (t, s) -> Fmt.str "Default %d %s" (u8 t) s

(* A case of bytes of a literal size, explicit or the default, is read as the
   codec reads it, a slice being the buffer's own bytes, written back by
   [encode], and refused by it where its value does not have that size. *)
let test_literals () =
  let str what = Alcotest.(check string) what in
  List.iter
    (fun (what, buf) ->
      let want = Result.get_ok (Codec.decode Schemas.literals buf ~off:0) in
      let v = Result.get_ok (L.check buf ~off:0) in
      str (what ^ ": body")
        (show_literal want.literal)
        (Option.fold ~none:"none" ~some:literal (L.body v));
      str (what ^ ": pad") (show_pad want.pad)
        (Option.fold ~none:"none" ~some:pad (L.pad v));
      (match (L.body v, L.pad v) with
      | Some (Case_2 s), _ | _, Some (Case_1 s) ->
          Alcotest.(check bool)
            (what ^ ": no copy") true
            (Bytesrw.Bytes.Slice.bytes s == buf)
      | _ -> ());
      let r = Result.get_ok (L.decode buf ~off:0) in
      str
        (what ^ ": body of the value")
        (show_literal want.literal)
        (literal r.body);
      str (what ^ ": pad of the value") (show_pad want.pad) (pad r.pad);
      Alcotest.(check int) (what ^ ": size") (Bytes.length buf) (L.size r);
      let out = Bytes.make (Bytes.length buf) '\xaa' in
      L.encode r out ~off:0;
      str (what ^ ": encode") (Bytes.to_string buf) (Bytes.to_string out))
    literals;
  let r = Result.get_ok (L.decode (snd (List.hd literals)) ~off:0) in
  let refused what r =
    match L.encode r (Bytes.make 64 '\xaa') ~off:0 with
    | () -> Alcotest.failf "%s: encoded" what
    | exception Invalid_argument _ -> ()
  in
  refused "a case of 2 bytes for 3" { r with body = Case_1 "ab" };
  refused "a default of 3 bytes for 2"
    { r with pad = Default (UInt8.v 9, "uvw") }

(* The check and [decode] refuse each prefix of a record as the codec does. *)
let test_literals_short () =
  List.iter
    (fun (what, buf) ->
      for n = 0 to Bytes.length buf do
        let buf = Bytes.sub buf 0 n in
        let what = Fmt.str "%s: %d bytes" what n in
        Alcotest.(check string)
          (what ^ ": check")
          (show (View.check Schemas.literals buf ~off:0))
          (show (L.check buf ~off:0));
        Alcotest.(check string)
          (what ^ ": decode")
          (show (Codec.decode Schemas.literals buf ~off:0))
          (show (L.decode buf ~off:0))
      done)
    literals

module P = S_sized_by

(* A case of bytes an input parameter sizes, against the codec with the same
   input, a size below zero included. *)
let test_sized_by () =
  let frame tag body = Fmt.kstr Bytes.of_string "%c%s\x55" tag body in
  let bodies = [ ""; "a"; "ab"; "abc" ] and tags = [ '\001'; '\007' ] in
  let each n buf =
    let what = Fmt.str "n = %d: %S" n (Bytes.to_string buf) in
    let str w = Alcotest.(check string) (what ^ ": " ^ w) in
    let env =
      Param.bind Schemas.sized_by_n (UInt8.v n) (Codec.env Schemas.sized_by)
    in
    let n = UInt8.v n in
    let want = Codec.decode ~env Schemas.sized_by buf ~off:0 in
    let check = P.check buf ~off:0 ~n and decode = P.decode buf ~off:0 ~n in
    str "check" (show want) (show check);
    str "decode" (show want) (show decode);
    match (want, check, decode) with
    | Ok (want, _), Ok v, Ok r ->
        let want =
          match want with
          | Exact s -> "Case_1 " ^ s
          | Rest (t, s) -> Fmt.str "Default %d %s" (u8 t) (slice s)
        and body : P.Body.t -> string = function
          | Case_1 s -> "Case_1 " ^ s
          | Default (t, s) -> Fmt.str "Default %d %s" (u8 t) (slice s)
        in
        str "body" want (Option.fold ~none:"none" ~some:body (P.body v));
        str "body of the value" want (body r.body);
        let out = Bytes.make (P.size ~n r) '\xaa' in
        P.encode r out ~off:0 ~n;
        str "encode"
          (Bytes.sub_string buf 0 (Bytes.length out))
          (Bytes.to_string out)
    | _ -> ()
  in
  for n = 0 to 4 do
    List.iter (fun t -> List.iter (fun b -> each n (frame t b)) bodies) tags
  done

module T = G_wide_tags

(* A {!Schemas.wide_tags} record: the [uint64] tag, big-endian, its body, the
   [int64] tag, little-endian, its body, and [last]. *)
let wide_frame wide body signed sbody =
  let b = Bytes.create 8 and s = Bytes.create 8 in
  Bytes.set_int64_be b 0 wide;
  Bytes.set_int64_le s 0 signed;
  Bytes.of_string
    (String.concat ""
       [ Bytes.to_string b; body; Bytes.to_string s; sbody; "\x55" ])

let u64 x = Int64.to_string (UInt64.to_int64 x)

let show_wide = function
  | Schemas.Hi v -> Fmt.str "hi %d" (u8 v)
  | Lo v -> Fmt.str "lo %d" (u16 v)
  | Unclaimed (t, v) -> Fmt.str "unclaimed %s %d" (u64 t) (u8 v)

let show_signed = function
  | Schemas.Least v -> Fmt.str "least %d" (u8 v)
  | Minus_one v -> Fmt.str "minus one %d" (u16 v)
  | Seven -> "seven"

let wide_view : T.Wide.t -> string = function
  | Case_9223372036854775809 v -> Fmt.str "hi %d" (u8 v)
  | Case_1 v -> Fmt.str "lo %d" (u16 v)
  | Default (t, v) -> Fmt.str "unclaimed %s %d" (u64 t) (u8 v)

let signed_view : T.Signed.t -> string = function
  | Case_m9223372036854775808 v -> Fmt.str "least %d" (u8 v)
  | Case_m1 v -> Fmt.str "minus one %d" (u16 v)
  | Case_7 -> "seven"

let wide_record : T.Wide.record -> string = function
  | Case_9223372036854775809 v -> Fmt.str "hi %d" (u8 v)
  | Case_1 v -> Fmt.str "lo %d" (u16 v)
  | Default (t, v) -> Fmt.str "unclaimed %s %d" (u64 t) (u8 v)

let signed_record : T.Signed.record -> string = function
  | Case_m9223372036854775808 v -> Fmt.str "least %d" (u8 v)
  | Case_m1 v -> Fmt.str "minus one %d" (u16 v)
  | Case_7 -> "seven"

let wide_tags_rand = Random.State.make [| 7 |]

(* The tags of {!Schemas.wide_tags} each case has, and some no case has: [1]
   and [2^63 + 1] share their low 63 bits, as [0] and [2^63] do. *)
let wide_tags = [| 0x8000_0000_0000_0001L; 1L; 0x8000_0000_0000_0000L; 0L |]
let signed_tags = [| Int64.min_int; -1L; 7L; Int64.max_int; -2L |]

(* Random bodies after tags of {!wide_tags} and {!signed_tags}, often cut
   short: the codec and the module answer the same check, value and error, and
   [encode] writes back the bytes it read. *)
let test_wide_tags () =
  let pick a = a.(Random.State.int wide_tags_rand (Array.length a)) in
  let body () =
    String.init (Random.State.int wide_tags_rand 3) (fun _ ->
        Char.chr (Random.State.int wide_tags_rand 256))
  in
  for i = 1 to 2000 do
    let buf =
      wide_frame (pick wide_tags) (body ()) (pick signed_tags) (body ())
    in
    let buf =
      if i mod 4 = 0 then
        Bytes.sub buf 0 (Random.State.int wide_tags_rand (Bytes.length buf))
      else buf
    in
    let what = Fmt.str "%S" (Bytes.to_string buf) in
    let str w = Alcotest.(check string) (what ^ ": " ^ w) in
    str "check"
      (show (View.check Schemas.wide_tags buf ~off:0))
      (show (T.check buf ~off:0));
    str "decode"
      (show (Codec.decode Schemas.wide_tags buf ~off:0))
      (show (T.decode buf ~off:0));
    match (Codec.decode Schemas.wide_tags buf ~off:0, T.check buf ~off:0) with
    | Ok want, Ok v ->
        str "wide" (show_wide want.wide)
          (Option.fold ~none:"none" ~some:wide_view (T.wide v));
        str "signed" (show_signed want.signed)
          (Option.fold ~none:"none" ~some:signed_view (T.signed v));
        let r = Result.get_ok (T.decode buf ~off:0) in
        str "wide value" (show_wide want.wide) (wide_record r.wide);
        str "signed value" (show_signed want.signed) (signed_record r.signed);
        let out = Bytes.make (T.size r) '\xaa' in
        T.encode r out ~off:0;
        str "encode"
          (Bytes.sub_string buf 0 (Bytes.length out))
          (Bytes.to_string out)
    | _ -> ()
  done

(* The fold of records back to back hands each its cases, as the codec
   decodes them, and stops at the first a tag no case has refuses. *)
let test_wide_tags_fold () =
  let records =
    [
      wide_frame 0x8000_0000_0000_0001L "\x05" Int64.min_int "\x06";
      wide_frame 1L "\x12\x34" (-1L) "\x56\x78";
      wide_frame 0x8000_0000_0000_0002L "\x09" 7L "";
    ]
  in
  let buf = Bytes.concat Bytes.empty records in
  let folded buf =
    match
      T.fold buf ~init:[] ~f:(fun acc ~wide ~signed ~last ->
          Fmt.str "%s, %s, %d" (wide_view wide) (signed_view signed) (u8 last)
          :: acc)
    with
    | Ok l -> List.rev l
    | Error (e, _) -> [ Fmt.str "%a" Error.pp e ]
  in
  let want =
    List.map
      (fun b ->
        let r = Result.get_ok (Codec.decode Schemas.wide_tags b ~off:0) in
        Fmt.str "%s, %s, %d" (show_wide r.wide) (show_signed r.signed)
          (u8 r.last))
      records
  in
  Alcotest.(check (list string)) "the records" want (folded buf);
  let refused = wide_frame 1L "\x12\x34" (-2L) "" in
  Alcotest.(check (list string))
    "a tag no case has"
    [ show (View.check Schemas.wide_tags refused ~off:0) ]
    (folded refused)

let suite =
  ( "casetypes",
    [
      Alcotest.test_case "views of the cases" `Quick test_views;
      Alcotest.test_case "values of the cases" `Quick test_values;
      Alcotest.test_case "errors of the cases" `Quick test_errors;
      Alcotest.test_case "cases written after the check" `Quick test_rewritten;
      Alcotest.test_case "folds of a case" `Quick test_fold;
      Alcotest.test_case "a case of a slice" `Quick test_slice;
      Alcotest.test_case "cases of a literal size" `Quick test_literals;
      Alcotest.test_case "cases of a literal size cut short" `Quick
        test_literals_short;
      Alcotest.test_case "cases sized by a parameter" `Quick test_sized_by;
      Alcotest.test_case "tags the native int does not hold" `Quick
        test_wide_tags;
      Alcotest.test_case "a fold of tags the native int does not hold" `Quick
        test_wide_tags_fold;
    ] )
