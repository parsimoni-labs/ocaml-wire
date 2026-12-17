(* The fold of a generated module over a union, against the codec: each
   record of a stream framed back to back, as ITCH frames its messages, is
   handed to [f] as the case its tag selects. *)

open Wire
module F = S_framed

let u8 = UInt8.to_int
let u16 = UInt16.to_int

(* A stream of framed messages, back to back: Case_1 0x1234, Case_2
   (0x01000007, 9), and the default, kind 7 and no body. *)
let stream () =
  Bytes.of_string "\002\001\x12\x34\005\002\001\000\000\007\009\000\007"

let show_framed = function
  | Schemas.Tiny { x } -> Fmt.str "Case_1 %d" (u16 x)
  | Big { y; z } -> Fmt.str "Case_2 (%d, %d)" (UInt32.to_int y) (u8 z)
  | Unclaimed t -> Fmt.str "Default %d" (u8 t)

(* A fold of a union hands [f] the case its tag selects, a constructor of its
   variant carrying the view of its body, the cases [View.iter] hands as
   values. *)
let test_fold_union () =
  let seen = ref [] in
  let f ~body =
    seen :=
      (match body with
      | F.Body.Case_1 v -> Fmt.str "Case_1 %d" (u16 (F.Framed_short.x v))
      | Case_2 v ->
          Fmt.str "Case_2 (%d, %d)"
            (UInt32.to_int (F.Framed_long.y v))
            (u8 (F.Framed_long.z v))
      | Default t -> Fmt.str "Default %d" (u8 t))
      :: !seen
  in
  (match F.iter (stream ()) ~f with
  | Ok () -> ()
  | Error e -> Alcotest.failf "refused: %a" Error.pp e);
  let want = ref [] in
  (match
     View.iter Schemas.framed
       Codec.[ Schemas.framed_body ]
       (stream ())
       ~f:(fun b -> want := show_framed b :: !want)
   with
  | Ok () -> ()
  | Error e -> Alcotest.failf "View.iter refused: %a" Error.pp e);
  Alcotest.(check (list string)) "the cases" (List.rev !want) (List.rev !seen);
  Alcotest.(check (list string))
    "in order"
    [ "Case_1 4660"; "Case_2 (16777223, 9)"; "Default 7" ]
    (List.rev !seen)

(* [View.iter] over the fields [fields] of [c], each record shown by [show]. *)
let interpreted c fields show buf =
  let seen = ref [] in
  let f x last = seen := (show x, u8 last) :: !seen in
  match View.iter c fields buf ~f with
  | Ok () -> List.rev !seen
  | Error e -> Alcotest.failf "View.iter refused: %a" Error.pp e

let records = Alcotest.(list (pair string int))

(* A case of bytes is handed as its accessor answers it, a copy or a slice of
   the buffer, the default after its tag: sized by the fields before it, of no
   byte, and followed by a field. *)
let test_fold_bytes () =
  let buf =
    Bytes.of_string "\004\001abcd\011\003\009uv\013\000\001\014\001\007\015"
  in
  let seen = ref [] in
  let f ~body ~last =
    let body =
      match body with
      | S_texts.Body.Case_1 s -> "Case_1 " ^ s
      | Default (t, s) -> Fmt.str "Default %d %s" (u8 t) s
    in
    seen := (body, u8 last) :: !seen
  in
  (match S_texts.iter buf ~f with
  | Ok () -> ()
  | Error e -> Alcotest.failf "refused: %a" Error.pp e);
  let show = function
    | Schemas.Known s -> "Case_1 " ^ s
    | Other (t, s) -> Fmt.str "Default %d %s" (u8 t) s
  in
  Alcotest.check records "as View.iter"
    (interpreted Schemas.texts
       Codec.[ Schemas.text_body; Schemas.text_end ]
       show buf)
    (List.rev !seen);
  Alcotest.check records "in order"
    [
      ("Case_1 abcd", 11);
      ("Default 9 uv", 13);
      ("Case_1 ", 14);
      ("Default 7 ", 15);
    ]
    (List.rev !seen)

let test_fold_slice () =
  let buf = Bytes.of_string "\005\001abc\011\000\002\x12\x34\012\002\001\013" in
  let slice s = "Raw " ^ Bytesrw.Bytes.Slice.to_string s in
  let seen = ref [] in
  let f ~body ~last =
    let body =
      match body with
      | S_slices.Body.Case_1 s ->
          if not (Bytesrw.Bytes.Slice.is_eod s) then
            Alcotest.(check bool)
              "the buffer's own bytes" true
              (Bytesrw.Bytes.Slice.bytes s == buf);
          slice s
      | Case_2 x -> Fmt.str "Pair %d" (u16 x)
    in
    seen := (body, u8 last) :: !seen
  in
  (match S_slices.iter buf ~f with
  | Ok () -> ()
  | Error e -> Alcotest.failf "refused: %a" Error.pp e);
  let show = function
    | Schemas.Raw s -> slice s
    | Pair x -> Fmt.str "Pair %d" (u16 x)
  in
  Alcotest.check records "as View.iter"
    (interpreted Schemas.slices
       Codec.[ Schemas.slice_body; Schemas.slice_stop ]
       show buf)
    (List.rev !seen);
  Alcotest.check records "in order"
    [ ("Raw abc", 11); ("Pair 4660", 12); ("Raw ", 13) ]
    (List.rev !seen)

(* A case of bytes of a literal size, in records of one body and one pad. *)
let test_fold_literals () =
  let buf =
    Bytes.of_string "\001abc\000pq\011\002de\001wxyz\012\007f\000rs\013"
  in
  let slice = Bytesrw.Bytes.Slice.to_string in
  let show = function
    | Schemas.Code s -> "Case_1 " ^ s
    | Ref s -> "Case_2 " ^ slice s
    | Fill (t, s) -> Fmt.str "Default %d %s" (u8 t) s
  in
  let want = ref [] and seen = ref [] in
  (match
     View.iter Schemas.literals
       Codec.[ Schemas.literal_body ]
       buf
       ~f:(fun b -> want := show b :: !want)
   with
  | Ok () -> ()
  | Error e -> Alcotest.failf "View.iter refused: %a" Error.pp e);
  let f ~body =
    seen :=
      (match body with
      | S_literals.Body.Case_1 s -> "Case_1 " ^ s
      | Case_2 s ->
          Alcotest.(check bool)
            "the buffer's own bytes" true
            (Bytesrw.Bytes.Slice.bytes s == buf);
          "Case_2 " ^ slice s
      | Default (t, s) -> Fmt.str "Default %d %s" (u8 t) s)
      :: !seen
  in
  (match S_literals.iter buf ~f with
  | Ok () -> ()
  | Error e -> Alcotest.failf "refused: %a" Error.pp e);
  Alcotest.(check (list string)) "as View.iter" !want !seen;
  Alcotest.(check (list string))
    "in order"
    [ "Case_1 abc"; "Case_2 de"; "Default 7 f" ]
    (List.rev !seen)

(* A casetype with a default case hands it the tag it read, and a casetype or
   a union after a field of variable size is handed where the record holds
   it, as [View.iter] hands them: {!Schemas.cases}'s [mode] follows a body of
   variable size, and every case of {!Schemas.late} follows [len] bytes. *)
let test_fold_defaults () =
  let cases =
    Bytes.of_string
      (String.concat ""
         [
           "\001\001\x12\x34\000\007\009\x55";
           "\002\002\007\x03\xe7\001\001\002\xbe\xef\x55";
           "\009\003\000\000\xde\xad\xbe\xef\x55";
           "\001\x80\005\001\000\003\001\x55";
         ])
  in
  let show_body = function
    | Schemas.Short v -> Fmt.str "Case_1 %d" (u16 v)
    | Point (x, y) -> Fmt.str "Case_2 (%d, %d)" (u8 x) (u16 y)
    | Stop -> "Case_3"
    | Other (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)
  in
  let show_mode = function
    | Schemas.Off v -> Fmt.str "Off %d" (u8 v)
    | On v -> Fmt.str "On %d" (u16 v)
  in
  let show_extra = function
    | Schemas.Small v -> Fmt.str "Case_1 %d" (u8 v)
    | Wide v -> Fmt.str "Case_2 %d" (u16 v)
    | Unknown (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (UInt32.to_int v)
  in
  let want = ref [] in
  (match
     View.iter Schemas.cases
       Codec.[ Schemas.cases_body; Schemas.cases_mode; Schemas.cases_extra ]
       cases
       ~f:(fun b m e ->
         want :=
           String.concat ", " [ show_body b; show_mode m; show_extra e ]
           :: !want)
   with
  | Ok () -> ()
  | Error e -> Alcotest.failf "View.iter refused: %a" Error.pp e);
  let seen = ref [] in
  let f ~body ~mode ~extra =
    let body =
      match body with
      | S_cases.Body.Case_1 v -> Fmt.str "Case_1 %d" (u16 v)
      | Case_2 p ->
          Fmt.str "Case_2 (%d, %d)"
            (u8 (S_cases.Elems_point.x p))
            (u16 (S_cases.Elems_point.y p))
      | Case_3 -> "Case_3"
      | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)
    in
    let mode =
      match mode with
      | S_cases.Mode.Off v -> Fmt.str "Off %d" (u8 v)
      | On v -> Fmt.str "On %d" (u16 v)
    in
    let extra =
      match extra with
      | S_cases.Extra.Case_1 v -> Fmt.str "Case_1 %d" (u8 v)
      | Case_2 v -> Fmt.str "Case_2 %d" (u16 v)
      | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (UInt32.to_int v)
    in
    seen := String.concat ", " [ body; mode; extra ] :: !seen
  in
  (match S_cases.cases_iter cases ~f with
  | Ok () -> ()
  | Error e -> Alcotest.failf "refused: %a" Error.pp e);
  Alcotest.(check (list string)) "cases: as View.iter" !want !seen;
  Alcotest.(check (list string))
    "cases: in order"
    [
      "Case_1 4660, Off 7, Case_1 9";
      "Case_2 (7, 999), On 258, Case_2 48879";
      "Case_3, Off 0, Default (9, 3735928559)";
      "Default (128, 5), On 3, Case_1 1";
    ]
    (List.rev !seen);
  let late =
    String.concat ""
      [
        "\001a\001\x12\x34\x05\x0b";
        "\003xyz\002\x07\x03\xe7\x01\x02\x0c";
        "\000\003pq\x00\x09\x0d";
        "\002mn\x80\x05\xbe\xef\x0e";
        "\001b\x09\x06\x07\x0f";
      ]
  in
  let show_late_body = function
    | Schemas.Word v -> Fmt.str "Case_1 %d" (u16 v)
    | Spot (x, y) -> Fmt.str "Case_2 (%d, %d)" (u8 x) (u16 y)
    | Duo s -> "Case_3 " ^ s
    | Spare (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)
  in
  let show_late_extra = function
    | Schemas.Byte v -> Fmt.str "Case_1 %d" (u8 v)
    | Remains (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u16 v)
  in
  let interpreted buf =
    View.fold Schemas.late
      Codec.[ Schemas.late_body; Schemas.late_extra; Schemas.late_last ]
      buf ~init:[]
      ~f:(fun acc b e l ->
        Fmt.str "%s, %s, %d" (show_late_body b) (show_late_extra e) (u8 l)
        :: acc)
  in
  let generated buf =
    S_late.fold buf ~init:[] ~f:(fun acc ~body ~extra ~last ->
        let body =
          match body with
          | S_late.Body.Case_1 v -> Fmt.str "Case_1 %d" (u16 v)
          | Case_2 p ->
              Fmt.str "Case_2 (%d, %d)"
                (u8 (S_late.Elems_point.x p))
                (u16 (S_late.Elems_point.y p))
          | Case_3 s -> Fmt.str "Case_3 %c%c" s.[0] s.[1]
          | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u8 v)
        in
        let extra =
          match extra with
          | S_late.Extra.Case_1 v -> Fmt.str "Case_1 %d" (u8 v)
          | Default (t, v) -> Fmt.str "Default (%d, %d)" (u8 t) (u16 v)
        in
        Fmt.str "%s, %s, %d" body extra (u8 last) :: acc)
  in
  let show = function
    | Ok l -> List.rev l
    | Error (e, l) -> List.rev (Fmt.str "%a" Error.pp e :: l)
  in
  let check what buf =
    let buf = Bytes.of_string buf in
    Alcotest.(check (list string))
      ("late: " ^ what)
      (show (interpreted buf))
      (show (generated buf))
  in
  check "as View.fold" late;
  check "cut short" (String.sub late 0 (String.length late - 3));
  Alcotest.(check (list string))
    "late: in order"
    [
      "Case_1 4660, Case_1 5, 11";
      "Case_2 (7, 999), Default (3, 258), 12";
      "Case_3 pq, Default (0, 9), 13";
      "Default (128, 5), Default (2, 48879), 14";
      "Default (9, 6), Case_1 7, 15";
    ]
    (show (generated (Bytes.of_string late)))

let suite =
  ( "framed",
    [
      Alcotest.test_case "folds of a union" `Quick test_fold_union;
      Alcotest.test_case "folds of cases of bytes" `Quick test_fold_bytes;
      Alcotest.test_case "folds of a case of a slice" `Quick test_fold_slice;
      Alcotest.test_case "folds of cases of a literal size" `Quick
        test_fold_literals;
      Alcotest.test_case "folds of cases with defaults, placed late" `Quick
        test_fold_defaults;
    ] )
