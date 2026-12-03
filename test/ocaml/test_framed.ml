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

(* A casetype after a field of variable size, and one with a default whose
   tag is its own, are refused when the fold is declared, naming the path. *)
let test_fold_union_refused () =
  let refused path why =
    match
      Wire_ocaml.v ~folds:[ Wire_ocaml.fold_paths [ path ] ] Schemas.cases
    with
    | _ -> Alcotest.failf "a fold of %s: generated" path
    | exception Invalid_argument m ->
        let has s =
          let n = String.length s in
          let rec go i =
            i + n <= String.length m && (String.sub m i n = s || go (i + 1))
          in
          go 0
        in
        Alcotest.(check bool) (path ^ ": " ^ why) true (has path && has why)
  in
  refused "mode" "variable size";
  refused "body" "a field of its own"

let suite =
  ( "framed",
    [
      Alcotest.test_case "folds of a union" `Quick test_fold_union;
      Alcotest.test_case "folds of cases of bytes" `Quick test_fold_bytes;
      Alcotest.test_case "folds of a case of a slice" `Quick test_fold_slice;
      Alcotest.test_case "folds of cases of a literal size" `Quick
        test_fold_literals;
      Alcotest.test_case "folds of a union refused" `Quick
        test_fold_union_refused;
    ] )
