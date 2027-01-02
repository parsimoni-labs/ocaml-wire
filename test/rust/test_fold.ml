(* The fold of the module Wire_rust writes: the fields its paths name, the
   walk of one record that answers them, and its loops over records. *)

open Wire
open Rust_src

let pair =
  Codec.make "Pair"
    (fun a b -> (a, b))
    Codec.[ Field.make "a" uint8 $ fst; Field.make "b" uint16be $ snd ]

(* A fold hands [f] the fields its paths name, in the order of the paths,
   each read by the walk of one record; records of a constant size are read
   back to back in chunks of that size. [for_each] is the fold of [()], whose
   [f] takes the fields alone, through the same loops. *)
let test_fold () =
  let src = rs ~fold:[ "b"; "a" ] pair in
  let fold = has "fold" src in
  fold "fn fold_frame(frame: &[u8]) -> Option<(u16, u8, i64)>";
  fold "F: FnMut(A, u16, u8) -> A,";
  fold "in buf.chunks_exact(3).enumerate() {";
  fold "pub fn for_each<F>(";
  fold "invalid: Option<&mut dyn FnMut()>,";
  fold "F: FnMut(u16, u8),";
  has "for_each"
    (section src "pub fn for_each")
    "in buf.chunks_exact(3).enumerate() {"

(* A union is handed as the case its tag selects, the view of its body
   borrowing the record's window and holding the bytes of the body the
   check proved. *)
let test_union () =
  let src = rs ~fold:[ "body" ] Schemas.framed in
  let fold = has "fold" src in
  fold "fn fold_frame(frame: &[u8]) -> Option<(body::View<'_>, i64)>";
  fold "F: FnMut(A, body::View<'_>) -> A,";
  fold
    "body::View::Case1(framed_short::View { buf: frame, off: (0i64 + 2i64), \
     head: head(frame, (0i64 + 2i64)) })";
  fold "body::View::Default((f2_kind as u8))"

(* A case of bytes is handed as the bytes the check found, borrowed from the
   record's window, the default after its tag. *)
let test_bytes () =
  let fold =
    has "fold" (section (rs ~fold:[ "body" ] Schemas.texts) "fn fold_frame")
  in
  fold "body::View::Case1({";
  fold "let n_1: i64 = f1_len;";
  fold "body::View::Default((f2_kind as u8), {";
  fold "let n: i64 = (f1_len - 1i64);";
  fold "=> frame.get(";
  has "fold"
    (section (rs ~fold:[ "body" ] Schemas.slices) "fn fold_frame")
    "let n: i64 = (f1_n - 2i64);";
  let fold =
    has "fold" (section (rs ~fold:[ "body" ] Schemas.literals) "fn fold_frame")
  in
  fold "body::View::Case1({";
  fold "{ fix::<3>(&(";
  fold "{ fix::<2>(&(";
  fold "body::View::Default((f1_kind as u8), {";
  fold "{ fix::<1>(&("

(* A path that names no field of the codec is refused, naming it. *)
let test_refused () =
  match Wire_rust.make ~folds:[ Wire_gen.fold_paths [ "nope" ] ] pair with
  | _ -> Alcotest.fail "a fold of no field: generated"
  | exception Invalid_argument m ->
      Alcotest.(check bool) "names the path" true (contains m "nope")

let suite =
  ( "fold",
    [
      Alcotest.test_case "fields and loops" `Quick test_fold;
      Alcotest.test_case "a union" `Quick test_union;
      Alcotest.test_case "cases of bytes" `Quick test_bytes;
      Alcotest.test_case "a path of no field" `Quick test_refused;
    ] )
