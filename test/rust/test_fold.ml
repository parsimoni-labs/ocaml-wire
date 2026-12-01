(* The fold of the module Wire_rust writes: the fields its paths name, the
   walk of one record that answers them, and its loops over records. *)

open Wire
open Rust_src

let pair =
  Codec.v "Pair"
    (fun a b -> (a, b))
    Codec.[ Field.v "a" uint8 $ fst; Field.v "b" uint16be $ snd ]

(* A fold hands [f] the fields its paths name, in the order of the paths,
   each read by the walk of one record; records of a constant size are read
   back to back in chunks of that size. [for_each] is the fold of [()], whose
   [f] takes the fields alone, through the same loops. *)
let test_fold () =
  let src = rs ~fold:[ "b"; "a" ] pair in
  let fold = has "fold" src in
  fold "fn fold_frame(frame: &[u8]) -> Option<(u16, u8)>";
  fold "F: FnMut(A, u16, u8) -> A,";
  fold "let mut records = buf.chunks_exact(3);";
  fold "pub fn for_each<F>(";
  fold "invalid: Option<&mut dyn FnMut()>,";
  fold "F: FnMut(u16, u8),";
  fold "fold(buf, records, (), invalid, |(), x0, x1| f(x0, x1))"

(* A path that names no field of the codec is refused, naming it. *)
let test_refused () =
  match Wire_rust.v ~fold:[ "nope" ] pair with
  | _ -> Alcotest.fail "a fold of no field: generated"
  | exception Invalid_argument m ->
      Alcotest.(check bool) "names the path" true (contains m "nope")

let suite =
  ( "fold",
    [
      Alcotest.test_case "fields and loops" `Quick test_fold;
      Alcotest.test_case "a path of no field" `Quick test_refused;
    ] )
