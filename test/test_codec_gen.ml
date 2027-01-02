(* Tests of what generated modules check of their codec: the digest names
   the codec's shape, and the frames of a fold are checked before any is
   read. *)

open Wire
module Gen = Private.Gen

let codec name typ =
  Codec.make name Fun.id Codec.[ Field.make "x" typ $ Fun.id ]

let test_digest () =
  let a = codec "A" uint8 and a' = codec "A" uint8 and b = codec "A" uint16 in
  Alcotest.(check string) "same shape" (Gen.digest a) (Gen.digest a');
  if String.equal (Gen.digest a) (Gen.digest b) then
    Alcotest.fail "a wider field keeps the digest";
  Gen.check a (Gen.digest a);
  match Gen.check a (Gen.digest b) with
  | () -> Alcotest.fail "a stale digest is accepted"
  | exception Invalid_argument _ -> ()

let test_frames () =
  let buf = Bytes.create 10 in
  let offs =
    Gen.frames ~name:"t" buf 0 10 ~stride:4 ~init:[] (fun acc o _ -> o :: acc)
  in
  Alcotest.(check (list int)) "whole frames" [ 4; 0 ] offs;
  List.iter
    (fun (off, len, stride) ->
      match
        Gen.frames ~name:"t" buf off len ~stride ~init:() (fun () _ _ -> ())
      with
      | () -> Alcotest.failf "frames %d %d %d accepted" off len stride
      | exception Invalid_argument _ -> ())
    [ (-1, 4, 4); (0, 11, 4); (0, 4, 0); (8, 4, 4) ]

let test_index () =
  let sum =
    Gen.index ~name:"t" ~offs:[| 1; 2 |] ~lens:[| 3; 4 |] ~init:0
      (fun acc o l -> acc + o + l)
  in
  Alcotest.(check int) "sum" 10 sum;
  match
    Gen.index ~name:"t" ~offs:[| 1 |] ~lens:[||] ~init:() (fun () _ _ -> ())
  with
  | () -> Alcotest.fail "offs and lens of different lengths accepted"
  | exception Invalid_argument _ -> ()

let suite =
  ( "codec_gen",
    [
      Alcotest.test_case "digest names the shape" `Quick test_digest;
      Alcotest.test_case "frames refuse bad bounds" `Quick test_frames;
      Alcotest.test_case "index refuses lengths that differ" `Quick test_index;
    ] )
