(* The module [Word], printed from its hand-built tree and compiled by the
   compiler that runs this test, checks, reads, writes, decodes and folds as
   its tree says. *)

let u16 = Wire_runtime.UInt16.to_int
let error = Alcotest.testable Wire_runtime.Error.pp Wire_runtime.Error.equal

(* Two records: tag 0x1234 of length 5, tag 0xabcd of length 256. *)
let records () = Bytes.of_string "\x12\x34\x00\x05\xab\xcd\x01\x00"

let test_check () =
  let buf = records () in
  match P_word.check buf ~off:0 with
  | Error e -> Alcotest.failf "check: %a" Wire_runtime.Error.pp e
  | Ok v ->
      Alcotest.(check int) "tag" 0x1234 (u16 (P_word.tag v));
      Alcotest.(check int) "len" 5 (P_word.len v);
      P_word.set_len v 7;
      Alcotest.(check int) "len set" 7 (P_word.len v);
      Alcotest.(check char) "stored" '\x07' (Bytes.get buf 3)

let eof ~at ~got =
  {
    Wire_runtime.Error.at;
    field = [];
    kind = Unexpected_eof { expected = 4; got };
  }

let refused buf off =
  match P_word.check buf ~off with
  | Ok _ -> Alcotest.failf "check accepts the record at %d" off
  | Error e -> e

let test_refused () =
  let buf = records () in
  Alcotest.check error "short" (eof ~at:6 ~got:2) (refused buf 6);
  Alcotest.check error "negative" (eof ~at:(-1) ~got:0) (refused buf (-1));
  Alcotest.check error "past the end" (eof ~at:9 ~got:0) (refused buf 9);
  Alcotest.check error "max_int" (eof ~at:max_int ~got:0) (refused buf max_int)

let test_decode () =
  match P_word.decode (records ()) ~off:4 with
  | Error e -> Alcotest.failf "decode: %a" Wire_runtime.Error.pp e
  | Ok r ->
      Alcotest.(check int) "tag" 0xabcd (u16 r.tag);
      Alcotest.(check int) "len" 256 r.len;
      Alcotest.(check string)
        "pp" "{ tag = 43981; len = 256; }" (Fmt.str "%a" P_word.pp r)

let test_fold () =
  let seen =
    P_word.fold (records ()) ~init:[] ~f:(fun acc ~tag ~len ->
        (u16 tag, len) :: acc)
  in
  Alcotest.(check (list (pair int int)))
    "records"
    [ (0xabcd, 256); (0x1234, 5) ]
    seen

let suite =
  ( "word",
    [
      Alcotest.test_case "check, accessors and setter" `Quick test_check;
      Alcotest.test_case "refused" `Quick test_refused;
      Alcotest.test_case "decode" `Quick test_decode;
      Alcotest.test_case "fold" `Quick test_fold;
    ] )
