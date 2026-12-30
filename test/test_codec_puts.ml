(* Each fast path of a fixed-size encode writes what the general encoder
   writes, and refuses what it refuses. *)

open Wire

(* The bytes [c] writes for [x] at offset 1 of a buffer of [size + 2] bytes,
   the bytes around it kept. *)
let encode c x ~size =
  let buf = Bytes.make (size + 2) '\xAA' in
  Codec.encode c x buf ~off:1;
  Bytes.to_string buf

let same_as_general codec ~size pp values =
  let general = Private.Testing.general codec in
  List.iter
    (fun x ->
      Alcotest.(check string)
        (Fmt.str "%a" pp x) (encode general x ~size) (encode codec x ~size))
    values

let refused codec x ~size =
  let buf = Bytes.make size '\x00' in
  match Codec.encode codec x buf ~off:0 with
  | () -> Alcotest.failf "a value too wide for its field was encoded"
  | exception Invalid_argument _ -> Bytes.to_string buf

(* A record of at most 7 bytes of big-endian integers and bitfields, one of
   them in a 32-bit word, is put together in one int; a bitfield value too wide
   for its field is refused before any byte is written. *)
let test_word_encode () =
  let open Codec in
  let a = Field.make "a" (bits ~width:3 U32be) $ fun (a, _, _, _, _, _) -> a in
  let b = Field.make "b" (bits ~width:29 U32be) $ fun (_, b, _, _, _, _) -> b in
  let c = Field.make "c" int8 $ fun (_, _, c, _, _, _) -> c in
  let d = Field.make "d" (bits ~width:4 U8) $ fun (_, _, _, d, _, _) -> d in
  let e = Field.make "e" (bits ~width:4 U8) $ fun (_, _, _, _, e, _) -> e in
  let f = Field.make "f" int8 $ fun (_, _, _, _, _, f) -> f in
  let codec =
    make "Word7" (fun a b c d e f -> (a, b, c, d, e, f)) [ a; b; c; d; e; f ]
  in
  Alcotest.(check bool)
    "selects the word encoder where an int holds 63 bits" (Sys.int_size >= 63)
    (List.mem "encode.word" (Private.Testing.paths codec));
  let pp ppf (a, b, c, d, e, f) =
    Fmt.pf ppf "%d %d %d %d %d %d" a b (SInt8.to_int c) d e (SInt8.to_int f)
  in
  same_as_general codec ~size:7 pp
    [
      (0, 0, SInt8.of_int 0, 0, 0, SInt8.of_int 0);
      (7, (1 lsl 29) - 1, SInt8.of_int (-1), 15, 15, SInt8.of_int (-128));
      (5, 0x1234567, SInt8.of_int 127, 3, 12, SInt8.of_int (-2));
    ];
  List.iter
    (fun x ->
      Alcotest.(check string)
        "buffer untouched" (String.make 7 '\x00') (refused codec x ~size:7))
    [
      (8, 0, SInt8.of_int 0, 0, 0, SInt8.of_int 0);
      (0, 1 lsl 29, SInt8.of_int 0, 0, 0, SInt8.of_int 0);
      (0, 0, SInt8.of_int 0, 0, -1, SInt8.of_int 0);
    ]

(* A bitfield of a 32-bit word in a record of more than 7 bytes is written by
   the staged rows, beside a byte. *)
let test_staged_bits32 () =
  let open Codec in
  let a = Field.make "a" (bits ~width:3 U32be) $ fun (a, _, _, _, _) -> a in
  let b = Field.make "b" (bits ~width:29 U32be) $ fun (_, b, _, _, _) -> b in
  let c = Field.make "c" uint8 $ fun (_, _, c, _, _) -> c in
  let d = Field.make "d" (bits ~width:16 U32be) $ fun (_, _, _, d, _) -> d in
  let e = Field.make "e" (bits ~width:16 U32be) $ fun (_, _, _, _, e) -> e in
  let codec =
    make "Staged9" (fun a b c d e -> (a, b, c, d, e)) [ a; b; c; d; e ]
  in
  Alcotest.(check bool)
    "selects the staged rows" true
    (List.mem "encode.staged.1" (Private.Testing.paths codec));
  let pp ppf (a, b, c, d, e) =
    Fmt.pf ppf "%d %d %d %d %d" a b (UInt8.to_int c) d e
  in
  same_as_general codec ~size:9 pp
    [
      (0, 0, UInt8.of_int 0, 0, 0);
      (7, (1 lsl 29) - 1, UInt8.of_int 255, 0xFFFF, 0xFFFF);
      (5, 0x1234567, UInt8.of_int 0x5A, 0x8001, 0x7FFE);
    ];
  ignore (refused codec (0, 0, UInt8.of_int 0, 0x10000, 0) ~size:9 : string)

(* A [bit] or a [map] over a bitfield has the put of the field it maps, so a
   word of bits and maps, as CLCW's lockout, wait and retransmit flags, encodes
   as one word. *)
let test_word_encode_bits () =
  let open Codec in
  let a = Field.make "a" (bits ~width:4 U32be) $ fun (a, _, _, _, _) -> a in
  let b =
    Field.make "b" (bit (bits ~width:1 U32be)) $ fun (_, b, _, _, _) -> b
  in
  let c =
    Field.make "c"
      (map
         ~decode:(fun x -> x * 2)
         ~encode:(fun x -> x lsr 1)
         (bits ~width:27 U32be))
    $ fun (_, _, c, _, _) -> c
  in
  let d = Field.make "d" (bit (bits ~width:1 U8)) $ fun (_, _, _, d, _) -> d in
  let e = Field.make "e" (bits ~width:7 U8) $ fun (_, _, _, _, e) -> e in
  let codec =
    make "WordBits" (fun a b c d e -> (a, b, c, d, e)) [ a; b; c; d; e ]
  in
  Alcotest.(check bool)
    "selects the word encoder where an int holds 63 bits" (Sys.int_size >= 63)
    (List.mem "encode.word" (Private.Testing.paths codec));
  let pp ppf (a, b, c, d, e) = Fmt.pf ppf "%d %b %d %b %d" a b c d e in
  same_as_general codec ~size:5 pp
    [
      (0, false, 0, false, 0);
      (15, true, ((1 lsl 27) - 1) * 2, true, 127);
      (5, true, 0x1234566, false, 0x5A);
    ];
  Alcotest.(check string)
    "buffer untouched" (String.make 5 '\x00')
    (refused codec (0, false, 1 lsl 28, false, 0) ~size:5)

let suite =
  ( "codec_puts",
    [
      Alcotest.test_case "a record of one word encodes as the general path"
        `Quick test_word_encode;
      Alcotest.test_case "32-bit bitfields in the staged rows" `Quick
        test_staged_bits32;
      Alcotest.test_case "a record of bits and maps encodes as one word" `Quick
        test_word_encode_bits;
    ] )
