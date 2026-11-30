open Wire_runtime
module U = Target.Int64_u
module I32 = Target.Int32_u
module L = Target.Local

(* The loads of the generated code, at an [int64_u] position. *)
let u8 b i = L.u8 b (Target.offset i)
let u16be b i = L.u16be b (Target.offset i)
let u16le b i = L.u16le b (Target.offset i)
let i32be b i = I32.to_int32 (L.i32be b (Target.offset i))
let i32le b i = I32.to_int32 (L.i32le b (Target.offset i))
let i64be b i = U.to_int64 (L.i64be b (Target.offset i))
let i64le b i = U.to_int64 (L.i64le b (Target.offset i))

let words () =
  List.iter
    (fun byte ->
      for len = 0 to 24 do
        let b =
          Bytes.init len (fun i -> Char.chr ((byte + (i * 73)) land 255))
        in
        for off = 0 to len do
          let index = U.of_int off in
          if off < len then
            Alcotest.(check int) "byte" (Bytes.get_uint8 b off) (u8 b index);
          if len - off >= 2 then (
            Alcotest.(check int)
              "u16be"
              (Bytes.get_uint16_be b off)
              (u16be b index);
            Alcotest.(check int)
              "u16le"
              (Bytes.get_uint16_le b off)
              (u16le b index));
          if len - off >= 4 then (
            Alcotest.(check int32)
              "i32be" (Bytes.get_int32_be b off) (i32be b index);
            Alcotest.(check int32)
              "i32le" (Bytes.get_int32_le b off) (i32le b index));
          if len - off >= 8 then (
            Alcotest.(check int64)
              "i64be" (Bytes.get_int64_be b off) (i64be b index);
            Alcotest.(check int64)
              "i64le" (Bytes.get_int64_le b off) (i64le b index))
        done
      done)
    [ 0; 1; 127; 128; 255 ];
  let bytes = Bytes.init 256 Char.chr in
  for i = 0 to 255 do
    Alcotest.(check int) "all bytes" i (u8 bytes (U.of_int i))
  done

let bad_indices () =
  let readers =
    [
      (1, fun b i -> ignore (u8 b i));
      (2, fun b i -> ignore (u16be b i));
      (2, fun b i -> ignore (u16le b i));
      (4, fun b i -> ignore (i32be b i));
      (4, fun b i -> ignore (i32le b i));
      (8, fun b i -> ignore (i64be b i));
      (8, fun b i -> ignore (i64le b i));
    ]
  in
  List.iter
    (fun (width, read) ->
      for len = 0 to 16 do
        let b = Bytes.make len '\255' in
        let indices =
          [
            -1L;
            Int64.min_int;
            Int64.max_int;
            0x4000000000000000L;
            Int64.of_int (max 0 (len - width + 1));
            Int64.of_int len;
          ]
        in
        List.iter
          (fun off ->
            match read b (U.of_int64 off) with
            | () ->
                Alcotest.failf "accepted width=%d length=%d index=%Ld" width len
                  off
            | exception Invalid_argument _ -> ())
          indices
      done)
    readers

(* The stores of the generated code at an [int64_u] position, each against
   [Bytes]' own on a copy: the same bytes written, none beside them. *)
let writers =
  let v = 0x0123456789abcdefL in
  [
    ( 2,
      (fun b o -> L.set_u16be_at b o 0xabcd),
      fun b o -> Bytes.set_uint16_be b o 0xabcd );
    ( 2,
      (fun b o -> L.set_u16le_at b o 0xabcd),
      fun b o -> Bytes.set_uint16_le b o 0xabcd );
    ( 4,
      (fun b o -> L.set_i32be_at b o (I32.of_int32 0x89abcdefl)),
      fun b o -> Bytes.set_int32_be b o 0x89abcdefl );
    ( 4,
      (fun b o -> L.set_i32le_at b o (I32.of_int32 0x89abcdefl)),
      fun b o -> Bytes.set_int32_le b o 0x89abcdefl );
    ( 4,
      (fun b o -> L.set_u32be_at b o (U.of_int64 v)),
      fun b o -> Bytes.set_int32_be b o (Int64.to_int32 v) );
    ( 4,
      (fun b o -> L.set_u32le_at b o (U.of_int64 v)),
      fun b o -> Bytes.set_int32_le b o (Int64.to_int32 v) );
    ( 8,
      (fun b o -> L.set_i64be_at b o (U.of_int64 v)),
      fun b o -> Bytes.set_int64_be b o v );
    ( 8,
      (fun b o -> L.set_i64le_at b o (U.of_int64 v)),
      fun b o -> Bytes.set_int64_le b o v );
  ]

let stores () =
  List.iteri
    (fun k (width, write, reference) ->
      for len = width to 24 do
        for off = 0 to len - width do
          let b = Bytes.init len (fun i -> Char.chr (i * 73 land 255)) in
          let expected = Bytes.copy b in
          write b (U.of_int off);
          reference expected off;
          Alcotest.(check bytes)
            (Fmt.str "writer %d, length %d, offset %d" k len off)
            expected b
        done
      done)
    writers

let bad_stores () =
  List.iteri
    (fun k (width, write, _) ->
      for len = 0 to 16 do
        let b = Bytes.make len '\255' in
        List.iter
          (fun off ->
            match write b (U.of_int64 off) with
            | () ->
                Alcotest.failf "writer %d accepted length=%d index=%Ld" k len
                  off
            | exception Invalid_argument _ -> ())
          [
            -1L;
            Int64.min_int;
            Int64.max_int;
            0x4000000000000000L;
            Int64.of_int (max 0 (len - width + 1));
            Int64.of_int len;
          ]
      done)
    writers

(* The scans of a buffer that may be [local] answer what a loop over its
   bytes answers, on every span of buffers of up to three words: zeros, bytes
   with one zero among them and zeros with one byte that is not. *)
let scans () =
  let check b =
    let len = Bytes.length b in
    for first = 0 to len do
      for n = 0 to len - first do
        let rec zeros i =
          i >= first + n || (Bytes.get_uint8 b i = 0 && zeros (i + 1))
        in
        let rec nul_end i =
          if i >= first + n then -1
          else if Bytes.get_uint8 b i = 0 then i + 1 - first
          else nul_end (i + 1)
        in
        Alcotest.(check bool) "zeros" (zeros first) (L.zeros b first n);
        Alcotest.(check int) "nul_end" (nul_end first) (L.nul_end b first n)
      done
    done
  in
  for len = 0 to 26 do
    check (Bytes.make len '\000');
    List.iter
      (fun fill ->
        check (Bytes.make len fill);
        for at = 0 to len - 1 do
          let b = Bytes.make len fill in
          Bytes.set b at '\000';
          check b;
          let b = Bytes.make len '\000' in
          Bytes.set b at fill;
          check b
        done)
      [ '\x01'; '\x80'; '\xff'; '\x7f' ]
  done

let suite =
  ( "target",
    [
      Alcotest.test_case "word values and misaligned offsets" `Quick words;
      Alcotest.test_case "stores at misaligned offsets" `Quick stores;
      Alcotest.test_case "scans of zeros and to a zero byte" `Quick scans;
    ]
    @
    if Unchecked.checked then
      [
        Alcotest.test_case "full-width checked indices" `Quick bad_indices;
        Alcotest.test_case "full-width checked stores" `Quick bad_stores;
      ]
    else [] )
