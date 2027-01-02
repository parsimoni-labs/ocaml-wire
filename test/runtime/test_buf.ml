(* Tests for Buf: naming a buffer changes its type and nothing else. The
   named buffer is the same bytes, its length is read from them, and the
   printer never shows what they hold. *)

open Wire_runtime

let bytes_of (Buf.Any b) = (b :> bytes)
let length_of (Buf.Any b) = (Buf.length b :> int)
let pp_of (Buf.Any b) = Fmt.str "%a" Buf.pp b

(* The name costs nothing: the buffer under it is the very bytes given, so a
   write through either is seen by the other. *)
let test_same_bytes () =
  let raw = Bytes.of_string "abc" in
  let named = Buf.of_bytes raw in
  Alcotest.(check bool) "physically equal" true (bytes_of named == raw);
  Bytes.set raw 0 'z';
  Alcotest.(check string)
    "a write shows through" "zbc"
    (Bytes.to_string (bytes_of named))

(* The length is the buffer's, including the empty buffer and a buffer whose
   contents are all zero bytes. *)
let test_length () =
  List.iter
    (fun raw ->
      Alcotest.(check int)
        (Fmt.str "length of %d bytes" (Bytes.length raw))
        (Bytes.length raw)
        (length_of (Buf.of_bytes raw)))
    [ Bytes.empty; Bytes.make 1 '\000'; Bytes.make 6 '\255'; Bytes.create 4096 ]

(* Two names for one buffer are two values of [any]; each keeps the bytes. *)
let test_two_names () =
  let raw = Bytes.of_string "xy" in
  let a = Buf.of_bytes raw and b = Buf.of_bytes raw in
  Alcotest.(check bool)
    "both name the same bytes" true
    (bytes_of a == bytes_of b)

(* A buffer may hold a secret or a packet an attacker chose, so the printer
   shows its length and never its bytes. *)
let test_pp_hides_contents () =
  Alcotest.(check string) "empty" "<0 bytes>" (pp_of (Buf.of_bytes Bytes.empty));
  let secret = Bytes.of_string "password" in
  let s = pp_of (Buf.of_bytes secret) in
  Alcotest.(check string) "length only" "<8 bytes>" s;
  Alcotest.(check bool)
    "no byte of the contents" false
    (String.exists (fun c -> c = 'p' || c = 'w') s)

let suite =
  ( "buf",
    [
      Alcotest.test_case "same bytes" `Quick test_same_bytes;
      Alcotest.test_case "length" `Quick test_length;
      Alcotest.test_case "two names" `Quick test_two_names;
      Alcotest.test_case "pp hides contents" `Quick test_pp_hides_contents;
    ] )
