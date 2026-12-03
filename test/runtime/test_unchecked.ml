(* Tests for the scans of Unchecked: each reads its bytes 8 a load where 8 are
   left, and answers what a loop over the bytes one at a time answers. *)

open Wire_runtime

(* Whether each of the [n] bytes of [b] at [first] is zero. *)
let zeros b first n =
  let rec go i = i >= first + n || (Bytes.get_uint8 b i = 0 && go (i + 1)) in
  go first

(* How many of the [n] bytes of [b] at [first] the first zero byte ends, or
   [-1]. *)
let nul_end b first n =
  let rec go i =
    if i >= first + n then -1
    else if Bytes.get_uint8 b i = 0 then i + 1 - first
    else go (i + 1)
  in
  go first

(* Every span of [b], at every alignment. *)
let spans b f =
  let len = Bytes.length b in
  for first = 0 to len do
    for n = 0 to len - first do
      f first n
    done
  done

let check b =
  spans b (fun first n ->
      Alcotest.(check bool)
        (Fmt.str "zeros %S %d %d" (Bytes.to_string b) first n)
        (zeros b first n)
        (Unchecked.zeros b first n);
      Alcotest.(check int)
        (Fmt.str "nul_end %S %d %d" (Bytes.to_string b) first n)
        (nul_end b first n)
        (Unchecked.nul_end b first n))

(* Buffers of up to three words: all zeros, with no zero, and with one byte
   apart from the others at each place, a zero among bytes that are not, or a
   byte that is not zero, each value a word's test could take for another,
   among zeros. *)
let test_one_apart () =
  for len = 0 to 26 do
    check (Bytes.make len '\000');
    List.iter
      (fun fill ->
        check (Bytes.make len fill);
        for at = 0 to len - 1 do
          let b = Bytes.make len fill in
          Bytes.set b at '\000';
          check b
        done)
      [ '\x01'; '\x80'; '\xff'; '\x7f'; 'a' ];
    List.iter
      (fun byte ->
        for at = 0 to len - 1 do
          let b = Bytes.make len '\000' in
          Bytes.set b at byte;
          check b
        done)
      [ '\x01'; '\x80'; '\xff' ]
  done

let test_random () =
  let rand = Random.State.make [| 0x7a11 |] in
  for _ = 1 to 400 do
    let len = Random.State.int rand 30 in
    (* Mostly zeros, mostly ones and 0x80, which borrow in the word's test,
       or any byte. *)
    let byte =
      match Random.State.int rand 3 with
      | 0 -> fun () -> if Random.State.int rand 5 = 0 then 1 else 0
      | 1 ->
          fun () ->
            [| 0; 1; 0x80; 0x81; 0xff; 0x100 - 1; 2 |].(Random.State.int rand 7)
      | _ -> fun () -> Random.State.int rand 256
    in
    check (Bytes.init len (fun _ -> Char.chr (byte ())))
  done

(* A span of no byte, or of fewer, holds no zero byte and only zeros. *)
let test_empty () =
  let b = Bytes.of_string "\001\000\001" in
  Alcotest.(check bool) "zeros of none" true (Unchecked.zeros b 0 0);
  Alcotest.(check bool) "zeros of fewer" true (Unchecked.zeros b 0 (-1));
  Alcotest.(check int) "nul_end of none" (-1) (Unchecked.nul_end b 1 0);
  Alcotest.(check int) "nul_end of fewer" (-1) (Unchecked.nul_end b 1 (-3))

let suite =
  ( "unchecked",
    [
      Alcotest.test_case "one byte apart" `Quick test_one_apart;
      Alcotest.test_case "random bytes" `Quick test_random;
      Alcotest.test_case "empty spans" `Quick test_empty;
    ] )
