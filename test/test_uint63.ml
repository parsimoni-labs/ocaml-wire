(* Widths are [Int64] literals compared through [Optint.Int63.to_int64], as a
   7-byte int literal truncates on a narrow-int target (js_of_ocaml,
   wasm_of_ocaml), where these tests also run. *)

open Wire

let of_int64 = Optint.Int63.of_int64
let sizes = [ 1; 2; 3; 4; 5; 6; 7 ]

let refuses name ~size v =
  match UInt63.check_encode ~size v with
  | () -> Alcotest.failf "%s: expected Invalid_argument" name
  | exception Invalid_argument msg ->
      Alcotest.(check bool)
        (name ^ ": message names the field width")
        true
        (String.ends_with
           ~suffix:(Fmt.str "does not fit an unsigned %d-byte field" size)
           msg)

let test_v_identity () =
  Alcotest.(check int) "identity" 42 (UInt63.to_int (UInt63.of_int 42))

(* The widest value of each width passes the encode guard, and the next one is
   refused rather than truncated. *)
let test_check_encode_widths () =
  List.iter
    (fun size ->
      let widest = Int64.sub (Int64.shift_left 1L (8 * size)) 1L in
      UInt63.check_encode ~size (of_int64 widest);
      refuses
        (Fmt.str "uint(%d) <- 0x%Lx" size (Int64.add widest 1L))
        ~size
        (of_int64 (Int64.add widest 1L)))
    sizes

(* A negative value is refused rather than written as its low bytes. *)
let test_check_encode_rejects_negative () =
  List.iter
    (fun size -> refuses (Fmt.str "uint(%d) <- -1" size) ~size (of_int64 (-1L)))
    sizes

let test_v_rejects_negative () =
  (match UInt63.of_int (-1) with
  | _ -> Alcotest.fail "UInt63.of_int (-1): expected Invalid_argument"
  | exception Invalid_argument _ -> ());
  Alcotest.(check bool)
    "v_opt (-1)" true
    (Option.is_none (UInt63.of_int_opt (-1)));
  Alcotest.(check (option int))
    "v_opt 42" (Some 42)
    (Option.map UInt63.to_int (UInt63.of_int_opt 42))

(* The carrier spans 0 to 2^62 - 1, in the order of the integers. *)
let test_bounds () =
  Alcotest.(check bool) "min_int is zero" true UInt63.(equal min_int zero);
  Alcotest.(check bool)
    "zero below max_int" true
    UInt63.(compare zero max_int < 0);
  Alcotest.(check int64)
    "max_int" 0x3FFF_FFFF_FFFF_FFFFL
    (Optint.Int63.to_int64 UInt63.max_int)

let suite =
  ( "uint63",
    [
      Alcotest.test_case "v identity" `Quick test_v_identity;
      Alcotest.test_case "v rejects negative" `Quick test_v_rejects_negative;
      Alcotest.test_case "bounds" `Quick test_bounds;
      Alcotest.test_case "check_encode widths" `Quick test_check_encode_widths;
      Alcotest.test_case "check_encode rejects negative" `Quick
        test_check_encode_rejects_negative;
    ] )
