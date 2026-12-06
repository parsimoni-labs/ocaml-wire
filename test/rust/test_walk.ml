(* The walk of a plan as Rust: the folds, their arithmetic, enums, optional
   fields in linear code and decision trees. *)

open Wire
open Rust_src

(* The fold of the packet stack hands its fields to [f], typed by their width
   and sign, each prefix read by [first_chunk]. *)
let test_fold () =
  let src =
    rs ~fold:[ "ether_type"; "ipv4.src"; "ipv4.tcp.flags" ] Packet_stack.codec
  in
  let fold = has "fold" src in
  fold
    "fn fold_frame(frame: &[u8]) -> Option<(u16, Option<u32>, Option<u16>, \
     i64)>";
  fold "F: FnMut(A, u16, Option<u32>, Option<u16>) -> A,";
  fold "match frame.first_chunk::<14>() {";
  fold ".first_chunk::<20>() {";
  (* A fold of no field keeps every check: the range of the IPv4 version and
     header length byte, the TCP data offset and the UDP length. *)
  let v = section (rs ~fold:[] Packet_stack.codec) "fn fold_frame" in
  let validation = has "validation only" v in
  validation "fn fold_frame(frame: &[u8]) -> Option<i64> {";
  validation "if ((bw.wrapping_sub(69i64) as u64) > 10u64) { return None }";
  validation " >= 8i64)) { return None }";
  validation " == 2048i64) {";
  validation " == 6i64) {";
  validation " == 17i64) {"

(* An optional byte gated by [present] over a field [x] of type [t]. *)
let gated t present =
  let x = Field.v "x" t in
  Codec.v "Gated"
    (fun x y -> (x, y))
    Codec.
      [
        x $ fst; Field.optional "y" ~present:(present (Field.ref x)) uint8 $ snd;
      ]

(* Arithmetic is plain where the ranges the plan knows, narrowed by the
   checks passed, keep it in the 63-bit int, and wraps with a comparison on
   [u64] where they do not, as the codec computes it on 64 bits. A size is
   compared with what is left of the frame, and tested for a negative value
   only where its ranges allow one: [sized]'s is a square, and has no test of
   its own. *)
let test_arithmetic () =
  let src c = section (folded c) "fn fold_frame" in
  has "u8 squared"
    (src (gated uint8 (fun x -> Expr.(x * x >= int 0))))
    "(f1_x * f1_x)";
  let x =
    Field.v "x" uint32be ~where:(fun x -> Expr.(Field.ref x <= int 1000))
  in
  let refined =
    Codec.v "Refined"
      (fun x m -> (x, m))
      Codec.
        [
          x $ fst;
          Field.optional "m"
            ~present:Expr.(Field.ref x * Field.ref x * Field.ref x > int 0)
            uint8
          $ snd;
        ]
  in
  has "u32 below 1000, cubed" (src refined) "((f1_x * f1_x) * f1_x)";
  has "u32 squared"
    (src (gated uint32be (fun x -> Expr.(x * x >= int 0))))
    "((f1_x.wrapping_mul(f1_x) as u64) >= (0i64 as u64))";
  let overflow = src Schemas.overflow in
  let near_max = Fmt.str "%di64" (max_int - 5) in
  let max = Fmt.str "%di64" max_int in
  has "overflow" overflow
    (Fmt.str "((f1_a.wrapping_add(%s) as u64) != (%s as u64))" near_max max);
  has "overflow" overflow
    (Fmt.str "((f3_lo.wrapping_add(%s) as u64) != (%s as u64))" near_max max);
  let remainder = src Schemas.remainder in
  has "remainder" remainder "((f1_even % 2i64) == 0i64)";
  has "remainder" remainder
    (Fmt.str "let n: i64 = f2_word.wrapping_add(%s);" near_max);
  has "remainder" remainder "} as u64) != (3i64 as u64))";
  has "remainder" remainder "((((f3_lo * 3i64) + f4_hi) % 5i64) != 4i64)";
  has "a quotient by a positive divisor"
    (src (gated uint8 (fun x -> Expr.(x / (x + int 1) = int 0))))
    "((f1_x / (f1_x + 1i64)) == 0i64)";
  has "a remainder by a field"
    (src (gated uint8 (fun x -> Expr.(x >= int 1 && int 7 mod x = int 0))))
    "(7i64.checked_rem(f1_x).unwrap_or(0i64) == 0i64)";
  let sized = src Schemas.sized in
  has "sized" sized "if ((lsr(f1_n, 16i64) * lsr(f1_n, 16i64)) != 1i64) {";
  has "sized" sized "if (n > ((frame.len() as i64) - 4i64)) { return None }";
  Alcotest.(check bool)
    "sized: no test for a negative size" false (contains sized "< 0");
  has "packet" (src Packet_stack.codec)
    "if (n_5 > (n_3 - 8i64)) { return None }"

(* A closed enum's membership is a check like any other. *)
let test_enum () =
  let e = enum "E" [ ("a", 1); ("b", 2) ] uint8 in
  let c = Codec.v "E" Fun.id Codec.[ Field.v "e" e $ Fun.id ] in
  let check = "if (!((f1_e == 1i64) || (f1_e == 2i64))) { None }" in
  has "enum" (section (folded c) "fn fold_frame") check;
  has "enum, no field" (section (rs ~fold:[] c) "fn fold_frame") check

(* The walk after an optional field is written once and an output under
   more than [Plan.slot_depth] of them is bound once, so the module grows
   linearly with the number of optional fields, in a run or nested, whatever
   its fold hands out. As test/ocaml measures the OCaml scanner, in lines
   and in words, a word being a run of letters, digits and underscores,
   which a long line cannot hide. *)
let lines s = List.length (String.split_on_char '\n' s)

let words s =
  let word = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let n = ref 0 and inside = ref false in
  String.iter
    (fun c ->
      if word c && not !inside then incr n;
      inside := word c)
    s;
  !n

(* [n] optional fields nested inside each other whose fold hands out every
   output: a level of the fold's walk costs 18 lines and 74 words, its three
   slots, the split and reads of its two prefixes, its presence, the block
   that leaves its tail, and its three arguments of [valid]. The first four
   levels bind their outputs in tuples instead. *)
let nested_budget n = ((20 * n) + 80, (80 * n) + 450)

let test_linear () =
  List.iter
    (fun (name, codec, outputs) ->
      let size n =
        let c = codec n in
        lines (rs ~fold:(Option.value outputs ~default:(paths c)) c)
      in
      let s8 = size 8 and s16 = size 16 and s32 = size 32 in
      if s32 - s16 > (2 * (s16 - s8)) + 2 then
        Alcotest.failf "%s: 8, 16 and 32 optional fields: %d, %d and %d lines"
          name s8 s16 s32)
    [
      ("in a run", Schemas.gated, None);
      ("in a run, checks only", Schemas.gated, Some []);
      ("nested, checks only", Schemas.nested, Some []);
      ("nested", Schemas.nested, None);
    ];
  List.iter
    (fun n ->
      let src = section (folded (Schemas.nested n)) "fn fold_frame" in
      let max_lines, max_words = nested_budget n in
      if lines src > max_lines || words src > max_words then
        Alcotest.failf
          "%d nested optional fields, every output: %d lines and %d words, \
           over %d and %d"
          n (lines src) (words src) max_lines max_words)
    [ 8; 16; 32; 64 ]

(* A run of optional fields is one decision tree, which tests each atom once
   on a path. A subtree two paths reach is one closure, called from each, and
   each case is written once. *)
let test_decision () =
  let src = section (folded Schemas.shared) "fn fold_frame" in
  let shared = has "shared" src in
  shared " = || {";
  shared "() }";
  let count sub =
    let n = String.length sub in
    let rec go i acc =
      if i + n > String.length src then acc
      else go (i + 1) (if String.sub src i n = sub then acc + 1 else acc)
    in
    go 0 0
  in
  Alcotest.(check int) "the test of c, once" 1 (count "(f3_c == 1i64)");
  Alcotest.(check int) "x read once" 1 (count "let f5_x");
  Alcotest.(check int) "each case once" 3 (count ".first_chunk::<4>()")

let suite =
  ( "walk",
    [
      Alcotest.test_case "folds" `Quick test_fold;
      Alcotest.test_case "arithmetic" `Quick test_arithmetic;
      Alcotest.test_case "enums" `Quick test_enum;
      Alcotest.test_case "optional fields in linear code" `Quick test_linear;
      Alcotest.test_case "decision trees" `Quick test_decision;
    ] )
