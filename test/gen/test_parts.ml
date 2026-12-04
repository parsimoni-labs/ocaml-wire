open Wire
module Parts = Wire_gen.Parts

let a = Field.v "a" uint8

(* Two bytes: a fixed record and a walk. *)
let fixed =
  Codec.v "Fixed" (fun a b -> (a, b)) Codec.[ a $ fst; Field.v "b" uint8 $ snd ]

(* A length and that many bytes: a walk, and no fixed record. *)
let sized =
  let n = Field.v "n" uint8 in
  Codec.v "Sized"
    (fun n s -> (n, s))
    Codec.[ n $ fst; Field.v "s" (byte_array ~size:(Field.ref n)) $ snd ]

let parts ?maps c = Parts.v ~by:"Test_parts" ?maps c
let absent = Alcotest.(list (pair string string))

let test_fixed () =
  let p = parts fixed in
  Alcotest.(check bool) "record" true (Option.is_some p.record);
  Alcotest.(check bool) "walk" true (Option.is_some p.walk);
  Alcotest.check absent "absent" [] p.absent

let test_variable () =
  let p = parts sized in
  Alcotest.(check bool) "record" false (Option.is_some p.record);
  Alcotest.(check bool) "walk" true (Option.is_some p.walk);
  Alcotest.(check (list string)) "absent" [ "record" ] (List.map fst p.absent)

(* A map takes the walk away and keeps the fixed record, which it needs. *)
let test_mapped () =
  let p = parts ~maps:[ ("M.of_int", Wire_gen.Plan.Typ uint8) ] fixed in
  Alcotest.(check bool) "record" true (Option.is_some p.record);
  Alcotest.check absent "absent"
    [ ("walk", "a map, which the walks do not take") ]
    p.absent

(* A codec with neither part is refused, naming the walk's reason. *)
let test_refused () =
  match parts ~maps:[ ("M.of_int", Wire_gen.Plan.Typ uint8) ] sized with
  | (_ : Parts.t) -> Alcotest.fail "declared"
  | exception Invalid_argument m ->
      Alcotest.(check bool)
        m true
        (String.starts_with ~prefix:"Test_parts: cannot specialise Sized: " m)

let test_names () =
  Alcotest.(check string) "step" "fold_step" (Parts.step_of "fold");
  Alcotest.(check string) "step of a name" "stats_step" (Parts.step_of "stats");
  Alcotest.(check string) "iter" "iter" (Parts.iter_of "fold");
  Alcotest.(check string) "iter of a name" "stats_iter" (Parts.iter_of "stats")

let suite =
  ( "parts",
    [
      Alcotest.test_case "fixed record" `Quick test_fixed;
      Alcotest.test_case "variable size" `Quick test_variable;
      Alcotest.test_case "a map" `Quick test_mapped;
      Alcotest.test_case "no part" `Quick test_refused;
      Alcotest.test_case "names" `Quick test_names;
    ] )
