module Plan = Wire_gen.Plan
module T = Wire.Private.Types

let test_sum_size () =
  Alcotest.(check int) "zero" 0 (Plan.sum_size (Plan.sum_int 0));
  Alcotest.(check int) "constant" 1 (Plan.sum_size (Plan.sum_int 3));
  Alcotest.(check int) "term" 1 (Plan.sum_size (Plan.sum_atom (T.Int 1)))

let test_simplify () =
  let x = T.Ref (T.I, "x") in
  let facts = Plan.assume Plan.no_facts (T.Eq (x, T.Int 1)) true in
  Alcotest.(check bool)
    "x = 2 is false" true
    (Plan.simplify facts (T.Eq (x, T.Int 2)) = T.Bool false);
  Alcotest.(check (pair int int))
    "range" (3, 3)
    (Plan.range Plan.Smap.empty (T.Add (T.Int 1, T.Int 2)))

let suite =
  ( "ranges",
    [
      Alcotest.test_case "sum_size" `Quick test_sum_size;
      Alcotest.test_case "simplify" `Quick test_simplify;
    ] )
