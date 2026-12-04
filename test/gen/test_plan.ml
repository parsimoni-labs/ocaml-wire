module Plan = Wire_gen.Plan

let test_stubs () =
  Alcotest.check_raises "Plan.v" (Invalid_argument "Plan.v: not written")
    (fun () -> ignore (Plan.v Schemas.ipv4))

let test_sum_size () =
  Alcotest.(check int) "zero" 0 (Plan.sum_size (Plan.sum_int 0));
  Alcotest.(check int) "constant" 1 (Plan.sum_size (Plan.sum_int 3));
  Alcotest.(check int)
    "term" 1
    (Plan.sum_size (Plan.sum_atom (Wire.Private.Types.Int 1)))

let suite =
  ( "plan",
    [
      Alcotest.test_case "stubs raise" `Quick test_stubs;
      Alcotest.test_case "sum_size" `Quick test_sum_size;
    ] )
