module Ir = Wire_gen.Ir

let test_fresh () =
  let a = Ir.var "x" (Rep Int) and b = Ir.var "x" (Rep Int) in
  Alcotest.(check bool) "distinct" true (a.id <> b.id);
  Alcotest.(check string) "name" "x" a.name

let test_stubs () =
  let m = { Ir.name = "m"; doc = ""; wide = false; items = [] } in
  Alcotest.check_raises "Ir.wf" (Invalid_argument "Ir.wf: not written")
    (fun () -> match Ir.wf m with Ok () | Error _ -> ());
  Alcotest.check_raises "Ir.pp" (Invalid_argument "Ir.pp: not written")
    (fun () -> Ir.pp Format.str_formatter (Bool true))

let suite =
  ( "ir",
    [
      Alcotest.test_case "fresh variables" `Quick test_fresh;
      Alcotest.test_case "stubs raise" `Quick test_stubs;
    ] )
