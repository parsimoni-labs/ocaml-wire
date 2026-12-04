let test_stubs () =
  Alcotest.check_raises "Wire_fstar.main"
    (Invalid_argument "Wire_fstar.main: not written") (fun () ->
      Wire_fstar.main [])

let suite =
  ("wire_fstar", [ Alcotest.test_case "stubs raise" `Quick test_stubs ])
