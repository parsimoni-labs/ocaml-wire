let () =
  Alcotest.run "wire.gen"
    [ Test_decl.suite; Test_plan.suite; Test_ir.suite; Test_wire_gen.suite ]
