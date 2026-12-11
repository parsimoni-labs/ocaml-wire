let () =
  Alcotest.run "wire.gen"
    [
      Test_decl.suite;
      Test_parts.suite;
      Test_plan.suite;
      Test_ranges.suite;
      Test_records.suite;
      Test_ir.suite;
      Test_wire_gen.suite;
    ]
