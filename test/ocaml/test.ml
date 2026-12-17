let () =
  Alcotest.run "wire_ocaml"
    [
      Test_wire_ocaml.suite;
      Test_numbers.suite;
      Test_oxcaml.suite;
      Test_view_module.suite;
      Test_writer.suite;
      Test_value_module.suite;
      Test_scan.suite;
      Test_reduce.suite;
      Test_frame_loss.suite;
      Test_maps.suite;
      Test_access.suite;
      Test_casetypes.suite;
      Test_framed.suite;
    ]
