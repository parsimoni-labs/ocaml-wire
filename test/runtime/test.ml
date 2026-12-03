let () =
  Alcotest.run "wire.runtime"
    [
      Test_errors.suite;
      Test_arith.suite;
      Test_buf.suite;
      Test_unchecked.suite;
      Test_float32.suite;
    ]
