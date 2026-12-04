let () =
  Alcotest.run "next reductions" [ Test_reduce.suite; Test_frame_loss.suite ]
