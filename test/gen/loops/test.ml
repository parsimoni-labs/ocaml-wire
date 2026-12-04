let () =
  Cases.run ();
  Fmt.pr "%d comparisons@." !Harness.compared
