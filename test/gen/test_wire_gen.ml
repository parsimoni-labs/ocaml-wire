module Target = Wire_gen.Target

let test_targets () =
  Alcotest.(check bool) "OCaml copies" true Target.ocaml.copies;
  Alcotest.(check bool) "OCaml refs" false Target.ocaml.mutable_locals;
  Alcotest.(check bool) "OxCaml unboxed" true (Target.oxcaml.pos = U64);
  Alcotest.(check bool) "Rust slices" true Target.rust.slices;
  Alcotest.(check bool) "Rust joins" false Target.rust.copies;
  Alcotest.(check bool) "Rust positional" false Target.rust.labels

let suite = ("wire_gen", [ Alcotest.test_case "targets" `Quick test_targets ])
