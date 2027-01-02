module Plan = Wire_gen.Plan
module T = Wire.Private.Types

let test_pp () =
  let plan = Plan.make Schemas.checked in
  Alcotest.(check string)
    "nodes"
    "prefix 5\n\
    \  f1_version Version at 0\n\
    \    constraint (f1_version == 4)\n\
    \  f2_ihl IHL at 0\n\
    \  f3_length Length at 1\n\
    \    constraint (f3_length >= (f2_ihl << 2))\n\
    \  f4_ttl TTL at 3\n\
    \    constraint (f4_ttl > 0)\n\
    \  f5_proto Proto at 4\n\
    \    enum 1,6,17 (((f5_proto == 1) || (f5_proto == 6)) || (f5_proto == 17))"
    (Fmt.str "%a" Plan.pp plan)

let test_outputs () =
  let plan = Plan.make Schemas.checked in
  Alcotest.(check (list string))
    "outputs"
    [ "version"; "ihl"; "length"; "ttl"; "proto" ]
    (List.map (fun (o : Plan.output) -> o.name) plan.outputs);
  Alcotest.(check (list string))
    "selected" [ "ttl" ]
    (List.map
       (fun (o : Plan.output) -> o.name)
       (Plan.select plan (Some [ "ttl" ])));
  Alcotest.check_raises "unknown" (Invalid_argument "unknown output \"Nope\"")
    (fun () -> ignore (Plan.select plan (Some [ "Nope" ])))

let test_decide () =
  let x = T.Ref (T.I, "x") in
  let cases = [ (0, T.Eq (x, T.Int 1)); (1, T.Eq (x, T.Int 2)) ] in
  let tree = Plan.decide Plan.no_facts cases in
  let shared, case_shared = Plan.shared tree in
  Alcotest.(check bool) "root not shared" false (shared tree);
  Alcotest.(check bool) "case 0 once" false (case_shared 0);
  match tree.node with
  | Branch (_, { node = Leaf (Some 0); _ }, _) -> ()
  | _ -> Alcotest.fail "the first test runs case 0"

let suite =
  ( "plan",
    [
      Alcotest.test_case "pp" `Quick test_pp;
      Alcotest.test_case "outputs" `Quick test_outputs;
      Alcotest.test_case "decide" `Quick test_decide;
    ] )
