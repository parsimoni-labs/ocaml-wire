module Records = Wire_gen.Records

let test_records () =
  let r = Records.v Schemas.checked in
  Alcotest.(check (list string))
    "members"
    [ "version"; "ihl"; "length"; "ttl"; "proto" ]
    (List.map Records.member_name r.root.members);
  Alcotest.(check int) "no sub-record" 0 (List.length r.records);
  Alcotest.(check (option int)) "size" (Some 5) r.size;
  Alcotest.(check bool) "no stop" false (Records.carries_stop r r.root)

let suite = ("records", [ Alcotest.test_case "members" `Quick test_records ])
