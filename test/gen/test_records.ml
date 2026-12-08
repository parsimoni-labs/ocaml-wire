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

(* Fields whose names lower-case alike, in a record and in the record it
   holds: each keeps its order, the later one takes [_2]. *)
let test_alike () =
  let inner =
    Wire.Codec.v "Inner"
      (fun a b -> (a, b))
      Wire.Codec.
        [ Wire.Field.v "A" Wire.uint8 $ fst; Wire.Field.v "a" Wire.uint8 $ snd ]
  in
  let outer =
    Wire.Codec.v "Outer"
      (fun x y h -> (x, y, h))
      Wire.Codec.
        [
          (Wire.Field.v "x" Wire.uint8 $ fun (x, _, _) -> x);
          (Wire.Field.v "X" Wire.uint8 $ fun (_, y, _) -> y);
          (Wire.Field.v "H" (Wire.codec inner) $ fun (_, _, h) -> h);
        ]
  in
  let r = Records.v outer in
  Alcotest.(check (list string))
    "members" [ "x"; "x_2"; "h" ]
    (List.map Records.member_name r.root.members);
  match r.records with
  | [ sub ] ->
      Alcotest.(check (list string))
        "the held record's" [ "a"; "a_2" ]
        (List.map Records.member_name sub.members)
  | rs -> Alcotest.failf "%d held records" (List.length rs)

let suite =
  ( "records",
    [
      Alcotest.test_case "members" `Quick test_records;
      Alcotest.test_case "names alike" `Quick test_alike;
    ] )
