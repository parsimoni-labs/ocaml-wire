module Records = Wire_gen.Records

let test_records () =
  let r = Records.make Schemas.checked in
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
    Wire.Codec.make "Inner"
      (fun a b -> (a, b))
      Wire.Codec.
        [
          Wire.Field.make "A" Wire.uint8 $ fst;
          Wire.Field.make "a" Wire.uint8 $ snd;
        ]
  in
  let outer =
    Wire.Codec.make "Outer"
      (fun x y h -> (x, y, h))
      Wire.Codec.
        [
          (Wire.Field.make "x" Wire.uint8 $ fun (x, _, _) -> x);
          (Wire.Field.make "X" Wire.uint8 $ fun (_, y, _) -> y);
          (Wire.Field.make "H" (Wire.codec inner) $ fun (_, _, h) -> h);
        ]
  in
  let r = Records.make outer in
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
