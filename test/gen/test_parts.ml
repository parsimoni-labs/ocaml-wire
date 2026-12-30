open Wire
module Parts = Wire_gen.Parts

let a = Field.make "a" uint8

(* Two bytes: a fixed record and a walk. *)
let fixed =
  Codec.make "Fixed"
    (fun a b -> (a, b))
    Codec.[ a $ fst; Field.make "b" uint8 $ snd ]

(* A length and that many bytes: a walk, and no fixed record. *)
let sized =
  let n = Field.make "n" uint8 in
  Codec.make "Sized"
    (fun n s -> (n, s))
    Codec.[ n $ fst; Field.make "s" (byte_array ~size:(Field.ref n)) $ snd ]

let parts ?maps c = Parts.make ~by:"Test_parts" ?maps c
let absent = Alcotest.(list (pair string string))

let test_fixed () =
  let p = parts fixed in
  Alcotest.(check bool) "record" true (Option.is_some p.record);
  Alcotest.(check bool) "walk" true (Option.is_some p.walk);
  Alcotest.check absent "absent" [] p.absent

let test_variable () =
  let p = parts sized in
  Alcotest.(check bool) "record" false (Option.is_some p.record);
  Alcotest.(check bool) "walk" true (Option.is_some p.walk);
  Alcotest.(check (list string)) "absent" [ "record" ] (List.map fst p.absent)

(* A byte under a map, then a length and its bytes. *)
let m = map ~decode:UInt8.to_int ~encode:UInt8.of_int uint8

let mapped_sized =
  let n = Field.make "n" uint8 in
  Codec.make "Mapped_sized"
    (fun m n s -> (m, n, s))
    Codec.
      [
        (Field.make "m" m $ fun (m, _, _) -> m);
        (n $ fun (_, n, _) -> n);
        (Field.make "s" (byte_array ~size:(Field.ref n)) $ fun (_, _, s) -> s);
      ]

let maps = [ ("M.of_int", Wire_gen.Plan.Typ m) ]

(* A field under a map keeps both parts of a fixed record. *)
let test_mapped () =
  let mapped =
    Codec.make "Mapped"
      (fun m b -> (m, b))
      Codec.[ Field.make "m" m $ fst; a $ snd ]
  in
  let p = parts ~maps mapped in
  Alcotest.(check bool) "record" true (Option.is_some p.record);
  Alcotest.(check bool) "walk" true (Option.is_some p.walk);
  Alcotest.check absent "absent" [] p.absent

(* A record of variable size with a field under a map has the walk, which
   reads that field through the map in its views. *)
let test_mapped_variable () =
  let p = parts ~maps mapped_sized in
  Alcotest.(check bool) "record" false (Option.is_some p.record);
  match p.walk with
  | None -> Alcotest.fail "no walk"
  | Some w ->
      let mapped =
        List.filter_map
          (fun (f : Wire_gen.Plan.field) -> f.map)
          (Wire_gen.Plan.fields_of w.views.root.plan.nodes)
      in
      Alcotest.(check (list string)) "views" [ "M.of_int" ] mapped

(* A map the codec reads as a 64-bit integer is refused by the walk too. *)
let test_refused () =
  let wide = map ~decode:Fun.id ~encode:Fun.id uint64be in
  let c =
    Codec.make "Wide"
      (fun w s -> (w, s))
      Codec.[ Field.make "w" wide $ fst; Field.make "s" all_bytes $ snd ]
  in
  match parts ~maps:[ ("M.wide", Wire_gen.Plan.Typ wide) ] c with
  | (_ : Parts.t) -> Alcotest.fail "declared"
  | exception Invalid_argument m ->
      Alcotest.(check string)
        "reason"
        "Test_parts: cannot specialise Wide: field w: a map of a 64-bit \
         integer, a float or a uint, whose functions take no int"
        m

let test_names () =
  Alcotest.(check string) "step" "fold_step" (Parts.step_of "fold");
  Alcotest.(check string) "step of a name" "stats_step" (Parts.step_of "stats");
  Alcotest.(check string) "iter" "iter" (Parts.iter_of "fold");
  Alcotest.(check string) "iter of a name" "stats_iter" (Parts.iter_of "stats")

let suite =
  ( "parts",
    [
      Alcotest.test_case "fixed record" `Quick test_fixed;
      Alcotest.test_case "variable size" `Quick test_variable;
      Alcotest.test_case "a map" `Quick test_mapped;
      Alcotest.test_case "a map, variable size" `Quick test_mapped_variable;
      Alcotest.test_case "no part" `Quick test_refused;
      Alcotest.test_case "names" `Quick test_names;
    ] )
