module Names = Wire.Private.Names

let clash = Alcotest.(option (triple string string string))

let test_clash () =
  Alcotest.check clash "distinct" None (Names.clash [ ("a", "a"); ("b", "b") ]);
  Alcotest.check clash "one source, several identifiers" None
    (Names.clash [ ("a", "get_a"); ("a", "read_a"); ("a", "get_a") ]);
  Alcotest.check clash "the first shared identifier"
    (Some ("x", "X", "x"))
    (Names.clash [ ("x", "x"); ("y", "y"); ("X", "x"); ("Y", "y") ])

let test_escape () =
  Alcotest.(check string) "keyword" "int_" (Names.escape Names.c_keywords "int");
  Alcotest.(check string) "name" "end" (Names.escape Names.c_keywords "end");
  Alcotest.(check string)
    "a keyword's escape" "int__"
    (Names.escape Names.c_keywords "int_");
  Alcotest.(check string)
    "a longer name" "integer"
    (Names.escape Names.c_keywords "integer");
  Alcotest.(check string)
    "a keyword ending in _" "int__"
    (Names.escape [ "int_" ] "int_");
  Alcotest.(check string)
    "another suffix" "typeof_3d3d"
    (Names.escape ~suffix:"3d" [ "typeof" ] "typeof_3d");
  let names = [ "end"; "end_"; "end__"; "ending"; "_end"; "end_x" ] in
  let escaped = List.map (Names.escape [ "end" ]) names in
  Alcotest.(check (list string))
    "injective"
    [ "end_"; "end__"; "end___"; "ending"; "_end"; "end_x" ]
    escaped

let test_is_identifier () =
  let check name want =
    Alcotest.(check bool) (Fmt.str "%S" name) want (Names.is_identifier name)
  in
  List.iter (fun n -> check n true) [ "a"; "_a"; "A_b9"; "_" ];
  List.iter
    (fun n -> check n false)
    [ ""; "9a"; "a-b"; "a b"; "a.b"; "\xc3\xa9" ]

let test_ocaml_label () =
  let check name want =
    Alcotest.(check string) name want (Names.ocaml_label name)
  in
  check "Length" "length";
  check "done" "done_";
  check "effect" "effect_";
  check "local_" "local__";
  check "done_" "done__";
  check "a-b" "a_b";
  check "9lives" "f_9lives";
  Alcotest.(check string)
    "stock compiler only" "local_"
    (Names.ocaml_label ~oxcaml:false "local_")

let test_labels () =
  let check what names want =
    Alcotest.(check (list (option string)))
      what want
      (Names.labels (List.map Option.some names))
  in
  check "apart" [ "a"; "b" ] [ Some "a"; Some "b" ];
  check "one case fold" [ "X"; "x" ] [ Some "x"; Some "x_2" ];
  check "the later one renamed" [ "x"; "X" ] [ Some "x"; Some "x_2" ];
  check "past a name the record has" [ "X"; "x"; "x_2" ]
    [ Some "x"; Some "x_3"; Some "x_2" ];
  check "three alike" [ "a_b"; "a_B"; "A_b" ]
    [ Some "a_b"; Some "a_b_2"; Some "a_b_3" ];
  check "keywords" [ "Done"; "done" ] [ Some "done_"; Some "done__2" ];
  Alcotest.(check (list (option string)))
    "anonymous"
    [ None; Some "x"; None; Some "x_2" ]
    (Names.labels [ None; Some "x"; None; Some "X" ])

let test_apart () =
  let check what names want =
    Alcotest.(check (list (option string)))
      what want
      (Names.apart String.uppercase_ascii (List.map Option.some names))
  in
  check "apart" [ "a"; "b" ] [ Some "A"; Some "B" ];
  check "one case fold" [ "X"; "x" ] [ Some "X"; Some "X_2" ];
  check "past a name the record has" [ "X"; "x"; "x_2" ]
    [ Some "X"; Some "X_3"; Some "X_2" ];
  check "an escape kept apart" [ "done"; "done_" ] [ Some "DONE"; Some "DONE_" ]

let suite =
  ( "names",
    [
      Alcotest.test_case "clash" `Quick test_clash;
      Alcotest.test_case "escape" `Quick test_escape;
      Alcotest.test_case "is_identifier" `Quick test_is_identifier;
      Alcotest.test_case "ocaml_label" `Quick test_ocaml_label;
      Alcotest.test_case "labels" `Quick test_labels;
      Alcotest.test_case "apart" `Quick test_apart;
    ] )
