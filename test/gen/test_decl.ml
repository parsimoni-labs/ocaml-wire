open Wire

let a = Field.v "a" uint8
let a_f = Codec.(a $ fst)

let ab =
  Codec.v "Pair" (fun a b -> (a, b)) Codec.[ a_f; Field.v "b" uint8 $ snd ]

let pair n1 n2 =
  Codec.v "Pair"
    (fun a b -> (a, b))
    Codec.[ Field.v n1 uint8 $ fst; Field.v n2 uint8 $ snd ]

let input name typ =
  let p = Param.input name typ in
  Codec.v "In" Fun.id
    Codec.
      [
        Field.v "x" uint8 ~where:(fun x -> Expr.(Field.ref x <= Param.expr p))
        $ Fun.id;
      ]

let with_bytes =
  Codec.v "Raw"
    (fun a r -> (a, r))
    Codec.[ a $ fst; Field.v "raw" (byte_array ~size:(int 2)) $ snd ]

(* A module [Wire_gen.v] declares, named [what]. *)
let accepted what f =
  match f () with
  | m -> Alcotest.(check string) what what (Wire_gen.name m)
  | exception Invalid_argument m -> Alcotest.failf "%s: refused: %s" what m

(* A module [Wire_gen.v] refuses, naming the codec [codec] and [why], as
   [Wire_ocaml.v] does. *)
let refused what f ~codec why =
  match f () with
  | (_ : Wire_gen.t) -> Alcotest.failf "%s: declared" what
  | exception Invalid_argument m ->
      Alcotest.(check string)
        what
        (Fmt.str "Wire_gen: cannot specialise %s: %s" codec why)
        m

(* Modules test/ocaml/gen.ml declares, with a fold, a reduction, a casetype
   and maps. [~simd] depends on the target: [Wire_ocaml.v] refuses it but on
   OxCaml, [Wire_gen.v] takes it. *)
let test_accepted () =
  accepted "ipv4" (fun () ->
      Wire_gen.(v ~folds:[ fold Codec.[ Schemas.ipv4_proto ] ] Schemas.ipv4));
  accepted "g_checked" (fun () ->
      Wire_gen.(
        v ~name:"g_checked"
          ~folds:[ fold_paths [ "version"; "ihl"; "length"; "ttl"; "proto" ] ]
          ~reduces:[ reduce ~name:"stats" Schemas.checked_stats ]
          Schemas.checked));
  accepted "s_cases" (fun () ->
      Wire_gen.(
        v ~name:"s_cases"
          ~folds:[ fold_paths [ "kind"; "body.case_1"; "last" ] ]
          Schemas.cases));
  accepted "g_mapped" (fun () ->
      Wire_gen.(
        v ~name:"g_mapped"
          ~maps:
            [
              map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
              map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
              map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
                Schemas.proto_lookup;
              map "Schemas.flag_bit" ~typ:"bool" Schemas.flag_bit;
            ]
          Schemas.mapped));
  accepted "lanes" (fun () ->
      Wire_gen.(
        v ~name:"lanes" ~simd:true
          ~reduces:[ reduce ~name:"stats" Schemas.lanes_stats ]
          Schemas.lanes))

(* What test/ocaml refuses through [Wire_ocaml.v], refused with the same
   reason. *)
let test_refused () =
  let paths c paths () = Wire_gen.(v ~folds:[ fold_paths paths ] c) in
  let named folds () = Wire_gen.v ~folds ab in
  let f = Codec.[ a_f ] in
  refused "two outputs of one name"
    (paths (pair "a_b" "a_B") [ "a_b" ])
    ~codec:"Pair" {|fields "a_b" and "a_B" both define a_b|};
  refused "an unknown field"
    (paths (pair "a" "b") [ "c" ])
    ~codec:"Pair" {|the fold path "c" names no field "c"|};
  refused "through a byte"
    (paths (pair "a" "b") [ "a.b" ])
    ~codec:"Pair"
    {|the fold path "a.b" goes through "a", which holds no record|};
  refused "an empty path"
    (paths (pair "a" "b") [ "" ])
    ~codec:"Pair" {|the fold path "" names no field ""|};
  refused "two paths of one label"
    (paths (pair "a" "b") [ "a"; "a" ])
    ~codec:"Pair" {|the fold paths "a" and "a" define the same label ~a|};
  refused "a field of bytes"
    (paths with_bytes [ "raw" ])
    ~codec:"Raw" {|the fold path "raw" names a field no fold reads|};
  refused "a case with no scalar body"
    (paths Schemas.cases [ "body.case_9" ])
    ~codec:"Cases"
    {|the fold path "body.case_9" names no case "case_9" with a scalar body|};
  refused "a field of another codec"
    (fun () -> Wire_gen.(v ~folds:[ fold f ] (pair "a" "b")))
    ~codec:"Pair" {|View.get: field "a" does not belong to codec "Pair"|};
  refused "two fields of one label"
    (fun () -> Wire_gen.(v ~folds:[ fold Codec.[ a_f; a_f ] ] ab))
    ~codec:"Pair" {|the fold paths "a" and "a" define the same label ~a|};
  refused "two folds of one name"
    Wire_gen.(named [ fold f; fold f ])
    ~codec:"Pair" {|two folds are named "fold"|};
  refused "a fold named as a value of the module"
    Wire_gen.(named [ fold ~name:"check" f ])
    ~codec:"Pair" {|the fold name "check" is a value of the module|};
  refused "a fold named as a keyword"
    Wire_gen.(named [ fold ~name:"method" f ])
    ~codec:"Pair" {|the fold name "method" is not an OCaml value name|};
  refused "a fold named as no value"
    Wire_gen.(named [ fold ~name:"Fold" f ])
    ~codec:"Pair" {|the fold name "Fold" is not an OCaml value name|};
  refused "a fold named as the walk of another"
    Wire_gen.(named [ fold ~name:"count" f; fold ~name:"count_step" f ])
    ~codec:"Pair" {|the folds "count" and "count_step" both define count_step|};
  refused "a fold named as the iter of another"
    Wire_gen.(named [ fold ~name:"count" f; fold ~name:"count_iter" f ])
    ~codec:"Pair" {|the folds "count" and "count_iter" both define count_iter|};
  refused "a fold named as the iter of the fold"
    Wire_gen.(named [ fold f; fold ~name:"iter" f ])
    ~codec:"Pair" {|the folds "fold" and "iter" both define iter|};
  refused "two fields of one OCaml name"
    (fun () -> Wire_gen.v (pair "X" "x"))
    ~codec:"Pair" {|fields "X" and "x" both define x|};
  refused "a parameter of 64 bits"
    (fun () -> Wire_gen.v (input "lim" uint64be))
    ~codec:"In" "the parameter lim, which is not an integer of at most 32 bits";
  refused "a fold of a codec with inputs"
    (paths (input "lim" uint8) [ "x" ])
    ~codec:"In" "a fold of a record with input parameters";
  refused "a reduction of a codec with inputs"
    (fun () ->
      Wire_gen.(v ~reduces:[ reduce Schemas.checked_stats ] Schemas.params))
    ~codec:"Params" "a reduction of a record with input parameters";
  refused "a reduction Wire.Reduce refuses"
    (fun () ->
      Wire_gen.(v ~reduces:[ reduce Schemas.checked_stats ] Schemas.ipv4))
    ~codec:"IPv4"
    {|the reduction reduce: Wire.Reduce: "IHL" is not an integer field of at most 32 bits at the top of the codec|};
  refused "maps on a codec the record's members do not cover"
    (fun () -> Wire_gen.(v ~maps:[] Schemas.variable))
    ~codec:"Variable" "field Rest: its type, UINT8[:byte-size N]";
  refused "a map and a fold"
    (fun () ->
      Wire_gen.(
        v
          ~maps:[ map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int ]
          ~folds:[ fold_paths [ "len" ] ]
          Schemas.mapped))
    ~codec:"Mapped" "a map, which the walks do not take"

let suite =
  ( "decl",
    [
      Alcotest.test_case "accepted" `Quick test_accepted;
      Alcotest.test_case "refused" `Quick test_refused;
    ] )
