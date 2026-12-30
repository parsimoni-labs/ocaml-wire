(* What Wire_rust accepts, refuses and names. The code it writes is compared
   with the codec by the differential fuzzer in fuzz/diff/rust, and compiled
   here without std when BUILD_RUST=1. *)

open Wire
open Rust_src

(* A field's name becomes a Rust identifier, its record field's and its
   accessor's: lower-cased, made an identifier, escaped when a keyword of any
   edition, never the lone [_] pattern. *)
let test_ident () =
  List.iter
    (fun (label, ident) ->
      let src =
        rs (Codec.make "C" Fun.id Codec.[ Field.make label uint8 $ Fun.id ])
      in
      has label src (Fmt.str "    pub %s: u8," ident);
      has label src (Fmt.str "pub fn %s(&self) -> u8 {" ident))
    [
      ("Version", "version");
      ("a-b", "a_b");
      ("1x", "f_1x");
      ("_", "f__");
      ("", "f_");
      ("type", "type_");
      ("Self", "self_");
      ("async", "async_");
      ("gen", "gen_");
      ("union", "union");
    ]

let refused what ?fold ?maps c names =
  match Wire_rust.make ?folds:(Rust_src.folds fold) ?maps c with
  | _ -> Alcotest.failf "%s: generated" what
  | exception Invalid_argument m ->
      List.iter
        (fun n ->
          Alcotest.(check bool)
            (Fmt.str "%s: names %s in %S" what n m)
            true (contains m n))
        names

(* What the OCaml writer refuses is refused with its message; a name that
   is not UTF-8 has no Rust literal. *)
let test_refused () =
  refused "an unknown field" ~fold:[ "nope" ] Packet_stack.codec [ "nope" ];
  refused "a field of bytes" ~fold:[ "dst" ] Packet_stack.codec [ "dst" ];
  refused "a field holding a record" ~fold:[ "ipv4" ] Packet_stack.codec
    [ "ipv4" ];
  refused "a name that is not UTF-8"
    (Codec.make "C" Fun.id Codec.[ Field.make "\xff" uint8 $ Fun.id ])
    [ "UTF-8" ];
  refused "a fold of a codec with inputs" ~fold:[ "kind" ] Schemas.params
    [ "a fold of a record with input parameters" ];
  (* A map's functions are OCaml code, which Rust cannot call: a map is
     refused even where no field of the codec goes through it. *)
  let m = map ~decode:UInt8.to_int ~encode:UInt8.of_int uint8 in
  let mapped = Codec.make "Mapped" Fun.id Codec.[ Field.make "m" m $ Fun.id ] in
  refused "a map"
    ~maps:[ Wire_gen.map "M.m" ~typ:"int" m ]
    mapped
    [ "Wire_rust: cannot specialise Mapped"; "the map M.m"; "OCaml code" ];
  refused "a map no field goes through"
    ~maps:[ Wire_gen.map "M.m" ~typ:"int" m ]
    Packet_stack.codec [ "the map M.m" ];
  refused "a repeat of strings that end at a zero byte"
    (Codec.make "Strings" Fun.id
       Codec.[ Field.repeat "w" ~size:(int 4) zeroterm $ Fun.id ])
    [ "Wire_rust: cannot specialise"; "field w"; "an element of variable size" ]

(* Field names that spell one name twice are labelled apart, the later one
   taking [_2]: two functions of one name do not compile. *)
let test_clash () =
  let pair n1 t1 n2 t2 =
    Codec.make "C"
      (fun a b -> (a, b))
      Codec.[ Field.make n1 t1 $ fst; Field.make n2 t2 $ snd ]
  in
  let src = rs (pair "X" uint8 "x" uint8) in
  has "X and x" src "pub x: u8,\n    pub x_2: u8,";
  has "X and x, accessors" src "pub fn x_2(";
  (* The keyword escape is injective: [type] and [type_] are [type_] and
     [type__]. *)
  has "type and type_"
    (rs (pair "type" uint8 "type_" uint8))
    "pub type_: u8,\n    pub type__: u8,";
  (* A field may be called [buf], [off] or [b], the parameters of the
     module's functions. *)
  let c =
    Codec.make "C"
      (fun a b c -> (a, b, c))
      Codec.
        [
          (Field.make "buf" uint8 $ fun (x, _, _) -> x);
          (Field.make "off" uint8 $ fun (_, x, _) -> x);
          (Field.make "b" uint8 $ fun (_, _, x) -> x);
        ]
  in
  has "buf, off, b" (rs c) "pub buf: u8,\n    pub off: u8,\n    pub b: u8,"

(* The fold hands [f] the fields its paths name, in order, each in its Rust
   type: an [Option] where the field is optional, and one more under a layer,
   whether the layer is optional or not. *)
let test_fold_fields () =
  has "paths"
    (rs
       ~fold:[ "ipv4.tcp.dst_port"; "ether_type"; "ipv4.protocol" ]
       Packet_stack.codec)
    "F: FnMut(A, Option<u16>, u16, Option<u8>) -> A,";
  has "an optional field"
    (rs ~fold:[ "a"; "x" ] Schemas.skipped)
    "F: FnMut(A, Option<u8>, u8) -> A,";
  has "no field" (rs ~fold:[] Schemas.checked) "F: FnMut(A) -> A,"

(* A case tag the native int does not hold, a [uint64] with its top bit set or
   a negative [int64], names its variant and is compared on 64 bits. *)
let test_wide_tags () =
  let src = rs ~fold:[ "signed"; "last" ] Schemas.wide_tags in
  has "a uint64 tag" src "Case9223372036854775809(u8)";
  has "an int64 tag" src "CaseM9223372036854775808(u8)";
  has "its label, as its bits" src "((-9223372036854775807i64) as u64)"

let suite =
  ( "wire_rust",
    [
      Alcotest.test_case "identifiers" `Quick test_ident;
      Alcotest.test_case "unsupported codecs are refused" `Quick test_refused;
      Alcotest.test_case "clashing names are labelled apart" `Quick test_clash;
      Alcotest.test_case "the fields of the fold" `Quick test_fold_fields;
      Alcotest.test_case "case tags the native int does not hold" `Quick
        test_wide_tags;
    ] )
