(* The modules the differential fuzzer generates for its codecs, against the
   codecs, through its driver. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let paths c =
  let rec go prefix (view : Wire_ocaml.Views.t) =
    List.concat_map
      (function
        | Wire_ocaml.Views.Int { name; _ } | Num { name; _ } ->
            [ prefix ^ name ]
        | Record { name; view; _ } -> go (prefix ^ name ^ ".") view
        | Bool _ | Bytes _ | Uint _ | Elements _ | Cases _ -> [])
      view.members
  in
  go "" (Wire_ocaml.Views.v c)

let scanner c =
  Wire_ocaml.(to_ml (v ~target:`OCaml ~folds:[ fold_paths (paths c) ] c))

(* An Ethernet, IPv4 and TCP header of [Packet_stack.codec] in 64 bytes,
   which [edit] changes. *)
let stack_frame edit =
  let b = Bytes.make 64 '\000' in
  Bytes.set_uint16_be b 12 0x0800;
  Bytes.set_uint8 b 14 0x45;
  Bytes.set_uint16_be b 16 50;
  Bytes.set_uint8 b 22 64;
  Bytes.set_uint8 b 23 6;
  Bytes.set_int32_be b 26 0xc0a80001l;
  Bytes.set_int32_be b 30 0xc0a80002l;
  Bytes.set_uint16_be b 34 443;
  Bytes.set_uint16_be b 36 51000;
  Bytes.set_uint8 b 46 0x50;
  edit b;
  b

(* On OCaml the step functions read the Ethernet type from the word that also
   holds the start of the IPv4 header, loaded before the dispatch on the type.
   They give the codec's answers on records each check rejects and on frames
   cut around the bounds that word straddles. *)
let test_shared_words () =
  let src = scanner Packet_stack.codec in
  Alcotest.(check bool)
    "the Ethernet type from the word at 12" true
    (contains src "(Int64.shift_right_logical w12 48)");
  let case =
    List.find
      (fun (Diff_codecs.Scan c) -> c.label = "scan_packet")
      Diff_codecs.scan_cases
  in
  let reference = Diff_ocaml.of_scan_case case
  and backends = (List.assoc "scan_packet" Ocaml_index.scanners) () in
  let records =
    [
      ("TCP", true, ignore);
      ("not IPv4", true, fun b -> Bytes.set_uint16_be b 12 0x86dd);
      ("version", false, fun b -> Bytes.set_uint8 b 14 0x65);
      ("header length", false, fun b -> Bytes.set_uint8 b 14 0x44);
      ("total length", false, fun b -> Bytes.set_uint16_be b 16 16);
      ("total past the frame", false, fun b -> Bytes.set_uint16_be b 16 51);
      ("fragment", true, fun b -> Bytes.set_uint16_be b 20 1);
      ( "UDP length",
        false,
        fun b ->
          Bytes.set_uint8 b 23 17;
          Bytes.set_uint16_be b 38 7 );
      ("data offset", false, fun b -> Bytes.set_uint8 b 46 0x40);
    ]
  in
  let frames =
    List.map
      (fun (what, ok, edit) ->
        let b = stack_frame edit in
        Alcotest.(check bool)
          (what ^ " accepted") ok
          (Result.is_ok (Codec.decode Packet_stack.codec b ~off:0));
        b)
      records
  in
  Diff_ocaml.check_scan ~strides:[ 64 ] ~expand:false reference backends
    (Bytes.concat Bytes.empty frames);
  let ip = stack_frame ignore
  and other = stack_frame (fun b -> Bytes.set_uint16_be b 12 0x86dd) in
  List.iter
    (fun n ->
      let cut b = Bytes.sub b 0 n in
      Diff_ocaml.check_scan ~strides:[ n ] ~expand:false reference backends
        (Bytes.concat Bytes.empty [ cut ip; cut other; cut ip ]))
    [ 13; 14; 19; 20; 21; 33; 34; 35 ]

(* A frame the differential fuzzer found: an IPv4 header of 28 bytes whose
   total length leaves its UDP header 6 bytes, with a length field of 0. *)
let fuzzed_udp =
  "\000\000bv\000\002\000i\000\000\000\000\b\000G=\000\"\000\000\000\000\218\017\000\000r\173\190\239\135ZCZ0\194\222\000\145=\000\000\000\000\131\208\000\000J\000:\000\000\000\000\000\000\000_\000\000\163\000\167\000\246\"\026\001\187\000\166\000\000\238\000\000\133\000\003'\000\000r\000\000\000\000\142\000\127\000\000\000\150\193\000\000^\000\000\007$\000GC\000\000\000\000%\000\000\000\159\000\000\000\173\000\000\000\000\000\000\000\000\143"

(* A UDP header cut short by the IPv4 total length, whose length field lies
   inside the cut and breaks its constraint, gets the error EverParse's
   validator gives, the constraint, from the codec and from every module, at
   header lengths 5 and 7 and on [fuzzed_udp]. *)
let test_cut_udp () =
  let case =
    List.find
      (fun (Diff_codecs.Scan c) -> c.label = "scan_packet")
      Diff_codecs.scan_cases
  in
  let reference = Diff_ocaml.of_scan_case case
  and backends = (List.assoc "scan_packet" Ocaml_index.scanners) () in
  let cut ihl =
    let udp = 14 + (ihl * 4) in
    stack_frame (fun b ->
        Bytes.set_uint8 b 14 (0x40 lor ihl);
        Bytes.set_uint16_be b 16 ((ihl * 4) + 6);
        Bytes.set_uint8 b 23 17;
        Bytes.set_uint16_be b (udp + 4) 0)
  in
  List.iter
    (fun (b, at) ->
      Alcotest.(check string)
        (Fmt.str "codec error at %d" at)
        (Fmt.str "ipv4.udp.length@%d: field constraint violated (value 0)" at)
        (match Codec.decode Packet_stack.codec b ~off:0 with
        | Ok _ -> "ok"
        | Error e -> Fmt.str "%a" Error.pp e);
      Diff_ocaml.check_scan
        ?oracle:(Diff_driver.oracle "scan_packet")
        ~expand:false reference backends b)
    [ (cut 5, 38); (cut 7, 46); (Bytes.of_string fuzzed_udp, 46) ]

(* The structured cases' corpora, and the EverParse C validator when built. *)
let test_scanners () =
  List.iter
    (fun (Diff_codecs.Scan c as case) ->
      Diff_ocaml.scan_corpus
        ?oracle:(Diff_driver.oracle c.label)
        case
        ((List.assoc c.label Ocaml_index.scanners) ()))
    Diff_codecs.scan_cases

(* A 32-bit signalling NaN, which the hardware widens to a quiet one: the
   codec's value, the record module and every fold give the bits on the wire,
   as the EverParse C visitor does. *)
let test_signalling_nan () =
  let bits = 0x7F9C_0019l in
  let on_wire label what = function
    | Some [ (_, v) ] when v = Int32.to_int bits -> ()
    | got ->
        Alcotest.failf "%s: %s gives %a, not %08lx" label what
          Fmt.(Dump.option (Dump.list (Dump.pair string int)))
          got bits
  in
  List.iter
    (fun (label, set) ->
      let b = Bytes.create 4 in
      set b 0 bits;
      let p = List.assoc label Diff_ocaml.codecs in
      Diff_ocaml.check label p ((List.assoc label Ocaml_index.covered) p) b;
      let p = List.assoc label Diff_ocaml.scan_codecs in
      let reference = Diff_ocaml.of_sampled label p in
      let backends = (List.assoc label Ocaml_index.sampled_scanners) p in
      (let (Diff_ocaml.Reference r) = reference in
       on_wire label "Wire.Codec"
         (Result.to_option
            (Result.map (r.project b) (Codec.decode r.codec b ~off:0))));
      List.iter
        (fun (s : Diff_ocaml.scan_ops) ->
          on_wire label s.scan_name (s.scan b 0 4))
        backends;
      Diff_ocaml.check_scan
        ?oracle:(Diff_sampled.oracle label)
        ~expand:false reference backends b)
    [ ("float32", Bytes.set_int32_le); ("float32be", Bytes.set_int32_be) ]

(* The codec and every scanner, alone and in a frame fold, accept the frames
   of [cases] marked accepted and reject the others. *)
let check_packet cases =
  let label = "scan_packet" in
  let codec =
    match
      List.find
        (fun (Diff_codecs.Scan c) -> c.label = label)
        Diff_codecs.scan_cases
    with
    | Diff_codecs.Scan c ->
        fun b -> Result.is_ok (Codec.decode c.codec b ~off:0)
  in
  let backends = (List.assoc label Ocaml_index.scanners) () in
  List.iter
    (fun (name, b, accepted) ->
      let len = Bytes.length b in
      Alcotest.(check bool) (name ^ ": codec") accepted (codec b);
      List.iter
        (fun (s : Diff_ocaml.scan_ops) ->
          Alcotest.(check bool)
            (Fmt.str "%s: %s" name s.scan_name)
            accepted
            (Option.is_some (s.scan b 0 len));
          Option.iter
            (fun batch ->
              let frames =
                Option.value ~default:[] (batch (Bytes.cat b b) 0 (2 * len) len)
              in
              Alcotest.(check (list bool))
                (Fmt.str "%s: %s fold_frames" name s.scan_name)
                [ accepted; accepted ]
                (List.map Option.is_some frames))
            s.scan_batch)
        backends)
    cases

(* A frame that exactly fits a bound is accepted, and one a byte over is
   rejected. *)
let test_packet_bounds () = check_packet Diff_codecs.packet_bounds

(* The IPv4 version and header length byte is accepted exactly in
   [0x45, 0x4f]. *)
let test_packet_versions () = check_packet Diff_codecs.packet_versions

let () =
  Alcotest.run "wire_ocaml_diff"
    [
      ( "diff",
        [
          Alcotest.test_case "a word shared across prefixes" `Quick
            test_shared_words;
          Alcotest.test_case "a cut UDP header" `Quick test_cut_udp;
          Alcotest.test_case "structured scanners" `Quick test_scanners;
          Alcotest.test_case "a signalling NaN" `Quick test_signalling_nan;
          Alcotest.test_case "packet bounds" `Quick test_packet_bounds;
          Alcotest.test_case "packet versions" `Quick test_packet_versions;
        ] );
    ]
