(** The codecs the differential fuzzer compares against the EverParse-generated
    C validator: a deterministic, well-distributed Boltzmann {!Fuzz_gen.sample}
    of the shape space (not a handpicked list, and not {!Fuzz_gen.registry},
    which the OCaml-only suites drive off), filtered to the ones with a
    standalone fixed-size validator. The sampled vocabulary spans scalars of
    every width and endianness, bitfields, enums and lookups, and the fixed-size
    refined shapes -- byte spans with and without a per-byte predicate, range
    bounds, cross-field constraints, variable-width integers.

    A codec is includable iff it has a positive fixed wire size (variable-size
    codecs need the structured oracle interface; zero-size unit codecs hit a
    setter arity mismatch), binds no [Param.env], and is not a [casetype].
    Codecs that share a synthesised type (an [enum], a [_RefByte_*] or [Se_*]
    element struct) are all included: each validator is compiled as its own
    translation unit and linked, so the shared types stay translation-unit-local
    and cannot collide. See the [libdiffcodecs] archive rule in
    [fuzz/diff/dune]. *)

(* Sample size: each includable codec costs one EverParse run at generation
   time, so this is the knob trading differential breadth against CI time. *)
let sample_count = 64
let sample_seed = 1

let starts_with s p =
  let s = String.trim s in
  String.length s >= String.length p && String.sub s 0 (String.length p) = p

let lines_of (Fuzz_gen.Pack g) =
  String.split_on_char '\n'
    (Wire.Private.Everparse.Raw.to_3d
       (Wire.Private.Everparse.module_
          (Wire.Everparse.project ~mode:`Ffi (Fuzz_gen.codec g))))

type exclusion =
  | Name_clash
  | Variable_size
  | Zero_size
  | Parameterised
  | Casetype

let string_of_exclusion = function
  | Name_clash -> "two names spell one generated identifier"
  | Variable_size -> "variable size, outside the fixed-record FFI interface"
  | Zero_size -> "zero size, setter arity mismatch"
  | Parameterised -> "parameterised, binds Param.env"
  | Casetype -> "casetype, projects an embedded sub-validator"

(* The scope filter: [None] is includable, [Some r] is out of the differential's
   scope for reason [r]. The FFI pipeline refuses two field names that spell
   one identifier, checked first since projecting such a codec to 3D raises. A
   casetype or variable/zero-size codec has no standalone fixed-size validator;
   a parameterised one needs an env the harness does not set up. *)
let names_clash (Fuzz_gen.Pack g) =
  match
    Wire_stubs.Private.check_names
      (Wire.Private.Everparse.Raw.struct_of_codec (Fuzz_gen.codec g))
  with
  | () -> false
  | exception Invalid_argument _ -> true

let scope_exclusion (Fuzz_gen.Pack g as p) =
  if names_clash p then Some Name_clash
  else
    let s = Wire.Everparse.project ~mode:`Ffi (Fuzz_gen.codec g) in
    match Wire.Private.Everparse.wire_size s with
    | None -> Some Variable_size
    | Some 0 -> Some Zero_size
    | Some _ when Fuzz_gen.binds_env p -> Some Parameterised
    | Some _ when List.exists (fun l -> starts_with l "casetype ") (lines_of p)
      ->
        Some Casetype
    | Some _ -> None

let candidates = Fuzz_gen.sample ~seed:sample_seed ~count:sample_count
let in_scope p = Option.is_none (scope_exclusion p)

(* Every candidate with a standalone fixed-size validator is included; the rest
   carry an explicit out-of-scope reason. A shared synthesised type does not
   force a drop: each validator is its own translation unit (see the module
   doc). *)
let included, excluded =
  let inc, exc =
    List.fold_left
      (fun (inc, exc) (label, p) ->
        match scope_exclusion p with
        | Some r -> (inc, (label, p, r) :: exc)
        | None -> ((label, p) :: inc, exc))
      ([], []) candidates
  in
  (List.rev inc, List.rev exc)

type compared_field = { name : string; width : int }

(* Which fields the differential can compare by value. Two conditions, and both
   are about what the two sides can actually hand back rather than about what is
   interesting:

   - The field must occupy whole bytes of its own on the wire
     ([Private.Everparse.Raw.int_slots]). A bitfield shares its base word with its
     neighbours, so it has no slot; a float is not an integer; a byte span, an
     array and a nested record are not scalars. None of those are compared.
   - The default visitor must report the field's value. A byte span, a nested
     region and a variable-width integer all route to [<Name>SetBytes], which
     hands back the field's byte offset instead, so there is no value on the C
     side to compare. That drops [uint], the one whole-byte integer the
     visitor does not carry.

   What is left is the fixed-width scalars -- [uint8] .. [uint64], [int8] ..
   [int64], and the enums, lookups, maps and refinements layered over them. *)
let compared_fields (Fuzz_gen.Pack g) =
  let s = Wire.Private.Everparse.Raw.struct_of_codec (Fuzz_gen.codec g) in
  let schema = Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi s in
  let reported_as_offset (p : Wire.Private.Everparse.visitor_field) =
    if String.ends_with ~suffix:"SetBytes" p.setter then Some p.name else None
  in
  let offsets =
    List.filter_map reported_as_offset
      (Wire.Private.Everparse.visitor_fields schema)
  in
  List.filter_map
    (fun (name, (slot : Wire.Private.Everparse.Raw.int_slot)) ->
      if List.mem name offsets then None else Some { name; width = slot.width })
    (Wire.Private.Everparse.Raw.int_slots s)

let summary =
  let tally =
    List.fold_left
      (fun acc (_, _, r) ->
        let k =
          match r with
          | Name_clash -> "name clash"
          | Variable_size -> "variable-size"
          | Zero_size -> "zero-size"
          | Parameterised -> "parameterised"
          | Casetype -> "casetype"
        in
        let n = try List.assoc k acc with Not_found -> 0 in
        (k, n + 1) :: List.remove_assoc k acc)
      [] excluded
  in
  let by_reason =
    String.concat ", " (List.rev_map (fun (k, n) -> Fmt.str "%d %s" n k) tally)
  in
  Fmt.str "%d candidates: %d included, %d excluded%s" (List.length candidates)
    (List.length included) (List.length excluded)
    (if by_reason = "" then "" else Fmt.str " (%s)" by_reason)

(* Structured decoders share the differential driver's input and replay
   contract, but need a bounded frame and a value projection rather than the
   fixed-record encoder/getter interface. *)
type scan_case =
  | Scan : {
      label : string;
      codec : 'a Wire.Codec.t;
      project : 'a -> (string * int) list;
      inputs : bytes -> bytes list;
      corpus : unit -> bytes list;
    }
      -> scan_case

type c_oracle = {
  fields : (string * int) list;
  scan : bytes -> int -> int -> int * (string * int) list;
  standalone : bytes -> int -> int -> int * (string * int) list;
}

let c_oracle members params scan standalone =
  let read fields stub buf off len =
    let out = Array.make (List.length fields) 0 in
    let end_ = stub buf off len out in
    (end_, List.mapi (fun i (name, _) -> (name, out.(i))) fields)
  in
  let fields = members @ params in
  { fields; scan = read fields scan; standalone = read params standalone }

let packet ~tcp ~ihl ~words ~fragment =
  let b = Bytes.make 128 '\000' in
  Bytes.set_uint16_be b 12 0x0800;
  Bytes.set_uint8 b 14 (0x40 lor ihl);
  Bytes.set_uint16_be b 16 70;
  Bytes.set_uint16_be b 20 fragment;
  Bytes.set_uint8 b 22 64;
  Bytes.set_uint8 b 23 (if tcp then 6 else 17);
  Bytes.set_int32_be b 26 0xdeadbeefl;
  Bytes.set_int32_be b 30 0x87654321l;
  let transport = 14 + (ihl * 4) in
  Bytes.set_uint16_be b transport 12345;
  Bytes.set_uint16_be b (transport + 2) 443;
  if tcp then Bytes.set_uint8 b (transport + 12) (words lsl 4)
  else Bytes.set_uint16_be b (transport + 4) words;
  b

let packet_values (p : Packet_stack.t) =
  let open Wire in
  let present name x = (name, if Option.is_some x then 1 else 0) in
  [ ("ether_type", UInt16.to_int p.ether_type); present "ipv4_present" p.ipv4 ]
  @
  match p.ipv4 with
  | None -> []
  | Some ip -> (
      [
        ("ipv4_version", ip.version);
        ("ipv4_ihl", ip.ihl);
        ("ipv4_dscp", ip.dscp);
        ("ipv4_ecn", ip.ecn);
        ("ipv4_total_length", UInt16.to_int ip.total_length);
        ("ipv4_identification", UInt16.to_int ip.identification);
        ("ipv4_flags", ip.flags);
        ("ipv4_fragment_offset", ip.fragment_offset);
        ("ipv4_ttl", UInt8.to_int ip.ttl);
        ("ipv4_protocol", UInt8.to_int ip.protocol);
        ("ipv4_checksum", UInt16.to_int ip.checksum);
        ("ipv4_src", UInt32.to_int ip.src);
        ("ipv4_dst", UInt32.to_int ip.dst);
        present "ipv4_tcp_present" ip.tcp;
        present "ipv4_udp_present" ip.udp;
        present "ipv4_opaque_present" ip.opaque;
      ]
      @ (match ip.tcp with
        | None -> []
        | Some t ->
            [
              ("ipv4_tcp_src_port", UInt16.to_int t.src_port);
              ("ipv4_tcp_dst_port", UInt16.to_int t.dst_port);
              ("ipv4_tcp_seq", UInt32.to_int t.seq);
              ("ipv4_tcp_ack", UInt32.to_int t.ack);
              ("ipv4_tcp_data_offset", t.data_offset);
              ("ipv4_tcp_reserved", t.reserved);
              ("ipv4_tcp_flags", t.flags);
              ("ipv4_tcp_window", UInt16.to_int t.window);
              ("ipv4_tcp_checksum", UInt16.to_int t.checksum);
              ("ipv4_tcp_urgent", UInt16.to_int t.urgent);
            ])
      @
      match ip.udp with
      | None -> []
      | Some u ->
          [
            ("ipv4_udp_src_port", UInt16.to_int u.src_port);
            ("ipv4_udp_dst_port", UInt16.to_int u.dst_port);
            ("ipv4_udp_length", UInt16.to_int u.length);
            ("ipv4_udp_checksum", UInt16.to_int u.checksum);
          ])

let packet_inputs raw =
  let n = Bytes.length raw in
  let byte i = if n = 0 then 0 else Bytes.get_uint8 raw (i mod n) in
  let mutate tcp fragment =
    let b =
      packet ~tcp
        ~ihl:(5 + (byte 1 mod 11))
        ~words:(if tcp then 5 + (byte 2 mod 11) else 8 + (byte 2 mod 64))
        ~fragment
    in
    for i = 5 to n - 1 do
      Bytes.set_uint8 b (byte i mod Bytes.length b) (byte (i + 1))
    done;
    b
  in
  let tcp = mutate true 0 and udp = mutate false 0 in
  [ raw; tcp; udp; mutate true 0x2000; Bytes.sub tcp 0 (byte 3 mod 129) ]

(* The packet fixture cut to [len] bytes, with the IPv4 total length set to
   [total]. *)
let edge ~tcp ~ihl ~words ~fragment ~total len =
  let b = packet ~tcp ~ihl ~words ~fragment in
  Bytes.set_uint16_be b 16 total;
  Bytes.sub b 0 len

let packet_bounds =
  let pair name ~tcp ~ihl ~words ?(fragment = 0) ~total ~len ~short () =
    let fits = edge ~tcp ~ihl ~words ~fragment ~total len in
    [
      (name ^ " fits", fits, true);
      (name ^ " overflows by one byte", short fits, false);
    ]
  in
  let cut b = Bytes.sub b 0 (Bytes.length b - 1) in
  let at i v b =
    let b = Bytes.copy b in
    Bytes.set_uint16_be b i v;
    b
  in
  let total_minus_one b = at 16 (Bytes.get_uint16_be b 16 - 1) b in
  pair "IPv4 options in the frame" ~tcp:true ~ihl:15 ~words:5 ~fragment:0x2000
    ~total:60 ~len:74 ~short:cut ()
  @ pair "IPv4 payload in the frame" ~tcp:true ~ihl:5 ~words:5 ~total:70 ~len:84
      ~short:cut ()
  @ pair "IPv4 payload after options in the frame" ~tcp:true ~ihl:6 ~words:5
      ~total:70 ~len:84 ~short:cut ()
  @ pair "TCP options in the TCP header" ~tcp:true ~ihl:5 ~words:6 ~total:44
      ~len:128 ~short:total_minus_one ()
  @ pair "TCP options after IPv4 options" ~tcp:true ~ihl:7 ~words:6 ~total:52
      ~len:128 ~short:total_minus_one ()
  @ pair "UDP payload in the IPv4 payload" ~tcp:false ~ihl:5 ~words:18 ~total:38
      ~len:128 ~short:total_minus_one ()
  @ pair "UDP payload after IPv4 options" ~tcp:false ~ihl:6 ~words:18 ~total:42
      ~len:128 ~short:total_minus_one ()

(* Fragments that differ only in the IPv4 version and header length byte, so
   that byte alone decides whether the codec accepts them. *)
let packet_versions =
  List.map
    (fun (byte, accepted) ->
      let b = edge ~tcp:true ~ihl:15 ~words:5 ~fragment:0x2000 ~total:60 74 in
      Bytes.set_uint8 b 14 byte;
      (Fmt.str "IPv4 version and header length 0x%02x" byte, b, accepted))
    [
      (0x3f, false);
      (0x44, false);
      (0x45, true);
      (0x4f, true);
      (0x50, false);
      (0x35, false);
      (0x55, false);
    ]

let packet_corpus () =
  let cases =
    ref (List.map (fun (_, b, _) -> b) (packet_bounds @ packet_versions))
  in
  List.iter
    (fun tcp ->
      List.iter
        (fun ihl ->
          List.iter
            (fun words ->
              List.iter
                (fun fragment ->
                  let b = packet ~tcp ~ihl ~words ~fragment in
                  for len = 0 to Bytes.length b do
                    cases := Bytes.sub b 0 len :: !cases
                  done)
                [ 0; 1; 0x2000; 0x4000 ])
            (if tcp then [ 0; 4; 5; 6; 15 ] else [ 0; 7; 8; 30; 70 ]))
        [ 5; 6; 15 ])
    [ false; true ];
  (* A UDP header the IPv4 total length cuts at each of its fields, with a
     length that breaks its constraint and one that keeps it. *)
  List.iter
    (fun ihl ->
      List.iter
        (fun words ->
          List.iter
            (fun k ->
              cases :=
                edge ~tcp:false ~ihl ~words ~fragment:0
                  ~total:((ihl * 4) + k)
                  128
                :: !cases)
            [ 1; 2; 4; 5; 6; 7 ])
        [ 0; 8 ])
    [ 5; 7; 15 ];
  List.rev !cases

(* Long frames reuse the packet fixture of the scalar lanes, with the IPv4 and
   UDP lengths set to cover the payload. *)
let packet_payload_corpus () =
  List.concat_map
    (fun length ->
      List.concat_map
        (fun (tcp, ihl, fragment) ->
          let header =
            packet ~tcp ~ihl ~words:(if tcp then 15 else 8) ~fragment
          in
          let frame =
            Bytes.init length (fun i ->
                if i < Bytes.length header then Bytes.get header i
                else Char.chr (i land 255))
          in
          let total = length - 14 in
          Bytes.set_uint16_be frame 16 total;
          if not tcp then
            Bytes.set_uint16_be frame (14 + (ihl * 4) + 4) (total - (ihl * 4));
          [ frame; Bytes.sub frame 0 (length - 1) ])
        [ (true, 5, 0); (true, 15, 0); (false, 15, 0); (true, 5, 0x2000) ])
    [ 1500; 9000; 65535; 65549 ]

let small_scan at_most =
  let open Wire in
  let size_f = Field.v "size" uint8 in
  let inner = if at_most then nested_at_most else nested in
  let codec =
    Codec.v
      (if at_most then "ScanAtMost" else "ScanExact")
      (fun size_f value tail -> (size_f, value, tail))
      Codec.
        [
          (size_f $ fun (x, _, _) -> x);
          ( Field.v "value" (inner ~size:(Field.ref size_f) uint16be)
          $ fun (_, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, x) -> x);
        ]
  in
  let project (n, v, t) =
    [
      ("size", UInt8.to_int n);
      ("value", UInt16.to_int v);
      ("tail", UInt8.to_int t);
    ]
  in
  Scan
    {
      label = (if at_most then "scan_at_most" else "scan_exact");
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun n ->
              let b =
                Bytes.init 20 (fun i -> Char.chr (if i = 0 then n else i))
              in
              List.init 21 (fun len -> Bytes.sub b 0 len))
            (List.init 16 Fun.id));
    }

(* A region of a constant size holding a record: EverParse before v2026.10
   gave its standalone validator a module that krml could not bundle
   (project-everest/everparse#321). *)
let const_region_scan at_most =
  let open Wire in
  let leaf =
    Codec.v "ConstLeaf" Fun.id Codec.[ Field.v "v" uint32be $ Fun.id ]
  in
  let inner = if at_most then nested_at_most else nested in
  let codec =
    Codec.v
      (if at_most then "ScanConstAtMost" else "ScanConstExact")
      (fun t a -> (t, a))
      Codec.
        [
          Field.v "t" uint8 $ fst;
          Field.v "a" (inner ~size:(int 4) (codec leaf)) $ snd;
        ]
  in
  let project (t, a) = [ ("t", UInt8.to_int t); ("a_v", UInt32.to_int a) ] in
  Scan
    {
      label = (if at_most then "scan_const_at_most" else "scan_const_exact");
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun t ->
              let b =
                Bytes.init 8 (fun i -> Char.chr (if i = 0 then t else i))
              in
              List.init 9 (fun len -> Bytes.sub b 0 len))
            [ 0; 1; 255 ]);
    }

let optional_scan ~region =
  let open Wire in
  let tag = Field.v "tag" uint8 and size_f = Field.v "size" uint8 in
  let inner =
    if region then nested_at_most ~size:(Field.ref size_f) uint16be
    else uint16be
  in
  let codec =
    Codec.v
      (if region then "ScanOptionalRegion" else "ScanOptionalScalar")
      (fun tag size_f value tail -> (tag, size_f, value, tail))
      Codec.
        [
          (tag $ fun (x, _, _, _) -> x);
          (size_f $ fun (_, x, _, _) -> x);
          ( Field.optional "value" ~present:Expr.(Field.ref tag = int 1) inner
          $ fun (_, _, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, _, x) -> x);
        ]
  in
  let project (tag, size_f, value, tail) =
    [
      ("tag", UInt8.to_int tag);
      ("size", UInt8.to_int size_f);
      ("value_present", if Option.is_some value then 1 else 0);
      ("value", Option.fold ~none:0 ~some:UInt16.to_int value);
      ("tail", UInt8.to_int tail);
    ]
  in
  Scan
    {
      label =
        (if region then "scan_optional_region" else "scan_optional_scalar");
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun tag ->
              List.concat_map
                (fun size ->
                  let b =
                    Bytes.init 12 (fun i ->
                        Char.chr
                          (if i = 0 then tag else if i = 1 then size else i))
                  in
                  List.init 13 (fun len -> Bytes.sub b 0 len))
                [ 0; 1; 2; 3; 7; 255 ])
            [ 0; 1; 2; 255 ]);
    }

(* An optional scalar of an embedded codec: the scanners and the visitor hand
   out its value and its presence by path. *)
let nested_optional_scan =
  let open Wire in
  let kind = Field.v "kind" uint8 in
  let inner =
    Codec.v "ScanNestedOptionalInner"
      (fun kind value tail -> (kind, value, tail))
      Codec.
        [
          (kind $ fun (x, _, _) -> x);
          ( Field.optional "value"
              ~present:Expr.(Field.ref kind = int 1)
              uint16be
          $ fun (_, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, x) -> x);
        ]
  in
  let codec =
    Codec.v "ScanNestedOptional"
      (fun tag inner -> (tag, inner))
      Codec.[ Field.v "tag" uint8 $ fst; Field.v "inner" (codec inner) $ snd ]
  in
  let project (tag, (kind, value, tail)) =
    [
      ("tag", UInt8.to_int tag);
      ("inner_kind", UInt8.to_int kind);
      ("inner_value_present", if Option.is_some value then 1 else 0);
      ("inner_value", Option.fold ~none:0 ~some:UInt16.to_int value);
      ("inner_tail", UInt8.to_int tail);
    ]
  in
  Scan
    {
      label = "scan_nested_optional";
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun kind ->
              let b =
                Bytes.init 8 (fun i ->
                    Char.chr (if i = 1 then kind else i + 16))
              in
              List.init 9 (fun len -> Bytes.sub b 0 len))
            [ 0; 1; 2; 255 ]);
    }

let scan_words =
  let open Wire in
  let codec =
    Codec.v "ScanWords"
      (fun a b c d -> (a, b, c, d))
      Codec.
        [
          (Field.v "signed_be" int32be $ fun (a, _, _, _) -> a);
          (Field.v "unsigned_le" uint32 $ fun (_, b, _, _) -> b);
          (Field.v "signed_le" int32 $ fun (_, _, c, _) -> c);
          (Field.v "unsigned_be" uint32be $ fun (_, _, _, d) -> d);
        ]
  in
  Scan
    {
      label = "scan_words";
      codec;
      project =
        (fun (a, b, c, d) ->
          [
            ("signed_be", SInt32.to_int a);
            ("unsigned_le", UInt32.to_int b);
            ("signed_le", SInt32.to_int c);
            ("unsigned_be", UInt32.to_int d);
          ]);
      inputs = (fun b -> [ b ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun byte ->
              let b = Bytes.make 16 (Char.chr byte) in
              List.init 17 (fun len -> Bytes.sub b 0 len))
            [ 0; 1; 127; 128; 254; 255 ]);
    }

(* The inner tag deliberately shadows the outer tag. Facts learned from an
   outer dispatch must not decide a nested dispatch over another wire byte. *)
let branch_codec =
  let open Wire in
  let tag = Field.v "tag" uint8 in
  let inner_tag = Field.v "tag" uint8 in
  let inner =
    Codec.v "ScanBranchInner"
      (fun tag value -> (tag, value))
      Codec.
        [
          inner_tag $ fst;
          Field.optional "value"
            ~present:Expr.(Field.ref inner_tag = int 1)
            uint8
          $ snd;
        ]
  in
  let one = Expr.(Field.ref tag = int 1)
  and two = Expr.(Field.ref tag = int 2) in
  Codec.v "ScanBranches"
    (fun tag one two other tail -> (tag, one, two, other, tail))
    Codec.
      [
        (tag $ fun (x, _, _, _, _) -> x);
        ( Field.optional "one" ~present:one (codec inner)
        $ fun (_, x, _, _, _) -> x );
        (Field.optional "two" ~present:two uint16be $ fun (_, _, x, _, _) -> x);
        ( Field.optional "other" ~present:Expr.(not (one || two)) uint8
        $ fun (_, _, _, x, _) -> x );
        (Field.v "tail" uint8 $ fun (_, _, _, _, x) -> x);
      ]

let branch_values (tag, one, two, other, tail) =
  let open Wire in
  let u8 = Option.fold ~none:0 ~some:UInt8.to_int in
  let present x = if Option.is_some x then 1 else 0 in
  [
    ("tag", UInt8.to_int tag);
    ("one_present", present one);
    ("one_tag", Option.fold ~none:0 ~some:(fun (t, _) -> UInt8.to_int t) one);
    ( "one_value_present",
      Option.fold ~none:0 ~some:(fun (_, v) -> present v) one );
    ("one_value", Option.fold ~none:0 ~some:(fun (_, v) -> u8 v) one);
    ("two_present", present two);
    ("two", Option.fold ~none:0 ~some:UInt16.to_int two);
    ("other_present", present other);
    ("other", u8 other);
    ("tail", UInt8.to_int tail);
  ]

let branch_scan =
  Scan
    {
      label = "scan_branches";
      codec = branch_codec;
      project = branch_values;
      inputs =
        (fun raw ->
          raw
          :: List.map
               (fun prefix -> Bytes.cat (Bytes.of_string prefix) raw)
               [ "\001\001"; "\001\002"; "\002" ]);
      corpus =
        (fun () ->
          List.concat_map
            (fun tag ->
              List.concat_map
                (fun inner ->
                  let b =
                    Bytes.init 7 (fun i ->
                        Char.chr
                          (if i = 0 then tag else if i = 1 then inner else i))
                  in
                  List.init 8 (fun n -> Bytes.sub b 0 n))
                [ 0; 1; 2; 255 ])
            [ 0; 1; 2; 255 ]);
    }

(* Opposite predicates choose payloads with different lengths. A wrong merge
   changes presence, field values and consumed length, including on truncation. *)
let bit_guard_codec name base bit_order width =
  let open Wire in
  let a = Field.v "a" (bits ~bit_order ~width:3 base) in
  let b = Field.v "b" (bits ~bit_order ~width:2 base) in
  let x = Expr.((Field.ref a land lnot (int 2)) lsr int 1) in
  let y = Field.ref b in
  Codec.v name
    (fun a b padding zero nonzero tail -> (a, b, padding, zero, nonzero, tail))
    Codec.
      [
        (a $ fun (x, _, _, _, _, _) -> x);
        (b $ fun (_, x, _, _, _, _) -> x);
        ( Field.v "padding" (bits ~bit_order ~width:(width - 5) base)
        $ fun (_, _, x, _, _, _) -> x );
        ( Field.optional "zero" ~present:Expr.(x = int 0 && int 0 = y) uint8
        $ fun (_, _, _, x, _, _) -> x );
        ( Field.optional "nonzero"
            ~present:Expr.(int 0 <> x || y <> int 0)
            uint16be
        $ fun (_, _, _, _, x, _) -> x );
        (Field.v "tail" uint8 $ fun (_, _, _, _, _, x) -> x);
      ]

let bit_guard_values (a, b, padding, zero, nonzero, tail) =
  let open Wire in
  [
    ("a", a);
    ("b", b);
    ("padding", padding);
    ("zero_present", if Option.is_some zero then 1 else 0);
    ("zero", Option.fold ~none:0 ~some:UInt8.to_int zero);
    ("nonzero_present", if Option.is_some nonzero then 1 else 0);
    ("nonzero", Option.fold ~none:0 ~some:UInt16.to_int nonzero);
    ("tail", UInt8.to_int tail);
  ]

let bit_guard_corpus width big () =
  let patterns =
    if width = 8 then List.init 256 Int64.of_int
    else
      [
        0L;
        1L;
        2L;
        3L;
        0x1fL;
        0xffL;
        0x8000L;
        0xffffL;
        0x80000000L;
        0xffffffffL;
        0x55555555L;
        0xaaaaaaaaL;
      ]
  in
  List.concat_map
    (fun word ->
      let b =
        Bytes.init 8 (fun i ->
            if i >= width / 8 then Char.chr i
            else
              let shift = 8 * if big then (width / 8) - 1 - i else i in
              Char.chr
                (Int64.to_int
                   (Int64.logand 255L (Int64.shift_right_logical word shift))))
      in
      List.init 9 (fun n -> Bytes.sub b 0 n))
    patterns

let bit_guard_scans =
  let open Wire in
  List.concat_map
    (fun (name, base, width, big) ->
      List.map
        (fun bit_order ->
          let order = if bit_order = Msb_first then "Msb" else "Lsb" in
          Scan
            {
              label = "scan_bit_guards_" ^ name ^ order;
              (* No capital after a digit or a capital: KaRaMeL lowercases
                 one in the C names it emits, which the FFI's would miss. *)
              codec =
                bit_guard_codec
                  ("ScanBitGuards" ^ order
                  ^ String.capitalize_ascii (String.lowercase_ascii name))
                  base bit_order width;
              project = bit_guard_values;
              inputs = (fun b -> [ b ]);
              corpus = bit_guard_corpus width big;
            })
        [ Msb_first; Lsb_first ])
    [
      ("U8", U8, 8, true);
      ("U16BE", U16be, 16, true);
      ("U16LE", U16, 16, false);
      ("U32BE", U32be, 32, true);
      ("U32LE", U32, 32, false);
    ]

(* A checked inner size must not refine a same-named outer field. *)
let refined_size_values =
 fun (tag, inner, size, _, tail) ->
  let u8 = Wire.UInt8.to_int in
  [
    ("tag", u8 tag);
    ("inner_present", if Option.is_some inner then 1 else 0);
    ("inner_size", Option.fold ~none:0 ~some:(fun (n, _) -> u8 n) inner);
    ("size", u8 size);
    ("tail", u8 tail);
  ]

let refined_size_corpus =
 fun () ->
  List.concat_map
    (fun tag ->
      List.concat_map
        (fun inner ->
          List.concat_map
            (fun outer ->
              let data = Bytes.init 24 (fun i -> Char.chr (i land 255)) in
              Bytes.set data 0 (Char.chr tag);
              if tag = 1 then Bytes.set data 1 (Char.chr inner);
              let offset = if tag = 1 then 2 + max 0 (inner - 5) else 1 in
              if offset < Bytes.length data then
                Bytes.set data offset (Char.chr outer);
              List.init 25 (fun n -> Bytes.sub data 0 n))
            [ 0; 4; 5; 6; 15; 255 ])
        [ 0; 4; 5; 6; 15; 255 ])
    [ 0; 1; 2 ]

let refined_size_scan =
  let open Wire in
  let checked =
    Field.v "size" uint8 ~where:(fun x -> Expr.(Field.ref x >= int 5))
  in
  let inner =
    Codec.v "ScanRefinedSizeInner"
      (fun size data -> (size, data))
      Codec.
        [
          checked $ fst;
          Field.v "data" (byte_slice ~size:Expr.(Field.ref checked - int 5))
          $ snd;
        ]
  in
  let tag = Field.v "tag" uint8 and size_f = Field.v "size" uint8 in
  let codec =
    Codec.v "ScanRefinedSizes"
      (fun tag inner size_f data tail -> (tag, inner, size_f, data, tail))
      Codec.
        [
          (tag $ fun (x, _, _, _, _) -> x);
          ( Field.optional "inner"
              ~present:Expr.(Field.ref tag = int 1)
              (codec inner)
          $ fun (_, x, _, _, _) -> x );
          (size_f $ fun (_, _, x, _, _) -> x);
          ( Field.v "data" (byte_slice ~size:Expr.(Field.ref size_f - int 5))
          $ fun (_, _, _, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, _, _, x) -> x);
        ]
  in
  Scan
    {
      label = "scan_refined_sizes";
      codec;
      project = refined_size_values;
      inputs = (fun b -> [ b ]);
      corpus = refined_size_corpus;
    }

(* A bound checked once before a dispatch holds only in the window it was
   checked against. The two scans below repeat the checked span inside a
   smaller region, in a case and after the dispatch. [region_word] holds a
   scalar because EverParse cannot extract a standalone validator for a
   constant-size_f region that holds a record. *)
let region_word = Wire.(nested_at_most ~size:(int 4) uint32be)

let region_inner =
  let open Wire in
  Codec.v "ScanRegionInner"
    (fun x y w -> (x, y, w))
    Codec.
      [
        (Field.v "x" uint8 $ fun (x, _, _) -> x);
        (Field.v "y" uint8 $ fun (_, y, _) -> y);
        (Field.v "w" region_word $ fun (_, _, w) -> w);
      ]

let region_inner_values name (x, y, w) =
  let u8 = Wire.UInt8.to_int in
  [
    (name ^ "_x", u8 x); (name ^ "_y", u8 y); (name ^ "_w", Wire.UInt32.to_int w);
  ]

let region_cases body =
  let open Wire in
  let tag = Field.v "tag" uint8 in
  let zero = Expr.(Field.ref tag = int 0) in
  ( tag,
    Field.optional "a" ~present:zero body,
    Field.optional "b" ~present:Expr.(not zero) body )

let region_present name project = function
  | None -> [ (name ^ "_present", 0) ]
  | Some v -> (name ^ "_present", 1) :: project v

(* Both tags, with the inner region shorter and longer than the 6 bytes
   [region_inner] needs, each frame cut at every length. *)
let region_corpus () =
  List.concat_map
    (fun tag ->
      List.concat_map
        (fun len ->
          let b =
            Bytes.init 20 (fun i ->
                Char.chr (if i = 0 then tag else if i = 6 then len else i))
          in
          List.init 21 (fun n -> Bytes.sub b 0 n))
        [ 0; 4; 5; 6; 7; 255 ])
    [ 0; 1 ]

let region_in_case_scan =
  let open Wire in
  let len = Field.v "len" uint8 in
  let case =
    Codec.v "ScanRegionCase"
      (fun h len r -> (h, len, r))
      Codec.
        [
          (Field.v "h" region_word $ fun (x, _, _) -> x);
          (len $ fun (_, x, _) -> x);
          ( Field.v "r"
              (nested_at_most ~size:(Field.ref len) (codec region_inner))
          $ fun (_, _, x) -> x );
        ]
  in
  let tag, a, b = region_cases (codec case) in
  let codec =
    Codec.v "ScanRegionInCase"
      (fun tag pad a b -> (tag, pad, a, b))
      Codec.
        [
          (tag $ fun (x, _, _, _) -> x);
          (Field.v "pad" uint8 $ fun (_, x, _, _) -> x);
          (a $ fun (_, _, x, _) -> x);
          (b $ fun (_, _, _, x) -> x);
        ]
  in
  let case_values name (h, len, r) =
    [ (name ^ "_h", UInt32.to_int h); (name ^ "_len", UInt8.to_int len) ]
    @ region_inner_values (name ^ "_r") r
  in
  let project (tag, pad, a, b) =
    [ ("tag", UInt8.to_int tag); ("pad", UInt8.to_int pad) ]
    @ region_present "a" (case_values "a") a
    @ region_present "b" (case_values "b") b
  in
  Scan
    {
      label = "scan_region_in_case";
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus = region_corpus;
    }

let region_after_cases_scan =
  let open Wire in
  let tag, a, b = region_cases region_word in
  let len = Field.v "len" uint8 in
  let codec =
    Codec.v "ScanRegionAfterCases"
      (fun tag pad a b len r tail -> (tag, pad, a, b, len, r, tail))
      Codec.
        [
          (tag $ fun (x, _, _, _, _, _, _) -> x);
          (Field.v "pad" uint8 $ fun (_, x, _, _, _, _, _) -> x);
          (a $ fun (_, _, x, _, _, _, _) -> x);
          (b $ fun (_, _, _, x, _, _, _) -> x);
          (len $ fun (_, _, _, _, x, _, _) -> x);
          ( Field.v "r"
              (nested_at_most ~size:(Field.ref len) (codec region_inner))
          $ fun (_, _, _, _, _, x, _) -> x );
          (Field.v "tail" uint8 $ fun (_, _, _, _, _, _, x) -> x);
        ]
  in
  let word name w = [ (name, UInt32.to_int w) ] in
  let project (tag, pad, a, b, len, r, tail) =
    [ ("tag", UInt8.to_int tag); ("pad", UInt8.to_int pad) ]
    @ region_present "a" (word "a") a
    @ region_present "b" (word "b") b
    @ [ ("len", UInt8.to_int len) ]
    @ region_inner_values "r" r
    @ [ ("tail", UInt8.to_int tail) ]
  in
  Scan
    {
      label = "scan_region_after_cases";
      codec;
      project;
      inputs = (fun b -> [ b ]);
      corpus = region_corpus;
    }

(* {2 Captures}

   Header-only frames of [Packet_stack.capture], as a MAWI trace keeps them:
   Ethernet, IPv4 or IPv6, then a TCP header of [words] words or a UDP header,
   with IP and UDP lengths that claim payloads the frame does not hold. *)

let capture_frame ~v6 ~tcp ~ihl ~words ~fragment =
  let ip = if v6 then 40 else ihl * 4 in
  let l4 = if tcp then words * 4 else 8 in
  let b = Bytes.make (14 + ip + l4) '\000' in
  for i = 0 to 11 do
    Bytes.set_uint8 b i (0x11 * (i + 1) land 255)
  done;
  Bytes.set_uint16_be b 12 (if v6 then 0x86dd else 0x0800);
  let proto = if tcp then 6 else 17 in
  if v6 then begin
    Bytes.set_int32_be b 14 0x6abcdef1l;
    Bytes.set_uint16_be b 18 1400;
    Bytes.set_uint8 b 20 proto;
    Bytes.set_uint8 b 21 64;
    for i = 0 to 31 do
      Bytes.set_uint8 b (22 + i) (((i * 37) + 1) land 255)
    done
  end
  else begin
    Bytes.set_uint8 b 14 (0x40 lor ihl);
    Bytes.set_uint16_be b 16 1400;
    Bytes.set_uint16_be b 20 fragment;
    Bytes.set_uint8 b 22 64;
    Bytes.set_uint8 b 23 proto;
    Bytes.set_int32_be b 26 0xc0a80001l;
    Bytes.set_int32_be b 30 0x8f000002l
  end;
  let t = 14 + ip in
  Bytes.set_uint16_be b t 51000;
  Bytes.set_uint16_be b (t + 2) 443;
  if tcp then begin
    Bytes.set_int32_be b (t + 4) 0x01020304l;
    Bytes.set_uint8 b (t + 12) (words lsl 4);
    Bytes.set_uint8 b (t + 13) 0x18
  end
  else Bytes.set_uint16_be b (t + 4) words;
  b

let present name x = (name, if Option.is_some x then 1 else 0)

let capture_tcp prefix (t : Packet_stack.tcp option) =
  let open Wire in
  match t with
  | None -> []
  | Some t ->
      [
        (prefix ^ "src_port", UInt16.to_int t.src_port);
        (prefix ^ "dst_port", UInt16.to_int t.dst_port);
        (prefix ^ "seq", UInt32.to_int t.seq);
        (prefix ^ "ack", UInt32.to_int t.ack);
        (prefix ^ "data_offset", t.data_offset);
        (prefix ^ "reserved", t.reserved);
        (prefix ^ "flags", t.flags);
        (prefix ^ "window", UInt16.to_int t.window);
        (prefix ^ "checksum", UInt16.to_int t.checksum);
        (prefix ^ "urgent", UInt16.to_int t.urgent);
      ]

let capture_udp prefix (u : Packet_stack.udp_header option) =
  let open Wire in
  match u with
  | None -> []
  | Some u ->
      [
        (prefix ^ "src_port", UInt16.to_int u.src_port);
        (prefix ^ "dst_port", UInt16.to_int u.dst_port);
        (prefix ^ "length", UInt16.to_int u.length);
        (prefix ^ "checksum", UInt16.to_int u.checksum);
      ]

let captured_ipv4_values (ip : Packet_stack.captured_ipv4) =
  let open Wire in
  [
    ("ipv4_version", ip.version);
    ("ipv4_ihl", ip.ihl);
    ("ipv4_dscp", ip.dscp);
    ("ipv4_ecn", ip.ecn);
    ("ipv4_total_length", UInt16.to_int ip.total_length);
    ("ipv4_identification", UInt16.to_int ip.identification);
    ("ipv4_flags", ip.flags);
    ("ipv4_fragment_offset", ip.fragment_offset);
    ("ipv4_ttl", UInt8.to_int ip.ttl);
    ("ipv4_protocol", UInt8.to_int ip.protocol);
    ("ipv4_checksum", UInt16.to_int ip.checksum);
    ("ipv4_src", UInt32.to_int ip.src);
    ("ipv4_dst", UInt32.to_int ip.dst);
    present "ipv4_tcp_present" ip.tcp;
    present "ipv4_udp_present" ip.udp;
  ]
  @ capture_tcp "ipv4_tcp_" ip.tcp
  @ capture_udp "ipv4_udp_" ip.udp

let ipv6_values (ip : Packet_stack.ipv6) =
  let open Wire in
  [
    ("ipv6_version", ip.version);
    ("ipv6_traffic_class", ip.traffic_class);
    ("ipv6_flow_label", ip.flow_label);
    ("ipv6_payload_length", UInt16.to_int ip.payload_length);
    ("ipv6_next_header", UInt8.to_int ip.next_header);
    ("ipv6_hop_limit", UInt8.to_int ip.hop_limit);
    ("ipv6_src0", UInt32.to_int ip.src0);
    ("ipv6_src1", UInt32.to_int ip.src1);
    ("ipv6_src2", UInt32.to_int ip.src2);
    ("ipv6_src3", UInt32.to_int ip.src3);
    ("ipv6_dst0", UInt32.to_int ip.dst0);
    ("ipv6_dst1", UInt32.to_int ip.dst1);
    ("ipv6_dst2", UInt32.to_int ip.dst2);
    ("ipv6_dst3", UInt32.to_int ip.dst3);
    present "ipv6_tcp_present" ip.tcp;
    present "ipv6_udp_present" ip.udp;
  ]
  @ capture_tcp "ipv6_tcp_" ip.tcp
  @ capture_udp "ipv6_udp_" ip.udp

let capture_values (p : Packet_stack.capture) =
  [
    ("ether_type", Wire.UInt16.to_int p.ether_type);
    present "ipv4_present" p.ipv4;
    present "ipv6_present" p.ipv6;
  ]
  @ Option.fold ~none:[] ~some:captured_ipv4_values p.ipv4
  @ Option.fold ~none:[] ~some:ipv6_values p.ipv6

let capture_inputs raw =
  let n = Bytes.length raw in
  let byte i = if n = 0 then 0 else Bytes.get_uint8 raw (i mod n) in
  let mutate ~v6 ~tcp =
    let b =
      capture_frame ~v6 ~tcp
        ~ihl:(5 + (byte 1 mod 11))
        ~words:(if tcp then 5 + (byte 2 mod 11) else byte 2 mod 16)
        ~fragment:(if byte 4 land 1 = 0 then 0x4000 else 0x2000)
    in
    for i = 5 to n - 1 do
      Bytes.set_uint8 b (byte i mod Bytes.length b) (byte (i + 1))
    done;
    b
  in
  let v4 = mutate ~v6:false ~tcp:true and v6 = mutate ~v6:true ~tcp:false in
  [
    raw;
    v4;
    v6;
    mutate ~v6:false ~tcp:false;
    mutate ~v6:true ~tcp:true;
    Bytes.sub v6 0 (byte 3 mod (Bytes.length v6 + 1));
  ]

let capture_corpus () =
  let cases = ref [] in
  List.iter
    (fun (v6, tcp, ihl, words, fragment) ->
      let b = capture_frame ~v6 ~tcp ~ihl ~words ~fragment in
      for len = 0 to Bytes.length b do
        cases := Bytes.sub b 0 len :: !cases
      done;
      let other = Bytes.copy b in
      Bytes.set_uint16_be other 12 0x0806;
      cases := other :: !cases)
    [
      (false, true, 5, 5, 0x4000);
      (false, true, 6, 8, 0);
      (false, true, 15, 4, 0);
      (false, true, 5, 15, 0x2000);
      (false, true, 5, 5, 1);
      (false, false, 5, 8, 0);
      (false, false, 5, 7, 0);
      (false, false, 4, 8, 0);
      (true, true, 5, 5, 0);
      (true, true, 5, 10, 0);
      (true, true, 5, 4, 0);
      (true, false, 5, 8, 0);
      (true, false, 5, 0, 0);
    ];
  let tail = capture_frame ~v6:true ~tcp:true ~ihl:5 ~words:5 ~fragment:0 in
  cases := Bytes.cat tail (Bytes.make 6 '\x5a') :: !cases;
  let ext = Bytes.copy tail in
  Bytes.set_uint8 ext 20 0;
  cases := ext :: !cases;
  let version = Bytes.copy tail in
  Bytes.set_uint8 version 14 0x4a;
  cases := version :: !cases;
  List.rev !cases

(* Quotients, remainders, casts and [sizeof] in constraints and in sizes: a
   quotient and a remainder each field must equal, a span of a quotient's
   bytes, and one of a remainder's bytes plus a sum of sizes. *)
let arith_codec =
  let open Wire in
  let a = Field.v "a" uint8 and b = Field.v "b" uint8 in
  let quotient = Expr.(Field.ref a / (Field.ref b + int 1)) in
  let q = Field.v "q" uint8 ~where:(fun q -> Expr.(Field.ref q = quotient)) in
  let r =
    Field.v "r" uint8 ~where:(fun r ->
        Expr.(Field.ref b = int 0 || Field.ref r = Field.ref a mod Field.ref b))
  in
  let pad =
    Expr.((to_uint32 (Field.ref a) mod int 3) + (sizeof_this + sizeof uint16be))
  in
  let tail =
    Field.v "tail" uint8 ~where:(fun t ->
        Expr.(
          Wire.Private.Types.Expr.to_uint64 (Field.ref t) land int 1
          = to_uint8 (Field.ref a) land int 1))
  in
  Codec.v "ScanArith"
    (fun a b q r data pad tail -> (a, b, q, r, data, pad, tail))
    Codec.
      [
        (a $ fun (x, _, _, _, _, _, _) -> x);
        (b $ fun (_, x, _, _, _, _, _) -> x);
        (q $ fun (_, _, x, _, _, _, _) -> x);
        (r $ fun (_, _, _, x, _, _, _) -> x);
        ( Field.v "data" (byte_array ~size:quotient)
        $ fun (_, _, _, _, x, _, _) -> x );
        (Field.v "pad" (byte_array ~size:pad) $ fun (_, _, _, _, _, x, _) -> x);
        (tail $ fun (_, _, _, _, _, _, x) -> x);
      ]

let arith_values (a, b, q, r, _, _, tail) =
  let open Wire in
  [
    ("a", UInt8.to_int a);
    ("b", UInt8.to_int b);
    ("q", UInt8.to_int q);
    ("r", UInt8.to_int r);
    ("tail", UInt8.to_int tail);
  ]

(* The frame {!arith_codec} accepts for [a] and [b]. *)
let arith_frame a b =
  let q = a / (b + 1) and r = if b = 0 then 7 else a mod b in
  let pad = (a mod 3) + 6 in
  let n = 4 + q + pad + 1 in
  let f = Bytes.init n (fun i -> Char.chr (0x40 lor (i land 0x3e))) in
  Bytes.set_uint8 f 0 a;
  Bytes.set_uint8 f 1 b;
  Bytes.set_uint8 f 2 q;
  Bytes.set_uint8 f 3 r;
  Bytes.set_uint8 f (n - 1) (a land 1);
  f

(* [f], and [f] with its quotient, its remainder and its last byte broken. *)
let arith_variants f =
  let broken at =
    let g = Bytes.copy f in
    Bytes.set_uint8 g at (Bytes.get_uint8 g at lxor 1);
    g
  in
  [ f; broken 2; broken 3; broken (Bytes.length f - 1) ]

(* Each frame cut at every length, and with a byte after it. *)
let arith_corpus () =
  let cuts f =
    Bytes.cat f (Bytes.make 1 '\000')
    :: List.init (Bytes.length f + 1) (fun n -> Bytes.sub f 0 n)
  in
  List.concat_map
    (fun a ->
      List.concat_map
        (fun b -> List.concat_map cuts (arith_variants (arith_frame a b)))
        [ 0; 1; 2; 3; 7; 254; 255 ])
    [ 0; 1; 2; 3; 4; 9; 128; 254; 255 ]

let arith_scan =
  Scan
    {
      label = "scan_arith";
      codec = arith_codec;
      project = arith_values;
      inputs =
        (fun raw ->
          let byte i =
            if Bytes.length raw = 0 then 0
            else Bytes.get_uint8 raw (i mod Bytes.length raw)
          in
          raw :: arith_variants (arith_frame (byte 0) (byte 1)));
      corpus = arith_corpus;
    }

(* Numbers no [int] of 32 bits carries: integers of 64 bits, floats and
   integers of 3, 5 and a number of bytes a field gives. A 64-bit integer is
   compared on its 64 bits, unsigned, a signed one with a literal, a float by
   its bits; one decides an optional field of 64 bits, and the record's where
   clause wants the last float finite. *)
type num_record = {
  n : Wire.UInt8.t;
  u : Wire.UInt64.t;
  i : int64;
  f : float;
  v : Wire.Private.UInt63.t;
  w : Wire.Private.UInt63.t;
  o : Wire.UInt64.t option;
  d : Wire.Private.UInt63.t;
  g : float;
  tail : Wire.UInt8.t;
}

let num_codec =
  let open Wire in
  let n = Field.v "n" uint8 ~where:(fun n -> Expr.(Field.ref n <= int 7)) in
  let u = Field.v "u" uint64be ~where:(fun u -> Expr.(Field.ref u >= int 2)) in
  let i = Field.v "i" int64 ~where:(fun i -> Expr.(Field.ref i <> int 7)) in
  let f = Field.v "f" float32 ~where:(fun f -> Expr.(Field.ref f <> int 0)) in
  let g = Field.v "g" float64be ~where:(fun g -> is_finite g) in
  Codec.v "ScanNum"
    (fun n u i f v w o d g tail -> { n; u; i; f; v; w; o; d; g; tail })
    Codec.
      [
        (n $ fun r -> r.n);
        (u $ fun r -> r.u);
        (i $ fun r -> r.i);
        (f $ fun r -> r.f);
        (Field.v "v" (uint ~endian:Little 3) $ fun r -> r.v);
        (Field.v "w" (uint 5) $ fun r -> r.w);
        ( Field.optional "o" ~present:Expr.(Field.ref i = int 9) uint64
        $ fun r -> r.o );
        (Field.v "d" (uint_var (Field.ref n)) $ fun r -> r.d);
        (g $ fun r -> r.g);
        (Field.v "tail" uint8 $ fun r -> r.tail);
      ]

(* A fold holds a field of 64 bits, and a float's bits, as an [int64], which
   the references state as [Int64.to_int] keeps it. *)
let num_values r =
  let open Wire in
  let u64 x = Int64.to_int (UInt64.to_int64 x) in
  [
    ("n", UInt8.to_int r.n);
    ("u", u64 r.u);
    ("i", Int64.to_int r.i);
    ("f", Int32.to_int (Float32.to_bits r.f) land 0xFFFF_FFFF);
    ("v", Wire.Private.UInt63.to_int r.v);
    ("w", Wire.Private.UInt63.to_int r.w);
    ("o_present", Bool.to_int (Option.is_some r.o));
    ("o", Option.fold ~none:0 ~some:u64 r.o);
    ("g", Int64.to_int (Int64.bits_of_float r.g));
    ("tail", UInt8.to_int r.tail);
  ]

(* The frame of {!num_codec} whose integer [d] takes [n] bytes, with [i] in its
   second 64-bit field and [bits] the bits of its last float; [raw] fills the
   others. *)
let num_frame ~raw ~n ~i ~bits =
  let byte k =
    if Bytes.length raw = 0 then 0x5a
    else Bytes.get_uint8 raw (k mod Bytes.length raw)
  in
  let o = if Int64.equal i 9L then 8 else 0 in
  let len = 1 + 8 + 8 + 4 + 3 + 5 + o + n + 8 + 1 in
  let b = Bytes.init len (fun k -> Char.chr (byte k)) in
  Bytes.set_uint8 b 0 n;
  Bytes.set_int64_le b 9 i;
  Bytes.set_int64_be b (len - 9) bits;
  b

(* [f] and [f] with a byte of each checked field changed. *)
let num_variants f =
  let changed at x =
    let g = Bytes.copy f in
    if at < Bytes.length g then Bytes.set_uint8 g at x;
    g
  in
  let zeroed at n =
    let g = Bytes.copy f in
    if at + n <= Bytes.length g then Bytes.fill g at n '\000';
    g
  in
  [
    f;
    changed 0 8;
    zeroed 1 8;
    changed 1 0x80;
    zeroed 9 8;
    changed 9 7;
    zeroed 17 4;
    changed (Bytes.length f - 9) 0x7f;
    changed (Bytes.length f - 8) 0xf0;
  ]

let num_frames raw =
  List.concat_map
    (fun (n, i, bits) -> num_variants (num_frame ~raw ~n ~i ~bits))
    [
      (0, 0L, 0L);
      (1, 9L, 0x3ff0_0000_0000_0000L);
      (3, 7L, 0x7ff0_0000_0000_0000L);
      (7, 9L, 0xfff8_0000_0000_0001L);
      (7, -1L, 0x8000_0000_0000_0000L);
      (5, Int64.min_int, 0x7fef_ffff_ffff_ffffL);
    ]

(* Each frame cut at every length, and with a byte after it. *)
let num_corpus () =
  let cuts f =
    Bytes.cat f (Bytes.make 1 '\000')
    :: List.init (Bytes.length f + 1) (fun n -> Bytes.sub f 0 n)
  in
  List.concat_map cuts
    (num_frames (Bytes.of_string "\x01\xfe\x80\x7f\x00\xff\x10\x33\x99"))

let num_scan =
  Scan
    {
      label = "scan_num";
      codec = num_codec;
      project = num_values;
      inputs = (fun raw -> raw :: num_frames raw);
      corpus = num_corpus;
    }

let tail_outputs name s =
  [
    (name ^ "_len", String.length s);
    ( name ^ "_sum",
      String.fold_left
        (fun a c -> ((a * 31) + Char.code c) land 0x3fff_ffff)
        0 s );
  ]

(* Fields that take the rest of their bytes, and fields that end at a zero
   byte: a name of at most 4 bytes that a zero byte ends, a region of a size
   a field gives that holds a record that holds a record whose last field
   takes what the region has left, an optional record of a string a zero byte
   ends, and an optional record that ends with zeros to the end. *)
type tail_record = {
  flags : Wire.UInt8.t;
  size : Wire.UInt8.t;
  name : string;
  body : Wire.UInt8.t * (Wire.UInt8.t * string);
  note : string option;
  trailer : (Wire.UInt8.t * string) option;
}

let tail_codec =
  let open Wire in
  let rest =
    Codec.v "ScanTailRest"
      (fun level rest -> (level, rest))
      Codec.[ Field.v "level" uint8 $ fst; Field.v "rest" all_bytes $ snd ]
  in
  let body =
    Codec.v "ScanTailBody"
      (fun kind inner -> (kind, inner))
      Codec.[ Field.v "kind" uint8 $ fst; Field.v "inner" (codec rest) $ snd ]
  in
  let note =
    Codec.v "ScanTailNote" Fun.id Codec.[ Field.v "text" zeroterm $ Fun.id ]
  in
  let trailer =
    Codec.v "ScanTailTrailer"
      (fun mark pad -> (mark, pad))
      Codec.[ Field.v "mark" uint8 $ fst; Field.v "pad" all_zeros $ snd ]
  in
  let flags = Field.v "flags" uint8 and len = Field.v "size" uint8 in
  let bit n = Expr.(Field.ref flags land int n <> int 0) in
  Codec.v "ScanTail"
    (fun flags size name body note trailer ->
      { flags; size; name; body; note; trailer })
    Codec.
      [
        (flags $ fun r -> r.flags);
        (len $ fun r -> r.size);
        (Field.v "name" (zeroterm_at_most ~size:(int 4)) $ fun r -> r.name);
        ( Field.v "body" (nested ~size:(Field.ref len) (codec body)) $ fun r ->
          r.body );
        (Field.optional "note" ~present:(bit 1) (codec note) $ fun r -> r.note);
        ( Field.optional "trailer" ~present:(bit 2) (codec trailer) $ fun r ->
          r.trailer );
      ]

let tail_values r =
  let open Wire in
  [
    ("flags", UInt8.to_int r.flags);
    ("size", UInt8.to_int r.size);
    ("body_kind", UInt8.to_int (fst r.body));
    ("body_inner_level", UInt8.to_int (fst (snd r.body)));
    ("note_present", Bool.to_int (Option.is_some r.note));
    ("trailer_present", Bool.to_int (Option.is_some r.trailer));
    ( "trailer_mark",
      Option.fold ~none:0 ~some:(fun (m, _) -> UInt8.to_int m) r.trailer );
  ]
  @ tail_outputs "name" r.name
  @ tail_outputs "body_inner_rest" (snd (snd r.body))
  @ tail_outputs "note_text" (Option.value ~default:"" r.note)
  @ tail_outputs "trailer_pad" (Option.fold ~none:"" ~some:snd r.trailer)

(* The frame of {!tail_codec} of the name [name], a body of [size] bytes, a
   note when [note] is given, and a trailer of [pad] zeros when it is; [raw]
   fills its other bytes, none with a zero. *)
let tail_frame ~raw ~name ~size ~note ~pad =
  let byte k =
    if Bytes.length raw = 0 then 0x5a
    else Bytes.get_uint8 raw (k mod Bytes.length raw) lor 1
  in
  let text = Option.fold ~none:"" ~some:(fun s -> s ^ "\000") note in
  let bit n x = if Option.is_some x then n else 0 in
  let b = Buffer.create 32 in
  Buffer.add_uint8 b (byte 0 land 0xfc lor bit 1 note lor bit 2 pad);
  Buffer.add_uint8 b size;
  Buffer.add_string b name;
  Buffer.add_string b (String.make (4 - String.length name) '\000');
  Buffer.add_string b (String.init size (fun k -> Char.chr (byte (k + 1))));
  Buffer.add_string b text;
  Option.iter
    (fun pad ->
      Buffer.add_uint8 b (byte 7);
      Buffer.add_string b (String.make pad '\000'))
    pad;
  Buffer.to_bytes b

(* [f], and [f] with each byte a check reads changed: no zero in its name, a
   zero early in it, its size one more and one less, its note and its
   trailer asked for and not, and a byte of its zeros that is not zero. *)
let tail_variants f =
  let changed at x =
    let g = Bytes.copy f in
    if at >= 0 && at < Bytes.length g then Bytes.set_uint8 g at x;
    g
  in
  let n = Bytes.length f in
  let at k = if k < n then Bytes.get_uint8 f k else 0 in
  [
    f;
    Bytes.cat (Bytes.sub f 0 (min n 2)) (Bytes.make (max 0 (n - 2)) 'x');
    changed 2 0;
    changed 5 0x41;
    changed 1 (at 1 + 1);
    changed 1 (max 0 (at 1 - 1));
    changed 1 0;
    changed 1 255;
    changed 0 (at 0 lxor 1);
    changed 0 (at 0 lxor 2);
    changed 0 (at 0 lxor 3);
    changed (n - 1) 7;
    changed (n - 2) 0x80;
  ]

let tail_frames raw =
  List.concat_map
    (fun (name, size, note, pad) ->
      tail_variants (tail_frame ~raw ~name ~size ~note ~pad))
    [
      ("", 2, None, None);
      ("", 1, None, Some 0);
      ("abc", 2, None, Some 3);
      ("ab", 4, Some "", None);
      ("a", 9, Some "note", Some 9);
      ("abc", 17, Some "a longer note than a word", Some 17);
      ("", 3, None, Some 31);
    ]

(* Each frame cut at every length, and with a byte after it, zero and not. *)
let tail_corpus () =
  let cuts f =
    Bytes.cat f (Bytes.make 1 '\000')
    :: Bytes.cat f (Bytes.make 1 '\001')
    :: List.init (Bytes.length f + 1) (fun n -> Bytes.sub f 0 n)
  in
  List.concat_map cuts
    (tail_frames (Bytes.of_string "\x01\xfe\x80\x7f\x00\xff\x10\x33\x99"))

let tail_scan =
  Scan
    {
      label = "scan_tail";
      codec = tail_codec;
      project = tail_values;
      inputs = (fun raw -> raw :: tail_frames raw);
      corpus = tail_corpus;
    }

let param_output name = "param " ^ name

let mix ints =
  List.fold_left (fun a x -> ((a * 31) + x) land 0x3fff_ffff) 0 ints

let elements_outputs name ints =
  [ (name ^ "_len", List.length ints); (name ^ "_sum", mix ints) ]

(* Arrays and repeats: three big-endian 16-bit integers, a closed enum of a
   byte repeated over the bytes [count] gives, records of a byte and a
   constrained 16-bit integer repeated over the bytes [pairs] gives, which
   need not be a whole number of them, and two records of a constrained
   byte. *)
type elems_record = {
  count : Wire.UInt8.t;
  pairs : Wire.UInt8.t;
  words : Wire.UInt16.t list;
  colours : Wire.UInt8.t list;
  points : (Wire.UInt8.t * Wire.UInt16.t) list;
  levels : Wire.UInt8.t list;
  last : Wire.UInt8.t;
}

let elems_codec =
  let open Wire in
  let point =
    Codec.v "ScanElemsPoint"
      (fun x y -> (x, y))
      Codec.
        [
          Field.v "x" uint8 $ fst;
          Field.v "y" uint16be ~where:(fun y -> Expr.(Field.ref y < int 1000))
          $ snd;
        ]
  in
  let level =
    Codec.v "ScanElemsLevel" Fun.id
      Codec.
        [
          Field.v "v" uint8 ~where:(fun v ->
              Expr.(Field.ref v >= int 10 && Field.ref v <= int 100))
          $ Fun.id;
        ]
  in
  let colour =
    enum "ScanElemsColour" [ ("Red", 1); ("Green", 2); ("Blue", 3) ] uint8
  in
  let count = Field.v "count" uint8 and pairs = Field.v "pairs" uint8 in
  Codec.v "ScanElems"
    (fun count pairs words colours points levels last ->
      { count; pairs; words; colours; points; levels; last })
    Codec.
      [
        (count $ fun r -> r.count);
        (pairs $ fun r -> r.pairs);
        (Field.v "words" (array ~len:(int 3) uint16be) $ fun r -> r.words);
        ( Field.repeat "colours" ~size:(Field.ref count) colour $ fun r ->
          r.colours );
        ( Field.repeat "points" ~size:(Field.ref pairs) (codec point) $ fun r ->
          r.points );
        (Field.v "levels" (array ~len:(int 2) (codec level)) $ fun r -> r.levels);
        (Field.v "last" uint8 $ fun r -> r.last);
      ]

let elems_values r =
  let open Wire in
  [
    ("count", UInt8.to_int r.count);
    ("pairs", UInt8.to_int r.pairs);
    ("last", UInt8.to_int r.last);
  ]
  @ elements_outputs "words" (List.map UInt16.to_int r.words)
  @ elements_outputs "colours" (List.map UInt8.to_int r.colours)
  @ elements_outputs "points"
      (List.map
         (fun (x, y) -> mix [ UInt8.to_int x; UInt16.to_int y ])
         r.points)
  @ elements_outputs "levels"
      (List.map (fun v -> mix [ UInt8.to_int v ]) r.levels)

(* The frame of {!elems_codec} of [colours] colours and [points] points, its
   other bytes from [raw], each a value its field accepts. *)
let elems_frame ~raw ~colours ~points =
  let byte k =
    if Bytes.length raw = 0 then 0x5a
    else Bytes.get_uint8 raw (k mod Bytes.length raw)
  in
  let b = Buffer.create 32 in
  Buffer.add_uint8 b colours;
  Buffer.add_uint8 b (3 * points);
  for k = 0 to 5 do
    Buffer.add_uint8 b (byte k)
  done;
  for k = 0 to colours - 1 do
    Buffer.add_uint8 b (1 + (byte (k + 6) mod 3))
  done;
  for k = 0 to points - 1 do
    Buffer.add_uint8 b (byte (k + 7));
    Buffer.add_uint16_be b (byte (k + 8) * 3)
  done;
  Buffer.add_uint8 b (10 + (byte 9 mod 91));
  Buffer.add_uint8 b (10 + (byte 10 mod 91));
  Buffer.add_uint8 b (byte 11);
  Buffer.to_bytes b

(* [f], and [f] with each byte a check or a size reads changed: a count and
   a size of points one more and one less, a colour no case has, a point
   whose integer is too large, a level out of its range. *)
let elems_variants ~colours f =
  let changed at x =
    let g = Bytes.copy f in
    if at >= 0 && at < Bytes.length g then Bytes.set_uint8 g at x;
    g
  in
  let n = Bytes.length f in
  let at k = if k < n then Bytes.get_uint8 f k else 0 in
  let points = 8 + colours in
  [
    f;
    changed 0 (at 0 + 1);
    changed 0 (max 0 (at 0 - 1));
    changed 1 (at 1 + 1);
    changed 1 (max 0 (at 1 - 1));
    changed 1 (at 1 + 3);
    changed 8 0;
    changed 8 4;
    changed (points + 1) 0x03;
    changed (n - 3) 5;
    changed (n - 2) 200;
    changed 1 255;
  ]

let elems_frames raw =
  List.concat_map
    (fun (colours, points) ->
      elems_variants ~colours (elems_frame ~raw ~colours ~points))
    [ (0, 0); (1, 0); (0, 1); (3, 2); (7, 5); (2, 9) ]

(* Each frame cut at every length, and with a byte after it. *)
let elems_corpus () =
  let cuts f =
    Bytes.cat f (Bytes.make 1 '\007')
    :: List.init (Bytes.length f + 1) (fun n -> Bytes.sub f 0 n)
  in
  List.concat_map cuts
    (elems_frames (Bytes.of_string "\x01\xfe\x80\x7f\x00\xff\x10\x33\x99"))

let elems_scan =
  Scan
    {
      label = "scan_elems";
      codec = elems_codec;
      project = elems_values;
      inputs = (fun raw -> raw :: elems_frames raw);
      corpus = elems_corpus;
    }

(* The structured cases whose expressions the Hardcaml decoder does not
   write, and those of fields it does not read. *)
(* {2 A record cut short}

   [Schemas.cut_gated]: a byte count [N], [N] bytes, then a record of 6 bytes
   present where [N] is 0, whose second field is at least 8. Each frame is cut
   at every length, so that the buffer ends inside the optional record, where
   the codec reports the end of input of the record before any check of a
   field it holds. *)
let cut_gated_scan =
  let u16 = Wire.UInt16.to_int in
  let project (n, _, x) =
    ("n", Wire.UInt8.to_int n)
    :: ("x_present", if Option.is_some x then 1 else 0)
    ::
    (match x with
    | Some (a, b, c) -> [ ("x_a", u16 a); ("x_b", u16 b); ("x_c", u16 c) ]
    | None -> [])
  in
  let corpus () =
    List.concat_map
      (fun s ->
        List.init
          (String.length s + 1)
          (fun n -> Bytes.of_string (String.sub s 0 n)))
      [
        "\000\000\001\000\008\000\002";
        "\000\000\001\000\007\000\002";
        "\001\255\000\001\000\008\000\002";
        "\002\255\255";
      ]
  in
  Scan
    {
      label = "scan_cut_gated";
      codec = Schemas.cut_gated;
      project;
      inputs = (fun b -> [ b ]);
      corpus;
    }

let software_only = [ "scan_arith"; "scan_num"; "scan_tail"; "scan_elems" ]

let scan_cases =
  (refined_size_scan :: bit_guard_scans)
  @ [
      scan_words;
      branch_scan;
      small_scan false;
      small_scan true;
      const_region_scan false;
      const_region_scan true;
      optional_scan ~region:false;
      optional_scan ~region:true;
      nested_optional_scan;
      region_in_case_scan;
      region_after_cases_scan;
      Scan
        {
          label = "scan_packet";
          codec = Packet_stack.codec;
          project = packet_values;
          inputs = packet_inputs;
          corpus = packet_corpus;
        };
      Scan
        {
          label = "scan_capture";
          codec = Packet_stack.capture;
          project = capture_values;
          inputs = capture_inputs;
          corpus = capture_corpus;
        };
      arith_scan;
      num_scan;
      tail_scan;
      elems_scan;
      cut_gated_scan;
    ]

let hardware_cases =
  List.filter (fun (Scan c) -> not (List.mem c.label software_only)) scan_cases
