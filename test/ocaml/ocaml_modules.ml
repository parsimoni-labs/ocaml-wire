(* The modules under test, for the compiler that builds the generator. With
   [WIRE_SIMD=1] in the environment, which the OxCaml rule sets on arm64 or
   amd64, g_lanes has the SIMD lanes of its records. The folds of
   s_capture_step name their fields as [Codec.View.fold] does; the others by
   their paths. *)

(* Every field of [Schemas.nested n]: its tag and the field after its inner
   record, at each level. *)
let nested_paths n =
  let rec level prefix k =
    let path f = prefix ^ f in
    if k <= 1 then [ path "tag"; path "after" ]
    else (path "tag" :: level (prefix ^ "inner.") (k - 1)) @ [ path "after" ]
  in
  level "" n

(* The fields of the folds of s_capture_step. *)
let capture =
  let open Packet_stack in
  let ipv4 = Wire.Codec.opt_layer capture_ipv4
  and ipv6 = Wire.Codec.opt_layer capture_ipv6 in
  Wire.Codec.
    [
      ipv4 / captured_ipv4_protocol;
      ipv4 / captured_ipv4_src;
      ipv4 / captured_ipv4_dst;
      ipv4 // opt_layer captured_ipv4_tcp / tcp_dst_port;
      ipv4 // opt_layer captured_ipv4_udp / udp_header_dst_port;
      ipv6 / ipv6_next_header;
      ipv6 / ipv6_dst3;
    ]

let all =
  let simd = Sys.getenv_opt "WIRE_SIMD" = Some "1" in
  Wire_ocaml.
    [
      make ~name:"g_ipv4" Schemas.ipv4;
      make ~name:"g_ipv4_record" Schemas.ipv4;
      make ~name:"g_mixed_record" Schemas.mixed;
      make ~name:"g_checked"
        ~folds:
          [ Wire_gen.fold_paths [ "version"; "ihl"; "length"; "ttl"; "proto" ] ]
        ~reduces:
          [
            Wire_gen.reduce ~name:"stats" Schemas.checked_stats;
            Wire_gen.reduce ~name:"hash" Schemas.checked_hash;
          ]
        Schemas.checked;
      make ~name:"g_where_bits" Schemas.where_bits;
      make ~name:"g_cut_plain" Schemas.cut_plain;
      make ~name:"g_cut_gated" Schemas.cut_gated;
      make ~name:"g_cut_region" Schemas.cut_region;
      make ~name:"g_mixed" Schemas.mixed;
      make ~name:"g_small" Schemas.small;
      make ~name:"g_tail" Schemas.tail;
      make ~name:"g_eth" Schemas.eth;
      make ~name:"g_wide" Schemas.wide;
      make ~name:"g_signed" Schemas.signed;
      make ~name:"g_flags" Schemas.flags;
      make ~name:"g_unmapped" Schemas.mapped;
      make ~name:"g_unmapped_cases" Schemas.mapped_cases;
      make ~name:"g_defaults" Schemas.defaults;
      make ~name:"g_packed" Schemas.packed;
      make ~name:"g_refined" Schemas.refined;
      make ~name:"g_overflow" Schemas.overflow;
      make ~name:"g_remainder" Schemas.remainder;
      make ~name:"g_lanes" ~simd
        ~reduces:
          [
            Wire_gen.reduce ~name:"stats" Schemas.lanes_stats;
            Wire_gen.reduce ~name:"byte" Schemas.lanes_byte;
            Wire_gen.reduce ~name:"nibbles" Schemas.lanes_nibbles;
            Wire_gen.reduce ~name:"wraps" Schemas.lanes_wraps;
            Wire_gen.reduce ~name:"hash" Schemas.lanes_hash;
          ]
        Schemas.lanes;
      make ~name:"g_tm_frame" ~simd
        ~reduces:[ Wire_gen.reduce ~name:"frame_loss" Space.frame_loss ]
        Space.tm_frame_codec;
      make ~name:"s_sized"
        ~folds:[ Wire_gen.fold_paths [ "n"; "tail" ] ]
        Schemas.sized;
      make ~name:"s_overflow"
        ~folds:[ Wire_gen.fold_paths [ "a"; "hi"; "lo"; "b"; "c" ] ]
        Schemas.overflow;
      make ~name:"s_skipped"
        ~folds:[ Wire_gen.fold_paths [ "n"; "x"; "a"; "b" ] ]
        Schemas.skipped;
      make ~name:"s_tails"
        ~folds:[ Wire_gen.fold_paths [ "tag"; "len" ] ]
        Schemas.tails;
      make ~name:"s_elems"
        ~folds:[ Wire_gen.fold_paths [ "count"; "pairs"; "last" ] ]
        Schemas.elems;
      make ~name:"s_elems_where"
        ~folds:[ Wire_gen.fold_paths [ "named"; "closing" ] ]
        Schemas.elems_where;
      make ~name:"s_elems_nested"
        ~folds:[ Wire_gen.fold_paths [ "rowed"; "final" ] ]
        Schemas.elems_nested;
      make ~name:"s_cases"
        ~folds:
          [
            Wire_gen.fold_paths [ "kind"; "body.case_1"; "last" ];
            Wire_gen.fold_paths ~name:"cases" [ "body"; "mode"; "extra" ];
          ]
        Schemas.cases;
      make ~name:"s_late"
        ~folds:[ Wire_gen.fold_paths [ "body"; "extra"; "last" ] ]
        Schemas.late;
      make ~name:"s_slices"
        ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
        Schemas.slices;
      make ~name:"s_framed"
        ~folds:[ Wire_gen.fold_paths [ "body" ] ]
        Schemas.framed;
      make ~name:"s_texts"
        ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
        Schemas.texts;
      make ~name:"s_literals"
        ~folds:[ Wire_gen.fold_paths [ "body" ] ]
        Schemas.literals;
      make ~name:"s_sized_by" Schemas.sized_by;
      make ~name:"s_params" Schemas.params;
      make ~name:"s_huge"
        ~folds:[ Wire_gen.fold_paths [ "flag"; "tail" ] ]
        Schemas.huge;
      make ~name:"s_nested"
        ~folds:[ Wire_gen.fold_paths (nested_paths 12) ]
        (Schemas.nested 12);
      make ~name:"s_capture" Packet_stack.capture;
      make ~name:"s_capture_step"
        ~folds:[ Wire_gen.fold capture; Wire_gen.fold ~name:"classify" capture ]
        Packet_stack.capture;
      make ~name:"g_mapped" Schemas.mapped
        ~maps:
          [
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
            Wire_gen.map "Schemas.flag_bit" ~typ:"bool" Schemas.flag_bit;
          ];
      make ~name:"g_mapped_held" Schemas.mapped_held
        ~folds:[ Wire_gen.fold_paths [ "on"; "opt"; "inner.port" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      make ~name:"g_kind_sized" Schemas.kind_sized
        ~folds:[ Wire_gen.fold_paths [ "kind"; "len"; "port" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      make ~name:"g_mapped_cases" Schemas.mapped_cases
        ~folds:[ Wire_gen.fold_paths [ "tag"; "msg"; "len" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      make ~name:"g_mapped_tags" Schemas.mapped_tags
        ~folds:[ Wire_gen.fold_paths [ "kind"; "alt" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.shifted" ~typ:"int" Schemas.shifted;
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
          ];
      make ~name:"g_folded_tags" Schemas.folded_tags
        ~maps:
          [
            Wire_gen.map "Schemas.folded" ~typ:"int" Schemas.folded;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
          ];
      make ~name:"g_wide_tags"
        ~folds:[ Wire_gen.fold_paths [ "signed"; "last" ] ]
        Schemas.wide_tags;
      make ~name:"g_mapped_elems" Schemas.mapped_elems
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
    ]
