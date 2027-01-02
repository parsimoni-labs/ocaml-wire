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
      v ~name:"g_ipv4" Schemas.ipv4;
      v ~name:"g_ipv4_record" Schemas.ipv4;
      v ~name:"g_mixed_record" Schemas.mixed;
      v ~name:"g_checked"
        ~folds:
          [ Wire_gen.fold_paths [ "version"; "ihl"; "length"; "ttl"; "proto" ] ]
        ~reduces:
          [
            Wire_gen.reduce ~name:"stats" Schemas.checked_stats;
            Wire_gen.reduce ~name:"hash" Schemas.checked_hash;
          ]
        Schemas.checked;
      v ~name:"g_where_bits" Schemas.where_bits;
      v ~name:"g_cut_plain" Schemas.cut_plain;
      v ~name:"g_cut_gated" Schemas.cut_gated;
      v ~name:"g_cut_region" Schemas.cut_region;
      v ~name:"g_mixed" Schemas.mixed;
      v ~name:"g_small" Schemas.small;
      v ~name:"g_tail" Schemas.tail;
      v ~name:"g_eth" Schemas.eth;
      v ~name:"g_wide" Schemas.wide;
      v ~name:"g_signed" Schemas.signed;
      v ~name:"g_flags" Schemas.flags;
      v ~name:"g_unmapped" Schemas.mapped;
      v ~name:"g_unmapped_cases" Schemas.mapped_cases;
      v ~name:"g_defaults" Schemas.defaults;
      v ~name:"g_packed" Schemas.packed;
      v ~name:"g_refined" Schemas.refined;
      v ~name:"g_overflow" Schemas.overflow;
      v ~name:"g_remainder" Schemas.remainder;
      v ~name:"g_lanes" ~simd
        ~reduces:
          [
            Wire_gen.reduce ~name:"stats" Schemas.lanes_stats;
            Wire_gen.reduce ~name:"byte" Schemas.lanes_byte;
            Wire_gen.reduce ~name:"nibbles" Schemas.lanes_nibbles;
            Wire_gen.reduce ~name:"wraps" Schemas.lanes_wraps;
            Wire_gen.reduce ~name:"hash" Schemas.lanes_hash;
          ]
        Schemas.lanes;
      v ~name:"g_tm_frame" ~simd
        ~reduces:[ Wire_gen.reduce ~name:"frame_loss" Space.frame_loss ]
        Space.tm_frame_codec;
      v ~name:"s_sized"
        ~folds:[ Wire_gen.fold_paths [ "n"; "tail" ] ]
        Schemas.sized;
      v ~name:"s_overflow"
        ~folds:[ Wire_gen.fold_paths [ "a"; "hi"; "lo"; "b"; "c" ] ]
        Schemas.overflow;
      v ~name:"s_skipped"
        ~folds:[ Wire_gen.fold_paths [ "n"; "x"; "a"; "b" ] ]
        Schemas.skipped;
      v ~name:"s_tails"
        ~folds:[ Wire_gen.fold_paths [ "tag"; "len" ] ]
        Schemas.tails;
      v ~name:"s_elems"
        ~folds:[ Wire_gen.fold_paths [ "count"; "pairs"; "last" ] ]
        Schemas.elems;
      v ~name:"s_elems_where"
        ~folds:[ Wire_gen.fold_paths [ "named"; "closing" ] ]
        Schemas.elems_where;
      v ~name:"s_elems_nested"
        ~folds:[ Wire_gen.fold_paths [ "rowed"; "final" ] ]
        Schemas.elems_nested;
      v ~name:"s_cases"
        ~folds:
          [
            Wire_gen.fold_paths [ "kind"; "body.case_1"; "last" ];
            Wire_gen.fold_paths ~name:"cases" [ "body"; "mode"; "extra" ];
          ]
        Schemas.cases;
      v ~name:"s_late"
        ~folds:[ Wire_gen.fold_paths [ "body"; "extra"; "last" ] ]
        Schemas.late;
      v ~name:"s_slices"
        ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
        Schemas.slices;
      v ~name:"s_framed"
        ~folds:[ Wire_gen.fold_paths [ "body" ] ]
        Schemas.framed;
      v ~name:"s_texts"
        ~folds:[ Wire_gen.fold_paths [ "body"; "last" ] ]
        Schemas.texts;
      v ~name:"s_literals"
        ~folds:[ Wire_gen.fold_paths [ "body" ] ]
        Schemas.literals;
      v ~name:"s_sized_by" Schemas.sized_by;
      v ~name:"s_params" Schemas.params;
      v ~name:"s_huge"
        ~folds:[ Wire_gen.fold_paths [ "flag"; "tail" ] ]
        Schemas.huge;
      v ~name:"s_nested"
        ~folds:[ Wire_gen.fold_paths (nested_paths 12) ]
        (Schemas.nested 12);
      v ~name:"s_capture" Packet_stack.capture;
      v ~name:"s_capture_step"
        ~folds:[ Wire_gen.fold capture; Wire_gen.fold ~name:"classify" capture ]
        Packet_stack.capture;
      v ~name:"g_mapped" Schemas.mapped
        ~maps:
          [
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
            Wire_gen.map "Schemas.flag_bit" ~typ:"bool" Schemas.flag_bit;
          ];
      v ~name:"g_mapped_held" Schemas.mapped_held
        ~folds:[ Wire_gen.fold_paths [ "on"; "opt"; "inner.port" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      v ~name:"g_kind_sized" Schemas.kind_sized
        ~folds:[ Wire_gen.fold_paths [ "kind"; "len"; "port" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      v ~name:"g_mapped_cases" Schemas.mapped_cases
        ~folds:[ Wire_gen.fold_paths [ "tag"; "msg"; "len" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
      v ~name:"g_mapped_tags" Schemas.mapped_tags
        ~folds:[ Wire_gen.fold_paths [ "kind"; "alt" ] ]
        ~maps:
          [
            Wire_gen.map "Schemas.shifted" ~typ:"int" Schemas.shifted;
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
          ];
      v ~name:"g_folded_tags" Schemas.folded_tags
        ~maps:
          [
            Wire_gen.map "Schemas.folded" ~typ:"int" Schemas.folded;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
          ];
      v ~name:"g_wide_tags"
        ~folds:[ Wire_gen.fold_paths [ "signed"; "last" ] ]
        Schemas.wide_tags;
      v ~name:"g_mapped_elems" Schemas.mapped_elems
        ~maps:
          [
            Wire_gen.map "Schemas.raising_kind" ~typ:"int" Schemas.raising_kind;
            Wire_gen.map "Schemas.u16be_int" ~typ:"int" Schemas.u16be_int;
            Wire_gen.map "Schemas.i32be_int" ~typ:"int32" Schemas.i32be_int;
            Wire_gen.map "Schemas.proto_lookup" ~typ:"[ `Icmp | `Tcp | `Udp ]"
              Schemas.proto_lookup;
          ];
    ]
