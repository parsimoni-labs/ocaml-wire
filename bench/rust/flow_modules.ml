(* The modules Wire_ocaml writes for the benchmark: g_selected, the module
   of [Packet_stack.codec] whose fold hands out the fields the checksum reads;
   g_flow, that of [Packet_stack.capture] whose fold hands out the flow
   classifier's; g_capture, that of [Packet_stack.capture] with no fold,
   whose views the check/view row reads; and g_eth, g_ipv4, g_ipv6, g_tcp and
   g_udp, those of [Headers]. *)

let checksum =
  let open Packet_stack in
  let ipv4 = Wire.Codec.opt_layer eth_ipv4 in
  let tcp = Wire.Codec.(ipv4 // opt_layer ipv4_tcp)
  and udp = Wire.Codec.(ipv4 // opt_layer ipv4_udp) in
  Wire_ocaml.fold
    Wire.Codec.
      [
        eth_ether_type;
        ipv4 / ipv4_src;
        ipv4 / ipv4_dst;
        ipv4 / ipv4_ttl;
        ipv4 / ipv4_protocol;
        ipv4 / ipv4_total_length;
        tcp / tcp_src_port;
        tcp / tcp_dst_port;
        tcp / tcp_seq;
        tcp / tcp_ack;
        tcp / tcp_window;
        tcp / tcp_flags;
        tcp / tcp_data_offset;
        udp / udp_src_port;
        udp / udp_dst_port;
        udp / udp_length_field;
      ]

let flow =
  let open Packet_stack in
  let ipv4 = Wire.Codec.opt_layer capture_ipv4
  and ipv6 = Wire.Codec.opt_layer capture_ipv6 in
  let tcp4 = Wire.Codec.(ipv4 // opt_layer captured_ipv4_tcp)
  and udp4 = Wire.Codec.(ipv4 // opt_layer captured_ipv4_udp)
  and tcp6 = Wire.Codec.(ipv6 // opt_layer ipv6_tcp)
  and udp6 = Wire.Codec.(ipv6 // opt_layer ipv6_udp) in
  Wire_ocaml.fold
    Wire.Codec.
      [
        ipv4 / captured_ipv4_total_length;
        ipv4 / captured_ipv4_protocol;
        ipv4 / captured_ipv4_src;
        ipv4 / captured_ipv4_dst;
        tcp4 / tcp_src_port;
        tcp4 / tcp_dst_port;
        udp4 / udp_header_src_port;
        udp4 / udp_header_dst_port;
        ipv6 / ipv6_payload_length;
        ipv6 / ipv6_next_header;
        ipv6 / ipv6_src0;
        ipv6 / ipv6_src1;
        ipv6 / ipv6_src2;
        ipv6 / ipv6_src3;
        ipv6 / ipv6_dst0;
        ipv6 / ipv6_dst1;
        ipv6 / ipv6_dst2;
        ipv6 / ipv6_dst3;
        tcp6 / tcp_src_port;
        tcp6 / tcp_dst_port;
        udp6 / udp_header_src_port;
        udp6 / udp_header_dst_port;
      ]

let all =
  Wire_ocaml.
    [
      v ~name:"g_selected" ~folds:[ checksum ] Packet_stack.codec;
      v ~name:"g_flow" ~folds:[ flow ] Packet_stack.capture;
      v ~name:"g_capture" Packet_stack.capture;
      v ~name:"g_eth" Headers.eth;
      v ~name:"g_ipv4" Headers.ipv4;
      v ~name:"g_ipv6" Headers.ipv6;
      v ~name:"g_tcp" Headers.tcp;
      v ~name:"g_udp" Headers.udp;
    ]
