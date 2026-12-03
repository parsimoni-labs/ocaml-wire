(* The header modules of the swap rows: the modules Wire_ocaml generates from
   the codecs of [Headers], or the interpreted form over the same codecs,
   given the generated modules' names: [check] is [View.check] and each
   accessor a [View.get] of its field. *)

module V = Wire.View

module Interpreted = struct
  module Eth = struct
    let check buf ~off = V.check Headers.eth buf ~off
    let ether_type v = V.get v Headers.eth_type
  end

  module Ipv4 = struct
    let check buf ~off = V.check Headers.ipv4 buf ~off
    let ihl v = V.get v Headers.ipv4_ihl
    let flags v = V.get v Headers.ipv4_flags
    let fragment_offset v = V.get v Headers.ipv4_fragment_offset
    let total_length v = V.get v Headers.ipv4_total_length
    let protocol v = V.get v Headers.ipv4_protocol
    let src_addr v = V.get v Headers.ipv4_src
    let dst_addr v = V.get v Headers.ipv4_dst
  end

  module Tcp = struct
    let check buf ~off = V.check Headers.tcp buf ~off
    let data_offset v = V.get v Headers.tcp_data_offset
    let src_port v = V.get v Headers.tcp_src_port
    let dst_port v = V.get v Headers.tcp_dst_port
  end

  module Udp = struct
    let check buf ~off = V.check Headers.udp buf ~off
    let src_port v = V.get v Headers.udp_src_port
    let dst_port v = V.get v Headers.udp_dst_port
  end
end

module Generated = struct
  module Eth = G_eth
  module Ipv4 = G_ipv4
  module Tcp = G_tcp
  module Udp = G_udp
end
