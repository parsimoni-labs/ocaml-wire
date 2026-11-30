(* The header modules of the swap rows: the modules Wire_ocaml generates from
   the codecs of [Headers], or the interpreted form over the same codecs,
   given the generated modules' names as doc/api.mld shows: the same check,
   which answers a view or the codec's error, and accessors of the view, each
   field resolved once, when first read, so that the program starts where the
   interpreted views are not yet implemented. *)

module V = Wire.Codec.View

module Interpreted = struct
  (* A view of the interpreted form with the buffer it was checked in. *)
  type 'r view = View : 'b Wire.Buf.t * ('b, 'r) V.t -> 'r view

  let check c buf ~off =
    let (Wire.Buf.Any b) = Wire.Buf.v buf in
    let k = V.check c b ~off in
    if V.is_ok k then Ok (View (b, V.get k))
    else
      match Wire.Codec.validate c buf ~off with
      | Error e -> Error e
      | Ok () -> invalid_arg "Swap: the check refused what validate accepts"

  let read f (View (b, v)) = V.read b v (Lazy.force f)

  module Eth = struct
    let type_ = lazy (V.field Headers.eth Headers.eth_type)
    let check buf ~off = check Headers.eth buf ~off
    let ether_type v = read type_ v
  end

  module Ipv4 = struct
    let ihl_ = lazy (V.field Headers.ipv4 Headers.ipv4_ihl)
    let flags_ = lazy (V.field Headers.ipv4 Headers.ipv4_flags)

    let fragment_offset_ =
      lazy (V.field Headers.ipv4 Headers.ipv4_fragment_offset)

    let total_length_ = lazy (V.field Headers.ipv4 Headers.ipv4_total_length)
    let protocol_ = lazy (V.field Headers.ipv4 Headers.ipv4_protocol)
    let src_ = lazy (V.field Headers.ipv4 Headers.ipv4_src)
    let dst_ = lazy (V.field Headers.ipv4 Headers.ipv4_dst)
    let check buf ~off = check Headers.ipv4 buf ~off
    let ihl v = read ihl_ v
    let flags v = read flags_ v
    let fragment_offset v = read fragment_offset_ v
    let total_length v = read total_length_ v
    let protocol v = read protocol_ v
    let src_addr v = read src_ v
    let dst_addr v = read dst_ v
  end

  module Tcp = struct
    let data_offset_ = lazy (V.field Headers.tcp Headers.tcp_data_offset)
    let src_port_ = lazy (V.field Headers.tcp Headers.tcp_src_port)
    let dst_port_ = lazy (V.field Headers.tcp Headers.tcp_dst_port)
    let check buf ~off = check Headers.tcp buf ~off
    let data_offset v = read data_offset_ v
    let src_port v = read src_port_ v
    let dst_port v = read dst_port_ v
  end

  module Udp = struct
    let src_port_ = lazy (V.field Headers.udp Headers.udp_src_port)
    let dst_port_ = lazy (V.field Headers.udp Headers.udp_dst_port)
    let check buf ~off = check Headers.udp buf ~off
    let src_port v = read src_port_ v
    let dst_port v = read dst_port_ v
  end
end

module Generated = struct
  module Eth = G_eth
  module Ipv4 = G_ipv4
  module Tcp = G_tcp
  module Udp = G_udp
end
