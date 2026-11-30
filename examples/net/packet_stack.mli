(** One bounded Ethernet / IPv4 / TCP or UDP stack. Options and payloads are
    zero-copy slices. IPv4 fragments expose no transport header. *)

open Wire

type tcp = {
  src_port : UInt16.t;
  dst_port : UInt16.t;
  seq : UInt32.t;
  ack : UInt32.t;
  data_offset : int;
  reserved : int;
  flags : int;
  window : UInt16.t;
  checksum : UInt16.t;
  urgent : UInt16.t;
  options : Bytesrw.Bytes.Slice.t;
}

type udp = {
  src_port : UInt16.t;
  dst_port : UInt16.t;
  length : UInt16.t;
  checksum : UInt16.t;
  payload : Bytesrw.Bytes.Slice.t;
}

type ipv4 = {
  version : int;
  ihl : int;
  dscp : int;
  ecn : int;
  total_length : UInt16.t;
  identification : UInt16.t;
  flags : int;
  fragment_offset : int;
  ttl : UInt8.t;
  protocol : UInt8.t;
  checksum : UInt16.t;
  src : UInt32.t;
  dst : UInt32.t;
  options : Bytesrw.Bytes.Slice.t;
  tcp : tcp option;
  udp : udp option;
  opaque : Bytesrw.Bytes.Slice.t option;
}

type t = {
  dst : Bytesrw.Bytes.Slice.t;
  src : Bytesrw.Bytes.Slice.t;
  ether_type : UInt16.t;
  ipv4 : ipv4 option;
}

val tcp : tcp Codec.t
(** TCP prefix and options, sized by its data offset. *)

val udp : udp Codec.t
(** UDP header and payload, sized by its length. *)

val ipv4 : ipv4 Codec.t
(** IPv4 header, options and a payload region bounded by total_length. *)

val codec : t Codec.t
(** Ethernet II with IPv4 selected by EtherType; other EtherTypes stop after the
    Ethernet header. Unknown IPv4 protocols and fragments retain an opaque
    payload. Ethernet padding after the IPv4 total length is accepted. *)

(** {1:fields Fields}

    The fields the cross-language benchmark reads through checked views. *)

val tcp_src_port : (UInt16.t, tcp) Codec.field
(** The TCP source port. *)

val tcp_dst_port : (UInt16.t, tcp) Codec.field
(** The TCP destination port. *)

val tcp_seq : (UInt32.t, tcp) Codec.field
(** The TCP sequence number. *)

val tcp_ack : (UInt32.t, tcp) Codec.field
(** The TCP acknowledgment number. *)

val tcp_data_offset : (int, tcp) Codec.field
(** The TCP header length, in 32-bit words. *)

val tcp_flags : (int, tcp) Codec.field
(** The TCP flags. *)

val tcp_window : (UInt16.t, tcp) Codec.field
(** The TCP window. *)

val udp_src_port : (UInt16.t, udp) Codec.field
(** The UDP source port. *)

val udp_dst_port : (UInt16.t, udp) Codec.field
(** The UDP destination port. *)

val udp_length_field : (UInt16.t, udp) Codec.field
(** The UDP length, header included. *)

val ipv4_total_length : (UInt16.t, ipv4) Codec.field
(** The IPv4 total length, header included. *)

val ipv4_ttl : (UInt8.t, ipv4) Codec.field
(** The IPv4 time to live. *)

val ipv4_protocol : (UInt8.t, ipv4) Codec.field
(** The IPv4 protocol. *)

val ipv4_src : (UInt32.t, ipv4) Codec.field
(** The IPv4 source address. *)

val ipv4_dst : (UInt32.t, ipv4) Codec.field
(** The IPv4 destination address. *)

val ipv4_tcp : (tcp option, ipv4) Codec.field
(** The TCP header, present in an unfragmented packet of protocol 6. *)

val ipv4_udp : (udp option, ipv4) Codec.field
(** The UDP header, present in an unfragmented packet of protocol 17. *)

val eth_ether_type : (UInt16.t, t) Codec.field
(** The EtherType. *)

val eth_ipv4 : (ipv4 option, t) Codec.field
(** The IPv4 packet, present when the EtherType is 0x0800. *)

val pp : Format.formatter -> t -> unit
(** Display the selected network and transport layers. *)

(** {1 Captures}

    A capture keeps the first bytes of each packet, and a header-only one such
    as a MAWI trace leaves the IPv4 total length, the IPv6 payload length and
    the UDP length running past them. {!capture} bounds every layer by the bytes
    captured: each length field is read, and must cover its header where it
    counts one, but bounds no region. *)

type udp_header = {
  src_port : UInt16.t;
  dst_port : UInt16.t;
  length : UInt16.t;
  checksum : UInt16.t;
}

val udp_header : udp_header Codec.t
(** The UDP header, with a length of at least 8. *)

type captured_ipv4 = {
  version : int;
  ihl : int;
  dscp : int;
  ecn : int;
  total_length : UInt16.t;
  identification : UInt16.t;
  flags : int;
  fragment_offset : int;
  ttl : UInt8.t;
  protocol : UInt8.t;
  checksum : UInt16.t;
  src : UInt32.t;
  dst : UInt32.t;
  options : Bytesrw.Bytes.Slice.t;
  tcp : tcp option;
  udp : udp_header option;
}

val captured_ipv4 : captured_ipv4 Codec.t
(** The IPv4 header and options, then the TCP or UDP header of a packet that is
    not a fragment. The total length covers the header and bounds nothing. *)

type ipv6 = {
  version : int;
  traffic_class : int;
  flow_label : int;
  payload_length : UInt16.t;
  next_header : UInt8.t;
  hop_limit : UInt8.t;
  src0 : UInt32.t;
  src1 : UInt32.t;
  src2 : UInt32.t;
  src3 : UInt32.t;
  dst0 : UInt32.t;
  dst1 : UInt32.t;
  dst2 : UInt32.t;
  dst3 : UInt32.t;
  tcp : tcp option;
  udp : udp_header option;
}

val ipv6 : ipv6 Codec.t
(** The fixed IPv6 header (RFC 8200), each address as four 32-bit words from the
    most significant, then the TCP or UDP header its next header names. An
    extension header ends the walk: no transport header is read. *)

type capture = {
  dst : Bytesrw.Bytes.Slice.t;
  src : Bytesrw.Bytes.Slice.t;
  ether_type : UInt16.t;
  ipv4 : captured_ipv4 option;
  ipv6 : ipv6 option;
}

val capture : capture Codec.t
(** Ethernet II with IPv4 or IPv6 selected by EtherType, each layer bounded by
    the bytes captured. Bytes after the transport header are accepted. *)

(** {2 Capture fields}

    The fields of the capture codecs, which name them to a fold. *)

val udp_header_src_port : (UInt16.t, udp_header) Codec.field
(** The UDP source port. *)

val udp_header_dst_port : (UInt16.t, udp_header) Codec.field
(** The UDP destination port. *)

val captured_ipv4_total_length : (UInt16.t, captured_ipv4) Codec.field
(** The IPv4 total length. *)

val captured_ipv4_protocol : (UInt8.t, captured_ipv4) Codec.field
(** The IPv4 protocol. *)

val captured_ipv4_src : (UInt32.t, captured_ipv4) Codec.field
(** The IPv4 source address. *)

val captured_ipv4_dst : (UInt32.t, captured_ipv4) Codec.field
(** The IPv4 destination address. *)

val captured_ipv4_tcp : (tcp option, captured_ipv4) Codec.field
(** The TCP header of an IPv4 packet that is not a fragment. *)

val captured_ipv4_udp : (udp_header option, captured_ipv4) Codec.field
(** The UDP header of an IPv4 packet that is not a fragment. *)

val ipv6_payload_length : (UInt16.t, ipv6) Codec.field
(** The IPv6 payload length. *)

val ipv6_next_header : (UInt8.t, ipv6) Codec.field
(** The IPv6 next header. *)

val ipv6_src0 : (UInt32.t, ipv6) Codec.field
(** The most significant word of the IPv6 source address. *)

val ipv6_src1 : (UInt32.t, ipv6) Codec.field
(** The second word of the IPv6 source address. *)

val ipv6_src2 : (UInt32.t, ipv6) Codec.field
(** The third word of the IPv6 source address. *)

val ipv6_src3 : (UInt32.t, ipv6) Codec.field
(** The least significant word of the IPv6 source address. *)

val ipv6_dst0 : (UInt32.t, ipv6) Codec.field
(** The most significant word of the IPv6 destination address. *)

val ipv6_dst1 : (UInt32.t, ipv6) Codec.field
(** The second word of the IPv6 destination address. *)

val ipv6_dst2 : (UInt32.t, ipv6) Codec.field
(** The third word of the IPv6 destination address. *)

val ipv6_dst3 : (UInt32.t, ipv6) Codec.field
(** The least significant word of the IPv6 destination address. *)

val ipv6_tcp : (tcp option, ipv6) Codec.field
(** The TCP header of an IPv6 packet. *)

val ipv6_udp : (udp_header option, ipv6) Codec.field
(** The UDP header of an IPv6 packet. *)

val capture_ether_type : (UInt16.t, capture) Codec.field
(** The EtherType. *)

val capture_ipv4 : (captured_ipv4 option, capture) Codec.field
(** The IPv4 layer, present when the EtherType is 0x0800. *)

val capture_ipv6 : (ipv6 option, capture) Codec.field
(** The IPv6 layer, present when the EtherType is 0x86dd. *)
