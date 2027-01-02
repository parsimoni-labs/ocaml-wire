open Wire

type eth = string * string * UInt16.t

let eth_type = Codec.(Field.make "ether_type" uint16be $ fun (_, _, x) -> x)

let eth =
  Codec.make "Ethernet"
    (fun dst src ty -> (dst, src, ty))
    Codec.
      [
        (Field.make "dst" (byte_array ~size:(int 6)) $ fun (x, _, _) -> x);
        (Field.make "src" (byte_array ~size:(int 6)) $ fun (_, x, _) -> x);
        eth_type;
      ]

type ipv4 =
  int
  * int
  * int
  * int
  * UInt16.t
  * UInt16.t
  * int
  * int
  * UInt8.t
  * UInt8.t
  * UInt16.t
  * UInt32.t
  * UInt32.t

let ipv4_ihl =
  Codec.(
    Field.make "ihl" (bits ~width:4 U8) ~where:(fun self ->
        Expr.(Field.ref self >= int 5))
    $ fun (_, x, _, _, _, _, _, _, _, _, _, _, _) -> x)

let ipv4_flags =
  Codec.(
    Field.make "flags" (bits ~width:3 U16be)
    $ fun (_, _, _, _, _, _, x, _, _, _, _, _, _) -> x)

let ipv4_fragment_offset =
  Codec.(
    Field.make "fragment_offset" (bits ~width:13 U16be)
    $ fun (_, _, _, _, _, _, _, x, _, _, _, _, _) -> x)

let ipv4_total_length =
  Codec.(
    Field.make "total_length" uint16be ~where:(fun self ->
        Expr.(Field.ref self >= int 20))
    $ fun (_, _, _, _, x, _, _, _, _, _, _, _, _) -> x)

let ipv4_ttl =
  Codec.(
    Field.make "ttl" uint8 $ fun (_, _, _, _, _, _, _, _, x, _, _, _, _) -> x)

let ipv4_protocol =
  Codec.(
    Field.make "protocol" uint8 $ fun (_, _, _, _, _, _, _, _, _, x, _, _, _) ->
    x)

let ipv4_src =
  Codec.(
    Field.make "src_addr" uint32be
    $ fun (_, _, _, _, _, _, _, _, _, _, _, x, _) -> x)

let ipv4_dst =
  Codec.(
    Field.make "dst_addr" uint32be
    $ fun (_, _, _, _, _, _, _, _, _, _, _, _, x) -> x)

let ipv4 =
  Codec.make "IPv4"
    (fun v ihl dscp ecn len id flags frag ttl proto sum src dst ->
      (v, ihl, dscp, ecn, len, id, flags, frag, ttl, proto, sum, src, dst))
    Codec.
      [
        ( Field.make "version" (bits ~width:4 U8) ~where:(fun self ->
              Expr.(Field.ref self = int 4))
        $ fun (x, _, _, _, _, _, _, _, _, _, _, _, _) -> x );
        ipv4_ihl;
        ( Field.make "dscp" (bits ~width:6 U8)
        $ fun (_, _, x, _, _, _, _, _, _, _, _, _, _) -> x );
        ( Field.make "ecn" (bits ~width:2 U8)
        $ fun (_, _, _, x, _, _, _, _, _, _, _, _, _) -> x );
        ipv4_total_length;
        ( Field.make "identification" uint16be
        $ fun (_, _, _, _, _, x, _, _, _, _, _, _, _) -> x );
        ipv4_flags;
        ipv4_fragment_offset;
        ipv4_ttl;
        ipv4_protocol;
        ( Field.make "header_checksum" uint16be
        $ fun (_, _, _, _, _, _, _, _, _, _, x, _, _) -> x );
        ipv4_src;
        ipv4_dst;
      ]

type tcp =
  UInt16.t
  * UInt16.t
  * UInt32.t
  * UInt32.t
  * int
  * int
  * int
  * UInt16.t
  * UInt16.t
  * UInt16.t

let tcp_src_port =
  Codec.(
    Field.make "src_port" uint16be $ fun (x, _, _, _, _, _, _, _, _, _) -> x)

let tcp_dst_port =
  Codec.(
    Field.make "dst_port" uint16be $ fun (_, x, _, _, _, _, _, _, _, _) -> x)

let tcp_seq =
  Codec.(Field.make "seq" uint32be $ fun (_, _, x, _, _, _, _, _, _, _) -> x)

let tcp_ack =
  Codec.(Field.make "ack" uint32be $ fun (_, _, _, x, _, _, _, _, _, _) -> x)

let tcp_data_offset =
  Codec.(
    Field.make "data_offset" (bits ~width:4 U16be) ~where:(fun self ->
        Expr.(Field.ref self >= int 5))
    $ fun (_, _, _, _, x, _, _, _, _, _) -> x)

let tcp_flags =
  Codec.(
    Field.make "flags" (bits ~width:9 U16be)
    $ fun (_, _, _, _, _, _, x, _, _, _) -> x)

let tcp_window =
  Codec.(Field.make "window" uint16be $ fun (_, _, _, _, _, _, _, x, _, _) -> x)

let tcp =
  Codec.make "TCP"
    (fun sp dp seq ack off res flags win sum urg ->
      (sp, dp, seq, ack, off, res, flags, win, sum, urg))
    Codec.
      [
        tcp_src_port;
        tcp_dst_port;
        tcp_seq;
        tcp_ack;
        tcp_data_offset;
        ( Field.make "reserved" (bits ~width:3 U16be)
        $ fun (_, _, _, _, _, x, _, _, _, _) -> x );
        tcp_flags;
        tcp_window;
        ( Field.make "checksum" uint16be $ fun (_, _, _, _, _, _, _, _, x, _) ->
          x );
        ( Field.make "urgent_ptr" uint16be
        $ fun (_, _, _, _, _, _, _, _, _, x) -> x );
      ]

type udp = UInt16.t * UInt16.t * UInt16.t * UInt16.t

let udp_src_port =
  Codec.(Field.make "src_port" uint16be $ fun (x, _, _, _) -> x)

let udp_dst_port =
  Codec.(Field.make "dst_port" uint16be $ fun (_, x, _, _) -> x)

let udp_length =
  Codec.(
    Field.make "length" uint16be ~where:(fun self ->
        Expr.(Field.ref self >= int 8))
    $ fun (_, _, x, _) -> x)

let udp =
  Codec.make "UDP"
    (fun sp dp len sum -> (sp, dp, len, sum))
    Codec.
      [
        udp_src_port;
        udp_dst_port;
        udp_length;
        (Field.make "checksum" uint16be $ fun (_, _, _, x) -> x);
      ]

type ipv6 = {
  version : int;
  traffic_class : int;
  flow_label : int;
  payload_length : UInt16.t;
  next_header : UInt8.t;
  hop_limit : UInt8.t;
  src : UInt32.t * UInt32.t * UInt32.t * UInt32.t;
  dst : UInt32.t * UInt32.t * UInt32.t * UInt32.t;
}

let ipv6 =
  let word label f = Codec.(Field.make label uint32be $ f) in
  Codec.make "IPv6"
    (fun version traffic_class flow_label payload_length next_header hop_limit
         s0 s1 s2 s3 d0 d1 d2 d3 ->
      {
        version;
        traffic_class;
        flow_label;
        payload_length;
        next_header;
        hop_limit;
        src = (s0, s1, s2, s3);
        dst = (d0, d1, d2, d3);
      })
    Codec.
      [
        ( Field.make "version" (bits ~width:4 U32be) ~where:(fun self ->
              Expr.(Field.ref self = int 6))
        $ fun r -> r.version );
        ( Field.make "traffic_class" (bits ~width:8 U32be) $ fun r ->
          r.traffic_class );
        (Field.make "flow_label" (bits ~width:20 U32be) $ fun r -> r.flow_label);
        (Field.make "payload_length" uint16be $ fun r -> r.payload_length);
        (Field.make "next_header" uint8 $ fun r -> r.next_header);
        (Field.make "hop_limit" uint8 $ fun r -> r.hop_limit);
        word "src0" (fun { src = x, _, _, _; _ } -> x);
        word "src1" (fun { src = _, x, _, _; _ } -> x);
        word "src2" (fun { src = _, _, x, _; _ } -> x);
        word "src3" (fun { src = _, _, _, x; _ } -> x);
        word "dst0" (fun { dst = x, _, _, _; _ } -> x);
        word "dst1" (fun { dst = _, x, _, _; _ } -> x);
        word "dst2" (fun { dst = _, _, x, _; _ } -> x);
        word "dst3" (fun { dst = _, _, _, x; _ } -> x);
      ]
