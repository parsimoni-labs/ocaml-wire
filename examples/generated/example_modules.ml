(* The modules Wire_ocaml generates for the CLCW codec, [clcw], and for the
   Ethernet, IPv4 and TCP or UDP stack, [stack], which has a fold over the
   IPv4 protocol and the TCP destination port. The committed copies are for
   the OCaml target, whichever compiler builds them. *)

let all =
  let target = `OCaml in
  Wire_ocaml.
    [
      make ~target Space.clcw_codec;
      make ~target ~name:"stack"
        ~folds:
          [
            (let ipv4 = Wire.Codec.opt_layer Packet_stack.eth_ipv4 in
             Wire_gen.fold
               Wire.Codec.
                 [
                   ipv4 / Packet_stack.ipv4_protocol;
                   ipv4
                   // opt_layer Packet_stack.ipv4_tcp
                   / Packet_stack.tcp_dst_port;
                 ]);
          ]
        Packet_stack.codec;
    ]
