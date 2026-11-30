(* Writes the modules Wire_ocaml generates for the CLCW codec, [clcw], and
   for the Ethernet, IPv4 and TCP or UDP stack, [stack], or their
   interfaces, as its command line names them. [stack] has a fold over the
   IPv4 protocol and the TCP destination port. The committed copies are for
   the OCaml target, whichever compiler builds them. *)

let () =
  let target = `OCaml in
  Wire_ocaml.(
    main
      [
        v ~target Space.clcw_codec;
        v ~target ~name:"stack"
          ~folds:
            [
              (let ipv4 = Wire.Codec.opt_layer Packet_stack.eth_ipv4 in
               fold
                 Wire.Codec.
                   [
                     ipv4 / Packet_stack.ipv4_protocol;
                     ipv4
                     // opt_layer Packet_stack.ipv4_tcp
                     / Packet_stack.tcp_dst_port;
                   ]);
            ]
          Packet_stack.codec;
      ])
