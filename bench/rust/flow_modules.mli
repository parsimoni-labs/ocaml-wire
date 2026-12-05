(** The modules the cross-language benchmark generates, which its generator
    writes and fuzz/diff/fstar checks for every language. *)

val checksum : Packet_stack.t Wire_ocaml.fold
(** [checksum] is the fold of the fields the checksum reads, of
    [Packet_stack.codec]: a field under a layer is an option, [None] where the
    layer is absent. *)

val flow : Packet_stack.capture Wire_ocaml.fold
(** [flow] is the fold of the fields the flow classifier reads, of
    [Packet_stack.capture]. *)

val all : Wire_ocaml.t list
(** [all] is g_selected, g_flow, g_capture, g_eth, g_ipv4, g_ipv6, g_tcp and
    g_udp. *)
