(** The modules the cross-language benchmark generates, which its generator
    writes and fuzz/diff/fstar checks for every language. *)

val all : Wire_ocaml.t list
(** [all] is g_selected, g_flow, g_capture, g_eth, g_ipv4, g_ipv6, g_tcp and
    g_udp. *)
