(** The modules the application benchmarks generate, which their generator
    writes and fuzz/diff/fstar checks for every language. *)

val frame_loss : Wire_gen.reduce
(** [frame_loss] is the reduction {!Space.frame_loss} of the TM frame modules.
*)

val packets_hash : Wire_gen.reduce
(** [packets_hash] is the reduction {!Gateway_workload.packets_hash} of the
    space packet modules. *)

val all : Wire_ocaml.t list
(** [all] is g_space_packet, g_whole_packet, g_tm_frame, g_itch and g_ouch. *)
