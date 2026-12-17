(** The packet-stack codec in hardware, as the synthesis scripts measure it. *)

val circuit : unit -> Hardcaml.Circuit.t
(** The 64-byte parser, its registered ready/valid flow and checksum sink. *)

val contribution : Wire_hardcaml.t -> Hardcaml.Signal.t
(** The per-frame benchmark checksum before accumulation. *)
