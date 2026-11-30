(** The space packet codec of the README's quick start. *)

open Wire

type packet = {
  version : int;
  type_ : int;
  sec_hdr : int;
  apid : int;
  seq_flags : int;
  seq_count : int;
  data_len : UInt16.t;
}
(** The type for the primary header of a CCSDS space packet. *)

val apid : (int, packet) Codec.field
(** [apid] is the 11-bit APID field of {!type-packet}. *)

val packet : packet Codec.t
(** [packet] is the codec of {!type-packet}. *)
