(** Schemas of the differential tests against the EverParse C parsers. *)

type simple_header = {
  version : Wire.UInt8.t;
  length : Wire.UInt16.t;
  flags : Wire.UInt8.t;
}
(** The type for a header of a version, a length and flags. *)

val simple_header_codec : simple_header Wire.Codec.t
(** [simple_header_codec] is the codec of {!simple_header}. *)

val simple_header_struct : Wire.Private.Everparse.Raw.struct_
(** [simple_header_struct] is the 3D struct of {!simple_header_codec}. *)

val simple_header_module : Wire.Private.Everparse.Raw.module_
(** [simple_header_module] is the 3D module of {!simple_header_struct}. *)

type constrained_packet = { type_ : Wire.UInt8.t; length : Wire.UInt16.t }
(** The type for a packet of a type and a length. *)

val constrained_packet_codec : constrained_packet Wire.Codec.t
(** [constrained_packet_codec] is the codec of {!constrained_packet}. *)

val constrained_packet_module : Wire.Private.Everparse.Raw.module_
(** [constrained_packet_module] is the 3D module of {!constrained_packet_codec}.
*)
