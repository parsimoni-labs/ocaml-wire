(** Generate .3d files for differential testing schemas. *)

let () =
  let struct_name =
    Wire.Private.Everparse.Raw.struct_name Schema.simple_header_struct
  in
  assert (struct_name = "SimpleHeader");
  Wire.Private.Everparse.Raw.to_3d_file "SimpleHeader.3d"
    Schema.simple_header_module;
  Wire.Private.Everparse.Raw.to_3d_file "ConstrainedPacket.3d"
    Schema.constrained_packet_module
