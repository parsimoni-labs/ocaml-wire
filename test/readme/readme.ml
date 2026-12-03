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

let apid = Codec.(Field.v "APID" (bits ~width:11 U16be) $ fun p -> p.apid)

let packet =
  Codec.v "SpacePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len ->
      { version; type_; sec_hdr; apid; seq_flags; seq_count; data_len })
    Codec.
      [
        (Field.v "Version" (bits ~width:3 U16be) $ fun p -> p.version);
        (Field.v "Type" (bits ~width:1 U16be) $ fun p -> p.type_);
        (Field.v "SecHdrFlag" (bits ~width:1 U16be) $ fun p -> p.sec_hdr);
        apid;
        (Field.v "SeqFlags" (bits ~width:2 U16be) $ fun p -> p.seq_flags);
        (Field.v "SeqCount" (bits ~width:14 U16be) $ fun p -> p.seq_count);
        (Field.v "DataLength" uint16be $ fun p -> p.data_len);
      ]
