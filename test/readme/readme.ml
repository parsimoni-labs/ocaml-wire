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

let apid = Codec.(Field.make "APID" (bits ~width:11 U16be) $ fun p -> p.apid)

let packet =
  Codec.make "SpacePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len ->
      { version; type_; sec_hdr; apid; seq_flags; seq_count; data_len })
    Codec.
      [
        (Field.make "Version" (bits ~width:3 U16be) $ fun p -> p.version);
        (Field.make "Type" (bits ~width:1 U16be) $ fun p -> p.type_);
        (Field.make "SecHdrFlag" (bits ~width:1 U16be) $ fun p -> p.sec_hdr);
        apid;
        (Field.make "SeqFlags" (bits ~width:2 U16be) $ fun p -> p.seq_flags);
        (Field.make "SeqCount" (bits ~width:14 U16be) $ fun p -> p.seq_count);
        (Field.make "DataLength" uint16be $ fun p -> p.data_len);
      ]
