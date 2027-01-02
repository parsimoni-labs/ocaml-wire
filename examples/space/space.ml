open Wire

(* -- 1. CCSDS Space Packet primary header: 6 bytes -- *)

type packet = {
  version : int;
  type_ : int;
  sec_hdr : int;
  apid : int;
  seq_flags : int;
  seq_count : int;
  data_len : UInt16.t;
}

let f_sp_apid = Field.make "APID" (bits ~width:11 U16be)
let f_sp_seq_count = Field.make "SeqCount" (bits ~width:14 U16be)
let f_sp_data_len = Field.make "DataLength" uint16be

(* Bound before the codec, so they are its fields. *)
let bf_sp_apid = Codec.(f_sp_apid $ fun (p : packet) -> p.apid)
let bf_sp_seq_count = Codec.(f_sp_seq_count $ fun (p : packet) -> p.seq_count)
let bf_sp_data_len = Codec.(f_sp_data_len $ fun (p : packet) -> p.data_len)

let packet_codec =
  Codec.make "SpacePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len ->
      ({ version; type_; sec_hdr; apid; seq_flags; seq_count; data_len }
        : packet))
    Codec.
      [
        ( Field.make "Version" (bits ~width:3 U16be) $ fun (p : packet) ->
          p.version );
        (Field.make "Type" (bits ~width:1 U16be) $ fun (p : packet) -> p.type_);
        ( Field.make "SecHdrFlag" (bits ~width:1 U16be) $ fun (p : packet) ->
          p.sec_hdr );
        bf_sp_apid;
        ( Field.make "SeqFlags" (bits ~width:2 U16be) $ fun (p : packet) ->
          p.seq_flags );
        bf_sp_seq_count;
        bf_sp_data_len;
      ]

let packet_struct = Private.Everparse.Raw.struct_of_codec packet_codec
let packet_size = Codec.min_size packet_codec

let packet_default =
  {
    version = 0;
    type_ = 0;
    sec_hdr = 1;
    apid = 0x7FF;
    seq_flags = 3;
    seq_count = 0;
    data_len = UInt16.of_int 255;
  }

let packet_data n =
  Array.init n (fun i ->
      let b = Bytes.create packet_size in
      let w0 = ((i mod 2) lsl 12) lor (i mod 2048) in
      Bytes.set_uint16_be b 0 w0;
      Bytes.set_uint16_be b 2 (0xC000 lor (i mod 16384));
      Bytes.set_uint16_be b 4 (i mod 256);
      b)

(* -- 1a. A whole space packet: the primary header, then its data field of
   DataLength + 1 bytes, as packets lie back to back in a stream -- *)

type whole_packet = { header : packet; data : string }

let f_wp_data_len = Field.make "DataLength" uint16be

let bf_wp_apid =
  Codec.(
    Field.make "APID" (bits ~width:11 U16be) $ fun (p : whole_packet) ->
    p.header.apid)

let whole_packet_codec =
  Codec.make "WholePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len data ->
      {
        header =
          { version; type_; sec_hdr; apid; seq_flags; seq_count; data_len };
        data;
      })
    Codec.
      [
        ( Field.make "Version" (bits ~width:3 U16be) $ fun (p : whole_packet) ->
          p.header.version );
        ( Field.make "Type" (bits ~width:1 U16be) $ fun (p : whole_packet) ->
          p.header.type_ );
        ( Field.make "SecHdrFlag" (bits ~width:1 U16be)
        $ fun (p : whole_packet) -> p.header.sec_hdr );
        bf_wp_apid;
        ( Field.make "SeqFlags" (bits ~width:2 U16be) $ fun (p : whole_packet) ->
          p.header.seq_flags );
        ( Field.make "SeqCount" (bits ~width:14 U16be)
        $ fun (p : whole_packet) -> p.header.seq_count );
        (f_wp_data_len $ fun (p : whole_packet) -> p.header.data_len);
        ( Field.make "Data"
            (byte_array ~size:Expr.(Field.ref f_wp_data_len + int 1))
        $ fun (p : whole_packet) -> p.data );
      ]

(* -- 1b. Proximity-1-style frame: FrameLength is the whole frame's size,
   so the payload is FrameLength less the header -- *)

type full_packet = {
  version : int;
  type_ : int;
  apid : int;
  frame_len : UInt16.t;
  data : string;
}

let fp_header_size = 6

let f_fp_frame_len =
  Field.make "FrameLength" uint16be ~where:(fun len ->
      Expr.(Field.ref len >= int fp_header_size))

let full_packet_codec =
  Codec.make "FullPacket"
    (fun version type_ apid frame_len data ->
      ({ version; type_; apid; frame_len; data } : full_packet))
    Codec.
      [
        ( Field.make "Version" (bits ~width:3 U16be) $ fun (p : full_packet) ->
          p.version );
        ( Field.make "Type" (bits ~width:1 U16be) $ fun (p : full_packet) ->
          p.type_ );
        ( Field.make "APID" (bits ~width:12 U16be) $ fun (p : full_packet) ->
          p.apid );
        (f_fp_frame_len $ fun (p : full_packet) -> p.frame_len);
        ( Field.make "Data"
            (byte_array
               ~size:Expr.(Field.ref f_fp_frame_len - int fp_header_size))
        $ fun (p : full_packet) -> p.data );
      ]

(* -- 2. CLCW: 4 bytes of bitfields, as CCSDS 232.0-B-4 lays them out -- *)

type clcw = {
  type_ : int;
  version : int;
  status : int;
  cop : int;
  vcid : int;
  spare : int;
  no_rf : int;
  no_bitlock : int;
  lockout : int;
  wait : int;
  retransmit : int;
  farmb : int;
  spare2 : int;
  report : int;
}

let cw_lockout = Field.make "Lockout" (bits ~width:1 U32be)
let cw_wait = Field.make "Wait" (bits ~width:1 U32be)
let cw_retransmit = Field.make "Retransmit" (bits ~width:1 U32be)
let cw_report = Field.make "ReportValue" (bits ~width:8 U32be)

(* Bound before the codec, so they are its fields. *)
let bf_cw_lockout = Codec.(cw_lockout $ fun (c : clcw) -> c.lockout)
let bf_cw_wait = Codec.(cw_wait $ fun (c : clcw) -> c.wait)
let bf_cw_retransmit = Codec.(cw_retransmit $ fun (c : clcw) -> c.retransmit)
let bf_cw_report = Codec.(cw_report $ fun (c : clcw) -> c.report)

let clcw_codec =
  Codec.make "CLCW"
    (fun type_ version status cop vcid spare no_rf no_bitlock lockout wait
         retransmit farmb spare2 report ->
      ({
         type_;
         version;
         status;
         cop;
         vcid;
         spare;
         no_rf;
         no_bitlock;
         lockout;
         wait;
         retransmit;
         farmb;
         spare2;
         report;
       }
        : clcw))
    Codec.
      [
        ( Field.make "ControlWordType" (bits ~width:1 U32be) $ fun (c : clcw) ->
          c.type_ );
        ( Field.make "CLCWVersion" (bits ~width:2 U32be) $ fun (c : clcw) ->
          c.version );
        ( Field.make "StatusField" (bits ~width:3 U32be) $ fun (c : clcw) ->
          c.status );
        ( Field.make "COPInEffect" (bits ~width:2 U32be) $ fun (c : clcw) ->
          c.cop );
        (Field.make "VCID" (bits ~width:6 U32be) $ fun (c : clcw) -> c.vcid);
        (Field.make "Spare" (bits ~width:2 U32be) $ fun (c : clcw) -> c.spare);
        (Field.make "NoRF" (bits ~width:1 U32be) $ fun (c : clcw) -> c.no_rf);
        ( Field.make "NoBitlock" (bits ~width:1 U32be) $ fun (c : clcw) ->
          c.no_bitlock );
        bf_cw_lockout;
        bf_cw_wait;
        bf_cw_retransmit;
        ( Field.make "FARMBCounter" (bits ~width:2 U32be) $ fun (c : clcw) ->
          c.farmb );
        (Field.make "Spare2" (bits ~width:1 U32be) $ fun (c : clcw) -> c.spare2);
        bf_cw_report;
      ]

let clcw_struct = Private.Everparse.Raw.struct_of_codec clcw_codec
let clcw_size = Codec.min_size clcw_codec

let clcw_default =
  {
    type_ = 0;
    version = 0;
    status = 0;
    cop = 1;
    vcid = 7;
    spare = 0;
    no_rf = 0;
    no_bitlock = 0;
    lockout = 0;
    wait = 0;
    retransmit = 0;
    farmb = 0;
    spare2 = 0;
    report = 42;
  }

let clcw_data n =
  Array.init n (fun i ->
      let b = Bytes.create clcw_size in
      let w =
        ((i mod 4) lsl 29)
        lor ((i mod 8) lsl 26)
        lor ((i mod 4) lsl 24)
        lor ((i mod 64) lsl 18)
        lor ((i mod 32) lsl 12)
        lor ((i mod 4) lsl 10)
        lor ((i mod 256) lsl 1)
      in
      Bytes.set_int32_be b 0 (Int32.of_int w);
      b)

(* -- 3. TM Transfer Frame primary header: 6 bytes -- *)

type tm_frame = {
  version : int;
  scid : int;
  vcid : int;
  ocf_flag : int;
  mc_count : int;
  vc_count : int;
  sec_hdr : int;
  sync : int;
  packet_order : int;
  seg_id : int;
  first_hdr : int;
}

let f_tf_vcid = Field.make "VCID" (bits ~width:3 U16be)
let f_tf_first_hdr = Field.make "FirstHdrPtr" (bits ~width:11 U16be)

(* Bound before the codec, so they are its fields. *)
let bf_tf_vcid = Codec.(f_tf_vcid $ fun (f : tm_frame) -> f.vcid)
let bf_tf_first_hdr = Codec.(f_tf_first_hdr $ fun (f : tm_frame) -> f.first_hdr)
let f_tf_mc_count = Field.make "MCCount" (bits ~width:8 U16be)
let bf_tf_mc_count = Codec.(f_tf_mc_count $ fun (f : tm_frame) -> f.mc_count)

let frame_loss =
  let mc = Field.ref f_tf_mc_count in
  Reduce.count Expr.(mc <> (previous ~first:(int 255) mc + int 1) land int 0xFF)

let bf_tf_vc_count =
  Codec.(
    Field.make "VCCount" (bits ~width:8 U16be) $ fun (f : tm_frame) ->
    f.vc_count)

let tm_frame_codec =
  Codec.make "TMFrame"
    (fun version scid vcid ocf mc vc sec sync pkt seg hdr ->
      ({
         version;
         scid;
         vcid;
         ocf_flag = ocf;
         mc_count = mc;
         vc_count = vc;
         sec_hdr = sec;
         sync;
         packet_order = pkt;
         seg_id = seg;
         first_hdr = hdr;
       }
        : tm_frame))
    Codec.
      [
        ( Field.make "Version" (bits ~width:2 U16be) $ fun (f : tm_frame) ->
          f.version );
        (Field.make "SCID" (bits ~width:10 U16be) $ fun (f : tm_frame) -> f.scid);
        bf_tf_vcid;
        ( Field.make "OCFFlag" (bits ~width:1 U16be) $ fun (f : tm_frame) ->
          f.ocf_flag );
        bf_tf_mc_count;
        bf_tf_vc_count;
        ( Field.make "SecHdrFlag" (bits ~width:1 U16be) $ fun (f : tm_frame) ->
          f.sec_hdr );
        ( Field.make "SyncFlag" (bits ~width:1 U16be) $ fun (f : tm_frame) ->
          f.sync );
        ( Field.make "PacketOrder" (bits ~width:1 U16be) $ fun (f : tm_frame) ->
          f.packet_order );
        ( Field.make "SegLenId" (bits ~width:2 U16be) $ fun (f : tm_frame) ->
          f.seg_id );
        bf_tf_first_hdr;
      ]

let tm_frame_struct = Private.Everparse.Raw.struct_of_codec tm_frame_codec
let tm_frame_size = Codec.min_size tm_frame_codec

let tm_frame_default =
  {
    version = 0;
    scid = 0x1FF;
    vcid = 3;
    ocf_flag = 1;
    mc_count = 0;
    vc_count = 0;
    sec_hdr = 0;
    sync = 0;
    packet_order = 0;
    seg_id = 3;
    first_hdr = 0x7FE;
  }

let tm_frame_data n =
  Array.init n (fun i ->
      let b = Bytes.create tm_frame_size in
      let w0 =
        ((i mod 1024 land 0x3FF) lsl 4)
        lor ((i mod 8 land 0x7) lsl 1)
        lor (i mod 2)
      in
      Bytes.set_uint16_be b 0 w0;
      Bytes.set_uint16_be b 2 (((i mod 256) lsl 8) lor (i * 7 mod 256));
      Bytes.set_uint16_be b 4 ((1 lsl 14) lor (3 lsl 11) lor (i mod 2048));
      b)

(* -- 3b. TM Frame with its Operational Control Field, present when
   OCFFlag is 1 -- *)

type tm_with_ocf = {
  version : int;
  scid : int;
  vcid : int;
  ocf_flag : bool;
  mc_count : int;
  vc_count : int;
  first_hdr : int;
  ocf : UInt32.t option;
}

let f_tmo_ocf_flag = Field.make "OCFFlag" (bit (bits ~width:1 U16be))

let tm_with_ocf_codec =
  Codec.make "TMWithOCF"
    (fun version scid vcid ocf_flag mc vc hdr ocf ->
      ({
         version;
         scid;
         vcid;
         ocf_flag;
         mc_count = mc;
         vc_count = vc;
         first_hdr = hdr;
         ocf;
       }
        : tm_with_ocf))
    Codec.
      [
        ( Field.make "Version" (bits ~width:2 U16be) $ fun (f : tm_with_ocf) ->
          f.version );
        ( Field.make "SCID" (bits ~width:10 U16be) $ fun (f : tm_with_ocf) ->
          f.scid );
        ( Field.make "VCID" (bits ~width:3 U16be) $ fun (f : tm_with_ocf) ->
          f.vcid );
        (f_tmo_ocf_flag $ fun (f : tm_with_ocf) -> f.ocf_flag);
        ( Field.make "MCCount" (bits ~width:8 U16be) $ fun (f : tm_with_ocf) ->
          f.mc_count );
        ( Field.make "VCCount" (bits ~width:8 U16be) $ fun (f : tm_with_ocf) ->
          f.vc_count );
        ( Field.make "FirstHdrPtr" (bits ~width:11 U16be)
        $ fun (f : tm_with_ocf) -> f.first_hdr );
        ( Field.optional "OCF"
            ~present:Expr.(Field.ref f_tmo_ocf_flag <> int 0)
            uint32be
        $ fun (f : tm_with_ocf) -> f.ocf );
      ]

(* -- 4. Nested protocol -- *)

type inner_cmd = { id : UInt8.t; seq : UInt16.t; flags : UInt8.t }

let f_cmd_id = Field.make "CmdId" uint8
let f_cmd_seq = Field.make "Seq" uint16be

(* Bound before the codec, so they are its fields. *)
let bf_cmd_id = Codec.(f_cmd_id $ fun (c : inner_cmd) -> c.id)
let bf_cmd_seq = Codec.(f_cmd_seq $ fun (c : inner_cmd) -> c.seq)

let inner_cmd_codec =
  Codec.make "InnerCmd"
    (fun id seq flags -> ({ id; seq; flags } : inner_cmd))
    Codec.
      [
        bf_cmd_id;
        bf_cmd_seq;
        (Field.make "Flags" uint8 $ fun (c : inner_cmd) -> c.flags);
      ]

let inner_cmd_size = Codec.min_size inner_cmd_codec

type outer_hdr = {
  version : UInt8.t;
  type_ : UInt8.t;
  length : UInt16.t;
  payload : Bytesrw.Bytes.Slice.t;
}

let f_oh_length = Field.make "Length" uint16be

let f_oh_payload =
  Field.make "Payload" (byte_slice ~size:(Field.ref f_oh_length))

(* Bound before the codec, so they are its fields. *)
let bf_oh_length = Codec.(f_oh_length $ fun (h : outer_hdr) -> h.length)
let bf_oh_payload = Codec.(f_oh_payload $ fun (h : outer_hdr) -> h.payload)

let outer_hdr_codec =
  Codec.make "OuterHdr"
    (fun version type_ length payload ->
      ({ version; type_; length; payload } : outer_hdr))
    Codec.
      [
        (Field.make "Version" uint8 $ fun (h : outer_hdr) -> h.version);
        (Field.make "Type" uint8 $ fun (h : outer_hdr) -> h.type_);
        bf_oh_length;
        bf_oh_payload;
      ]

let outer_hdr_size = Codec.min_size outer_hdr_codec + inner_cmd_size

let nested_data n =
  Array.init n (fun i ->
      let b = Bytes.create outer_hdr_size in
      Bytes.set_uint8 b 0 1;
      Bytes.set_uint8 b 1 (i mod 4);
      Bytes.set_uint16_be b 2 inner_cmd_size;
      Bytes.set_uint8 b 4 (i mod 256);
      Bytes.set_uint16_be b 5 (i mod 65536);
      Bytes.set_uint8 b 7 (i mod 8);
      b)
