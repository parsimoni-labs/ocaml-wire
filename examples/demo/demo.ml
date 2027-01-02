open Wire

(* -- Minimal: one uint8 -- *)

type minimal = { m_value : UInt8.t }

let f_minimal_value = Field.make "Value" uint8
let bf_minimal_value = Codec.(f_minimal_value $ fun m -> m.m_value)

let minimal_codec =
  Codec.make "Minimal" (fun v -> { m_value = v }) [ bf_minimal_value ]

let minimal_size = Codec.min_size minimal_codec
let minimal_default = { m_value = UInt8.of_int 42 }

let minimal_data n =
  Array.init n (fun i ->
      let b = Bytes.create minimal_size in
      Bytes.set_uint8 b 0 (i mod 256);
      b)

(* -- AllInts: every integer width -- *)

type all_ints = {
  u8 : UInt8.t;
  u16 : UInt16.t;
  u16be : UInt16.t;
  u32 : UInt32.t;
  u32be : UInt32.t;
  u64be : UInt64.t;
}

let f_ints_u64be = Field.make "U64BE" uint64be
let bf_ints_u64be = Codec.(f_ints_u64be $ fun a -> a.u64be)

let all_ints_codec =
  Codec.make "AllInts"
    (fun u8 u16 u16be u32 u32be u64be -> { u8; u16; u16be; u32; u32be; u64be })
    Codec.
      [
        (Field.make "U8" uint8 $ fun a -> a.u8);
        (Field.make "U16" uint16 $ fun a -> a.u16);
        (Field.make "U16BE" uint16be $ fun a -> a.u16be);
        (Field.make "U32" uint32 $ fun a -> a.u32);
        (Field.make "U32BE" uint32be $ fun a -> a.u32be);
        bf_ints_u64be;
      ]

let all_ints_size = Codec.min_size all_ints_codec

let all_ints_default =
  {
    u8 = UInt8.of_int 0xFF;
    u16 = UInt16.of_int 0x1234;
    u16be = UInt16.of_int 0x5678;
    u32 = UInt32.of_int 0xDEADBEEF;
    u32be = UInt32.of_int 0xCAFEBABE;
    u64be = UInt64.of_int64 0x0102030405060708L;
  }

let all_ints_data n =
  Array.init n (fun i ->
      let b = Bytes.create all_ints_size in
      Bytes.set_uint8 b 0 (i mod 256);
      Bytes.set_uint16_le b 1 (i mod 65536);
      Bytes.set_uint16_be b 3 (i * 7 mod 65536);
      Bytes.set_int32_le b 5 (Int32.of_int (i * 13));
      Bytes.set_int32_be b 9 (Int32.of_int (i * 17));
      Bytes.set_int64_be b 13 (Int64.of_int (i * 31));
      b)

(* -- Bitfield8: bitfields in a U8 -- *)

type bf8 = { tag : int; value : int }

let f_bf8_value = Field.make "Value" (bits ~width:5 U8)
let bf_bf8_value = Codec.(f_bf8_value $ fun b -> b.value)

let bf8_codec =
  Codec.make "Bitfield8"
    (fun tag value -> { tag; value })
    Codec.
      [ (Field.make "Tag" (bits ~width:3 U8) $ fun b -> b.tag); bf_bf8_value ]

let bf8_size = Codec.min_size bf8_codec
let bf8_default = { tag = 5; value = 19 }

let bf8_data n =
  Array.init n (fun i ->
      let b = Bytes.create bf8_size in
      let w = ((i mod 8) lsl 5) lor (i mod 32) in
      Bytes.set_uint8 b 0 w;
      b)

(* -- Bitfield16: bitfields in a U16be -- *)

type bf16 = { flag : int; type_ : int; id : int }

let f_bf16_id = Field.make "Id" (bits ~width:11 U16be)
let bf_bf16_id = Codec.(f_bf16_id $ fun b -> b.id)

let bf16_codec =
  Codec.make "Bitfield16"
    (fun flag type_ id -> { flag; type_; id })
    Codec.
      [
        (Field.make "Flag" (bits ~width:1 U16be) $ fun b -> b.flag);
        (Field.make "Type" (bits ~width:4 U16be) $ fun b -> b.type_);
        bf_bf16_id;
      ]

let bf16_size = Codec.min_size bf16_codec
let bf16_default = { flag = 1; type_ = 9; id = 1023 }

let bf16_data n =
  Array.init n (fun i ->
      let b = Bytes.create bf16_size in
      let w = ((i mod 2) lsl 15) lor ((i * 3 mod 16) lsl 11) lor (i mod 2048) in
      Bytes.set_uint16_be b 0 w;
      b)

(* -- Bitfield32: bitfields in a U32be -- *)

type bf32 = { flags : int; chan : int; seq : int; pri : int }

let f_bf32_pri = Field.make "Priority" (bits ~width:8 U32be)
let bf_bf32_pri = Codec.(f_bf32_pri $ fun b -> b.pri)

let bf32_codec =
  Codec.make "Bitfield32"
    (fun flags chan seq pri -> { flags; chan; seq; pri })
    Codec.
      [
        (Field.make "Flags" (bits ~width:4 U32be) $ fun b -> b.flags);
        (Field.make "Channel" (bits ~width:6 U32be) $ fun b -> b.chan);
        (Field.make "Seq" (bits ~width:14 U32be) $ fun b -> b.seq);
        bf_bf32_pri;
      ]

let bf32_size = Codec.min_size bf32_codec
let bf32_default = { flags = 5; chan = 26; seq = 4660; pri = 171 }

let bf32_data n =
  Array.init n (fun i ->
      let b = Bytes.create bf32_size in
      let w =
        ((i mod 16) lsl 28)
        lor ((i * 3 mod 64) lsl 22)
        lor ((i * 17 mod 16384) lsl 8)
        lor (i mod 256)
      in
      Bytes.set_int32_be b 0 (Int32.of_int w);
      b)

(* -- BoolFields: one-bit booleans -- *)

type bool_fields = { active : bool; valid : bool; mode : int; code : UInt8.t }

let f_bool_active = Field.make "Active" (bit (bits ~width:1 U8))
let bf_bool_active = Codec.(f_bool_active $ fun b -> b.active)

let bool_fields_codec =
  Codec.make "BoolFields"
    (fun active valid mode code -> { active; valid; mode; code })
    Codec.
      [
        bf_bool_active;
        (Field.make "Valid" (bit (bits ~width:1 U8)) $ fun b -> b.valid);
        (Field.make "Mode" (bits ~width:6 U8) $ fun b -> b.mode);
        (Field.make "Code" uint8 $ fun b -> b.code);
      ]

let bool_fields_size = Codec.min_size bool_fields_codec

let bool_fields_default =
  { active = true; valid = false; mode = 7; code = UInt8.of_int 0xAB }

let bool_fields_data n =
  Array.init n (fun i ->
      let b = Bytes.create bool_fields_size in
      let w = ((i mod 2) lsl 7) lor (((i + 1) mod 2) lsl 6) lor (i mod 64) in
      Bytes.set_uint8 b 0 w;
      Bytes.set_uint8 b 1 (i mod 256);
      b)

(* -- Large: mixed widths -- *)

type large_mixed = {
  sync : UInt32.t;
  version : UInt8.t;
  type_ : UInt8.t;
  spacecraft : UInt16.t;
  vcid : UInt8.t;
  count : UInt8.t;
  offset : UInt16.t;
  length : UInt16.t;
  crc : UInt32.t;
  timestamp : UInt64.t;
}

let f_mixed_timestamp = Field.make "Timestamp" uint64be
let bf_mixed_timestamp = Codec.(f_mixed_timestamp $ fun l -> l.timestamp)

let large_mixed_codec =
  Codec.make "LargeMixed"
    (fun sync version type_ spacecraft vcid count offset length crc timestamp ->
      {
        sync;
        version;
        type_;
        spacecraft;
        vcid;
        count;
        offset;
        length;
        crc;
        timestamp;
      })
    Codec.
      [
        (Field.make "SyncMarker" uint32be $ fun l -> l.sync);
        (Field.make "Version" uint8 $ fun l -> l.version);
        (Field.make "Type" uint8 $ fun l -> l.type_);
        (Field.make "SpacecraftId" uint16be $ fun l -> l.spacecraft);
        (Field.make "VCID" uint8 $ fun l -> l.vcid);
        (Field.make "FrameCount" uint8 $ fun l -> l.count);
        (Field.make "DataOffset" uint16be $ fun l -> l.offset);
        (Field.make "DataLength" uint16be $ fun l -> l.length);
        (Field.make "CRC" uint32be $ fun l -> l.crc);
        bf_mixed_timestamp;
      ]

let large_mixed_size = Codec.min_size large_mixed_codec

let large_mixed_default =
  {
    sync = UInt32.of_int 0x1ACFFC1D;
    version = UInt8.of_int 2;
    type_ = UInt8.of_int 0;
    spacecraft = UInt16.of_int 0x01FF;
    vcid = UInt8.of_int 3;
    count = UInt8.of_int 66;
    offset = UInt16.of_int 16;
    length = UInt16.of_int 1024;
    crc = UInt32.of_int 0xDEADBEEF;
    timestamp = UInt64.of_int64 0x0102030405060708L;
  }

let large_mixed_data n =
  Array.init n (fun i ->
      let b = Bytes.create large_mixed_size in
      Bytes.set_int32_be b 0 0x1ACFFC1Dl;
      Bytes.set_uint8 b 4 (i mod 4);
      Bytes.set_uint8 b 5 (i mod 3);
      Bytes.set_uint16_be b 6 (i mod 1024);
      Bytes.set_uint8 b 8 (i mod 8);
      Bytes.set_uint8 b 9 (i mod 256);
      Bytes.set_uint16_be b 10 16;
      Bytes.set_uint16_be b 12 (i mod 2048);
      Bytes.set_int32_be b 14 (Int32.of_int (i * 0x1234));
      Bytes.set_int64_be b 18 (Int64.of_int (i * 1_000_000));
      b)

(* -- Mapped: a map, which 3D does not see, so a view read calls its
   decode and the C validator nothing -- *)

type priority = Low | Medium | High | Critical

let priority_of_int = function
  | 0 -> Low
  | 1 -> Medium
  | 2 -> High
  | _ -> Critical

let int_of_priority = function
  | Low -> 0
  | Medium -> 1
  | High -> 2
  | Critical -> 3

type mapped = { priority : priority; value : UInt8.t }

let f_mp_priority =
  Field.make "Priority"
    (map
       ~decode:(fun v -> priority_of_int (UInt8.to_int v))
       ~encode:(fun p -> UInt8.of_int (int_of_priority p))
       uint8)

let f_mp_value = Field.make "Value" uint8
let bf_mp_priority = Codec.(f_mp_priority $ fun m -> m.priority)

let mapped_codec =
  Codec.make "Mapped"
    (fun pri value -> { priority = pri; value })
    Codec.[ bf_mp_priority; (f_mp_value $ fun m -> m.value) ]

let mapped_size = Codec.min_size mapped_codec
let mapped_default = { priority = High; value = UInt8.of_int 42 }

let mapped_data n =
  let buf = Bytes.create (n * mapped_size) in
  for i = 0 to n - 1 do
    Codec.encode mapped_codec
      { priority = priority_of_int (i mod 4); value = UInt8.of_int (i mod 256) }
      buf ~off:(i * mapped_size)
  done;
  buf

(* -- CasesDemo: variants over a one-bit field, a plain bitfield in 3D -- *)

type ptype = Telemetry | Telecommand
type cases_demo = { type_ : ptype; id : int }

let f_cd_type =
  Field.make "PacketType"
    (variants "PacketType"
       [ ("TM", Telemetry); ("TC", Telecommand) ]
       (bits ~width:1 U8))

let f_cd_id = Field.make "Id" (bits ~width:7 U8)
let bf_cd_type = Codec.(f_cd_type $ fun c -> c.type_)

let cases_demo_codec =
  Codec.make "CasesDemo"
    (fun ptype id -> { type_ = ptype; id })
    Codec.[ bf_cd_type; (f_cd_id $ fun c -> c.id) ]

let cases_demo_size = Codec.min_size cases_demo_codec
let cases_demo_default = { type_ = Telemetry; id = 42 }

let cases_demo_data n =
  let buf = Bytes.create (n * cases_demo_size) in
  for i = 0 to n - 1 do
    Codec.encode cases_demo_codec
      {
        type_ = (if i mod 2 = 0 then Telemetry else Telecommand);
        id = i mod 128;
      }
      buf ~off:(i * cases_demo_size)
  done;
  buf

(* -- EnumDemo: an enum, which the C validator checks, under a map -- *)

type status = [ `Ok | `Warn | `Err | `Crit ]
type enum_demo = { status : status; code : UInt8.t }

let f_en_status =
  Field.make "StatusCode"
    (variants "Status"
       [ ("OK", `Ok); ("WARN", `Warn); ("ERR", `Err); ("CRIT", `Crit) ]
       uint8)

let f_en_code = Field.make "Code" uint8
let bf_en_status = Codec.(f_en_status $ fun e -> e.status)

let enum_demo_codec =
  Codec.make "EnumDemo"
    (fun status code -> { status; code })
    Codec.[ bf_en_status; (f_en_code $ fun e -> e.code) ]

let enum_demo_size = Codec.min_size enum_demo_codec
let enum_demo_default = { status = `Ok; code = UInt8.of_int 42 }

let enum_demo_data n =
  let buf = Bytes.create (n * enum_demo_size) in
  let statuses = [| `Ok; `Warn; `Err; `Crit |] in
  for i = 0 to n - 1 do
    Codec.encode enum_demo_codec
      { status = statuses.(i mod 4); code = UInt8.of_int (i mod 256) }
      buf ~off:(i * enum_demo_size)
  done;
  buf

(* -- Constrained: a field refinement, checked once by the view's check -- *)

type constrained = { version : UInt8.t; data : UInt8.t }

let f_co_version =
  Field.make "Version" ~where:(fun v -> Expr.(Field.ref v = int 0)) uint8

let f_co_data = Field.make "Data" uint8
let bf_co_data = Codec.(f_co_data $ fun c -> c.data)

let constrained_codec =
  Codec.make "Constrained"
    (fun version data -> { version; data })
    Codec.[ (f_co_version $ fun c -> c.version); bf_co_data ]

let constrained_size = Codec.min_size constrained_codec
let constrained_default = { version = UInt8.zero; data = UInt8.of_int 42 }

let constrained_data n =
  let buf = Bytes.create (n * constrained_size) in
  for i = 0 to n - 1 do
    Codec.encode constrained_codec
      { version = UInt8.zero; data = UInt8.of_int (i mod 256) }
      buf ~off:(i * constrained_size)
  done;
  buf

(* -- A lowercase name, which the file name capitalizes -- *)

type lowercase_record = { x : UInt8.t; y : UInt16.t }

let lowercase_codec =
  Codec.make "lowercase_record"
    (fun x y -> { x; y })
    Codec.
      [
        (Field.make "x" uint8 $ fun r -> r.x);
        (Field.make "y" uint16be $ fun r -> r.y);
      ]

(* -- Reserved-word field names -- *)

type reserved_fields = { type_ : UInt8.t; case : UInt8.t; value : UInt16.t }

let reserved_fields_codec =
  let f_type = Field.make "type" uint8 in
  Codec.make "ReservedFields"
    (fun t c v -> { type_ = t; case = c; value = v })
    Codec.
      [
        (f_type $ fun r -> r.type_);
        ( Field.make "case"
            ~where:(fun _ -> Expr.(Field.ref f_type <= int 10))
            uint8
        $ fun r -> r.case );
        (Field.make "value" uint16be $ fun r -> r.value);
      ]

(* -- Bitfields MSB-first on a U8 -- *)

type bf_reorder = { a : int; b : int }

let bf_reorder_codec =
  Codec.make "BfReorder"
    (fun a b -> { a; b })
    Codec.
      [
        (Field.make "a" (bits ~width:3 U8) $ fun r -> r.a);
        (Field.make "b" (bits ~width:5 U8) $ fun r -> r.b);
      ]

(* -- Constrained bitfield -- *)

type bf_constrained = { version : int; flags : int }

let bf_constrained_codec =
  let f_version = Field.make "Version" (bits ~width:4 U8) in
  Codec.make "BfConstrained"
    (fun version flags -> { version; flags })
    Codec.
      [
        (f_version $ fun r -> r.version);
        ( Field.make "Flags"
            ~where:(fun _ -> Expr.(Field.ref f_version <= int 5))
            (bits ~width:4 U8)
        $ fun r -> r.flags );
      ]
