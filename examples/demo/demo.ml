open Wire
open Wire.Private.Everparse.Raw

(* -- Minimal: one uint8 -- *)

type minimal = { m_value : UInt8.t }

let f_minimal_value = Field.make "Value" uint8
let bf_minimal_value = Codec.(f_minimal_value $ fun m -> m.m_value)

let minimal_codec =
  Codec.make "Minimal" (fun v -> { m_value = v }) [ bf_minimal_value ]

let minimal_struct = Private.Everparse.Raw.struct_of_codec minimal_codec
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

let all_ints_struct = Private.Everparse.Raw.struct_of_codec all_ints_codec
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

let bf8_struct = Private.Everparse.Raw.struct_of_codec bf8_codec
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

let bf16_struct = Private.Everparse.Raw.struct_of_codec bf16_codec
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

let bf32_struct = Private.Everparse.Raw.struct_of_codec bf32_codec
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

let bool_fields_struct = Private.Everparse.Raw.struct_of_codec bool_fields_codec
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

let large_mixed_struct = Private.Everparse.Raw.struct_of_codec large_mixed_codec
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

let mapped_struct = Private.Everparse.Raw.struct_of_codec mapped_codec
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

let cases_demo_struct = Private.Everparse.Raw.struct_of_codec cases_demo_codec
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

let enum_demo_struct = Private.Everparse.Raw.struct_of_codec enum_demo_codec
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

let constrained_struct = Private.Everparse.Raw.struct_of_codec constrained_codec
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

(* The structs below have no codec (variable-size or 3D-only) and project to
   3D only. *)

(* -- Array: a counted array -- *)

let f_count = field "Count" uint8

let array_struct =
  struct_ "ArrayDemo"
    [
      field "Count" uint8;
      field "Items" (array ~len:(field_ref f_count) uint16be);
    ]

(* -- ByteArray: a sized byte array -- *)

let f_ba_length = field "Length" uint16be

let byte_array_struct =
  struct_ "ByteArrayDemo"
    [
      field "Length" uint16be;
      field "Data" (byte_array ~size:(field_ref f_ba_length));
    ]

(* -- Trailing bytes: [Wire.rest_bytes total] projects to
   [UINT8[:byte-size (total_ - sizeof(this))]], [total] being an F*
   keyword -- *)
let all_bytes_struct =
  let total = Wire.Param.input "total" Wire.uint32be in
  param_struct "TrailingData"
    [ Wire.Param.decl total ]
    [ field "Header" uint32be; field "Rest" (Wire.rest_bytes total) ]

let all_zeros_struct =
  let total = Wire.Param.input "total" Wire.uint32be in
  param_struct "PaddedMsg"
    [ Wire.Param.decl total ]
    [ field "Value" uint16be; field "Padding" (Wire.rest_bytes total) ]

(* -- SingleElemArray: one element of a byte size -- *)

let f_se_size = field "Size" uint16be

let single_elem_struct =
  struct_ "SingleElem"
    [
      field "Size" uint16be;
      field "Elem" (nested ~size:(field_ref f_se_size) uint32be);
    ]

let f_se_maxsize = field "MaxSize" uint16be

let single_elem_at_most_struct =
  struct_ "SingleElemAtMost"
    [
      field "MaxSize" uint16be;
      field "Elem" (nested_at_most ~size:(field_ref f_se_maxsize) uint16be);
    ]

(* -- Anonymous fields (padding) -- *)

let anon_field_struct =
  struct_ "WithPadding"
    [ field "X" uint8; anon_field uint8; field "Y" uint16be ]

(* -- Actions run during validation -- *)

let f_magic = field "Magic" uint32be

let action_struct =
  struct_ "Validated"
    [
      field "Magic" uint32be;
      field "Data"
        ~action:
          (Action.on_success
             [ Action.return_bool Expr.(field_ref f_magic = int 0x1ACFFC1D) ])
        uint16be;
    ]

(* -- Every action: var, if_, assign, abort -- *)

let action_full_struct =
  let out_value = Param.output "out_value" uint32be in
  let f_tag = field "Tag" uint8 in
  let f_value = field "Value" uint16be in
  let f_x = field "x" uint16be in
  param_struct "ActionFull"
    [ Param.decl out_value ]
    [
      field "Tag" uint8;
      field "Value"
        ~action:
          (Action.on_act
             [
               Action.var "x" Expr.(field_ref f_tag + field_ref f_value);
               Action.if_
                 Expr.(field_ref f_x > int 0)
                 [ Action.assign out_value (field_ref f_x) ]
                 ~else_:[ Action.abort ];
             ])
        uint16be;
    ]

(* -- Parameterized struct -- *)

let param_demo_struct =
  let out_len = Param.output "out_len" uint16be in
  let f_pd_length = field "Length" uint16be in
  let f_pd_max_len = field "max_len" uint16be in
  param_struct "BoundedPayload"
    [ param "max_len" uint16be; Param.decl out_len ]
    ~where:Expr.(field_ref f_pd_length <= field_ref f_pd_max_len)
    [
      field "Length"
        ~action:
          (Action.on_success [ Action.assign out_len (field_ref f_pd_length) ])
        uint16be;
      field "Data" (byte_array ~size:(field_ref f_pd_length));
    ]

(* -- A byte array sized by a parameter -- *)

let param_payload_struct =
  let p_size = Wire.Param.input "payload_size" uint8 in
  param_struct "ParamPayload"
    [ param "payload_size" uint8 ]
    [
      field "Tag" uint8;
      field "Data" (byte_array ~size:(Wire.Param.expr p_size));
    ]

(* -- Casetype: a different layout per tag -- *)

let casetype_module =
  let f_dp_length = field "Length" uint16be in
  let f_msg_kind = field "Kind" uint8 in
  module_
    [
      typedef (struct_ "PingPayload" [ field "Timestamp" uint64be ]);
      typedef
        (struct_ "DataPayload"
           [
             field "SeqNo" uint32be;
             field "Length" uint16be;
             field "Body" (byte_array ~size:(field_ref f_dp_length));
           ]);
      typedef (struct_ "AckPayload" [ field "AckedSeqNo" uint32be ]);
      casetype_decl "MsgBody"
        [ param "kind" uint8 ]
        uint8
        [
          decl_case 0 (type_ref "PingPayload");
          decl_case 1 (type_ref "DataPayload");
          decl_case 2 (type_ref "AckPayload");
          decl_default uint8;
        ];
      typedef ~entrypoint:true
        (struct_ "Message"
           [
             field "Kind" uint8;
             field "Body" (apply (type_ref "MsgBody") [ field_ref f_msg_kind ]);
           ]);
    ]

(* -- Module declarations: define, extern_fn, extern_probe -- *)

let extern_module =
  let f_ext_length = field "Length" uint16be in
  module_
    [
      define "MAX_PAYLOAD" 1024;
      extern_fn "compute_crc"
        [ param "data" uint8; param "len" uint32be ]
        uint32be;
      extern_probe "on_packet";
      extern_probe ~init:true "init_parser";
      typedef ~entrypoint:true
        (struct_ "ExternDemo"
           [
             field "Length" uint16be;
             field "Payload" (byte_array ~size:(field_ref f_ext_length));
           ]);
    ]

(* -- Type references: type_ref, qualified_ref -- *)

let type_ref_module =
  module_
    [
      typedef (struct_ "Inner" [ field "Value" uint32be ]);
      typedef ~entrypoint:true
        (struct_ "Outer" [ field "Tag" uint8; field "Body" (type_ref "Inner") ]);
    ]

let qualified_ref_example : unit Wire.typ =
  qualified_ref "OtherModule" "SomeType"
