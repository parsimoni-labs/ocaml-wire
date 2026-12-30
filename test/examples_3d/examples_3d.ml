(* The Raw 3D descriptions of the example codecs, and the structs and modules
   that have no codec, which project to 3D only: what [gen_3d.exe] writes and
   [validate_3d.exe] checks. *)

open Wire
open Wire.Private.Everparse.Raw

let minimal_struct = struct_of_codec Demo.minimal_codec
let all_ints_struct = struct_of_codec Demo.all_ints_codec
let bf8_struct = struct_of_codec Demo.bf8_codec
let bf16_struct = struct_of_codec Demo.bf16_codec
let bf32_struct = struct_of_codec Demo.bf32_codec
let bool_fields_struct = struct_of_codec Demo.bool_fields_codec
let large_mixed_struct = struct_of_codec Demo.large_mixed_codec
let mapped_struct = struct_of_codec Demo.mapped_codec
let cases_demo_struct = struct_of_codec Demo.cases_demo_codec
let enum_demo_struct = struct_of_codec Demo.enum_demo_codec
let constrained_struct = struct_of_codec Demo.constrained_codec
let clcw_struct = struct_of_codec Space.clcw_codec
let packet_struct = struct_of_codec Space.packet_codec
let tm_frame_struct = struct_of_codec Space.tm_frame_codec
let ethernet_struct = struct_of_codec Net.ethernet_codec
let ipv4_struct = struct_of_codec Net.ipv4_codec
let tcp_struct = struct_of_codec Net.tcp_codec
let udp_struct = struct_of_codec Net.udp_codec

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
