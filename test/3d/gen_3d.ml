(* Generate .3d files for EverParse integration tests, and check them with
   [gen_3d.exe check FILE...]. *)

open Wire
open Wire.Private.Everparse.Raw

let bitfields () =
  let f_y = field "y" (bits ~width:10 U32) in
  let f_z = field "z" (bits ~width:16 U32) in
  let bf =
    struct_ "BF"
      [
        field "x" (bits ~width:6 U32);
        field "y"
          ~constraint_:Expr.(field_ref f_y <= int 900)
          (bits ~width:10 U32);
        field "z"
          ~constraint_:Expr.(field_ref f_y + field_ref f_z <= int 60000)
          (bits ~width:16 U32);
      ]
  in
  let outx = Param.output "outx" uint32 in
  let f_x = field "x" (type_ref "BF") in
  let bf2 =
    param_struct "BF2"
      [ Param.decl outx ]
      [
        field "x"
          ~action:
            (Action.on_success
               [
                 Action.assign outx (field_ref f_x);
                 Action.return_bool (Expr.bool true);
               ])
          (type_ref "BF");
      ]
  in
  let f_x3 = field "x" (bits ~width:6 U32) in
  let bf3 =
    struct_ "BF3"
      [
        field "a" uint8;
        field "x" ~constraint_:Expr.(field_ref f_x3 = int 0) (bits ~width:6 U32);
        field "y" (bits ~width:10 U32);
        field "z" (bits ~width:16 U32);
      ]
  in
  module_ [ typedef bf; typedef ~entrypoint:true bf2; typedef bf3 ]

let enumerations () =
  module_
    [
      enum_decl "Enum8" [ ("Enum8_1", 0); ("Enum8_2", 1); ("Enum8_3", 2) ] uint8;
      enum_decl "Enum32"
        [
          ("Enum32_0", 0); ("Enum32_1", 1); ("Enum32_2", 2); ("Enum32_Next", 100);
        ]
        uint32;
      typedef ~entrypoint:true
        (struct_ "Dummy"
           [ field "e_8" (type_ref "Enum8"); field "e_32" (type_ref "Enum32") ]);
    ]

let field_dependence () =
  let t_struct = param_struct "t" [ param "a" uint32 ] [ field "x" uint32 ] in
  let f_a = field "a" uint32 in
  let s_struct =
    struct_ "s"
      [ field "a" uint32; field "b" (apply (type_ref "t") [ field_ref f_a ]) ]
  in
  let d_casetype =
    casetype_decl "_D"
      [ param "key" uint32 ]
      uint32
      [
        decl_case 1 uint16;
        decl_case 2 uint32;
        decl_case 3 all_bytes;
        decl_case 4 all_zeros;
      ]
  in
  let f_length = field "length" uint32 in
  let f_key = field "key" uint32 in
  let s2 =
    struct_ "s2"
      [
        field "nondep" uint16;
        field "length" uint32;
        field "key" uint32;
        field "pl"
          (nested_at_most ~size:(field_ref f_length)
             (apply (type_ref "D") [ field_ref f_key ]));
        field "pl_array2"
          (nested ~size:(field_ref f_length)
             (apply (type_ref "D") [ field_ref f_key ]));
        field "payload" (apply (type_ref "D") [ field_ref f_key ]);
      ]
  in
  module_
    [
      typedef t_struct;
      typedef ~entrypoint:true s_struct;
      d_casetype;
      typedef ~entrypoint:true s2;
    ]

let gen_struct name s =
  let m = module_ [ typedef ~entrypoint:true s ] in
  to_3d_file (name ^ ".3d") m

let generate () =
  to_3d_file "Bitfields.3d" (bitfields ());
  to_3d_file "Enumerations.3d" (enumerations ());
  to_3d_file "FieldDependence.3d" (field_dependence ());

  (* Demo schemas *)
  gen_struct "Minimal" (struct_of_codec Demo.minimal_codec);
  gen_struct "AllInts" (struct_of_codec Demo.all_ints_codec);
  gen_struct "Bitfield8" (struct_of_codec Demo.bf8_codec);
  gen_struct "Bitfield16" (struct_of_codec Demo.bf16_codec);
  gen_struct "Bitfield32" (struct_of_codec Demo.bf32_codec);
  gen_struct "BoolFields" (struct_of_codec Demo.bool_fields_codec);
  gen_struct "LargeMixed" (struct_of_codec Demo.large_mixed_codec);

  (* Space schemas *)
  gen_struct "CLCW" (struct_of_codec Space.clcw_codec);
  gen_struct "SpacePacket" (struct_of_codec Space.packet_codec);
  gen_struct "TMFrame" (struct_of_codec Space.tm_frame_codec);

  (* Net schemas *)
  List.iter
    (fun s -> gen_struct (struct_name s) s)
    Net.
      [
        struct_of_codec ethernet_codec;
        struct_of_codec ipv4_codec;
        struct_of_codec tcp_codec;
        struct_of_codec udp_codec;
      ];

  (* Standalone specs: one FFI-free [.3d] per protocol family, which the [3d]
     alias compiles to C. *)
  List.iter
    (fun (name, ts) ->
      Wire.Everparse.write ~mode:(`Standalone name) ~outdir:"." ts)
    Wire.Everparse.
      [
        ( "net",
          [
            project ~mode:`Standalone Net.ethernet_codec;
            project ~mode:`Standalone Net.ipv4_codec;
            project ~mode:`Standalone Net.tcp_codec;
            project ~mode:`Standalone Net.udp_codec;
          ] );
        ( "space",
          [
            project ~mode:`Standalone Space.clcw_codec;
            project ~mode:`Standalone Space.packet_codec;
          ] );
        ( "demo",
          [
            project ~mode:`Standalone Demo.enum_demo_codec;
            project ~mode:`Standalone Demo.cases_demo_codec;
          ] );
      ]

(* EverParse's full [--batch] verification of each [.3d] file, by the
   [everparse-3d.exe] that {!Wire_3d.tool} finds. *)
let check files =
  List.iter
    (fun file ->
      match
        Wire_3d.parse_3d ~batch:true ~outdir:(Filename.dirname file)
          (Filename.basename file)
      with
      | Ok () -> ()
      | Error e ->
          Fmt.epr "%s: %s@." file e;
          exit 1)
    files

let () =
  match Array.to_list Sys.argv with
  | _ :: "check" :: files -> check files
  | _ -> generate ()
