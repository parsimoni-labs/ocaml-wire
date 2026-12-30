module Raw = Wire.Private.Everparse.Raw

let write_struct (s : Raw.struct_) =
  let name = Raw.struct_name s in
  let module_ = Raw.module_ [ Raw.typedef ~entrypoint:true s ] in
  Raw.to_3d_file (name ^ ".3d") module_

let write_named_module file module_ = Raw.to_3d_file file module_

let () =
  List.iter write_struct
    [
      Examples_3d.minimal_struct;
      Examples_3d.all_ints_struct;
      Examples_3d.bf8_struct;
      Examples_3d.bf16_struct;
      Examples_3d.bf32_struct;
      Examples_3d.bool_fields_struct;
      Examples_3d.large_mixed_struct;
      Examples_3d.mapped_struct;
      Examples_3d.cases_demo_struct;
      Examples_3d.enum_demo_struct;
      Examples_3d.constrained_struct;
      Examples_3d.array_struct;
      Examples_3d.byte_array_struct;
      Examples_3d.all_bytes_struct;
      Examples_3d.all_zeros_struct;
      Examples_3d.single_elem_struct;
      Examples_3d.single_elem_at_most_struct;
      Examples_3d.anon_field_struct;
      Examples_3d.action_struct;
      Examples_3d.action_full_struct;
      Examples_3d.param_demo_struct;
      Examples_3d.param_payload_struct;
      Examples_3d.clcw_struct;
      Examples_3d.packet_struct;
      Wire.Private.Everparse.Raw.struct_of_codec Space.full_packet_codec;
      Examples_3d.tm_frame_struct;
      Wire.Private.Everparse.Raw.struct_of_codec Space.tm_with_ocf_codec;
      Wire.Private.Everparse.Raw.struct_of_codec Space.inner_cmd_codec;
      Wire.Private.Everparse.Raw.struct_of_codec Space.outer_hdr_codec;
      Examples_3d.ethernet_struct;
      Examples_3d.ipv4_struct;
      Examples_3d.tcp_struct;
      Examples_3d.udp_struct;
    ];
  List.iter
    (fun (file, module_) -> write_named_module file module_)
    [
      ("Message.3d", Examples_3d.casetype_module);
      ("ExternDemo.3d", Examples_3d.extern_module);
      ("Outer.3d", Examples_3d.type_ref_module);
    ];
  (* Documentation specs: a whole protocol family in one readable [.3d],
     projected without the FFI scaffolding (see [Wire.Everparse.project]). *)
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
