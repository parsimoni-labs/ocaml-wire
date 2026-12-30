(** Validate every example schema by feeding it to [3d.exe] (parse-only, no
    [--batch]). Skipped when [3d.exe] is unavailable. *)

module Raw = Wire.Private.Everparse.Raw

(* A [Raw] struct is written by [to_3d_file]; a [Codec] is projected with
   [~mode:`Ffi], which adds the entrypoint's parameters, its outputs and the
   setters the visitor takes. *)
type case =
  | Raw of string * Raw.module_
  | Codec : string * 'a Wire.Codec.t -> case
  | Doc of string * Wire.Everparse.t list
      (** A protocol family projected with [~mode:`Standalone] and merged into
          one [<Name>.3d] by {!Wire.Everparse.write}. *)

let case_name = function Raw (n, _) | Codec (n, _) | Doc (n, _) -> n

let raw_struct ?(entrypoint = true) (s : Raw.struct_) =
  let module_ = Raw.module_ [ Raw.typedef ~entrypoint s ] in
  Raw (Raw.struct_name s, module_)

let raw_module name module_ = Raw (name, module_)

(* Whole protocol families projected with the documentation pipeline. *)
let doc_cases =
  [
    Doc
      ( "Net",
        Wire.Everparse.
          [
            project ~mode:`Standalone Net.ethernet_codec;
            project ~mode:`Standalone Net.ipv4_codec;
            project ~mode:`Standalone Net.tcp_codec;
            project ~mode:`Standalone Net.udp_codec;
          ] );
    Doc
      ( "Space",
        Wire.Everparse.
          [
            project ~mode:`Standalone Space.clcw_codec;
            project ~mode:`Standalone Space.packet_codec;
          ] );
    Doc
      ( "Demo",
        Wire.Everparse.
          [
            project ~mode:`Standalone Demo.enum_demo_codec;
            project ~mode:`Standalone Demo.cases_demo_codec;
          ] );
  ]

(* [enum], [enum_open], [lookup], [bit] and [variants] over a [uint32] or
   [int32] base, whose carrier is not [int], each of which must project. *)
let wide_base_struct =
  let open Wire in
  Raw.struct_ "WideBases"
    [
      Raw.field "c32" (enum "Code32" [ ("Code32A", 1); ("Code32B", 2) ] uint32);
      Raw.field "c32be"
        (enum "Code32be" [ ("Code32beA", 1); ("Code32beB", 2) ] uint32be);
      Raw.field "open32" (enum_open "Open32" [ ("Open32A", 1) ] uint32);
      Raw.field "flag" (bit uint32);
      Raw.field "idx" (lookup [ `A; `B; `C ] uint32);
      Raw.field "sign"
        (variants "Sign" [ ("Neg", `Neg); ("Zero", `Zero) ] int32);
    ]

let cases =
  [
    raw_struct wide_base_struct;
    raw_struct Examples_3d.minimal_struct;
    raw_struct Examples_3d.all_ints_struct;
    raw_struct Examples_3d.bf8_struct;
    raw_struct Examples_3d.bf16_struct;
    raw_struct Examples_3d.bf32_struct;
    raw_struct Examples_3d.bool_fields_struct;
    raw_struct Examples_3d.large_mixed_struct;
    raw_struct Examples_3d.mapped_struct;
    raw_struct Examples_3d.cases_demo_struct;
    raw_struct Examples_3d.enum_demo_struct;
    raw_struct Examples_3d.constrained_struct;
    raw_struct Examples_3d.array_struct;
    raw_struct Examples_3d.byte_array_struct;
    raw_struct Examples_3d.all_bytes_struct;
    raw_struct Examples_3d.all_zeros_struct;
    raw_struct Examples_3d.single_elem_struct;
    raw_struct Examples_3d.single_elem_at_most_struct;
    raw_struct Examples_3d.anon_field_struct;
    raw_struct Examples_3d.action_struct;
    raw_struct Examples_3d.action_full_struct;
    raw_struct Examples_3d.param_demo_struct;
    raw_struct Examples_3d.param_payload_struct;
    raw_struct Examples_3d.clcw_struct;
    raw_struct Examples_3d.packet_struct;
    raw_struct Examples_3d.tm_frame_struct;
    raw_struct Examples_3d.ethernet_struct;
    raw_struct Examples_3d.ipv4_struct;
    raw_struct Examples_3d.tcp_struct;
    raw_struct Examples_3d.udp_struct;
    raw_module "Message" Examples_3d.casetype_module;
    raw_module "ExternDemo" Examples_3d.extern_module;
    raw_module "Outer" Examples_3d.type_ref_module;
    Codec ("FullPacket", Space.full_packet_codec);
    Codec ("WholePacket", Space.whole_packet_codec);
    Codec ("TMWithOCF", Space.tm_with_ocf_codec);
    Codec ("InnerCmd", Space.inner_cmd_codec);
    Codec ("OuterHdr", Space.outer_hdr_codec);
    Codec ("EthernetStack", Packet_stack.codec);
    Codec ("CapturedStack", Packet_stack.capture);
    Codec ("ItchMessage", Itch.codec);
    Codec ("EnterOrder", Ouch.enter_order);
  ]
  @ doc_cases

let emit ~outdir = function
  | Raw (name, module_) ->
      let path = Filename.concat outdir (name ^ ".3d") in
      Raw.to_3d_file path module_;
      name ^ ".3d"
  | Codec (_, codec) ->
      let s = Wire.Everparse.project ~mode:`Ffi codec in
      Wire_3d.Private.generate_3d ~outdir [ s ];
      Wire.Everparse.filename s
  | Doc (name, ts) ->
      Wire.Everparse.write ~mode:(`Standalone name) ~outdir ts;
      String.capitalize_ascii name ^ ".3d"

(* A {!Wire_3d.Private.pool} job: 3d.exe parses the case's [.3d], written in
   [dir], or the job fails with EverParse's diagnostic and the [.3d]. *)
let validate case dir =
  let file = emit ~outdir:dir case in
  match Wire_3d.parse_3d ~outdir:dir file with
  | Ok () -> ()
  | Error err ->
      let content =
        try
          In_channel.with_open_text (Filename.concat dir file)
            In_channel.input_all
        with Sys_error _ -> "(could not read .3d)"
      in
      Fmt.failwith "@[<v>%s@,---@,%s@]" err content

let test_schemas () =
  match
    Wire_3d.Private.pool
      (List.map (fun case -> (case_name case, validate case)) cases)
  with
  | Ok _ -> ()
  | Error failed -> Alcotest.failf "EverParse rejected:\n%s" failed

let () =
  if Option.is_none (Wire_3d.tool ()) then begin
    Fmt.pr "everparse-3d.exe not found, skipping validation\n";
    exit 0
  end;
  Alcotest.run "validate_3d"
    [
      ( "schemas",
        [
          Alcotest.test_case
            (Fmt.str "%d schemas" (List.length cases))
            `Quick test_schemas;
        ] );
    ]
