(* The modules Wire_ocaml writes for the application benchmarks, for the
   compiler that builds the generator. With [WIRE_SIMD=1] in the environment,
   which the rule sets on OxCaml for arm64 or amd64, g_tm_frame is generated
   with [~simd:true]. *)

let frame_loss = Wire_gen.reduce ~name:"frame_loss" Space.frame_loss

let all =
  let simd = Sys.getenv_opt "WIRE_SIMD" = Some "1" in
  Wire_ocaml.
    [
      v ~name:"g_space_packet" Space.packet_codec;
      v ~name:"g_whole_packet"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Space.bf_wp_apid ] ]
        Space.whole_packet_codec;
      v ~name:"g_tm_frame" ~simd ~reduces:[ frame_loss ] Space.tm_frame_codec;
      v ~name:"g_itch"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Itch.f_message ] ]
        Itch.codec;
      v ~name:"g_ouch" Ouch.enter_order;
    ]
