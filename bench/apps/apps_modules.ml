(* The modules Wire_ocaml writes for the application benchmarks;
   [WIRE_SIMD=1] generates g_tm_frame with [~simd:true]. *)

let frame_loss = Wire_gen.reduce ~name:"frame_loss" Space.frame_loss

let packets_hash =
  Wire_gen.reduce ~name:"packets_hash" Gateway_workload.packets_hash

let all =
  let simd = Sys.getenv_opt "WIRE_SIMD" = Some "1" in
  Wire_ocaml.
    [
      make ~name:"g_space_packet" ~reduces:[ packets_hash ] Space.packet_codec;
      make ~name:"g_whole_packet"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Space.bf_wp_apid ] ]
        Space.whole_packet_codec;
      make ~name:"g_tm_frame" ~simd ~reduces:[ frame_loss ] Space.tm_frame_codec;
      make ~name:"g_itch"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Itch.f_message ] ]
        Itch.codec;
      make ~name:"g_ouch" Ouch.enter_order;
    ]
