(* Writes the code Wire generates from the codecs the application benchmarks
   read and write, Space.packet_codec, Space.whole_packet_codec,
   Space.tm_frame_codec, Itch.codec and Ouch.enter_order.

   With [--rust DIR], in [DIR]: the modules Wire_rust writes, space_packet.rs,
   whole_packet.rs, tm_frame.rs, itch.rs and ouch.rs. Otherwise the modules Wire_ocaml writes,
   g_space_packet, g_whole_packet, g_tm_frame, g_itch and g_ouch, as {!Wire_ocaml.main} reads
   its command line, for the compiler that builds this generator. The TM
   frame modules have the reduction [frame_loss] of {!Space.frame_loss},
   which frame_loss runs, and the ITCH modules the fold of the message's
   case, which itch runs. With
   [WIRE_SIMD=1] in the environment, which the rule sets on OxCaml for arm64
   or amd64, g_tm_frame is generated with [~simd:true]. *)

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

let frame_loss = Wire_ocaml.reduce ~name:"frame_loss" Space.frame_loss

let () =
  match Sys.argv with
  | [| _; "--rust"; dir |] ->
      let rs name ?fold ?reduces c =
        write
          (Filename.concat dir (name ^ ".rs"))
          (Wire_rust.to_rs (Wire_rust.v ~name ?fold ?reduces c))
      in
      rs "space_packet" Space.packet_codec;
      rs "whole_packet" ~fold:[ "apid" ] Space.whole_packet_codec;
      rs "tm_frame" ~reduces:[ frame_loss ] Space.tm_frame_codec;
      rs "itch" ~fold:[ "body" ] Itch.codec;
      rs "ouch" Ouch.enter_order
  | _ ->
      let simd = Sys.getenv_opt "WIRE_SIMD" = Some "1" in
      Wire_ocaml.(
        main
          [
            v ~name:"g_space_packet" Space.packet_codec;
            v ~name:"g_whole_packet"
              ~folds:[ fold Wire.Codec.[ Space.bf_wp_apid ] ]
              Space.whole_packet_codec;
            v ~name:"g_tm_frame" ~simd ~reduces:[ frame_loss ]
              Space.tm_frame_codec;
            v ~name:"g_itch"
              ~folds:[ fold Wire.Codec.[ Itch.f_message ] ]
              Itch.codec;
            v ~name:"g_ouch" Ouch.enter_order;
          ])
