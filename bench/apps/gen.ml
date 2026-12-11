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

let () =
  match Sys.argv with
  | [| _; "--rust"; dir |] ->
      let rs name ?folds ?reduces c =
        write
          (Filename.concat dir (name ^ ".rs"))
          (Wire_rust.to_rs (Wire_rust.v ~name ?folds ?reduces c))
      in
      rs "space_packet" Space.packet_codec;
      rs "whole_packet"
        ~folds:[ Wire_ocaml.fold Wire.Codec.[ Space.bf_wp_apid ] ]
        Space.whole_packet_codec;
      rs "tm_frame" ~reduces:[ Apps_modules.frame_loss ] Space.tm_frame_codec;
      rs "itch"
        ~folds:[ Wire_ocaml.fold Wire.Codec.[ Itch.f_message ] ]
        Itch.codec;
      rs "ouch" Ouch.enter_order
  | _ -> Wire_ocaml.main Apps_modules.all
