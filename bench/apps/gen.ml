(* The code generated from the codecs the application benchmarks read and
   write: with [--rust DIR] the Rust modules in [DIR], otherwise the OCaml
   modules {!Wire_ocaml.main} writes for the compiler that builds this
   generator. The TM frame modules carry the reduction [frame_loss] and the
   ITCH modules the fold of the message's case. *)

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
          (Wire_rust.to_rs (Wire_rust.make ~name ?folds ?reduces c))
      in
      rs "space_packet"
        ~reduces:[ Apps_modules.packets_hash ]
        Space.packet_codec;
      rs "whole_packet"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Space.bf_wp_apid ] ]
        Space.whole_packet_codec;
      rs "tm_frame" ~reduces:[ Apps_modules.frame_loss ] Space.tm_frame_codec;
      rs "itch"
        ~folds:[ Wire_gen.fold Wire.Codec.[ Itch.f_message ] ]
        Itch.codec;
      rs "ouch" Ouch.enter_order
  | _ -> Wire_ocaml.main Apps_modules.all
