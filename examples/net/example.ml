(** Demonstrates zero-copy TCP/IP header parsing with Wire.

    Three nested protocol layers checked once each and read in place through
    views: no intermediate record allocation, no buffer copies. *)

open Wire
open Net
module Slice = Bytesrw.Bytes.Slice

(* [view c b ~off] is the view of the record of [c] at [off] in [b]. *)
let view c b ~off =
  match View.check c b ~off with
  | Ok v -> v
  | Error e -> Fmt.failwith "%a" Error.pp e

let () =
  let buf = (tcp_frame_data 1).(0) in

  Fmt.pr "TCP/IP Zero-Copy Header Parsing with Wire\n";
  Fmt.pr "==========================================\n\n";
  Fmt.pr "Frame: %d bytes in a single buffer\n\n" (Bytes.length buf);

  (* Layer 1: Ethernet -- read ethertype, navigate to IPv4 sub-region *)
  let eth = view ethernet_codec buf ~off:0 in
  let etype = View.get eth bf_eth_ethertype in
  let ip_off = Slice.first (View.get eth bf_eth_payload) in
  Fmt.pr "Ethernet: ethertype=0x%04X payload_off=%d\n" (UInt16.to_int etype)
    ip_off;

  (* Layer 2: IPv4 -- read fields, navigate to TCP sub-region *)
  let ip = view ipv4_codec buf ~off:ip_off in
  let protocol = View.get ip bf_ip_protocol in
  let src = View.get ip bf_ip_src in
  let dst = View.get ip bf_ip_dst in
  let tcp_off = Slice.first (View.get ip bf_ip_payload) in
  Fmt.pr "IPv4:     protocol=%d src=%a dst=%a payload_off=%d\n"
    (UInt8.to_int protocol) pp_ipv4_addr src pp_ipv4_addr dst tcp_off;

  (* Layer 3: TCP -- read fields *)
  let tcp = view tcp_codec buf ~off:tcp_off in
  let src_port = View.get tcp bf_tcp_src_port in
  let dst_port = View.get tcp bf_tcp_dst_port in
  let syn = View.get tcp bf_tcp_syn in
  let ack = View.get tcp bf_tcp_ack in
  Fmt.pr "TCP:      %d -> %d SYN=%b ACK=%b\n\n" (UInt16.to_int src_port)
    (UInt16.to_int dst_port) syn ack;

  (* In-place mutation: change destination port *)
  (match View.set tcp bf_tcp_dst_port (UInt16.of_int 8080) with
  | Ok () -> ()
  | Error e -> Fmt.failwith "%a" Error.pp e);
  Fmt.pr "After set: TCP dst_port=%d\n"
    (UInt16.to_int (View.get tcp bf_tcp_dst_port));

  Fmt.pr
    "\n\
     3 protocol layers parsed from a single %dB buffer, zero allocation for \
     int fields.\n"
    (Bytes.length buf)
