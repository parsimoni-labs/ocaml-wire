(* APID demux: the packet stream; the router, which iterates over its whole
   packets with [View.iter]; and the per-packet step of bench/routing, each
   header checked by Wire's [View.check] and its fields read from the view
   with [View.get]. *)

module C = Wire.Codec
module V = Wire.View

let cf_sp_apid = Space.bf_sp_apid
let cf_sp_data_len = Space.bf_sp_data_len

let apid_of_index i =
  let r = i mod 100 in
  if r < 40 then i mod 256
  else if r < 75 then 256 + (i mod 768)
  else if r < 95 then 1024 + (i mod 512)
  else 0x7FF

let payload_size_of_apid apid =
  if apid < 256 then 32
  else if apid < 1024 then 256
  else if apid < 1536 then 64
  else 8

(* [n] whole packets, then one whose data field runs past the end of the
   buffer, as a capture that ends inside a packet: a reader of the stream
   routes the [n] whole packets and stops at the cut one. *)
let generate_stream n =
  let total = ref 0 in
  let hdr = Wire.Codec.min_size Space.packet_codec in
  for i = 0 to n - 1 do
    let apid = apid_of_index i in
    total := !total + hdr + payload_size_of_apid apid
  done;
  let tail = payload_size_of_apid (apid_of_index n) / 2 in
  total := !total + hdr + tail;
  let buf = Bytes.create !total in
  let off = ref 0 in
  let payload_total = ref 0 in
  for i = 0 to n do
    let apid = apid_of_index i in
    let plen = payload_size_of_apid apid in
    let o = !off in
    C.encode Space.packet_codec
      {
        Space.packet_default with
        Space.apid;
        seq_count = i mod 16384;
        data_len = Wire.UInt16.v (plen - 1);
      }
      buf ~off:o;
    off := o + hdr + plen;
    payload_total := !payload_total + if i < n then plen else tail
  done;
  (buf, !total, !payload_total)

let n_apids = 2048 (* 11-bit APID field: 0..2047 *)
let n_routes = 4

let table () =
  Array.init n_apids (fun apid ->
      if apid < 256 then 0
      else if apid < 1024 then 1
      else if apid < 1536 then 2
      else 3)

let routing_table = table ()

let pp_counts ppf (hk, sci, diag, idle) =
  Fmt.pf ppf "(hk=%d sci=%d diag=%d idle=%d)" hk sci diag idle

let route_of_apid apid = routing_table.(apid)
let hdr = Wire.Codec.min_size Space.packet_codec

(* A header is checked once, then its APID and data length read from its
   view. *)
type state = { off : int ref; handler_counts : int array }

let step ~buf ~total_bytes state () =
  if !(state.off) + hdr > total_bytes then state.off := 0;
  let o = !(state.off) in
  match V.check Space.packet_codec buf ~off:o with
  | Ok v ->
      let apid = V.get v cf_sp_apid in
      let dlen = V.get v cf_sp_data_len in
      let route = route_of_apid apid in
      state.handler_counts.(route) <- state.handler_counts.(route) + 1;
      state.off := o + hdr + Wire.UInt16.to_int dlen + 1
  | Error _ -> state.off := 0

let state () = { off = ref 0; handler_counts = Array.make n_routes 0 }

let reset state =
  state.off := 0;
  Array.fill state.handler_counts 0 n_routes 0

let counts state =
  ( state.handler_counts.(0),
    state.handler_counts.(1),
    state.handler_counts.(2),
    state.handler_counts.(3) )

(* Every whole packet of the stream, in one pass of [View.iter] over the
   whole-packet codec, which hands [f] the APID of each and stops at the
   packet the end of [buf] cuts. *)
let iter_apids = V.iter Space.whole_packet_codec C.[ Space.bf_wp_apid ]

let route table buf =
  let counts = Array.make n_routes 0 in
  (match
     iter_apids buf ~f:(fun apid ->
         let r = table.(apid) in
         counts.(r) <- counts.(r) + 1)
   with
  | Ok () | Error _ -> ());
  (counts.(0), counts.(1), counts.(2), counts.(3))

let run_packets ~buf ~total_bytes state n_pkts =
  let step = step ~buf ~total_bytes state in
  for _ = 0 to n_pkts - 1 do
    step ()
  done;
  counts state

(* The header {!Space.packet_default} encodes, a telemetry packet with a
   secondary header, unsegmented, with the three fields a router writes. *)
let stamp out o ~apid ~seq ~dlen =
  C.encode Space.packet_codec
    { Space.packet_default with Space.apid; seq_count = seq; data_len = dlen }
    out ~off:o

let restamp ~buf ~total_bytes ~out n =
  let seqs = Array.make n_routes 0 in
  let off = ref 0 in
  for _ = 1 to n do
    if !off + hdr > total_bytes then off := 0;
    let o = !off in
    match V.check Space.packet_codec buf ~off:o with
    | Ok v ->
        let apid = V.get v cf_sp_apid in
        let dlen = V.get v cf_sp_data_len in
        let route = route_of_apid apid in
        let seq = seqs.(route) in
        seqs.(route) <- (seq + 1) land 0x3FFF;
        stamp out o ~apid ~seq ~dlen;
        off := o + hdr + Wire.UInt16.to_int dlen + 1
    | Error _ -> off := 0
  done
