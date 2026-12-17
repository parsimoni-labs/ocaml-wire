(* The rows of the flow classifier that parse with Wire.Codec or with the
   generated modules, and the row that takes the keys from an array:
   each hands the key of every packet to [Flow_table]. The dune rules of this
   directory copy this file as [Flow_rows_parse], with [Flow_table] standing
   for [Flow_sum], and as [Flow_rows_keys], with [Flow_table] standing for
   [Flow_keys], so that every compiler calls each sink directly: a functor
   over the sink would call it through a closure on OCaml without flambda.

   The rows parse with the checks of [Packet_stack.capture]; bench.ml
   describes them. *)

open Wire

(* [Wire.Codec]: the pcap record around each frame bounds it, and
   [Codec.decode] builds the nested value of [Packet_stack.capture]. *)
let pcap_record =
  let incl_len = Field.v "incl_len" uint32 in
  Codec.v "PcapRecord"
    (fun _ _ _ _ p -> p)
    Codec.
      [
        (Field.v "ts_sec" uint32 $ fun _ -> UInt32.zero);
        (Field.v "ts_frac" uint32 $ fun _ -> UInt32.zero);
        (incl_len $ fun _ -> UInt32.zero);
        (Field.v "orig_len" uint32 $ fun _ -> UInt32.zero);
        Field.v "packet"
          (nested_at_most ~size:(Field.ref incl_len)
             (Wire.codec Packet_stack.capture))
        $ Fun.id;
      ]

let classify_value (p : Packet_stack.capture) =
  let port = UInt16.to_int in
  match (p.ipv4, p.ipv6) with
  | Some ip, _ ->
      let ports =
        match (ip.tcp, ip.udp) with
        | Some t, _ -> (port t.src_port lsl 16) lor port t.dst_port
        | _, Some u -> (port u.src_port lsl 16) lor port u.dst_port
        | _ -> 0
      in
      Flow_table.add4 ~src:(UInt32.to_int ip.src) ~dst:(UInt32.to_int ip.dst)
        ~proto:(UInt8.to_int ip.protocol) ~ports
        ~bytes:(UInt16.to_int ip.total_length)
  | _, Some ip ->
      let ports =
        match (ip.tcp, ip.udp) with
        | Some t, _ -> (port t.src_port lsl 16) lor port t.dst_port
        | _, Some u -> (port u.src_port lsl 16) lor port u.dst_port
        | _ -> 0
      in
      let w = UInt32.to_int in
      Flow_table.add6 ~s0:(w ip.src0) ~s1:(w ip.src1) ~s2:(w ip.src2)
        ~s3:(w ip.src3) ~d0:(w ip.dst0) ~d1:(w ip.dst1) ~d2:(w ip.dst2)
        ~d3:(w ip.dst3)
        ~proto:(UInt8.to_int ip.next_header)
        ~ports
        ~bytes:(40 + UInt16.to_int ip.payload_length)
  | None, None -> ()

let flow_codec buf (offs : int array) _ =
  for i = 0 to Array.length offs - 1 do
    match Codec.decode pcap_record buf ~off:(offs.(i) - 16) with
    | Error _ -> ()
    | Ok p -> classify_value p
  done

(* wire.ocaml, linked headers: the record modules of the fixed headers, and
   the harness making the checks that link them, the bounds against the
   capture ending at [cap] included. *)
let view_ports buf ~cap o proto =
  if proto = 6 then
    match G_tcp.check buf ~off:o with
    | Error _ -> -1
    | Ok t ->
        if o + (G_tcp.data_offset t * 4) > cap then -1
        else
          (UInt16.to_int (G_tcp.src_port t) lsl 16)
          lor UInt16.to_int (G_tcp.dst_port t)
  else if proto = 17 then
    if o + 8 > cap then -1
    else
      match G_udp.check buf ~off:o with
      | Error _ -> -1
      | Ok u ->
          (UInt16.to_int (G_udp.src_port u) lsl 16)
          lor UInt16.to_int (G_udp.dst_port u)
  else 0

let view_ipv4 buf ~cap o =
  if o + 20 <= cap then
    match G_ipv4.check buf ~off:o with
    | Error _ -> ()
    | Ok ip ->
        let hlen = (G_ipv4.ihl ip :> int) * 4
        and total = UInt16.to_int (G_ipv4.total_length ip) in
        if total >= hlen && o + hlen <= cap then
          let proto = UInt8.to_int (G_ipv4.protocol ip) in
          let ports =
            if G_ipv4.flags ip land 1 <> 0 || G_ipv4.fragment_offset ip <> 0
            then 0
            else view_ports buf ~cap (o + hlen) proto
          in
          if ports >= 0 then
            Flow_table.add4
              ~src:(UInt32.to_int (G_ipv4.src_addr ip))
              ~dst:(UInt32.to_int (G_ipv4.dst_addr ip))
              ~proto ~ports ~bytes:total

let view_ipv6 buf ~cap o =
  if o + 40 <= cap then
    match G_ipv6.check buf ~off:o with
    | Error _ -> ()
    | Ok ip ->
        let proto = UInt8.to_int (G_ipv6.next_header ip) in
        let ports = view_ports buf ~cap (o + 40) proto in
        if ports >= 0 then
          Flow_table.add6
            ~s0:(UInt32.to_int (G_ipv6.src0 ip))
            ~s1:(UInt32.to_int (G_ipv6.src1 ip))
            ~s2:(UInt32.to_int (G_ipv6.src2 ip))
            ~s3:(UInt32.to_int (G_ipv6.src3 ip))
            ~d0:(UInt32.to_int (G_ipv6.dst0 ip))
            ~d1:(UInt32.to_int (G_ipv6.dst1 ip))
            ~d2:(UInt32.to_int (G_ipv6.dst2 ip))
            ~d3:(UInt32.to_int (G_ipv6.dst3 ip))
            ~proto ~ports
            ~bytes:(40 + UInt16.to_int (G_ipv6.payload_length ip))

let view_frame buf o caplen =
  let cap = o + caplen in
  if caplen >= 14 then
    match G_eth.check buf ~off:o with
    | Error _ -> ()
    | Ok e ->
        let ty = UInt16.to_int (G_eth.ether_type e) in
        if ty = 0x0800 then view_ipv4 buf ~cap (o + 14)
        else if ty = 0x86dd then view_ipv6 buf ~cap (o + 14)

let flow_view buf (offs : int array) (lens : int array) =
  for i = 0 to Array.length offs - 1 do
    view_frame buf offs.(i) lens.(i)
  done

(* wire.ocaml check/view: the views the scanner of [Packet_stack.capture]
   writes. [check] makes every check of the frame once; each sub-record is
   then entered through the [sub_<field>] of its field, which tests its
   presence and places it again, and each field read by its accessor. *)
module S = G_capture

let check_ipv4 ip =
  let ports =
    match S.Captured_ipv4.sub_tcp ip with
    | Some t ->
        ((S.Stack_tcp.src_port t :> int) lsl 16)
        lor (S.Stack_tcp.dst_port t :> int)
    | None -> (
        match S.Captured_ipv4.sub_udp ip with
        | Some u ->
            ((S.Stack_udp_header.src_port u :> int) lsl 16)
            lor (S.Stack_udp_header.dst_port u :> int)
        | None -> 0)
  in
  Flow_table.add4
    ~src:(UInt32.to_int (S.Captured_ipv4.src ip))
    ~dst:(UInt32.to_int (S.Captured_ipv4.dst ip))
    ~proto:(S.Captured_ipv4.protocol ip :> int)
    ~ports
    ~bytes:(S.Captured_ipv4.total_length ip :> int)

let check_ipv6 ip =
  let ports =
    match S.Stack_ipv6.sub_tcp ip with
    | Some t ->
        ((S.Stack_tcp.src_port t :> int) lsl 16)
        lor (S.Stack_tcp.dst_port t :> int)
    | None -> (
        match S.Stack_ipv6.sub_udp ip with
        | Some u ->
            ((S.Stack_udp_header.src_port u :> int) lsl 16)
            lor (S.Stack_udp_header.dst_port u :> int)
        | None -> 0)
  in
  Flow_table.add6
    ~s0:(UInt32.to_int (S.Stack_ipv6.src0 ip))
    ~s1:(UInt32.to_int (S.Stack_ipv6.src1 ip))
    ~s2:(UInt32.to_int (S.Stack_ipv6.src2 ip))
    ~s3:(UInt32.to_int (S.Stack_ipv6.src3 ip))
    ~d0:(UInt32.to_int (S.Stack_ipv6.dst0 ip))
    ~d1:(UInt32.to_int (S.Stack_ipv6.dst1 ip))
    ~d2:(UInt32.to_int (S.Stack_ipv6.dst2 ip))
    ~d3:(UInt32.to_int (S.Stack_ipv6.dst3 ip))
    ~proto:(S.Stack_ipv6.next_header ip :> int)
    ~ports
    ~bytes:(40 + (S.Stack_ipv6.payload_length ip :> int))

let check_frame buf o caplen =
  match S.check buf ~off:o ~len:caplen with
  | Error _ -> ()
  | Ok v -> (
      match S.sub_ipv4 v with
      | Some ip -> check_ipv4 ip
      | None -> (
          match S.sub_ipv6 v with Some ip -> check_ipv6 ip | None -> ()))

let flow_check buf (offs : int array) (lens : int array) =
  for i = 0 to Array.length offs - 1 do
    check_frame buf offs.(i) lens.(i)
  done

(* wire.ocaml fold: the fold of [Packet_stack.capture] over the frames of the
   index, its [f] given the classifier's fields, each under a layer an
   option: [ipv4.protocol] is [None] where the packet holds no IPv4 header,
   [ipv4.tcp.src_port] where it holds no TCP header. *)
let some f = function Some x -> f x | None -> 0
let u16 = some UInt16.to_int
let u32 = some UInt32.to_int

let[@inline always] ports tcp_sp tcp_dp udp_sp udp_dp =
  match (tcp_sp, udp_sp) with
  | Some sp, _ -> (UInt16.to_int sp lsl 16) lor u16 tcp_dp
  | None, Some sp -> (UInt16.to_int sp lsl 16) lor u16 udp_dp
  | None, None -> 0

let[@inline always] classify () ~ipv4_total_length:len4 ~ipv4_protocol:proto4
    ~ipv4_src:src4 ~ipv4_dst:dst4 ~ipv4_tcp_src_port:tsp4
    ~ipv4_tcp_dst_port:tdp4 ~ipv4_udp_src_port:usp4 ~ipv4_udp_dst_port:udp4
    ~ipv6_payload_length:len6 ~ipv6_next_header:nh6 ~ipv6_src0:s0 ~ipv6_src1:s1
    ~ipv6_src2:s2 ~ipv6_src3:s3 ~ipv6_dst0:d0 ~ipv6_dst1:d1 ~ipv6_dst2:d2
    ~ipv6_dst3:d3 ~ipv6_tcp_src_port:tsp6 ~ipv6_tcp_dst_port:tdp6
    ~ipv6_udp_src_port:usp6 ~ipv6_udp_dst_port:udp6 =
  match (proto4, nh6) with
  | Some proto, _ ->
      Flow_table.add4 ~src:(u32 src4) ~dst:(u32 dst4)
        ~proto:(UInt8.to_int proto)
        ~ports:(ports tsp4 tdp4 usp4 udp4)
        ~bytes:(u16 len4)
  | None, Some nh ->
      Flow_table.add6 ~s0:(u32 s0) ~s1:(u32 s1) ~s2:(u32 s2) ~s3:(u32 s3)
        ~d0:(u32 d0) ~d1:(u32 d1) ~d2:(u32 d2) ~d3:(u32 d3)
        ~proto:(UInt8.to_int nh)
        ~ports:(ports tsp6 tdp6 usp6 udp6)
        ~bytes:(40 + u16 len6)
  | None, None -> ()

let flow_fold buf (offs : int array) (lens : int array) =
  G_flow.fold buf ~offs ~lens ~invalid:Fun.id ~init:() ~f:classify
  |> Result.fold ~ok:Fun.id ~error:snd

(* The keys [keys] of {!Flow_keys}, handed to the sink without a parse. *)
let replay (keys : int array) =
  for i = 0 to (Array.length keys / Flow_keys.stride) - 1 do
    let k = i * Flow_keys.stride in
    if keys.(k) = 4 then
      Flow_table.add4
        ~src:keys.(k + 4)
        ~dst:keys.(k + 8)
        ~proto:keys.(k + 1)
        ~ports:keys.(k + 2)
        ~bytes:keys.(k + 3)
    else
      Flow_table.add6
        ~s0:keys.(k + 4)
        ~s1:keys.(k + 5)
        ~s2:keys.(k + 6)
        ~s3:keys.(k + 7)
        ~d0:keys.(k + 8)
        ~d1:keys.(k + 9)
        ~d2:keys.(k + 10)
        ~d3:keys.(k + 11)
        ~proto:keys.(k + 1)
        ~ports:keys.(k + 2)
        ~bytes:keys.(k + 3)
  done
