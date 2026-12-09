module C254.Cut

(* Spike: the fold of C254.Fold, the walks of its TCP segment and of its
   UDP datagram cut out as functions (step_tcp, step_udp), as a tree that
   keeps a function per optional field's codec would print them. *)

module P = WireGen.OCaml
module R = WireGen.Runtime
module S = C254.Visitor

#set-options "--z3refresh"
#set-options "--z3refresh"

let step_opaque (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{0 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 255}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) : S.t =
(S.valid init (P.to_int f3_ether_type) (Some (P.to_int f5_ipv4_version)) (Some (P.to_int f6_ipv4_ihl)) (Some (P.to_int f7_ipv4_dscp)) (Some (P.to_int f8_ipv4_ecn)) (Some (P.to_int f9_ipv4_total_length)) (Some (P.to_int f10_ipv4_identification)) (Some (P.to_int f11_ipv4_flags)) (Some (P.to_int f12_ipv4_fragment_offset)) (Some (P.to_int f13_ipv4_ttl)) (Some (P.to_int f14_ipv4_protocol)) (Some (P.to_int f15_ipv4_checksum)) (Some (P.to_int f16_ipv4_src)) (Some (P.to_int f17_ipv4_dst)) None None None None None None None None None None None None None None)

let step_udp_checksum (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{17 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 17}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (n:P.int64) (w0:P.int64) (f32_ipv4_udp_length:P.int64{8 <= f32_ipv4_udp_length /\ f32_ipv4_udp_length <= 65535}) : S.t =
if (P.int64_gt f32_ipv4_udp_length n) then (S.invalid init) else
let f33_ipv4_udp_checksum = (P.int64_logand w0 65535) in
let f31_ipv4_udp_dst_port = (P.int64_logand (P.shift_right_logical w0 32) 65535) in
let f30_ipv4_udp_src_port = (P.shift_right_logical w0 48) in
(S.valid init (P.to_int f3_ether_type) (Some (P.to_int f5_ipv4_version)) (Some (P.to_int f6_ipv4_ihl)) (Some (P.to_int f7_ipv4_dscp)) (Some (P.to_int f8_ipv4_ecn)) (Some (P.to_int f9_ipv4_total_length)) (Some (P.to_int f10_ipv4_identification)) (Some (P.to_int f11_ipv4_flags)) (Some (P.to_int f12_ipv4_fragment_offset)) (Some (P.to_int f13_ipv4_ttl)) (Some (P.to_int f14_ipv4_protocol)) (Some (P.to_int f15_ipv4_checksum)) (Some (P.to_int f16_ipv4_src)) (Some (P.to_int f17_ipv4_dst)) None None None None None None None None None None (Some (P.to_int f30_ipv4_udp_src_port)) (Some (P.to_int f31_ipv4_udp_dst_port)) (Some (P.to_int f32_ipv4_udp_length)) (Some (P.to_int f33_ipv4_udp_checksum)))

let step_tcp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{0 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 255}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_1:P.int{0 <= g_1 /\ g_1 + 20 <= P.length buf}) (n:P.int64) : S.t =
let w8 = (P.i64be buf (P.add g_1 8)) in
let bw_3 = (P.int64_logand (P.shift_right_logical w8 16) 65535) in
let f23_ipv4_tcp_data_offset = (P.shift_right_logical bw_3 12) in
if (not (P.int64_ge f23_ipv4_tcp_data_offset 5)) then (S.invalid init) else
if (P.int64_gt (P.shift_left f23_ipv4_tcp_data_offset 2) n) then (S.invalid init) else
let w12 = (P.i64be buf (P.add g_1 12)) in
let f28_ipv4_tcp_urgent = (P.int64_logand w12 65535) in
let f27_ipv4_tcp_checksum = (P.int64_logand (P.shift_right_logical w12 16) 65535) in
let f26_ipv4_tcp_window = (P.int64_logand w8 65535) in
let f25_ipv4_tcp_flags = (P.int64_logand bw_3 511) in
let f24_ipv4_tcp_reserved = (P.int64_logand (P.shift_right_logical bw_3 9) 7) in
let f22_ipv4_tcp_ack = (P.shift_right_logical w8 32) in
let w0 = (P.i64be buf g_1) in
let f21_ipv4_tcp_seq = (P.int64_logand w0 4294967295) in
let f20_ipv4_tcp_dst_port = (P.int64_logand (P.shift_right_logical w0 32) 65535) in
let f19_ipv4_tcp_src_port = (P.shift_right_logical w0 48) in
(S.valid init (P.to_int f3_ether_type) (Some (P.to_int f5_ipv4_version)) (Some (P.to_int f6_ipv4_ihl)) (Some (P.to_int f7_ipv4_dscp)) (Some (P.to_int f8_ipv4_ecn)) (Some (P.to_int f9_ipv4_total_length)) (Some (P.to_int f10_ipv4_identification)) (Some (P.to_int f11_ipv4_flags)) (Some (P.to_int f12_ipv4_fragment_offset)) (Some (P.to_int f13_ipv4_ttl)) (Some (P.to_int f14_ipv4_protocol)) (Some (P.to_int f15_ipv4_checksum)) (Some (P.to_int f16_ipv4_src)) (Some (P.to_int f17_ipv4_dst)) (Some (P.to_int f19_ipv4_tcp_src_port)) (Some (P.to_int f20_ipv4_tcp_dst_port)) (Some (P.to_int f21_ipv4_tcp_seq)) (Some (P.to_int f22_ipv4_tcp_ack)) (Some (P.to_int f23_ipv4_tcp_data_offset)) (Some (P.to_int f24_ipv4_tcp_reserved)) (Some (P.to_int f25_ipv4_tcp_flags)) (Some (P.to_int f26_ipv4_tcp_window)) (Some (P.to_int f27_ipv4_tcp_checksum)) (Some (P.to_int f28_ipv4_tcp_urgent)) None None None None)

let step_udp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{17 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 17}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_2:P.int{0 <= g_2 /\ g_2 + 8 <= P.length buf}) (n_1:P.int64) : S.t =
let w0_1 = (P.i64be buf g_2) in
let f32_ipv4_udp_length = (P.int64_logand (P.shift_right_logical w0_1 16) 65535) in
if (not (P.int64_ge f32_ipv4_udp_length 8)) then (S.invalid init) else
(step_udp_checksum init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version n_1 w0_1 f32_ipv4_udp_length)

let step_ipv4 (buf:P.buf) (off:P.int{0 <= off /\ off <= 144115188075855849}) (len:P.int{0 <= len /\ len <= 144115188075855863 /\ 0 <= len /\ 0 <= off /\ off + len <= P.length buf}) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) : S.t =
let r : P.int = off in
if (P.lt len 34) then (S.invalid init) else
let g : (g:P.int{0 <= g /\ g + 34 <= P.length buf}) = r in
let w14 = (P.i64be buf (P.add g 14)) in
let bw = (P.shift_right_logical w14 56) in
if ((P.int64_lt bw 69) || (P.int64_gt bw 79)) then (S.invalid init) else
let f9_ipv4_total_length = (P.int64_logand (P.shift_right_logical w14 32) 65535) in
let f6_ipv4_ihl = (P.int64_logand bw 15) in
if (not (P.int64_ge f9_ipv4_total_length (P.shift_left f6_ipv4_ihl 2))) then (S.invalid init) else
if (P.int64_gt f9_ipv4_total_length (P.int64_sub (P.int64_of_int len) 14)) then (S.invalid init) else
let f17_ipv4_dst = (P.int64_logand (P.int64_of_int32 (P.i32be buf (P.add g 30))) 0xffffffff) in
let w22 = (P.i64be buf (P.add g 22)) in
let f16_ipv4_src = (P.int64_logand w22 4294967295) in
let f15_ipv4_checksum = (P.int64_logand (P.shift_right_logical w22 32) 65535) in
let f14_ipv4_protocol = (P.int64_logand (P.shift_right_logical w22 48) 255) in
let f13_ipv4_ttl = (P.shift_right_logical w22 56) in
let bw_1 = (P.int64_logand w14 65535) in
let f12_ipv4_fragment_offset = (P.int64_logand bw_1 8191) in
let f11_ipv4_flags = (P.shift_right_logical bw_1 13) in
let f10_ipv4_identification = (P.int64_logand (P.shift_right_logical w14 16) 65535) in
let bw_2 = (P.int64_logand (P.shift_right_logical w14 48) 255) in
let f8_ipv4_ecn = (P.int64_logand bw_2 3) in
let f7_ipv4_dscp = (P.shift_right_logical bw_2 2) in
let f5_ipv4_version = (P.shift_right_logical bw 4) in
let c2_j2 () =
(step_opaque init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version) in
if (P.int64_eq (P.int64_logand bw_1 16383) 0) then (
if (P.int64_eq f14_ipv4_protocol 6) then (
let r_1 : (r_1:P.int{0 <= r_1 /\ r_1 + 14 <= P.length buf}) = (P.add r (P.to_int (P.shift_left f6_ipv4_ihl 2))) in
let n = (P.int64_sub f9_ipv4_total_length (P.shift_left f6_ipv4_ihl 2)) in
if (P.int64_lt n 20) then (S.invalid init) else
let g_1 : (g_1:P.int{0 <= g_1 /\ g_1 + 20 <= P.length buf}) = (P.add r_1 14) in
(step_tcp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_1 n)
) else (
if (P.int64_eq f14_ipv4_protocol 17) then (
let r_2 : (r_2:P.int{0 <= r_2 /\ r_2 + 14 <= P.length buf}) = (P.add r (P.to_int (P.shift_left f6_ipv4_ihl 2))) in
let n_1 = (P.int64_sub f9_ipv4_total_length (P.shift_left f6_ipv4_ihl 2)) in
if (P.int64_lt n_1 8) then (S.invalid init) else
let g_2 : (g_2:P.int{0 <= g_2 /\ g_2 + 8 <= P.length buf}) = (P.add r_2 14) in
(step_udp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_2 n_1)
) else (
(c2_j2 ())
)
)
) else (
(c2_j2 ())
)

let fold_step_within (buf:P.buf) (length:P.int{length == (P.length buf)}) (off:P.int) (len:P.int) (init:S.t) : S.t =
if ((P.lt off 0) || (P.gt len (R.sub length off))) then (S.invalid init) else
let r : (r:P.int{0 <= r /\ r + len <= P.length buf}) = off in
if (P.lt len 14) then (S.invalid init) else
let g : (g:P.int{0 <= g /\ g + 14 <= P.length buf /\ r <= g /\ g + 14 <= r + len}) = r in
let f3_ether_type = (P.int64_of_int (P.u16be buf (P.add g 12))) in
if (P.int64_eq f3_ether_type 2048) then (step_ipv4 buf off len init f3_ether_type) else
(S.valid init (P.to_int f3_ether_type) None None None None None None None None None None None None None None None None None None None None None None None None None None None)

