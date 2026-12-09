module C254.Nodes

(* Spike, written by hand as Wire_fstar would print it: the parser 3d.exe
   writes for C254, read type by type. Each reading names the readings of
   the types its type names; none is unfolded into another. *)

open WireGen.Lib
module P = WireGen.OCaml
module LP = LowParse.Spec.Base

type udp_o = { u_src:P.int; u_dst:P.int; u_len:P.int; u_ck:P.int }

type tcp_o = { t_src:P.int; t_dst:P.int; t_seq:P.int; t_ack:P.int; t_doff:P.int;
               t_res:P.int; t_flags:P.int; t_win:P.int; t_ck:P.int; t_urg:P.int }

type ipv4_o = { i_ver:P.int; i_ihl:P.int; i_dscp:P.int; i_ecn:P.int; i_tl:P.int;
                i_id:P.int; i_flags:P.int; i_frag:P.int; i_ttl:P.int; i_proto:P.int;
                i_ck:P.int; i_src:P.int; i_dst:P.int;
                i_tcp:option tcp_o; i_udp:option udp_o }

type eth_o = { e_type:P.int; e_ip:option ipv4_o }

let read_udp (s:bytes) : option (udp_o & nat) =
  let len = Seq.length s in
  if len < 8 then None else
  let l = be s 4 2 in
  if not (l >= 8) then None else
  if len < l then None else
  Some ({ u_src = be s 0 2; u_dst = be s 2 2; u_len = l; u_ck = be s 6 2 }, (l <: nat))

let read_tcp (s:bytes) : option (tcp_o & nat) =
  let len = Seq.length s in
  if len < 20 then None else
  let w = be s 12 2 in
  let d = P.bits w 12 4 in
  if not (d >= 5) then None else
  if len < d * 4 then None else
  Some ({ t_src = be s 0 2; t_dst = be s 2 2; t_seq = be s 4 4; t_ack = be s 8 4;
          t_doff = d; t_res = P.bits w 9 3; t_flags = P.bits w 0 9;
          t_win = be s 14 2; t_ck = be s 16 2; t_urg = be s 18 2 }, (d * 4 <: nat))

(* A region of [tl - ihl * 4] bytes that holds one value at its start. *)
let read_region (#o:Type) (read:bytes -> option (o & nat)) (tl ihl:nat) (s:bytes)
  : option (o & nat) =
  if not (tl >= ihl * 4) then None else
  let n : nat = tl - ihl * 4 in
  if Seq.length s < n then None else
  match read (Seq.slice s 0 n) with
  | None -> None
  | Some (x, _) -> Some (x, n)

let read_region_udp (tl ihl:nat) (s:bytes) = read_region read_udp tl ihl s
let read_region_tcp (tl ihl:nat) (s:bytes) = read_region read_tcp tl ihl s

let read_opt_udp (present:bool) (tl ihl:nat) (s:bytes) : option (option udp_o & nat) =
  WireGen.Compose.opt_read present (read_region_udp tl ihl s)

let read_opt_tcp (present:bool) (tl ihl:nat) (s:bytes) : option (option tcp_o & nat) =
  WireGen.Compose.opt_read present (read_region_tcp tl ihl s)

let read_ipv4 (s:bytes) : option (ipv4_o & nat) =
  let len = Seq.length s in
  if len < 20 then None else
  let b0 = be s 0 1 in
  let ihl = P.bits b0 0 4 in
  let ver = P.bits b0 4 4 in
  if not (ihl >= 5 && ver = 4) then None else
  let b1 = be s 1 1 in
  let tl = be s 2 2 in
  if not (tl >= ihl * 4) then None else
  let w = be s 6 2 in
  let flags = P.bits w 13 3 in
  let frag = P.bits w 0 13 in
  let proto = be s 9 1 in
  let p0 : nat = ihl * 4 in
  if len < p0 then None else
  let whole = flags % 2 = 0 && frag = 0 in
  let is_tcp = whole && proto = 6 in
  let is_udp = whole && proto = 17 in
  match read_opt_tcp is_tcp tl ihl (Seq.slice s p0 (Seq.length s)) with
  | None -> None
  | Some (tcp, c1) ->
    let p1 : nat = p0 + c1 in
    if len < p1 then None else
    match read_opt_udp is_udp tl ihl (Seq.slice s p1 (Seq.length s)) with
    | None -> None
    | Some (udp, c2) ->
      let p2 : nat = p1 + c2 in
      let n : nat = if not (is_tcp || is_udp) then tl - ihl * 4 else 0 in
      if len < p2 + n then None else
      Some ({ i_ver = ver; i_ihl = ihl; i_dscp = P.bits b1 2 6; i_ecn = P.bits b1 0 2;
              i_tl = tl; i_id = be s 4 2; i_flags = flags; i_frag = frag;
              i_ttl = be s 8 1; i_proto = proto; i_ck = be s 10 2;
              i_src = be s 12 4; i_dst = be s 16 4; i_tcp = tcp; i_udp = udp },
            (p2 + n <: nat))

let read_opt_ipv4 (present:bool) (s:bytes) : option (option ipv4_o & nat) =
  WireGen.Compose.opt_read present (read_ipv4 s)

let read_eth (s:bytes) : option (eth_o & nat) =
  let len = Seq.length s in
  if len < 14 then None else
  let et = be s 12 2 in
  match read_opt_ipv4 (et = 2048) (Seq.slice s 14 (Seq.length s)) with
  | None -> None
  | Some (ip, c) -> Some ({ e_type = et; e_ip = ip }, (14 + c <: nat))

(* The value 3d.exe's parser builds, its own type written out, the types
   it names left as 3d.exe names them. *)
let value : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))

val spec (s:bytes) : GTot (option value)

val answer (#r:Type) (invalid:unit -> r) (valid:eth_o -> r) (o:option value) : r

(* The top of the composition: the parser's answer is the reading's. *)
val eth_is_3d (#r:Type) (invalid:unit -> r) (valid:eth_o -> r) (s:bytes)
  : Lemma (answer invalid valid (spec s) ==
           (match read_eth s with
            | None -> invalid ()
            | Some (o, _) -> valid o))
