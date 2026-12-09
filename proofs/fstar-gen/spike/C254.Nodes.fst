module C254.Nodes

friend EverParse3d.Prelude
friend C254

open WireGen.Lib
module P = WireGen.OCaml
module LP = LowParse.Spec.Base
module EP = EverParse3d.Prelude
module U32 = FStar.UInt32

(* Each query to a fresh Z3. *)
#set-options "--z3refresh"

let nlist_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) (s:LP.bytes)
  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 EP.parse____UINT8) s in
           (Some? r <==> Seq.length s >= U32.v n) /\
           (match r with Some (_, k) -> k == U32.v n | None -> True))
          [SMTPat (LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 EP.parse____UINT8) s)]
  = fldata_u8_list (U32.v n) s

let nlist_parse_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) (s:LP.bytes)
  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s in
           (Some? r <==> Seq.length s >= U32.v n) /\
           (match r with Some (_, k) -> k == U32.v n | None -> True))
          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];
                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) s)]]]
  = fldata_u8_list (U32.v n) s

let at_most_eq (n:U32.t) #nz #wk (#k:EP.parser_kind nz wk) #t (p:EP.parser k t) (s:LP.bytes)
  : Lemma ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) s ==
           (if Seq.length s < U32.v n then None
            else match (p <: LP.bare_parser t) (Seq.slice s 0 (U32.v n)) with
              | None -> None
              | Some (v, c) ->
                Some ((v, Seq.slice (Seq.slice s 0 (U32.v n)) c (U32.v n)), U32.v n)))
          [SMTPat ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) s)]
  = if Seq.length s >= U32.v n then
      LowParse.Spec.Combinators.nondep_then_eq p EP.parse_all_bytes (Seq.slice s 0 (U32.v n))

let unit_eq (s:LP.bytes)
  : Lemma ((EP.parse_unit <: LP.bare_parser unit) s == Some ((), 0))
          [SMTPat ((EP.parse_unit <: LP.bare_parser unit) s)]
  = ()


(* udp *)
let value_udp  : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackUDP; `%C254.def____WireStackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()))

let outs_udp  (v:(EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()))) : udp_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackUDP; `%C254.def____WireStackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()));
  let v : value_udp  = coerce_eq () v in
  let (c1, (c2, (| c3, (c4, c5) |))) = v in
  { u_src = P.of_u16 c1; u_dst = P.of_u16 c2; u_len = P.of_u16 c3; u_ck = P.of_u16 c4 }

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let udp_is_3d  (s:bytes)
  : Lemma (requires True)
          (ensures (match (C254.parser____WireStackUDP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()))) s with
                    | None -> read_udp s == None
                    | Some (v, c) -> read_udp s == Some (outs_udp v, (c <: nat))))
          [SMTPat ((C254.parser____WireStackUDP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()))) s)]
  = assert (True ==>
            (match (C254.parser____WireStackUDP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackUDP ()))) s with
             | None -> read_udp s == None
             | Some (v, c) -> read_udp s == Some (outs_udp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireStackUDP; `%C254.def____WireStackUDP; `%C254.parser____WireStackUDP; `%outs_udp; `%value_udp; `%read_udp])
#pop-options

(* tcp *)
let value_tcp  : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackTCP; `%C254.def____WireStackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()))

let outs_tcp  (v:(EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()))) : tcp_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackTCP; `%C254.def____WireStackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()));
  let v : value_tcp  = coerce_eq () v in
  let (c1, (c2, (c3, (c4, (| c5, (c6, (c7, (c8, c9))) |))))) = v in
  { t_src = P.of_u16 c1; t_dst = P.of_u16 c2; t_seq = P.of_u32 c3; t_ack = P.of_u32 c4;
    t_doff = P.bits (P.of_u16 c5) 12 4; t_res = P.bits (P.of_u16 c5) 9 3; t_flags = P.bits (P.of_u16 c5) 0 9;
    t_win = P.of_u16 c6; t_ck = P.of_u16 c7; t_urg = P.of_u16 c8 }

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let tcp_is_3d  (s:bytes)
  : Lemma (requires True)
          (ensures (match (C254.parser____WireStackTCP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()))) s with
                    | None -> read_tcp s == None
                    | Some (v, c) -> read_tcp s == Some (outs_tcp v, (c <: nat))))
          [SMTPat ((C254.parser____WireStackTCP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()))) s)]
  = assert (True ==>
            (match (C254.parser____WireStackTCP () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackTCP ()))) s with
             | None -> read_tcp s == None
             | Some (v, c) -> read_tcp s == Some (outs_tcp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireStackTCP; `%C254.def____WireStackTCP; `%C254.parser____WireStackTCP; `%outs_tcp; `%value_tcp; `%read_tcp])
#pop-options

(* region_udp *)
let value_region_udp (k1 k2:FStar.Ghost.erased string) (tl ihl:FStar.UInt32.t) : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireStackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()))

let outs_region_udp (#k1 #k2:FStar.Ghost.erased string) (#tl #ihl:FStar.UInt32.t) (v:(EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()))) : udp_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireStackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()));
  let v : value_region_udp k1 k2 tl ihl  = coerce_eq () v in
  let (| _, (x, _) |) = v in
  outs_udp x

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let region_udp_is_3d (k1 k2:FStar.Ghost.erased string) (tl ihl:FStar.UInt32.t) (s:bytes)
  : Lemma (requires FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536)
          (ensures (match (C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()))) s with
                    | None -> read_region_udp (U32.v tl) (U32.v ihl) s == None
                    | Some (v, c) -> read_region_udp (U32.v tl) (U32.v ihl) s == Some (outs_region_udp v, (c <: nat))))
          [SMTPat ((C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()))) s)]
  = assert (FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536 ==>
            (match (C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP k1 k2 tl ihl ()))) s with
             | None -> read_region_udp (U32.v tl) (U32.v ihl) s == None
             | Some (v, c) -> read_region_udp (U32.v tl) (U32.v ihl) s == Some (outs_region_udp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireStackUDP; `%C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%outs_region_udp; `%value_region_udp; `%read_region_udp; `%read_region])
#pop-options

(* region_tcp *)
let value_region_tcp (k1 k2:FStar.Ghost.erased string) (tl ihl:FStar.UInt32.t) : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireStackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()))

let outs_region_tcp (#k1 #k2:FStar.Ghost.erased string) (#tl #ihl:FStar.UInt32.t) (v:(EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()))) : tcp_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireStackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()));
  let v : value_region_tcp k1 k2 tl ihl  = coerce_eq () v in
  let (| _, (x, _) |) = v in
  outs_tcp x

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let region_tcp_is_3d (k1 k2:FStar.Ghost.erased string) (tl ihl:FStar.UInt32.t) (s:bytes)
  : Lemma (requires FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536)
          (ensures (match (C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()))) s with
                    | None -> read_region_tcp (U32.v tl) (U32.v ihl) s == None
                    | Some (v, c) -> read_region_tcp (U32.v tl) (U32.v ihl) s == Some (outs_region_tcp v, (c <: nat))))
          [SMTPat ((C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()))) s)]
  = assert (FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536 ==>
            (match (C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP k1 k2 tl ihl ()))) s with
             | None -> read_region_tcp (U32.v tl) (U32.v ihl) s == None
             | Some (v, c) -> read_region_tcp (U32.v tl) (U32.v ihl) s == Some (outs_region_tcp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireStackTCP; `%C254.parser____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%outs_region_tcp; `%value_region_tcp; `%read_region_tcp; `%read_region])
#pop-options

(* opt_udp *)
let value_opt_udp (k0 k1 k2:FStar.Ghost.erased string) (present:FStar.UInt8.t) (tl ihl:FStar.UInt32.t) : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()))

let outs_opt_udp (#k0 #k1 #k2:FStar.Ghost.erased string) (#present:FStar.UInt8.t) (#tl #ihl:FStar.UInt32.t) (v:(EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()))) : (option udp_o) =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()));
  let v : value_opt_udp k0 k1 k2 present tl ihl  = coerce_eq () v in
  let c = v in
  WireGen.Lib3d.ite_case c (fun _ -> None) (fun _ b -> Some (outs_region_udp b))

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let opt_udp_is_3d (k0 k1 k2:FStar.Ghost.erased string) (present:FStar.UInt8.t) (tl ihl:FStar.UInt32.t) (s:bytes)
  : Lemma (requires FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536)
          (ensures (match (C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()))) s with
                    | None -> read_opt_udp (present <> 0uy) (U32.v tl) (U32.v ihl) s == None
                    | Some (v, c) -> read_opt_udp (present <> 0uy) (U32.v tl) (U32.v ihl) s == Some (outs_opt_udp v, (c <: nat))))
          [SMTPat ((C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()))) s)]
  = assert (FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536 ==>
            (match (C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP k0 k1 k2 present tl ihl ()))) s with
             | None -> read_opt_udp (present <> 0uy) (U32.v tl) (U32.v ihl) s == None
             | Some (v, c) -> read_opt_udp (present <> 0uy) (U32.v tl) (U32.v ihl) s == Some (outs_opt_udp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%outs_opt_udp; `%value_opt_udp; `%read_opt_udp; `%WireGen.Compose.opt_read])
#pop-options

(* opt_tcp *)
let value_opt_tcp (k0 k1 k2:FStar.Ghost.erased string) (present:FStar.UInt8.t) (tl ihl:FStar.UInt32.t) : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()))

let outs_opt_tcp (#k0 #k1 #k2:FStar.Ghost.erased string) (#present:FStar.UInt8.t) (#tl #ihl:FStar.UInt32.t) (v:(EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()))) : (option tcp_o) =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()));
  let v : value_opt_tcp k0 k1 k2 present tl ihl  = coerce_eq () v in
  let c = v in
  WireGen.Lib3d.ite_case c (fun _ -> None) (fun _ b -> Some (outs_region_tcp b))

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let opt_tcp_is_3d (k0 k1 k2:FStar.Ghost.erased string) (present:FStar.UInt8.t) (tl ihl:FStar.UInt32.t) (s:bytes)
  : Lemma (requires FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536)
          (ensures (match (C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()))) s with
                    | None -> read_opt_tcp (present <> 0uy) (U32.v tl) (U32.v ihl) s == None
                    | Some (v, c) -> read_opt_tcp (present <> 0uy) (U32.v tl) (U32.v ihl) s == Some (outs_opt_tcp v, (c <: nat))))
          [SMTPat ((C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()))) s)]
  = assert (FStar.UInt32.v ihl < 16 /\ FStar.UInt32.v tl < 65536 ==>
            (match (C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP k0 k1 k2 present tl ihl ()))) s with
             | None -> read_opt_tcp (present <> 0uy) (U32.v tl) (U32.v ihl) s == None
             | Some (v, c) -> read_opt_tcp (present <> 0uy) (U32.v tl) (U32.v ihl) s == Some (outs_opt_tcp v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.def__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp____WireOptRegion_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.parser__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%outs_opt_tcp; `%value_opt_tcp; `%read_opt_tcp; `%WireGen.Compose.opt_read])
#pop-options

(* ipv4 *)
let value_ipv4  : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackIPv4; `%C254.def____WireStackIPv4; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()))

let outs_ipv4  (v:(EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()))) : ipv4_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireStackIPv4; `%C254.def____WireStackIPv4; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackUDP]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()));
  let v : value_ipv4  = coerce_eq () v in
  let (| c6, (c7, (| c8, (c9, (| c10, (c11, (| c12, (c13, (c14, (c15, (c16, (c17, (c18, c19)))))) |)) |)) |)) |) = v in
  { i_ver = P.bits (P.of_u8 c6) 4 4; i_ihl = P.bits (P.of_u8 c6) 0 4;
    i_dscp = P.bits (P.of_u8 c7) 2 6; i_ecn = P.bits (P.of_u8 c7) 0 2;
    i_tl = P.of_u16 c8; i_id = P.of_u16 c9;
    i_flags = P.bits (P.of_u16 c10) 13 3; i_frag = P.bits (P.of_u16 c10) 0 13;
    i_ttl = P.of_u8 c11; i_proto = P.of_u8 c12; i_ck = P.of_u16 c13;
    i_src = P.of_u32 c14; i_dst = P.of_u32 c15;
    i_tcp = outs_opt_tcp c17; i_udp = outs_opt_udp c18 }

#push-options "--z3rlimit 400 --fuel 1 --ifuel 1"
let ipv4_is_3d  (s:bytes)
  : Lemma (requires True)
          (ensures (match (C254.parser____WireStackIPv4 () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()))) s with
                    | None -> read_ipv4 s == None
                    | Some (v, c) -> read_ipv4 s == Some (outs_ipv4 v, (c <: nat))))
          [SMTPat ((C254.parser____WireStackIPv4 () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()))) s)]
  = assert (True ==>
            (match (C254.parser____WireStackIPv4 () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireStackIPv4 ()))) s with
             | None -> read_ipv4 s == None
             | Some (v, c) -> read_ipv4 s == Some (outs_ipv4 v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireStackIPv4; `%C254.def____WireStackIPv4; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackTCP; `%C254.dtyp__Opt_seamsub_total_length_lsl_ihl_2_StackUDP; `%C254.parser____WireStackIPv4; `%outs_ipv4; `%value_ipv4; `%read_ipv4])
#pop-options

(* opt_ipv4 *)
let value_opt_ipv4 (k0:FStar.Ghost.erased string) (present:FStar.UInt8.t) : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_StackIPv4; `%C254.def__Opt_StackIPv4; `%C254.dtyp____WireStackIPv4]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()))

let outs_opt_ipv4 (#k0:FStar.Ghost.erased string) (#present:FStar.UInt8.t) (v:(EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()))) : (option ipv4_o) =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'__Opt_StackIPv4; `%C254.def__Opt_StackIPv4; `%C254.dtyp____WireStackIPv4]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()));
  let v : value_opt_ipv4 k0 present  = coerce_eq () v in
  let c = v in
  WireGen.Lib3d.ite_case c (fun _ -> None) (fun _ b -> Some (outs_ipv4 b))

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let opt_ipv4_is_3d (k0:FStar.Ghost.erased string) (present:FStar.UInt8.t) (s:bytes)
  : Lemma (requires True)
          (ensures (match (C254.parser__Opt_StackIPv4 k0 present () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()))) s with
                    | None -> read_opt_ipv4 (present <> 0uy) s == None
                    | Some (v, c) -> read_opt_ipv4 (present <> 0uy) s == Some (outs_opt_ipv4 v, (c <: nat))))
          [SMTPat ((C254.parser__Opt_StackIPv4 k0 present () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()))) s)]
  = assert (True ==>
            (match (C254.parser__Opt_StackIPv4 k0 present () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'__Opt_StackIPv4 k0 present ()))) s with
             | None -> read_opt_ipv4 (present <> 0uy) s == None
             | Some (v, c) -> read_opt_ipv4 (present <> 0uy) s == Some (outs_opt_ipv4 v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'__Opt_StackIPv4; `%C254.def__Opt_StackIPv4; `%C254.dtyp____WireStackIPv4; `%C254.parser__Opt_StackIPv4; `%outs_opt_ipv4; `%value_opt_ipv4; `%read_opt_ipv4; `%WireGen.Compose.opt_read])
#pop-options

(* eth *)
let value_eth  : Type0 =
  norm [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))

let outs_eth  (v:(EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))) : eth_o =
  norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4]; zeta; iota; primops]
    (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()));
  let v : value_eth  = coerce_eq () v in
  let (c1, (c2, (| c3, c4 |))) = v in
  { e_type = P.of_u16 c3; e_ip = outs_opt_ipv4 c4 }

#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
let eth_is_3d  (s:bytes)
  : Lemma (requires True)
          (ensures (match (C254.parser____WireEthernetStack () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))) s with
                    | None -> read_eth s == None
                    | Some (v, c) -> read_eth s == Some (outs_eth v, (c <: nat))))
          [SMTPat ((C254.parser____WireEthernetStack () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))) s)]
  = assert (True ==>
            (match (C254.parser____WireEthernetStack () <: LP.bare_parser (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()))) s with
             | None -> read_eth s == None
             | Some (v, c) -> read_eth s == Some (outs_eth v, (c <: nat))))
      by (WireGen.Compose.unfold_node [`%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4; `%C254.parser____WireEthernetStack; `%outs_eth; `%value_eth; `%read_eth])
#pop-options

let spec (s:bytes) : GTot (option value) =
  match LP.parse (C254.parser____WireEthernetStack ()) s with
  | None -> None
  | Some (v, _) ->
    norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4]; zeta; iota; primops]
      (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()));
    Some (coerce_eq () v)

let answer #r invalid valid o =
  match o with
  | None -> invalid ()
  | Some v ->
    norm_spec [delta_only [`%EverParse3d.Interpreter.as_type; `%EverParse3d.Interpreter.dtyp_as_type; `%EverParse3d.Interpreter.itype_as_type; `%EverParse3d.Interpreter.type_of_binding; `%EverParse3d.Interpreter.mk_dtyp_app; `%EverParse3d.Interpreter.coerce; `%C254.def'____WireEthernetStack; `%C254.def____WireEthernetStack; `%C254.dtyp__Opt_StackIPv4]; zeta; iota; primops]
      (EverParse3d.Interpreter.as_type (C254.def'____WireEthernetStack ()));
    valid (outs_eth (coerce_eq () v))

let eth_is_3d #r invalid valid s = eth_is_3d s
