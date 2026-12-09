module C254.FoldProof

(* Spike: the fold of C254 against the readings of C254.Nodes, all of them
   unfolded into one walk, by the tactic of today's StepProof. *)

open WireGen.Lib
open WireGen.Defs
open C254.Fold
module P = WireGen.OCaml
module R = WireGen.Runtime
module S = C254.Visitor
module N = C254.Nodes

let visit (init:S.t) (o:N.eth_o) : S.t =
  match o.N.e_ip with
  | None -> S.valid init o.N.e_type None None None None None None None None None None None None None None None None None None None None None None None None None None None
  | Some i -> S.valid init o.N.e_type (Some i.N.i_ver) (Some i.N.i_ihl) (Some i.N.i_dscp) (Some i.N.i_ecn) (Some i.N.i_tl) (Some i.N.i_id) (Some i.N.i_flags) (Some i.N.i_frag) (Some i.N.i_ttl) (Some i.N.i_proto) (Some i.N.i_ck) (Some i.N.i_src) (Some i.N.i_dst) (match i.N.i_tcp with Some t -> Some t.N.t_src | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_dst | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_seq | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ack | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_doff | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_res | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_flags | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_win | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ck | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_urg | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_src | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_dst | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_len | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_ck | None -> None)

#push-options "--z3rlimit 50 --fuel 0 --ifuel 0 --z3smtopt '(set-option :smt.arith.nl false)'"
let fact0 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 12 /\ o0 + 12 + 8 <= P.length buf)
    (ensures ((P.i64be buf (P.add o0 12)) == be buf (o0 + 12) 8))
    [SMTPat ((P.i64be buf (P.add o0 12)))]
  = WireGen.Tables.tables64 ()

let fact1 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.i64be buf (P.add o0 14)) == be buf (o0 + 14) 8))
    [SMTPat ((P.i64be buf (P.add o0 14)))]
  = WireGen.Tables.tables64 ()

let fact2 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 22 /\ o0 + 22 + 8 <= P.length buf)
    (ensures ((P.i64be buf (P.add o0 22)) == be buf (o0 + 22) 8))
    [SMTPat ((P.i64be buf (P.add o0 22)))]
  = WireGen.Tables.tables64 ()

let fact3 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.i64be buf (P.add o0 8)) == be buf (o0 + 8) 8))
    [SMTPat ((P.i64be buf (P.add o0 8)))]
  = WireGen.Tables.tables64 ()

let fact4 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.i64be buf o0) == be buf (o0) 8))
    [SMTPat ((P.i64be buf o0))]
  = WireGen.Tables.tables64 ()

let fact5 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 12 /\ o0 + 12 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf (P.add o0 12)) 65535) == be buf (o0 + 18) 2))
    [SMTPat ((P.int64_logand (P.i64be buf (P.add o0 12)) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 12) 8 2

let fact6 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf (P.add o0 14)) 65535) == be buf (o0 + 20) 2))
    [SMTPat ((P.int64_logand (P.i64be buf (P.add o0 14)) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 14) 8 2

let fact7 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 22 /\ o0 + 22 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf (P.add o0 22)) 4294967295) == be buf (o0 + 26) 4))
    [SMTPat ((P.int64_logand (P.i64be buf (P.add o0 22)) 4294967295))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 22) 8 4

let fact8 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf (P.add o0 8)) 65535) == be buf (o0 + 14) 2))
    [SMTPat ((P.int64_logand (P.i64be buf (P.add o0 8)) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 8) 8 2

let fact9 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf o0) 4294967295) == be buf (o0 + 4) 4))
    [SMTPat ((P.int64_logand (P.i64be buf o0) 4294967295))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0) 8 4

let fact10 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.i64be buf o0) 65535) == be buf (o0 + 6) 2))
    [SMTPat ((P.int64_logand (P.i64be buf o0) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0) 8 2

let fact11 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 8191) == P.bits64 (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 0 13))
    [SMTPat ((P.int64_logand (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 8191))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 14) 8 2

let fact12 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 3) == P.bits64 (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 0 2))
    [SMTPat ((P.int64_logand (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 3))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 6;
    WireGen.Defs.be_low buf (o0 + 14) 2 1

let fact13 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 511) == P.bits64 (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 0 9))
    [SMTPat ((P.int64_logand (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 511))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 8) 8 2;
    WireGen.Defs.be_low buf (o0 + 8) 6 2

let fact14 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 30 /\ o0 + 30 + 4 <= P.length buf)
    (ensures ((P.int64_logand (P.int64_of_int32 (P.i32be buf (P.add o0 30))) 0xffffffff) == be buf (o0 + 30) 4))
    [SMTPat ((P.int64_logand (P.int64_of_int32 (P.i32be buf (P.add o0 30))) 0xffffffff))]
  = WireGen.Tables.tables64 ()

let fact15 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 12 /\ o0 + 12 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 12)) 16) 65535) == be buf (o0 + 16) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 12)) 16) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 12) 8 2;
    WireGen.Defs.be_low buf (o0 + 12) 6 2

let fact16 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 16) 65535) == be buf (o0 + 18) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 16) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 2;
    WireGen.Defs.be_low buf (o0 + 14) 6 2

let fact17 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 32) 65535) == be buf (o0 + 16) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 32) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 4;
    WireGen.Defs.be_low buf (o0 + 14) 4 2

let fact18 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) == be buf (o0 + 15) 1))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 6;
    WireGen.Defs.be_low buf (o0 + 14) 2 1

let fact19 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 15) == P.bits64 (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 0 4))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 15))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 7

let fact20 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 22 /\ o0 + 22 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 22)) 32) 65535) == be buf (o0 + 24) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 22)) 32) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 22) 8 4;
    WireGen.Defs.be_low buf (o0 + 22) 4 2

let fact21 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 22 /\ o0 + 22 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 22)) 48) 255) == be buf (o0 + 23) 1))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 22)) 48) 255))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 22) 8 6;
    WireGen.Defs.be_low buf (o0 + 22) 2 1

let fact22 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) == be buf (o0 + 12) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 8) 8 2;
    WireGen.Defs.be_low buf (o0 + 8) 6 2

let fact23 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf o0) 16) 65535) == be buf (o0 + 4) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf o0) 16) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0) 8 2;
    WireGen.Defs.be_low buf (o0) 6 2

let fact24 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.i64be buf o0) 32) 65535) == be buf (o0 + 2) 2))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.i64be buf o0) 32) 65535))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0) 8 4;
    WireGen.Defs.be_low buf (o0) 4 2

let fact25 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.int64_logand (P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 9) 7) == P.bits64 (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 9 3))
    [SMTPat ((P.int64_logand (P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 9) 7))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 8) 8 2;
    WireGen.Defs.be_low buf (o0 + 8) 6 2

let fact26 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 12 /\ o0 + 12 + 2 <= P.length buf)
    (ensures ((P.int64_of_int (P.u16be buf (P.add o0 12))) == be buf (o0 + 12) 2))
    [SMTPat ((P.int64_of_int (P.u16be buf (P.add o0 12))))]
  = WireGen.Tables.tables64 ()

let fact27 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) == be buf (o0 + 14) 1))
    [SMTPat ((P.shift_right_logical (P.i64be buf (P.add o0 14)) 56))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 7

let fact28 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 22 /\ o0 + 22 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.i64be buf (P.add o0 22)) 56) == be buf (o0 + 22) 1))
    [SMTPat ((P.shift_right_logical (P.i64be buf (P.add o0 22)) 56))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 22) 8 7

let fact29 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.i64be buf (P.add o0 8)) 32) == be buf (o0 + 8) 4))
    [SMTPat ((P.shift_right_logical (P.i64be buf (P.add o0 8)) 32))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 8) 8 4

let fact30 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 /\ o0 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.i64be buf o0) 48) == be buf (o0) 2))
    [SMTPat ((P.shift_right_logical (P.i64be buf o0) 48))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0) 8 6

let fact31 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 13) == P.bits64 (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 13 3))
    [SMTPat ((P.shift_right_logical (P.int64_logand (P.i64be buf (P.add o0 14)) 65535) 13))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_low buf (o0 + 14) 8 2

let fact32 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 2) == P.bits64 (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 2 6))
    [SMTPat ((P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 14)) 48) 255) 2))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 6;
    WireGen.Defs.be_low buf (o0 + 14) 2 1

let fact33 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 8 /\ o0 + 8 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 12) == P.bits64 (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 12 4))
    [SMTPat ((P.shift_right_logical (P.int64_logand (P.shift_right_logical (P.i64be buf (P.add o0 8)) 16) 65535) 12))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 8) 8 2;
    WireGen.Defs.be_low buf (o0 + 8) 6 2

let fact34 (buf:P.buf) (o0:P.int)
  : Lemma (requires 0 <= o0 + 14 /\ o0 + 14 + 8 <= P.length buf)
    (ensures ((P.shift_right_logical (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 4) == P.bits64 (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 4 4))
    [SMTPat ((P.shift_right_logical (P.shift_right_logical (P.i64be buf (P.add o0 14)) 56) 4))]
  = WireGen.Tables.tables64 ();
    WireGen.Defs.be_high buf (o0 + 14) 8 7

#pop-options

#push-options "--z3rlimit 200 --fuel 1 --ifuel 1"
let step_is_nodes (buf:P.buf) (off len:P.int) (init:S.t)
  : Lemma (fold_step_within buf (P.length buf) off len init ==
           (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
            else match N.read_eth (Seq.slice buf off (off + len)) with
                 | None -> S.invalid init
                 | Some (o, _) -> visit init o))
  = assert (fold_step_within buf (P.length buf) off len init ==
           (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
            else match N.read_eth (Seq.slice buf off (off + len)) with
                 | None -> S.invalid init
                 | Some (o, _) -> visit init o))
      by (WireGen.Tac.unfold_step [`%C254.Fold.fold_step_within; `%C254.Fold.step_ipv4; `%C254.Fold.step_udp_checksum; `%C254.Fold.step_opaque; `%C254.Nodes.read_eth; `%C254.Nodes.read_opt_ipv4; `%C254.Nodes.read_ipv4; `%C254.Nodes.read_opt_tcp; `%C254.Nodes.read_opt_udp; `%C254.Nodes.read_region_tcp; `%C254.Nodes.read_region_udp; `%C254.Nodes.read_region; `%C254.Nodes.read_tcp; `%C254.Nodes.read_udp; `%WireGen.Compose.opt_read; `%visit])
#pop-options
