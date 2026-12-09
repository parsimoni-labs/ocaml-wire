module C254.CutProof

(* Spike: the fold of C254.Cut against the readings of C254.Nodes, one
   lemma per function of the fold, each about its own code and the reading
   of its own type; a function it calls stands for its lemma. *)

open WireGen.Lib
open WireGen.Defs
open C254.Cut
module P = WireGen.OCaml
module R = WireGen.Runtime
module S = C254.Visitor
module N = C254.Nodes
module T = FStar.Tactics
open FStar.List.Tot

let visit (init:S.t) (o:N.eth_o) : S.t =
  match o.N.e_ip with
  | None -> S.valid init o.N.e_type None None None None None None None None None None None None None None None None None None None None None None None None None None None
  | Some i -> S.valid init o.N.e_type (Some i.N.i_ver) (Some i.N.i_ihl) (Some i.N.i_dscp) (Some i.N.i_ecn) (Some i.N.i_tl) (Some i.N.i_id) (Some i.N.i_flags) (Some i.N.i_frag) (Some i.N.i_ttl) (Some i.N.i_proto) (Some i.N.i_ck) (Some i.N.i_src) (Some i.N.i_dst) (match i.N.i_tcp with Some t -> Some t.N.t_src | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_dst | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_seq | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ack | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_doff | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_res | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_flags | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_win | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ck | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_urg | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_src | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_dst | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_len | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_ck | None -> None)

(* {1 What each function answers} over the bytes of the buffer: the reading
   of its type at its window, the outputs read before it as parameters. *)

let spec_tcp (buf:P.buf) (init:S.t) (c0:P.int) (c1:P.int) (c2:P.int) (c3:P.int) (c4:P.int) (c5:P.int) (c6:P.int) (c7:P.int) (c8:P.int) (c9:P.int) (c10:P.int) (c11:P.int) (c12:P.int) (c13:P.int) (g n:int) : S.t =
  if g < 0 || n < 0 || g + n > Seq.length buf then S.invalid init else
  match N.read_tcp (Seq.slice buf g (g + n)) with
  | None -> S.invalid init
  | Some (t, _) -> S.valid init c0 (Some c1) (Some c2) (Some c3) (Some c4) (Some c5) (Some c6) (Some c7) (Some c8) (Some c9) (Some c10) (Some c11) (Some c12) (Some c13) (Some t.N.t_src) (Some t.N.t_dst) (Some t.N.t_seq) (Some t.N.t_ack) (Some t.N.t_doff) (Some t.N.t_res) (Some t.N.t_flags) (Some t.N.t_win) (Some t.N.t_ck) (Some t.N.t_urg) None None None None

let spec_udp (buf:P.buf) (init:S.t) (c0:P.int) (c1:P.int) (c2:P.int) (c3:P.int) (c4:P.int) (c5:P.int) (c6:P.int) (c7:P.int) (c8:P.int) (c9:P.int) (c10:P.int) (c11:P.int) (c12:P.int) (c13:P.int) (g n:int) : S.t =
  if g < 0 || n < 0 || g + n > Seq.length buf then S.invalid init else
  match N.read_udp (Seq.slice buf g (g + n)) with
  | None -> S.invalid init
  | Some (u, _) -> S.valid init c0 (Some c1) (Some c2) (Some c3) (Some c4) (Some c5) (Some c6) (Some c7) (Some c8) (Some c9) (Some c10) (Some c11) (Some c12) (Some c13) None None None None None None None None None None (Some u.N.u_src) (Some u.N.u_dst) (Some u.N.u_len) (Some u.N.u_ck)

let walk_ipv4 (buf:P.buf) (init:S.t) (et:P.int) (off len:int) : S.t =
  if off < 0 || len < 0 || off + len > Seq.length buf then S.invalid init else
  let p : nat = off + 14 in
  let wl : int = len - 14 in
  if wl < 20 then S.invalid init else
  let b0 = be buf p 1 in
  let ihl = P.bits b0 0 4 in
  let ver = P.bits b0 4 4 in
  if not (ihl >= 5 && ver = 4) then S.invalid init else
  let b1 = be buf (p + 1) 1 in
  let tl = be buf (p + 2) 2 in
  if not (tl >= ihl * 4) then S.invalid init else
  let w = be buf (p + 6) 2 in
  let flags = P.bits w 13 3 in
  let frag = P.bits w 0 13 in
  let proto = be buf (p + 9) 1 in
  let p0 : int = ihl * 4 in
  if wl < p0 then S.invalid init else
  let whole = flags % 2 = 0 && frag = 0 in
  let n : int = tl - ihl * 4 in
  if wl - p0 < n then S.invalid init else
  if whole && proto = 6 then spec_tcp buf init et ver ihl (P.bits b1 2 6) (P.bits b1 0 2) tl (be buf (p + 4) 2) flags frag (be buf (p + 8) 1) proto (be buf (p + 10) 2) (be buf (p + 12) 4) (be buf (p + 16) 4) (p + p0) n
  else if whole && proto = 17 then spec_udp buf init et ver ihl (P.bits b1 2 6) (P.bits b1 0 2) tl (be buf (p + 4) 2) flags frag (be buf (p + 8) 1) proto (be buf (p + 10) 2) (be buf (p + 12) 4) (be buf (p + 16) 4) (p + p0) n
  else S.valid init et (Some ver) (Some ihl) (Some (P.bits b1 2 6)) (Some (P.bits b1 0 2)) (Some tl) (Some (be buf (p + 4) 2)) (Some flags) (Some frag) (Some (be buf (p + 8) 1)) (Some proto) (Some (be buf (p + 10) 2)) (Some (be buf (p + 12) 4)) (Some (be buf (p + 16) 4)) None None None None None None None None None None None None None None

let walk_eth (buf:P.buf) (init:S.t) (off len:int) : S.t =
  if off < 0 || len < 0 || off + len > Seq.length buf then S.invalid init else
  if len < 14 then S.invalid init else
  let et = be buf (off + 12) 2 in
  if et = 2048 then walk_ipv4 buf init et off len
  else S.valid init et None None None None None None None None None None None None None None None None None None None None None None None None None None None

(* {1 The tactic}: that of WireGen.Tac, a call of a function that has a
   lemma replaced by what the lemma says it answers ([via]), then one query
   per argument. *)

let rec split (via:list T.term) (names:list string) : T.Tac unit =
  match T.cur_formula () with
  | T.Comp (T.Eq _) l r -> (
      match (T.inspect l, T.inspect r) with
      | T.Tv_Match c _ _, _ | _, T.Tv_Match c _ _ -> (
          let c =
            if T.term_eq (T.tc (T.cur_env ()) c) (`bool) then Some c
            else WireGen.Tac.inner_test c
          in
          match c with
          | Some c ->
              T.cases_bool c;
              T.iseq [ path via names; path via names ]
          | None -> leaf via)
      | _ -> leaf via)
  | _ -> WireGen.Tac.smt_path ()

and path (via:list T.term) (names:list string) () : T.Tac unit =
  T.or_else
    (fun () -> let h = T.implies_intro () in T.grewrite_eq h)
    T.idtac;
  T.norm [delta_only names; zeta; iota; primops];
  split via names

(* A lemma of [via] is [requires side /\ spec == x, ensures call == x]. *)
and leaf (via:list T.term) : T.Tac unit =
  match via with
  | [] -> T.print "LEAF"; WireGen.Tac.congruence ()
  | v :: rest ->
      T.or_else
        (fun () ->
          T.apply_lemma v;
          T.print "VIA";
          T.split ();
          T.iseq [ WireGen.Tac.smt_path; WireGen.Tac.congruence ])
        (fun () -> leaf rest)

let prove (via:list T.term) (names:list string) : T.Tac unit =
  ignore (T.pose_lemma (`WireGen.Tables.tables64 ()));
  T.norm [delta_only names; zeta; iota; primops];
  split via names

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

(* {1 Code against reading}, a function at a time *)

#push-options "--z3rlimit 200 --fuel 1 --ifuel 1"
let l_tcp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{0 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 255}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_1:P.int{0 <= g_1 /\ g_1 + 20 <= P.length buf}) (n:P.int64)
  : Lemma (requires 20 <= n /\ g_1 + n <= P.length buf)
          (ensures step_tcp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_1 n == spec_tcp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_1 n)
  = assert (step_tcp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_1 n == spec_tcp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_1 n)
      by (prove [] [`%C254.Cut.step_tcp; `%spec_tcp; `%N.read_tcp])

let l_udp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{17 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 17}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_2:P.int{0 <= g_2 /\ g_2 + 8 <= P.length buf}) (n_1:P.int64)
  : Lemma (requires 8 <= n_1 /\ g_2 + n_1 <= P.length buf)
          (ensures step_udp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_2 n_1 == spec_udp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_2 n_1)
  = assert (step_udp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_2 n_1 == spec_udp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_2 n_1)
      by (prove [] [`%C254.Cut.step_udp; `%C254.Cut.step_udp_checksum; `%spec_udp; `%N.read_udp])

let via_tcp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{0 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 255}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_1:P.int{0 <= g_1 /\ g_1 + 20 <= P.length buf}) (n:P.int64) (x:S.t)
  : Lemma (requires (20 <= n /\ g_1 + n <= P.length buf) /\
                    spec_tcp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_1 n == x)
          (ensures step_tcp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_1 n == x)
  = l_tcp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_1 n

let via_udp (buf:P.buf) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (f9_ipv4_total_length:P.int64{0 <= f9_ipv4_total_length /\ f9_ipv4_total_length <= 65535}) (f6_ipv4_ihl:P.int64{0 <= f6_ipv4_ihl /\ f6_ipv4_ihl <= 15}) (f17_ipv4_dst:P.int64{0 <= f17_ipv4_dst /\ f17_ipv4_dst <= 4294967295}) (f16_ipv4_src:P.int64{0 <= f16_ipv4_src /\ f16_ipv4_src <= 4294967295}) (f15_ipv4_checksum:P.int64{0 <= f15_ipv4_checksum /\ f15_ipv4_checksum <= 65535}) (f14_ipv4_protocol:P.int64{17 <= f14_ipv4_protocol /\ f14_ipv4_protocol <= 17}) (f13_ipv4_ttl:P.int64{0 <= f13_ipv4_ttl /\ f13_ipv4_ttl <= 255}) (f12_ipv4_fragment_offset:P.int64{0 <= f12_ipv4_fragment_offset /\ f12_ipv4_fragment_offset <= 8191}) (f11_ipv4_flags:P.int64{0 <= f11_ipv4_flags /\ f11_ipv4_flags <= 7}) (f10_ipv4_identification:P.int64{0 <= f10_ipv4_identification /\ f10_ipv4_identification <= 65535}) (f8_ipv4_ecn:P.int64{0 <= f8_ipv4_ecn /\ f8_ipv4_ecn <= 3}) (f7_ipv4_dscp:P.int64{0 <= f7_ipv4_dscp /\ f7_ipv4_dscp <= 63}) (f5_ipv4_version:P.int64{4 <= f5_ipv4_version /\ f5_ipv4_version <= 4}) (g_2:P.int{0 <= g_2 /\ g_2 + 8 <= P.length buf}) (n_1:P.int64) (x:S.t)
  : Lemma (requires (8 <= n_1 /\ g_2 + n_1 <= P.length buf) /\
                    spec_udp buf init (P.to_int f3_ether_type) (P.to_int f5_ipv4_version) (P.to_int f6_ipv4_ihl) (P.to_int f7_ipv4_dscp) (P.to_int f8_ipv4_ecn) (P.to_int f9_ipv4_total_length) (P.to_int f10_ipv4_identification) (P.to_int f11_ipv4_flags) (P.to_int f12_ipv4_fragment_offset) (P.to_int f13_ipv4_ttl) (P.to_int f14_ipv4_protocol) (P.to_int f15_ipv4_checksum) (P.to_int f16_ipv4_src) (P.to_int f17_ipv4_dst) g_2 n_1 == x)
          (ensures step_udp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_2 n_1 == x)
  = l_udp buf init f3_ether_type f9_ipv4_total_length f6_ipv4_ihl f17_ipv4_dst f16_ipv4_src f15_ipv4_checksum f14_ipv4_protocol f13_ipv4_ttl f12_ipv4_fragment_offset f11_ipv4_flags f10_ipv4_identification f8_ipv4_ecn f7_ipv4_dscp f5_ipv4_version g_2 n_1

let l_ipv4 (buf:P.buf) (off:P.int{0 <= off /\ off <= 144115188075855849}) (len:P.int{0 <= len /\ len <= 144115188075855863 /\ 0 <= len /\ 0 <= off /\ off + len <= P.length buf}) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048})
  : Lemma (step_ipv4 buf off len init f3_ether_type == walk_ipv4 buf init (P.to_int f3_ether_type) off len)
  = assert (step_ipv4 buf off len init f3_ether_type == walk_ipv4 buf init (P.to_int f3_ether_type) off len)
      by (prove [`via_tcp; `via_udp] [`%C254.Cut.step_ipv4; `%C254.Cut.step_opaque; `%walk_ipv4])

let via_ipv4 (buf:P.buf) (off:P.int{0 <= off /\ off <= 144115188075855849}) (len:P.int{0 <= len /\ len <= 144115188075855863 /\ 0 <= len /\ 0 <= off /\ off + len <= P.length buf}) (init:S.t) (f3_ether_type:P.int64{2048 <= f3_ether_type /\ f3_ether_type <= 2048}) (x:S.t)
  : Lemma (requires True /\ walk_ipv4 buf init (P.to_int f3_ether_type) off len == x)
          (ensures step_ipv4 buf off len init f3_ether_type == x)
  = l_ipv4 buf off len init f3_ether_type

let l_eth (buf:P.buf) (off len:P.int) (init:S.t)
  : Lemma (fold_step_within buf (P.length buf) off len init == walk_eth buf init off len)
  = assert (fold_step_within buf (P.length buf) off len init == walk_eth buf init off len)
      by (prove [`via_ipv4] [`%C254.Cut.fold_step_within; `%walk_eth])
#pop-options

(* {1 Reading at the buffer against the reading of each type} *)

#push-options "--z3rlimit 200 --fuel 1 --ifuel 1"
let w_ipv4 (buf:P.buf) (init:S.t) (et:P.int) (off len:int)
  : Lemma (walk_ipv4 buf init et off len ==
           (if off < 0 || len < 0 || off + len > Seq.length buf then S.invalid init
            else if len < 14 then S.invalid init
            else match N.read_ipv4 (Seq.slice buf (off + 14) (off + len)) with
                 | None -> S.invalid init
                 | Some (i, _) -> S.valid init et (Some i.N.i_ver) (Some i.N.i_ihl) (Some i.N.i_dscp) (Some i.N.i_ecn) (Some i.N.i_tl) (Some i.N.i_id) (Some i.N.i_flags) (Some i.N.i_frag) (Some i.N.i_ttl) (Some i.N.i_proto) (Some i.N.i_ck) (Some i.N.i_src) (Some i.N.i_dst) (match i.N.i_tcp with Some t -> Some t.N.t_src | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_dst | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_seq | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ack | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_doff | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_res | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_flags | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_win | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ck | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_urg | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_src | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_dst | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_len | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_ck | None -> None)))
          [SMTPat (walk_ipv4 buf init et off len)]
  = assert (walk_ipv4 buf init et off len ==
           (if off < 0 || len < 0 || off + len > Seq.length buf then S.invalid init
            else if len < 14 then S.invalid init
            else match N.read_ipv4 (Seq.slice buf (off + 14) (off + len)) with
                 | None -> S.invalid init
                 | Some (i, _) -> S.valid init et (Some i.N.i_ver) (Some i.N.i_ihl) (Some i.N.i_dscp) (Some i.N.i_ecn) (Some i.N.i_tl) (Some i.N.i_id) (Some i.N.i_flags) (Some i.N.i_frag) (Some i.N.i_ttl) (Some i.N.i_proto) (Some i.N.i_ck) (Some i.N.i_src) (Some i.N.i_dst) (match i.N.i_tcp with Some t -> Some t.N.t_src | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_dst | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_seq | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ack | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_doff | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_res | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_flags | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_win | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_ck | None -> None) (match i.N.i_tcp with Some t -> Some t.N.t_urg | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_src | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_dst | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_len | None -> None) (match i.N.i_udp with Some u -> Some u.N.u_ck | None -> None)))
      by (prove [] [`%walk_ipv4; `%spec_tcp; `%spec_udp; `%N.read_ipv4; `%N.read_opt_tcp; `%N.read_opt_udp; `%N.read_region_tcp; `%N.read_region_udp; `%N.read_region; `%WireGen.Compose.opt_read])

let w_eth (buf:P.buf) (init:S.t) (off len:P.int)
  : Lemma (walk_eth buf init off len ==
           (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
            else match N.read_eth (Seq.slice buf off (off + len)) with
                 | None -> S.invalid init
                 | Some (o, _) -> visit init o))
  = assert (walk_eth buf init off len ==
           (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
            else match N.read_eth (Seq.slice buf off (off + len)) with
                 | None -> S.invalid init
                 | Some (o, _) -> visit init o))
      by (prove [] [`%walk_eth; `%N.read_eth; `%N.read_opt_ipv4; `%WireGen.Compose.opt_read; `%visit])
#pop-options

(* {1 The theorem} of C254.StepProof, of this fold. *)

let fold_step_within_is_3d (buf:P.buf) (off len:P.int) (init:S.t)
  : Lemma (fold_step_within buf (P.length buf) off len init ==
           (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
            else N.answer (fun () -> S.invalid init) (visit init)
                   (N.spec (Seq.slice buf off (off + len)))))
  = l_eth buf off len init;
    w_eth buf init off len;
    if off < 0 || len < 0 || off + len > P.length buf then ()
    else N.eth_is_3d (fun () -> S.invalid init) (visit init) (Seq.slice buf off (off + len))
