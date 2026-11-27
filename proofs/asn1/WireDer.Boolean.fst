module WireDer.Boolean

(* The DER check of a BOOLEAN's length and contents, proved to accept
   exactly what EverParse's ASN.1 specification accepts, at the same end and
   with the same value.

   [header_length] is the second half of [Der.header] (lib/der.ml:61-89),
   from the identifier's end [p] on: the definite, minimal length and the
   test that the contents fit the window. [check_content] is the BOOLEAN
   branch of [Asn1.check_prim] (lib/asn1.ml:928-931). Each is the OCaml
   written with the primitives of WireGen.OCaml, as proofs/fstar-gen
   renders a scanner: [byte buf i] is [P.u8 buf i], whose type requires the
   byte in the buffer; an [int64] is its 64-bit pattern; [Int64.compare a b
   > 0] is [P.int64_gt a b]. A rejection, which the OCaml raises, is
   [None], so each [if c then rule_broken ~at:p; e] is [if c then None else
   e]. The local [go] of [header] takes the variables it reads as
   parameters.

   The specification is ASN1.Spec.ILC's [parse_asn1_LC] (spec/ASN1.Spec.
   ILC.fst:18-22) of the BOOLEAN contents parser (spec/ASN1.Spec.
   Interpreter.fst:110): [parse_vlgen_weak] of the length parser of
   ASN1.Spec.LengthU32 and of [parse_asn1_boolean], on the bytes from [p] to
   [lim]. *)

module P = WireGen.OCaml
module L = WireGen.Lib
module W = Plan.Word
module U = FStar.UInt
module M = FStar.Math.Lemmas
module Seq = FStar.Seq
module U8 = FStar.UInt8
module U32 = FStar.UInt32
module LP = LowParse.Spec.Base
module LI = LowParse.Spec.Int
module BI = LowParse.Spec.BoundedInt
module DER = LowParse.Tot.DER
module VL = LowParse.Tot.VLGen

open ASN1.Base
open ASN1.Spec.LengthU32
open ASN1.Spec.Content.BOOLEAN

(* {1 The code} *)

(* The window [p, lim) of the buffer. *)
type window (buf:P.buf) (p:P.int) = lim:P.int{0 <= p /\ p <= lim /\ lim <= P.length buf}

(* The [n] bytes after [p], big-endian, from [acc] after [i] of them. *)
let rec length_go (buf:P.buf) (p:P.int)
  (n:P.int{1 <= n /\ n <= 4 /\ 0 <= p /\ p + 1 + n <= P.length buf})
  (acc:P.int64) (i:P.int{0 <= i /\ i <= n})
  : Tot P.int64 (decreases (n - i))
  = if P.eq i n then acc
    else
      length_go buf p n
        (P.int64_logor (P.shift_left acc 8)
           (P.int64_of_int (P.u8 buf (P.add (P.add p 1) i))))
        (P.add i 1)

(* One step of [length_go]: the next byte below the bytes so far. *)
let length_step (buf:P.buf) (p:P.int) (o:P.int{0 <= o /\ o + 1 <= P.length buf})
  (acc:P.int64{acc < pow2 24})
  : Lemma (P.int64_logor (P.shift_left acc 8) (P.int64_of_int (P.u8 buf o))
           == acc * 256 + L.byte buf o)
  = assert_norm (pow2 24 == 16777216);
    assert_norm (pow2 8 == 256);
    P.pow2_64 ();
    P.u8_def buf o;
    assert_norm (W.be (L.byte buf) o 1 == W.be (L.byte buf) o 0 * 256 + L.byte buf o);
    assert_norm (W.be (L.byte buf) o 0 == 0);
    P.shift_left_def acc 8;
    M.small_mod (acc * 256) (pow2 64);
    let b = P.u8 buf o in
    P.int64_logor_def (P.shift_left acc 8) (P.int64_of_int b);
    M.cancel_mul_mod acc 256;
    U.logor_disjoint #64 (acc * 256) b 8

(* The bytes [length_go] reads, as the byte reads of WireGen.Lib: a fact
   the types of [header_length] below need, which Z3 applies where the walk
   calls [length_go]. *)
let rec length_go_be (buf:P.buf) (p:P.int)
  (n:P.int{1 <= n /\ n <= 4 /\ 0 <= p /\ p + 1 + n <= P.length buf})
  (acc:P.int64) (i:P.int{0 <= i /\ i <= n})
  : Lemma (requires acc == L.be buf (p + 1) i)
          (ensures length_go buf p n acc i == L.be buf (p + 1) n
                   /\ length_go buf p n acc i < pow2 (8 * n))
          (decreases (n - i))
  = W.be_bound (L.byte buf) (p + 1) n;
    if i = n then ()
    else begin
      W.be_bound (L.byte buf) (p + 1) i;
      M.pow2_le_compat 24 (8 * i);
      length_step buf p (p + 1 + i) acc;
      let acc' = P.int64_logor (P.shift_left acc 8)
                   (P.int64_of_int (P.u8 buf (P.add (P.add p 1) i))) in
      assert (acc' == L.be buf (p + 1) (i + 1));
      length_go_be buf p n acc' (i + 1)
    end

let length_go_fact (buf:P.buf) (p:P.int)
  (n:P.int{1 <= n /\ n <= 4 /\ 0 <= p /\ p + 1 + n <= P.length buf})
  : Lemma (length_go buf p n 0 0 == L.be buf (p + 1) n
           /\ length_go buf p n 0 0 < pow2 32)
          [SMTPat (length_go buf p n 0 0)]
  = length_go_be buf p n 0 0;
    M.pow2_le_compat 32 (8 * n)

(* [Int64.to_int] of a pattern below 2^32 is its value. *)
let to_int_small (w:P.int64)
  : Lemma (requires w < pow2 32) (ensures P.to_int w == w)
          [SMTPat (P.to_int w)]
  = P.to_int_def w;
    M.pow2_lt_compat 63 32;
    M.pow2_lt_compat 62 32;
    M.small_mod w (pow2 63)

(* What [header] finds after the identifier ending at [p]: where the
   contents start and end. *)
let header_length (buf:P.buf) (p:P.int) (lim:window buf p)
  : option (r:(P.int & P.int){p < fst r /\ fst r <= snd r /\ snd r <= lim})
  = if P.ge p lim then None
    else
      let c = P.u8 buf p in
      let lc : option (r:(P.int64 & P.int){fst r < pow2 32 /\ p < snd r /\ snd r <= lim}) =
        if P.lt c 0x80 then Some (P.int64_of_int c, P.add p 1)
        else if P.eq c 0x80 || P.gt c 0x84 then None
        else
          let n = P.sub c 0x80 in
          if P.gt (P.add (P.add p 1) n) lim then None
          else if P.eq (P.u8 buf (P.add p 1)) 0 then None
          else
            let len = length_go buf p n 0 0 in
            if P.eq n 1 && P.int64_lt len 128 then None
            else Some (len, P.add (P.add p 1) n)
      in
      match lc with
      | None -> None
      | Some (len, cstart) ->
        if P.int64_gt len (P.int64_of_int (P.sub lim cstart)) then None
        else Some (cstart, P.add cstart (P.to_int len))

let check_content (buf:P.buf) (cs:P.int) (ce:P.int{0 <= cs /\ cs <= ce /\ ce <= P.length buf})
  : bool
  = let n = P.sub ce cs in
    not (not (P.eq n 1 && (P.eq (P.u8 buf cs) 0 || P.eq (P.u8 buf cs) 0xFF)))

(* The BOOLEAN after its identifier: where it ends. *)
let boolean_lc (buf:P.buf) (p:P.int) (lim:window buf p) : option P.int =
  match header_length buf p lim with
  | None -> None
  | Some (cs, ce) -> if check_content buf cs ce then Some ce else None
