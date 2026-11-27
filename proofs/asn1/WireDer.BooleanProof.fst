module WireDer.BooleanProof

(* [WireDer.Boolean.header_length] finds the contents ASN1.Spec.LengthU32
   says, and [WireDer.Boolean.boolean_lc] accepts exactly the windows the
   specification's parser of a BOOLEAN's length and contents accepts, ends
   where it ends and reads the value it reads. *)

module P = WireGen.OCaml
module L = WireGen.Lib
module W = Plan.Word
module M = FStar.Math.Lemmas
module E = FStar.Endianness
module Seq = FStar.Seq
module U8 = FStar.UInt8
module U32 = FStar.UInt32
module LP = LowParse.Spec.Base
module LT = LowParse.Tot.Base
module LI = LowParse.Spec.Int
module BI = LowParse.Spec.BoundedInt
module DER = LowParse.Tot.DER
module VL = LowParse.Tot.VLGen

open ASN1.Base
open ASN1.Spec.LengthU32
open ASN1.Spec.Content.BOOLEAN
open WireDer.Boolean

(* The specification: [parse_asn1_LC] (spec/ASN1.Spec.ILC.fst:18-22) of the
   BOOLEAN contents parser (spec/ASN1.Spec.Interpreter.fst:110). *)
let content : asn1_weak_parser asn1_boolean_t = LT.weaken _ parse_asn1_boolean

let lc = VL.parse_vlgen_weak 0 4294967295 parse_asn1_length_u32_t content

(* {1 Bytes} *)

let byte_is (buf:P.buf) (o:P.int{0 <= o /\ o + 1 <= P.length buf})
  : Lemma (P.u8 buf o == L.byte buf o /\ L.byte buf o == U8.v (Seq.index buf o))
  = P.u8_def buf o;
    assert_norm (W.be (L.byte buf) o 1 == W.be (L.byte buf) o 0 * 256 + L.byte buf o);
    assert_norm (W.be (L.byte buf) o 0 == 0)

(* The sizes the bounds 0 and 2^32 - 1 give a length's payload. *)
let sizes ()
  : Lemma (DER.der_length_payload_size 0 == 0 /\ DER.der_length_payload_size 4294967295 == 4)
  = assert_norm (DER.tag_of_der_length 0 == 0uy);
    assert (DER.tag_of_der_length 4294967295 == DER.tag_of_der_length32' 4294967295);
    assert_norm (DER.tag_of_der_length32' 4294967295 == 132uy)

(* The [n] bytes after the length's first: a minimal big-endian value
   exactly when the first of them is not 0. *)
let payload_value (buf:P.buf) (p:P.int) (lim:window buf p) (n:nat{2 <= n /\ n <= 4 /\ p + 1 + n <= lim})
  : Lemma (let s' = Seq.slice (Seq.slice buf p lim) 1 (lim - p) in
           E.be_to_n (Seq.slice s' 0 n) == L.be buf (p + 1) n /\
           (L.be buf (p + 1) n >= pow2 (8 * (n - 1)) <==> L.byte buf (p + 1) <> 0))
  = let s' = Seq.slice (Seq.slice buf p lim) 1 (lim - p) in
    assert (Seq.equal (Seq.slice s' 0 n) (Seq.slice buf (p + 1) (p + 1 + n)));
    L.be_to_n_is_be buf (p + 1) n;
    W.be_split (L.byte buf) (p + 1) 1 (n - 1);
    W.be_bound (L.byte buf) (p + 2) (n - 1);
    assert_norm (W.be (L.byte buf) (p + 1) 1 == W.be (L.byte buf) (p + 1) 0 * 256 + L.byte buf (p + 1));
    assert_norm (W.be (L.byte buf) (p + 1) 0 == 0)


(* {1 The length} *)

(* [header_length]'s answer and the specification's, as plain pairs. *)
let hl (buf:P.buf) (p:P.int) (lim:window buf p) : option (nat & nat) =
  match header_length buf p lim with
  | None -> None
  | Some r -> Some (fst r, snd r)

let spec_length (s:LP.bytes) : GTot (option (nat & nat)) =
  match LP.parse parse_asn1_length_u32_t s with
  | None -> None
  | Some (len, c) -> Some (U32.v len, c)

(* The two agree: the same contents, or the specification's do not fit. *)
let agree (p lim:nat) (r q:option (nat & nat)) : prop =
  match r, q with
  | None, None -> True
  | None, Some (len, c) -> p + c + len > lim
  | Some (cs, ce), Some (len, c) -> cs == p + c /\ ce == cs + len
  | Some _, None -> False

(* The first byte of the window, as the specification reads it. *)
let first (buf:P.buf) (p:P.int) (lim:window buf p{p < lim})
  : Lemma (let s = Seq.slice buf p lim in
           LP.parse LI.parse_u8 s == Some (Seq.index s 0, 1) /\
           U8.v (Seq.index s 0) == P.u8 buf p)
  = let s = Seq.slice buf p lim in
    byte_is buf p;
    L.u8_parse s;
    assert_norm (W.be (L.byte s) 0 1 == W.be (L.byte s) 0 0 * 256 + L.byte s 0);
    assert_norm (W.be (L.byte s) 0 0 == 0)

(* The length's bytes after the first. *)
let rest (buf:P.buf) (p:P.int) (lim:window buf p{p < lim}) : LP.bytes =
  Seq.slice (Seq.slice buf p lim) 1 (lim - p)

#push-options "--z3rlimit 20"
let spec_unfold (buf:P.buf) (p:P.int) (lim:window buf p{p < lim})
  : Lemma (let s = Seq.slice buf p lim in
           let x = Seq.index s 0 in
           let n = DER.der_length_payload_size_of_tag x in
           spec_length s ==
           (if n <= 4 then
              match LP.parse (DER.parse_der_length_payload32 x) (rest buf p lim) with
              | Some (y, c) -> Some (U32.v y, 1 + c)
              | None -> None
            else None))
  = let s = Seq.slice buf p lim in
    sizes ();
    first buf p lim;
    DER.parse_bounded_der_length32_unfold 0 4294967295 s
#pop-options

let empty (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (requires p >= lim)
          (ensures agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = let s = Seq.slice buf p lim in
    DER.parse_bounded_der_length32_unfold 0 4294967295 s;
    L.u8_parse s

#push-options "--z3rlimit 20"
let short_form (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (requires p < lim /\ P.u8 buf p < 128)
          (ensures agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = let s = Seq.slice buf p lim in
    spec_unfold buf p lim;
    first buf p lim;
    P.pow2_64 ();
    DER.parse_der_length_payload32_unfold (Seq.index s 0) (rest buf p lim)

let bad_form (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (requires p < lim /\ (P.u8 buf p = 128 \/ P.u8 buf p > 132))
          (ensures agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = let s = Seq.slice buf p lim in
    spec_unfold buf p lim;
    first buf p lim;
    if P.u8 buf p = 128 || P.u8 buf p = 255 then
      DER.parse_der_length_payload32_unfold (Seq.index s 0) (rest buf p lim)

let one_byte (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (requires p < lim /\ P.u8 buf p = 129)
          (ensures agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = let s = Seq.slice buf p lim in
    let s' = rest buf p lim in
    spec_unfold buf p lim;
    first buf p lim;
    P.pow2_64 ();
    DER.parse_der_length_payload32_unfold (Seq.index s 0) s';
    L.u8_parse s';
    if p + 2 <= lim then begin
      byte_is buf (p + 1);
      assert_norm (W.be (L.byte s') 0 1 == W.be (L.byte s') 0 0 * 256 + L.byte s' 0);
      assert_norm (W.be (L.byte s') 0 0 == 0);
      assert_norm (W.be (L.byte buf) (p + 1) 1 == W.be (L.byte buf) (p + 1) 0 * 256 + L.byte buf (p + 1));
      assert_norm (W.be (L.byte buf) (p + 1) 0 == 0)
    end

let long_form (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (requires p < lim /\ 130 <= P.u8 buf p /\ P.u8 buf p <= 132)
          (ensures agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = let s = Seq.slice buf p lim in
    let s' = rest buf p lim in
    let n = P.u8 buf p - 128 in
    spec_unfold buf p lim;
    first buf p lim;
    P.pow2_64 ();
    DER.parse_der_length_payload32_unfold (Seq.index s 0) s';
    BI.parse_bounded_integer_spec n s';
    if p + 1 + n <= lim then begin
      byte_is buf (p + 1);
      payload_value buf p lim n
    end
#pop-options

(* [header_length] finds the contents the specification's length gives,
   and rejects exactly when there is no length or the contents do not fit
   the window. *)
let length_spec (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (agree p lim (hl buf p lim) (spec_length (Seq.slice buf p lim)))
  = if p >= lim then empty buf p lim
    else if P.u8 buf p < 128 then short_form buf p lim
    else if P.u8 buf p = 128 || P.u8 buf p > 132 then bad_form buf p lim
    else if P.u8 buf p = 129 then one_byte buf p lim
    else long_form buf p lim

(* {1 The BOOLEAN} *)

let lc_bare (s:LP.bytes)
  : Lemma (LP.parse lc s == VL.parse_vlgen_weak_bare 0 4294967295 parse_asn1_length_u32_t content s)
  = ()

#push-options "--z3rlimit 20"
let boolean_lc_spec (buf:P.buf) (p:P.int) (lim:window buf p)
  : Lemma (match boolean_lc buf p lim, LP.parse lc (Seq.slice buf p lim) with
           | None, None -> True
           | Some e, Some (v, c) -> e == p + c /\ p < e /\ v == (P.u8 buf (e - 1) = 0xFF)
           | _ -> False)
  = let s = Seq.slice buf p lim in
    length_spec buf p lim;
    lc_bare s;
    match LP.parse parse_asn1_length_u32_t s with
    | None -> ()
    | Some (len, c) ->
      if Seq.length s < c + U32.v len then ()
      else begin
        let s' = Seq.slice s c (c + U32.v len) in
        lemma_parse_asn1_boolean_unfold s';
        L.u8_parse s';
        if U32.v len >= 1 then begin
          byte_is buf (p + c);
          assert_norm (W.be (L.byte s') 0 1 == W.be (L.byte s') 0 0 * 256 + L.byte s' 0);
          assert_norm (W.be (L.byte s') 0 0 == 0)
        end
      end
#pop-options
