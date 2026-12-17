(* Every module Wire_ocaml writes for the OxCaml target meets the signatures
   of [Wire_ocaml] with the modes it takes: a function of a [local] value is
   no function of a global one, so the signatures, which hold for the OCaml
   target (test/ocaml/test_signature.ml), are copied here with each mode the
   OxCaml target gives. A check answers its view and its error on the
   caller's stack; the decoder and encoder of a module that holds a record
   of constant size take their buffer [local], those of a module that walks
   its record and the fold take it global. The ascriptions are
   checked when this file compiles, on an OxCaml compiler only. *)

module U8 = Wire.UInt8
module U16 = Wire.UInt16
module U32 = Wire.UInt32

module type RECORD = Wire_ocaml.RECORD
module type FOLD = Wire_ocaml.FOLD

(* The values of a module that holds a record of constant size. *)
module type S_LOCAL = sig
  include RECORD

  val decode : bytes @ local -> off:int -> (record, Wire.Error.t) result
  val encode : record -> bytes @ local -> off:int -> unit
end

(* A module of a codec of constant size that holds its record. *)
module type FIXED = sig
  include S_LOCAL

  val fixed_size : int
  val check : bytes -> off:int -> (t, Wire.Error.t) result
end

(* A module of a codec of constant size that walks its record. *)
module type FIXED_WALK = sig
  include Wire_ocaml.S

  val fixed_size : int
  val check : bytes -> off:int -> (t, Wire.Error.t) result
end

(* A module of a codec of variable size. *)
module type VARIABLE = sig
  include Wire_ocaml.S

  val min_size : int
  val check :
    ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
end

(* Records of constant size. *)
module _ : FIXED = G_ipv4
module _ : FIXED = G_ipv4_record
module _ : FIXED = G_mixed_record
module _ : FIXED = G_checked
module _ : FIXED = G_mixed
module _ : FIXED = G_small
module _ : FIXED = G_eth
module _ : FIXED = G_wide
module _ : FIXED = G_mapped
module _ : FIXED = G_flags
module _ : FIXED = G_unmapped
module _ : FIXED = G_signed
module _ : FIXED = G_packed
module _ : FIXED = G_refined
module _ : FIXED = G_overflow
module _ : FIXED = G_lanes
module _ : FIXED = S_overflow
module _ : FIXED_WALK = S_huge

(* Records of variable size, and the records their fields hold. *)
module _ : VARIABLE = S_sized
module _ : VARIABLE = S_skipped
module _ : VARIABLE = S_tails
module _ : RECORD = S_tails.Tails_body
module _ : RECORD = S_tails.Tails_note
module _ : VARIABLE = S_elems
module _ : RECORD = S_elems.Elems_point
module _ : RECORD = S_elems.Elems_level
module _ : VARIABLE = S_elems_where
module _ : RECORD = S_elems_where.Elems_name
module _ : VARIABLE = S_elems_nested
module _ : RECORD = S_elems_nested.Elems_row
module _ : RECORD = S_elems_nested.Elems_point
module _ : RECORD = S_elems_nested.Elems_level
module _ : VARIABLE = S_cases
module _ : RECORD = S_cases.Elems_point
module _ : VARIABLE = S_nested
module _ : VARIABLE = S_capture
module _ : RECORD = S_capture.Captured_ipv4
module _ : RECORD = S_capture.Stack_ipv6
module _ : RECORD = S_capture.Stack_tcp
module _ : RECORD = S_capture.Stack_udp_header
module _ : VARIABLE = S_capture_step

(* Folds, whose buffer the fold takes global. *)
module _ :
  FOLD
    with type 'acc visitor :=
      'acc ->
      version:int ->
      ihl:int ->
      length:U16.t ->
      ttl:U8.t ->
      proto:U8.t ->
      'acc =
  G_checked

module _ : FOLD with type 'acc visitor := 'acc -> n:U32.t -> tail:U8.t -> 'acc =
  S_sized

module _ :
  FOLD
    with type 'acc visitor :=
      'acc -> a:U32.t -> hi:int -> lo:int -> b:U32.t -> c:U32.t -> 'acc =
  S_overflow

module _ :
  FOLD
    with type 'acc visitor :=
      'acc -> n:U32.t -> x:U8.t -> a:U8.t option -> b:U8.t option -> 'acc =
  S_skipped

module _ : FOLD with type 'acc visitor := 'acc -> tag:U8.t -> len:U8.t -> 'acc =
  S_tails

module _ :
  FOLD
    with type 'acc visitor :=
      'acc -> count:U8.t -> pairs:U8.t -> last:U8.t -> 'acc =
  S_elems

module _ :
  FOLD with type 'acc visitor := 'acc -> named:U8.t -> closing:U8.t -> 'acc =
  S_elems_where

module _ :
  FOLD with type 'acc visitor := 'acc -> rowed:U8.t -> final:U8.t -> 'acc =
  S_elems_nested

module _ :
  FOLD
    with type 'acc visitor :=
      'acc -> kind:U8.t -> body_case_1:U16.t option -> last:U8.t -> 'acc =
  S_cases

module _ :
  FOLD with type 'acc visitor := 'acc -> flag:U8.t -> tail:U8.t -> 'acc =
  S_huge

module _ :
  FOLD
    with type 'acc visitor :=
      'acc ->
      ipv4_protocol:U8.t option ->
      ipv4_src:U32.t option ->
      ipv4_dst:U32.t option ->
      ipv4_tcp_dst_port:U16.t option ->
      ipv4_udp_dst_port:U16.t option ->
      ipv6_next_header:U8.t option ->
      ipv6_dst3:U32.t option ->
      'acc =
  S_capture_step
