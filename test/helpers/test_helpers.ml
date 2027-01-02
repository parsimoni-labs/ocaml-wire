open Wire

type inner = { tag : UInt8.t; value : UInt16.t }

let f_inner_tag = Field.make "Tag" uint8
let f_inner_value = Field.make "Value" uint16be

let inner_codec =
  Codec.make "Inner"
    (fun tag value -> ({ tag; value } : inner))
    Codec.
      [
        (f_inner_tag $ fun (r : inner) -> r.tag);
        (f_inner_value $ fun (r : inner) -> r.value);
      ]

type outer = { header : UInt8.t; inner : inner; trailer : UInt8.t }

let outer_codec =
  Codec.make "Outer"
    (fun header inner trailer -> ({ header; inner; trailer } : outer))
    Codec.
      [
        (Field.make "Header" uint8 $ fun (r : outer) -> r.header);
        (Field.make "Inner" (codec inner_codec) $ fun (r : outer) -> r.inner);
        (Field.make "Trailer" uint8 $ fun (r : outer) -> r.trailer);
      ]

type l2 = { x : UInt8.t }
type l1 = { inner : l2; y : UInt16.t }
type l0 = { inner : l1; z : UInt8.t }

let l2_codec =
  Codec.make "L2"
    (fun x -> ({ x } : l2))
    Codec.[ (Field.make "X" uint8 $ fun (r : l2) -> r.x) ]

let l1_codec =
  Codec.make "L1"
    (fun inner y -> ({ inner; y } : l1))
    Codec.
      [
        (Field.make "Inner" (codec l2_codec) $ fun (r : l1) -> r.inner);
        (Field.make "Y" uint16be $ fun (r : l1) -> r.y);
      ]

let l0_codec =
  Codec.make "L0"
    (fun inner z -> ({ inner; z } : l0))
    Codec.
      [
        (Field.make "Inner" (codec l1_codec) $ fun (r : l0) -> r.inner);
        (Field.make "Z" uint8 $ fun (r : l0) -> r.z);
      ]

type opt_record = { hdr : UInt8.t; payload : UInt16.t option; trail : UInt8.t }

let opt_codec ~present =
  Codec.make "OptRecord"
    (fun hdr payload trail -> ({ hdr; payload; trail } : opt_record))
    Codec.
      [
        (Field.make "Hdr" uint8 $ fun (r : opt_record) -> r.hdr);
        ( Field.optional "Payload" ~present:(Expr.bool present) uint16be
        $ fun (r : opt_record) -> r.payload );
        (Field.make "Trail" uint8 $ fun (r : opt_record) -> r.trail);
      ]

let opt_codec_present = opt_codec ~present:true
let opt_codec_absent = opt_codec ~present:false

type container = { length : UInt8.t; items : inner list }

let f_cnt_length = Field.make "Length" uint8

let repeat_codec =
  Codec.make "Container"
    (fun length items -> ({ length; items } : container))
    Codec.
      [
        (f_cnt_length $ fun (r : container) -> r.length);
        ( Field.repeat "Items" ~size:(Field.ref f_cnt_length) (codec inner_codec)
        $ fun (r : container) -> r.items );
      ]

type packet = { id : UInt8.t; data : UInt16.t }

let packet_codec =
  Codec.make "Packet"
    (fun id data -> ({ id; data } : packet))
    Codec.
      [
        (Field.make "Id" uint8 $ fun (r : packet) -> r.id);
        (Field.make "Data" uint16be $ fun (r : packet) -> r.data);
      ]

type multi_record = { x : UInt16.t; y : UInt16.t }

let multi_record_codec =
  Codec.make "MultiRecord"
    (fun x y -> ({ x; y } : multi_record))
    Codec.
      [
        (Field.make "x" uint16be $ fun (r : multi_record) -> r.x);
        (Field.make "y" uint16be $ fun (r : multi_record) -> r.y);
      ]

(* Decode assertions *)

let decode_ok = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected parse error: %a" Error.pp e

let ok = function Ok v -> v | Error e -> Wire_runtime.Errors.fail e

let reader ?env c f buf off =
  match View.check ?env c buf ~off with
  | Ok v -> View.get v f
  | Error e ->
      Alcotest.failf "reader: %s refuses the record at %d: %a" (Codec.name c)
        off Error.pp e

let setter ?env c f buf off x =
  match View.check ?env c buf ~off with
  | Error e ->
      Alcotest.failf "setter: %s refuses the record at %d: %a" (Codec.name c)
        off Error.pp e
  | Ok v -> (
      match View.set v f x with
      | Ok () -> ()
      | Error e ->
          Alcotest.failf "setter: %s refuses the write at %d: %a" (Codec.name c)
            off Error.pp e)

let accepts ?env c buf off = Result.is_ok (View.check ?env c buf ~off)

let codec_of_typ typ =
  Codec.make "Value" Fun.id Codec.[ Field.make "value" typ $ Fun.id ]

let decode_typ ?consume typ s =
  Codec.decode ?consume (codec_of_typ typ) (Bytes.of_string s) ~off:0

let encode_typ typ v = Codec.to_string (codec_of_typ typ) v

let expect_constraint_fail = function
  | Ok _ -> Alcotest.fail "expected a Constraint_failed parse error"
  | Error { Error.kind = Constraint_failed _; _ } -> ()
  | Error e -> Alcotest.failf "expected Constraint_failed, got %a" Error.pp e

let expect_kind pred = function
  | Ok _ -> Alcotest.fail "expected a parse error"
  | Error { Error.kind; _ } when pred kind -> ()
  | Error e -> Alcotest.failf "unexpected parse error: %a" Error.pp e

let roundtrip name typ testable v =
  Alcotest.check testable name v (decode_ok (decode_typ typ (encode_typ typ v)))

(* Codec test fixtures *)

open Wire.Private.Everparse.Raw

let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s
let flatten s = Re.replace_string (Re.compile (Re.rep1 Re.space)) ~by:" " s

let index_of ~sub s =
  let re = Re.compile (Re.str sub) in
  match Re.exec_opt re s with Some g -> Re.Group.start g 0 | None -> -1

let render_3d codec =
  to_3d (module_ [ typedef (Private.Everparse.Raw.struct_of_codec codec) ])

let encode_record codec v = Ok (Codec.to_string codec v)

let decode_record codec s =
  let ws = Codec.min_size codec in
  if String.length s < ws then
    Error
      {
        Error.at = 0;
        field = [];
        kind = Unexpected_eof { expected = ws; got = String.length s };
      }
  else Codec.decode codec (Bytes.of_string s) ~off:0

type simple_record = { a : UInt8.t; b : UInt16.t; c : UInt32.t }

let simple_record_codec =
  let open Codec in
  make "SimpleRecord"
    (fun a b c -> { a; b; c })
    [
      (Field.make "a" uint8 $ fun r -> r.a);
      (Field.make "b" uint16 $ fun r -> r.b);
      (Field.make "c" uint32 $ fun r -> r.c);
    ]

type meta_record = { x : UInt8.t }

let projection_limit = Param.input "limit" uint8
let projection_outx = Param.output "outx" uint8
let projection_f_x = Field.make "x" uint8

let projection_codec =
  let open Codec in
  make "ProjectionCodec"
    (fun x -> { x })
    [
      ( Field.make "x"
          ~where:(fun x ->
            Expr.(
              Field.ref x <= int 8 && Field.ref x <= Param.expr projection_limit))
          ~action:
            (Action.on_success
               [ Action.assign projection_outx (Field.ref projection_f_x) ])
          uint8
      $ fun r -> r.x );
    ]

(* Elsewhere [Gc.minor_words] stays at zero and an allocation test would pass
   whatever it allocates. *)
let skip_unless_gc_counters () =
  match Sys.backend_type with
  | Sys.Other _ -> Alcotest.skip ()
  | Sys.Native | Sys.Bytecode -> ()

let raises_invalid f =
  try
    ignore (f ());
    false
  with Invalid_argument _ -> true

let printable_byte b = Expr.(b >= int 0x20 && b <= int 0x7e)

let seq_list =
  Seq_map
    {
      empty = [];
      add = (fun acc x -> x :: acc);
      finish = List.rev;
      iter = List.iter;
    }

module Bs = Bytesrw.Bytes.Slice
