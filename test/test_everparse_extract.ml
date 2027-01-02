open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

type tm_like = {
  hdr : UInt16.t;
  data_len : UInt8.t;
  packets : packet list;
  ocf : UInt32.t option;
  fecf : UInt16.t option;
}

let f_tm_data_len = Field.make "DataLen" uint8

let tm_like_codec ~ocf ~fecf =
  Codec.make "TmLike"
    (fun hdr data_len packets ocf fecf -> { hdr; data_len; packets; ocf; fecf })
    Codec.
      [
        (Field.make "Hdr" uint16be $ fun r -> r.hdr);
        (f_tm_data_len $ fun r -> r.data_len);
        ( Field.repeat "Packets" ~size:(Field.ref f_tm_data_len)
            (codec packet_codec)
        $ fun r -> r.packets );
        (Field.optional "OCF" ~present:(Expr.bool ocf) uint32be $ fun r -> r.ocf);
        ( Field.optional "FECF" ~present:(Expr.bool fecf) uint16be $ fun r ->
          r.fecf );
      ]

let test_3d_codec_embed () =
  let s_inner = Private.Everparse.Raw.struct_of_codec inner_codec in
  let s_outer = Private.Everparse.Raw.struct_of_codec outer_codec in
  let m = module_ [ typedef s_inner; typedef s_outer ] in
  let output = to_3d m in
  Alcotest.(check bool)
    "inner struct defined" true
    (contains ~sub:"typedef struct WireInner" output);
  Alcotest.(check bool)
    "outer references Inner" true
    (contains ~sub:"Inner Inner" output);
  Alcotest.(check bool)
    "contains Header field" true
    (contains ~sub:"Header" output);
  Alcotest.(check bool)
    "contains Trailer field" true
    (contains ~sub:"Trailer" output)

let test_3d_codec_nested () =
  let s0 = Private.Everparse.Raw.struct_of_codec l0_codec in
  let m = module_ [ typedef s0 ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains L1 ref" true (contains ~sub:"L1" output);
  Alcotest.(check bool) "contains Z field" true (contains ~sub:"Z" output)

let test_3d_optional_present () =
  let s = Private.Everparse.Raw.struct_of_codec opt_codec_present in
  let m = module_ [ typedef s ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains Hdr" true (contains ~sub:"Hdr" output);
  Alcotest.(check bool) "contains UINT16" true (contains ~sub:"UINT16" output);
  Alcotest.(check bool) "contains Payload" true (contains ~sub:"Payload" output);
  Alcotest.(check bool) "contains Trail" true (contains ~sub:"Trail" output);
  Alcotest.(check bool)
    "no optional() syntax" false
    (contains ~sub:"optional(" output)

let test_3d_optional_absent () =
  let s = Private.Everparse.Raw.struct_of_codec opt_codec_absent in
  let m = module_ [ typedef s ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains Hdr" true (contains ~sub:"Hdr" output);
  Alcotest.(check bool) "contains Trail" true (contains ~sub:"Trail" output);
  Alcotest.(check bool)
    "no optional() syntax" false
    (contains ~sub:"optional(" output)

let test_3d_repeat () =
  let s_inner = Private.Everparse.Raw.struct_of_codec inner_codec in
  let s = Private.Everparse.Raw.struct_of_codec repeat_codec in
  let m = module_ [ typedef s_inner; typedef s ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains Length" true (contains ~sub:"Length" output);
  Alcotest.(check bool) "contains Items" true (contains ~sub:"Items" output);
  Alcotest.(check bool)
    "contains :byte-size" true
    (contains ~sub:":byte-size" output);
  Alcotest.(check bool)
    "references Inner elem type" true
    (contains ~sub:"Inner" output);
  Alcotest.(check bool)
    "no repeat() syntax" false
    (contains ~sub:"repeat(" output)

let test_3d_tm_like () =
  let c = tm_like_codec ~ocf:true ~fecf:true in
  let s_pkt = Private.Everparse.Raw.struct_of_codec packet_codec in
  let s = Private.Everparse.Raw.struct_of_codec c in
  let m = module_ [ typedef s_pkt; typedef s ] in
  let output = to_3d m in
  Alcotest.(check bool) "contains Hdr" true (contains ~sub:"Hdr" output);
  Alcotest.(check bool) "contains DataLen" true (contains ~sub:"DataLen" output);
  Alcotest.(check bool) "contains Packets" true (contains ~sub:"Packets" output);
  Alcotest.(check bool) "contains OCF" true (contains ~sub:"OCF" output);
  Alcotest.(check bool) "contains FECF" true (contains ~sub:"FECF" output);
  Alcotest.(check bool)
    "contains Packet typedef" true
    (contains ~sub:"typedef struct WirePacket" output);
  Alcotest.(check bool)
    "Packet type referenced" true
    (contains ~sub:"Packet" output)

type dep_frame = { frame_length : UInt16.t; data : string }

let f_frame_length = Field.make "FrameLength" uint16be
let header_size = 2

let dep_frame_codec =
  Codec.make "DepFrame"
    (fun frame_length data -> { frame_length; data })
    Codec.
      [
        (f_frame_length $ fun r -> r.frame_length);
        ( Field.make "Data"
            (byte_array ~size:Expr.(Field.ref f_frame_length - int header_size))
        $ fun r -> r.data );
      ]

let test_3d_dep_size_schema () =
  let schema = Everparse.project ~mode:`Ffi dep_frame_codec in
  Alcotest.(check bool)
    "variable wire_size" true
    (Wire.Private.Everparse.wire_size schema = None);
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  Alcotest.(check bool)
    "contains FrameLength" true
    (contains ~sub:"FrameLength" s);
  Alcotest.(check bool) "contains Data" true (contains ~sub:"Data" s);
  Alcotest.(check bool)
    "contains byte-size expr" true
    (contains ~sub:":byte-size (FrameLength - 2)" s)

let test_3d_dep_size_roundtrip () =
  let original = { frame_length = UInt16.of_int 7; data = "HELLO" } in
  let buf = Bytes.create 7 in
  Codec.encode dep_frame_codec original buf ~off:0;
  let decoded = Codec.decode dep_frame_codec buf ~off:0 in
  match decoded with
  | Ok v ->
      Alcotest.(check int) "frame_length" 7 (UInt16.to_int v.frame_length);
      Alcotest.(check string) "data" "HELLO" v.data
  | Error e -> Alcotest.failf "%a" Error.pp e

type param_frame = { pf_data : string }

let p_len = Param.input "len" uint16be

let param_frame_codec =
  Codec.make "ParamFrame"
    (fun data -> { pf_data = data })
    Codec.
      [
        ( Field.make "Data" (byte_array ~size:(Param.expr p_len)) $ fun r ->
          r.pf_data );
      ]

let test_3d_param_in_size () =
  let schema = Everparse.project ~mode:`Ffi param_frame_codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  Alcotest.(check bool)
    "typedef carries len param" true
    (contains ~sub:"UINT16BE len" s);
  Alcotest.(check bool) "size uses len" true (contains ~sub:":byte-size len" s)

(* A codec embedding a parametric sub-codec takes the sub-codec's parameter as
   its own formal and applies it at the use site. *)
let test_3d_param_embed () =
  let lim = Param.input "lim" uint8 in
  let sub =
    Codec.make "PSub"
      (fun v -> v)
      Codec.
        [
          Field.make "v" uint8 ~where:(fun v ->
              Expr.(Field.ref v <= Param.expr lim))
          $ Fun.id;
        ]
  in
  let outer =
    Codec.make "PEmbed"
      (fun s -> s)
      Codec.[ Field.make "s" (Wire.codec sub) $ Fun.id ]
  in
  let s =
    Wire.Private.Everparse.Raw.to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi outer))
  in
  Alcotest.(check bool)
    "sub typedef carries the formal" true
    (contains ~sub:"WirePSub(UINT8 lim)" s);
  Alcotest.(check bool)
    "use site applies the formal" true
    (contains ~sub:"PSub(lim) s" s)

(* A [nested] region over an array projects through a wrapper struct, since a
   single-element array needs a named element type. *)
let test_3d_nested_over_array () =
  let codec =
    Codec.make "NAEmbed"
      (fun xs -> xs)
      Codec.
        [
          Field.make "xs" (nested ~size:(int 16) (array ~len:(int 2) uint64be))
          $ Fun.id;
        ]
  in
  let s =
    Wire.Private.Everparse.Raw.to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool)
    "wrapper struct holds the array" true
    (contains ~sub:"UINT64BE v[:byte-size" s);
  Alcotest.(check bool)
    "use site is a single-element-array of the named wrapper" true
    (contains ~sub:"xs[:byte-size-single-element-array 16]" s)

(* A [nested] wrapper struct is a 3D scope of its own, so an inner sized by a
   field of the enclosing struct takes that field as a formal. A codec refuses
   this shape, so the test builds the 3D struct directly. *)
let test_3d_nested_inner_sized_by_a_field () =
  let n = field "n" uint8 in
  let s =
    struct_ "NestRef"
      [ n; field "a" (nested ~size:(int 4) (byte_array ~size:(field_ref n))) ]
  in
  let check mode =
    let out =
      flatten (to_3d (Wire.Private.Everparse.module_ (project_struct ~mode s)))
    in
    Alcotest.(check bool)
      "wrapper declares the field it is sized by" true
      (contains ~sub:"(UINT32 n)" out);
    Alcotest.(check bool)
      "use site passes the field to the wrapper" true
      (contains ~sub:"(n) a[:byte-size-single-element-array 4]" out)
  in
  check `Ffi;
  check `Standalone

(* Two [nested] inners of different shapes each get a wrapper of their
   own. *)
let test_3d_nested_wrapper_per_shape () =
  let n = field "n" uint8 in
  let m = field "m" uint8 in
  let s =
    struct_ "TwoNest"
      [
        n;
        m;
        field "a" (nested ~size:(int 4) (byte_array ~size:(field_ref n)));
        field "b" (nested ~size:(int 8) (byte_slice ~size:(field_ref m)));
      ]
  in
  let out =
    flatten
      (to_3d (Wire.Private.Everparse.module_ (project_struct ~mode:`Ffi s)))
  in
  Alcotest.(check bool)
    "the first inner keeps its own length" true
    (contains ~sub:"UINT8 v[:byte-size n]" out);
  Alcotest.(check bool)
    "the second inner keeps its own length" true
    (contains ~sub:"UINT8 v[:byte-size m]" out);
  Alcotest.(check bool)
    "each use site passes its own field" true
    (contains ~sub:"(m) b[:byte-size-single-element-array 8]" out)

let test_3d_byte_array_where () =
  (* 3D applies a per-byte constraint through a refinement struct for the
     element. *)
  let f_len = Field.make "Length" uint16be in
  let f_data =
    Field.make "Data"
      (byte_array_where ~size:(Field.ref f_len)
         ~per_byte:Expr.(fun b -> b >= int 0x20 && b <= int 0x7e))
  in
  let codec =
    Codec.make "Printable"
      (fun len data -> (len, data))
      Codec.[ f_len $ fst; f_data $ snd ]
  in
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  Alcotest.(check bool)
    "synth typedef present" true
    (contains ~sub:"struct Wire_RefByte_" s);
  Alcotest.(check bool)
    "field references synth" true
    (contains ~sub:"_RefByte_" s);
  Alcotest.(check bool)
    "constraint inlined" true
    (contains ~sub:">= 32" s && contains ~sub:"<= 126" s);
  let synth_ref =
    Re.execp
      (Re.compile
         (Re.seq
            [ Re.str "_RefByte_"; Re.rep1 Re.digit; Re.str " Data[:byte-size" ]))
      s
  in
  Alcotest.(check bool) "Data references synth not raw UINT8" true synth_ref

(* A lookup decodes only in-range indices, so its projection carries the
   matching [< len] refinement. *)
let test_lookup_index_bound () =
  let codec =
    Codec.make "Lk"
      (fun v -> v)
      Codec.
        [ (Field.make "v" (lookup [ 'a'; 'b'; 'c'; 'd' ] uint8) $ fun v -> v) ]
  in
  let output =
    to_3d (module_ [ typedef (Private.Everparse.Raw.struct_of_codec codec) ])
  in
  Alcotest.(check bool)
    "lookup field bounds its index" true
    (contains ~sub:"(v < 4)" output)

let test_array_lookup_element_bound () =
  (* A lookup array element is bounded through a refined-byte struct, as a
     byte_array_where is. *)
  let codec =
    Codec.make "ArrLk"
      (fun v -> v)
      Codec.
        [
          ( Field.make "a"
              (array ~len:(int 3) (lookup [ 'a'; 'b'; 'c'; 'd' ] uint8))
          $ fun v -> v );
        ]
  in
  (* [struct_of_codec] alone does not emit the element struct. *)
  let output =
    to_3d (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi codec))
  in
  Alcotest.(check bool)
    "array element bounds its index" true
    (contains ~sub:"(__elt_lk4 < 4)" output);
  Alcotest.(check bool)
    "element refined via synth struct" true
    (contains ~sub:"_RefByte_lk4 a" output)

(* A lookup whose variants fill its bit width ([nvariants = 2 ^ width]) admits
   every value, so its index bound is omitted. One variant fewer keeps it. *)
let test_lookup_index_bound_exhaustive () =
  let exhaustive =
    Codec.make "LkExhaustive"
      (fun v -> v)
      Codec.
        [
          ( Field.make "v" (lookup [ 'a'; 'b' ] (bits ~width:1 U32be)) $ fun v ->
            v );
        ]
  in
  let out =
    to_3d
      (module_ [ typedef (Private.Everparse.Raw.struct_of_codec exhaustive) ])
  in
  Alcotest.(check bool)
    "exhaustive lookup still emits the bitwidth suffix" true
    (contains ~sub:"UINT32BE v : 1" out);
  Alcotest.(check bool)
    "exhaustive lookup emits no range bound" false (contains ~sub:"< 2" out);
  let non_exhaustive =
    Codec.make "LkNonExhaustive"
      (fun v -> v)
      Codec.
        [
          ( Field.make "v" (lookup [ 'a'; 'b'; 'c' ] (bits ~width:2 U32be))
          $ fun v -> v );
        ]
  in
  let out2 =
    to_3d
      (module_
         [ typedef (Private.Everparse.Raw.struct_of_codec non_exhaustive) ])
  in
  Alcotest.(check bool)
    "one variant short of exhaustive still bounds its index" true
    (contains ~sub:"(v < 3)" out2)

let test_optional_scalar_regions () =
  List.iter
    (fun at_most ->
      let tag = Field.make "tag" uint8 and size_f = Field.make "size" uint8 in
      let region =
        (if at_most then nested_at_most else nested)
          ~size:(Field.ref size_f) uint16be
      in
      let c =
        Codec.make "OptionalRegion"
          (fun t s v -> (t, s, v))
          Codec.
            [
              (tag $ fun (t, _, _) -> t);
              (size_f $ fun (_, s, _) -> s);
              ( Field.optional "value"
                  ~present:Expr.(Field.ref tag = int 1)
                  region
              $ fun (_, _, v) -> v );
            ]
      in
      List.iter
        (fun mode ->
          let out =
            flatten
              (to_3d
                 (Wire.Private.Everparse.module_ (Everparse.project ~mode c)))
          in
          Alcotest.(check bool)
            "a gate preserves one optional region" true
            (contains ~sub:"OptRegion_" out);
          Alcotest.(check bool)
            "the scalar region has a guarded size" true
            (contains
               ~sub:
                 (if at_most then "_region_size >= 2" else "_region_size == 2")
               out);
          Alcotest.(check bool)
            "the scalar region has its own parser" true
            (contains
               ~sub:
                 (if at_most then "ScalarRegionAtMost_"
                  else "ScalarRegionExact_")
               out))
        [ `Ffi; `Standalone ])
    [ false; true ]

let suite =
  ( "everparse_extract",
    [
      Alcotest.test_case "3d: optional scalar regions" `Quick
        test_optional_scalar_regions;
      Alcotest.test_case "generation: lookup index bound" `Quick
        test_lookup_index_bound;
      Alcotest.test_case "generation: lookup index bound, exhaustive" `Quick
        test_lookup_index_bound_exhaustive;
      Alcotest.test_case "generation: array lookup element bound" `Quick
        test_array_lookup_element_bound;
      Alcotest.test_case "3d: codec embed" `Quick test_3d_codec_embed;
      Alcotest.test_case "3d: codec nested" `Quick test_3d_codec_nested;
      Alcotest.test_case "3d: optional present" `Quick test_3d_optional_present;
      Alcotest.test_case "3d: optional absent" `Quick test_3d_optional_absent;
      Alcotest.test_case "3d: repeat" `Quick test_3d_repeat;
      Alcotest.test_case "3d: tm-like" `Quick test_3d_tm_like;
      Alcotest.test_case "3d: dep-size schema" `Quick test_3d_dep_size_schema;
      Alcotest.test_case "3d: dep-size roundtrip" `Quick
        test_3d_dep_size_roundtrip;
      Alcotest.test_case "3d: param in size" `Quick test_3d_param_in_size;
      Alcotest.test_case "3d: param embed" `Quick test_3d_param_embed;
      Alcotest.test_case "3d: nested over array" `Quick
        test_3d_nested_over_array;
      Alcotest.test_case "3d: nested inner sized by a field" `Quick
        test_3d_nested_inner_sized_by_a_field;
      Alcotest.test_case "3d: one nested wrapper per shape" `Quick
        test_3d_nested_wrapper_per_shape;
      Alcotest.test_case "3d: byte_array_where synth typedef" `Quick
        test_3d_byte_array_where;
    ] )
