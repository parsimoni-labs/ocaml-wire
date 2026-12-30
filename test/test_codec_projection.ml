open Wire
open Test_helpers

(* A bitfield has no standalone element form, so [array] and [Field.repeat]
   over one are refused when built. *)
let test_repeat_array_reject_bitfield () =
  Alcotest.(check bool)
    "array over bits rejected" true
    (raises_invalid (fun () -> array ~len:(int 4) (bits ~width:3 U8)));
  Alcotest.(check bool)
    "repeat over bits rejected" true
    (raises_invalid (fun () ->
         Field.repeat "x" ~size:(int 4) (bits ~width:3 U8)));
  Alcotest.(check bool)
    "repeat over bit (bool over bits) rejected" true
    (raises_invalid (fun () ->
         Field.repeat "x" ~size:(int 4) (bit (bits ~width:1 U8))))

(* An array of a zero-width element such as [empty] projects to a zero-size 3D
   array, which EverParse rejects, so it is refused when built. *)
let test_reject_zero_width_element () =
  Alcotest.(check bool)
    "array over empty rejected" true
    (raises_invalid (fun () -> array ~len:(int 3) empty));
  Alcotest.(check bool)
    "array_seq over empty rejected" true
    (raises_invalid (fun () ->
         array_seq Wire.Private.Types.seq_list ~len:(int 3) empty));
  (* A byte-budget list of a zero-width element does not extract either. *)
  Alcotest.(check bool)
    "repeat over empty rejected" true
    (raises_invalid (fun () -> Field.repeat "r" ~size:(int 3) empty))

(* A byte span of literal size zero is zero-width too, and EverParse does not
   extract a zero-size element, so an [array] over one is refused when built. *)
let array_rejects elem =
  match array ~len:(int 2) elem with
  | _ -> false
  | exception Invalid_argument _ -> true

let test_array_rejects_zero_width_span () =
  Alcotest.(check bool)
    "byte_array of size 0" true
    (array_rejects (byte_array ~size:(int 0)));
  Alcotest.(check bool)
    "byte_slice of size 0" true
    (array_rejects (byte_slice ~size:(int 0)));
  Alcotest.(check bool)
    "byte_array of size 0 under a map" true
    (array_rejects
       (map ~decode:String.length
          ~encode:(fun _ -> "")
          (byte_array ~size:(int 0))));
  Alcotest.(check bool)
    "byte_array of a folded zero size" true
    (array_rejects (byte_array ~size:Expr.(int 1 - int 1)));
  Alcotest.(check bool)
    "array_seq over byte_array of size 0" true
    (match
       array_seq Wire.Private.Types.seq_list ~len:(int 2)
         (byte_array ~size:(int 0))
     with
    | _ -> false
    | exception Invalid_argument _ -> true);
  (* Constant folding leaves a [sizeof] symbolic, so a varint sized by one is
     refused as any varint of no literal width is. *)
  Alcotest.(check bool)
    "uint_var sized by sizeof empty" true
    (array_rejects (uint_var (sizeof empty)))

(* A span of positive literal size projects to a count of fixed-size
   elements. *)
let test_array_accepts_fixed_byte_span () =
  Alcotest.(check bool)
    "byte_array of size 4 allowed" false
    (array_rejects (byte_array ~size:(int 4)));
  Alcotest.(check bool)
    "byte_slice of size 1 allowed" false
    (array_rejects (byte_slice ~size:(int 1)))

(* An [array] of a fixed-size sub-codec projects as the sub-struct under a
   [:byte-size] budget. *)
type pt = { px : UInt8.t; py : UInt16.t }

let pt_codec =
  Codec.make "Pt"
    (fun px py -> { px; py })
    Codec.
      [
        (Field.make "px" uint8 $ fun r -> r.px);
        (Field.make "py" uint16be $ fun r -> r.py);
      ]

type arr_recs = { rtag : UInt8.t; pts : pt list }

let arr_recs_codec =
  Codec.make "ArrRecs"
    (fun rtag pts -> { rtag; pts })
    Codec.
      [
        (Field.make "rtag" uint8 $ fun r -> r.rtag);
        (Field.make "pts" (array ~len:(int 2) (codec pt_codec)) $ fun r -> r.pts);
      ]

let test_array_record_element () =
  let v =
    {
      rtag = UInt8.of_int 9;
      pts =
        [
          { px = UInt8.of_int 1; py = UInt16.of_int 0x0203 };
          { px = UInt8.of_int 4; py = UInt16.of_int 0x0506 };
        ];
    }
  in
  let sz = Codec.size arr_recs_codec v in
  Alcotest.(check int) "wire size" 7 sz;
  let buf = Bytes.create sz in
  Codec.encode arr_recs_codec v buf ~off:0;
  match Codec.decode arr_recs_codec buf ~off:0 with
  | Ok d ->
      Alcotest.(check (list (pair int int)))
        "pts"
        (List.map (fun p -> (UInt8.to_int p.px, UInt16.to_int p.py)) v.pts)
        (List.map (fun p -> (UInt8.to_int p.px, UInt16.to_int p.py)) d.pts)
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

let test_array_record_projection () =
  let out = render_3d arr_recs_codec in
  Alcotest.(check bool)
    "sub-struct element under byte-size on the array field" true
    (contains ~sub:"Pt pts[:byte-size (2 * 3)]" out)

(* [nested] and [nested_at_most] over a bitfield are refused when built. *)
let test_nested_reject_bitfield () =
  Alcotest.(check bool)
    "nested over bits rejected" true
    (raises_invalid (fun () -> nested ~size:(int 1) (bits ~width:3 U8)));
  Alcotest.(check bool)
    "nested_at_most over bits rejected" true
    (raises_invalid (fun () -> nested_at_most ~size:(int 1) (bits ~width:3 U8)))

(* A [nested] or [nested_at_most] region over an array or over another region
   round-trips: the inner decodes at the region's start and the region is
   zero-padded to its size. *)
let test_nested_over_array () =
  let codec =
    Codec.make "NestArr" Fun.id
      Codec.
        [
          Field.make "xs" (nested ~size:(int 16) (array ~len:(int 2) uint64be))
          $ Fun.id;
        ]
  in
  let v = List.map UInt64.of_int64 [ 1L; 2L ] in
  let buf = Bytes.create (Codec.size codec v) in
  Codec.encode codec v buf ~off:0;
  Alcotest.(check bool)
    "roundtrip" true
    (List.equal UInt64.equal (decode_ok (Codec.decode codec buf ~off:0)) v)

let test_nested_at_most_over_array () =
  let codec =
    Codec.make "NestAtmArr" Fun.id
      Codec.
        [
          Field.make "xs"
            (nested_at_most ~size:(int 16)
               (array_seq Wire.Private.Types.seq_list ~len:(int 2) uint64be))
          $ Fun.id;
        ]
  in
  let v = List.map UInt64.of_int64 [ 7L; 9L ] in
  let buf = Bytes.create (Codec.size codec v) in
  Codec.encode codec v buf ~off:0;
  Alcotest.(check bool)
    "roundtrip" true
    (List.equal UInt64.equal (decode_ok (Codec.decode codec buf ~off:0)) v)

let test_nested_exact_region () =
  let make name typ =
    Codec.make name Fun.id Codec.[ Field.make "value" typ $ Fun.id ]
  in
  let exact = make "NestedExact" (nested ~size:(int 4) zeroterm) in
  let at_most = make "NestedAtMost" (nested_at_most ~size:(int 4) zeroterm) in
  let padded = Bytes.of_string "A\x00\x00\x00" in
  (match Codec.decode exact padded ~off:0 with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "compiled exact nested accepted trailing padding");
  Alcotest.(check string)
    "compiled at-most accepts padding" "A"
    (decode_ok (Codec.decode at_most padded ~off:0));
  Alcotest.(check string)
    "compiled exact accepts full consumption" "ABC"
    (decode_ok (Codec.decode exact (Bytes.of_string "ABC\x00") ~off:0));
  (match Codec.size exact "A" with
  | _ -> Alcotest.fail "compiled exact nested encode accepted padding"
  | exception Invalid_argument msg ->
      Alcotest.(check bool) "nested error" true (contains ~sub:"nested" msg));
  let buf = Bytes.create 4 in
  Codec.encode at_most "A" buf ~off:0;
  Alcotest.(check bytes) "compiled at-most pads" padded buf

(* A case body that is a [nested] region decodes and sizes through the
   region. *)
type nest_case = N of SInt32.t | U of UInt8.t

let nest_case_codec =
  let ct =
    casetype "NcT" uint8
      [
        case ~index:(UInt8.of_int 1)
          (nested ~size:(int 4) int32be)
          ~inject:(fun v -> N v)
          ~project:(function N v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) uint8
          ~inject:(fun v -> U v)
          ~project:(function U v -> Some v | _ -> None);
      ]
  in
  Codec.make "Nc" Fun.id Codec.[ Field.make "b" ct $ Fun.id ]

let test_casetype_nested_case_body () =
  List.iter
    (fun v ->
      let buf = Bytes.create (Codec.size nest_case_codec v) in
      Codec.encode nest_case_codec v buf ~off:0;
      Alcotest.(check bool)
        "roundtrip" true
        (decode_ok (Codec.decode nest_case_codec buf ~off:0) = v))
    [ N (SInt32.of_int 12345); U (UInt8.of_int 7) ]

(* [Field.repeat] of a fixed-size [byte_array]: a list of 4-byte chunks within
   a byte budget. *)
type rep_chunks = { rn : UInt16.t; chunks : string list }

let rep_chunks_codec =
  let f_n = Field.make "n" uint16be in
  let f_chunks =
    Field.repeat "chunks" ~size:(Field.ref f_n) (byte_array ~size:(int 4))
  in
  Codec.make "RepChunks"
    (fun rn chunks -> { rn; chunks })
    Codec.[ (f_n $ fun r -> r.rn); (f_chunks $ fun r -> r.chunks) ]

let test_repeat_byte_array_element () =
  let v = { rn = UInt16.of_int 8; chunks = [ "aaaa"; "bbbb" ] } in
  let sz = Codec.size rep_chunks_codec v in
  Alcotest.(check int) "wire size" 10 sz;
  let buf = Bytes.create sz in
  Codec.encode rep_chunks_codec v buf ~off:0;
  match Codec.decode rep_chunks_codec buf ~off:0 with
  | Ok d ->
      Alcotest.(check int) "count" 8 (UInt16.to_int d.rn);
      Alcotest.(check (list string)) "chunks" [ "aaaa"; "bbbb" ] d.chunks
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

(* The schema projects the byte-span element as bare [UINT8] under the budget,
   not a double [:byte-size]. *)
let test_repeat_byte_array_projection () =
  let out = render_3d rep_chunks_codec in
  Alcotest.(check bool)
    "single byte-size on the chunks field" true
    (contains ~sub:"UINT8 chunks[:byte-size n]" out)

(* An element with no per-element 3D projection is refused when built. *)
let repeat_rejects elem =
  match Field.repeat "items" ~size:(int 4) elem with
  | _ -> false
  | exception Invalid_argument _ -> true

let test_repeat_rejects_unprojectable () =
  Alcotest.(check bool) "bits element" true (repeat_rejects (bits ~width:3 U8));
  Alcotest.(check bool) "all_zeros element" true (repeat_rejects all_zeros);
  Alcotest.(check bool)
    "zeroterm_at_most element" true
    (repeat_rejects (zeroterm_at_most ~size:(int 6)));
  Alcotest.(check bool)
    "byte_array_where element" true
    (repeat_rejects
       (byte_array_where ~size:(int 2) ~per_byte:(fun _ -> Expr.bool true)))

(* A byte-budget list of a zero-size span has nothing for EverParse to extract,
   and its decode loop never reaches the end of the region. *)
let test_repeat_rejects_zero_width_span () =
  Alcotest.(check bool)
    "byte_array of size 0" true
    (repeat_rejects (byte_array ~size:(int 0)));
  Alcotest.(check bool)
    "byte_slice of size 0" true
    (repeat_rejects (byte_slice ~size:(int 0)));
  Alcotest.(check bool)
    "byte_array of size 0 under a map" true
    (repeat_rejects
       (map ~decode:String.length
          ~encode:(fun _ -> "")
          (byte_array ~size:(int 0))));
  Alcotest.(check bool)
    "repeat_seq over byte_array of size 0" true
    (match
       Field.repeat_seq "items" ~seq:Wire.Private.Types.seq_list ~size:(int 4)
         (byte_array ~size:(int 0))
     with
    | _ -> false
    | exception Invalid_argument _ -> true);
  Alcotest.(check bool)
    "byte_array of size 1 allowed" false
    (repeat_rejects (byte_array ~size:(int 1)))

(* A sub-codec whose last field reads the rest of the buffer cannot be a repeat
   element, since the first element would take everything. *)
let test_repeat_rejects_greedy_tail_codec () =
  let greedy =
    Codec.make "GreedyTail"
      (fun a b -> (a, b))
      Codec.[ Field.make "n" uint8 $ fst; Field.make "rest" all_bytes $ snd ]
  in
  Alcotest.(check bool)
    "repeat over codec ending in all_bytes rejected" true
    (repeat_rejects (codec greedy));
  let plain =
    Codec.make "Plain" (fun a -> a) Codec.[ Field.make "n" uint8 $ Fun.id ]
  in
  Alcotest.(check bool)
    "repeat over a non-greedy codec allowed" false
    (repeat_rejects (codec plain))

(* [optional] and [optional_or] project to a conditional byte-size region or to
   a casetype on the gate, so an inner that is neither sized nor
   self-delimiting, such as [all_bytes], is refused when built. *)
let test_optional_reject_unprojectable () =
  Alcotest.(check bool)
    "optional over all_bytes rejected" true
    (raises_invalid (fun () ->
         Field.optional "x" ~present:(Expr.bool true) all_bytes));
  Alcotest.(check bool)
    "optional_or over all_bytes rejected" true
    (raises_invalid (fun () ->
         Field.optional_or "x" ~present:(Expr.bool true) ~default:"" all_bytes))

(* An [array] element is read one at a time, so a [nested] region, a refined
   byte span or an array, which have no array projection, are refused when
   built. *)
let test_array_reject_nonprojectable_element () =
  Alcotest.(check bool)
    "array over nested rejected" true
    (raises_invalid (fun () -> array ~len:(int 2) (nested ~size:(int 4) uint8)));
  Alcotest.(check bool)
    "array_seq over nested_at_most rejected" true
    (raises_invalid (fun () ->
         array_seq Wire.Private.Types.seq_list ~len:(int 2)
           (nested_at_most ~size:(int 4) uint8)));
  Alcotest.(check bool)
    "array over byte_array_where rejected" true
    (raises_invalid (fun () ->
         array ~len:(int 2)
           (byte_array_where ~size:(int 2) ~per_byte:(fun _ -> Expr.bool true))));
  Alcotest.(check bool)
    "array over array rejected" true
    (raises_invalid (fun () -> array ~len:(int 2) (array ~len:(int 2) uint8)))

(* [array] and [repeat] of a sub-codec project as a byte-budget list, whose
   element parser EverParse requires to consume at least one byte. A sub-codec
   of byte spans only may consume none and is refused; one fixed-size field is
   enough. *)
let lone_byte_codec =
  Codec.make "LoneBytes" Fun.id
    Codec.[ Field.make "blob" (byte_array ~size:(int 4)) $ Fun.id ]

let scalar_bearing_codec =
  Codec.make "Anchored"
    (fun a b -> (a, b))
    Codec.
      [
        Field.make "tag" uint8 $ fst;
        Field.make "blob" (byte_array ~size:(int 3)) $ snd;
      ]

let test_array_repeat_reject_non_nz_codec () =
  Alcotest.(check bool)
    "array over byte-span-only codec rejected" true
    (raises_invalid (fun () -> array ~len:(int 2) (codec lone_byte_codec)));
  Alcotest.(check bool)
    "repeat over byte-span-only codec rejected" true
    (repeat_rejects (codec lone_byte_codec));
  Alcotest.(check bool)
    "array over a codec with a fixed-size field allowed" false
    (raises_invalid (fun () -> array ~len:(int 2) (codec scalar_bearing_codec)));
  Alcotest.(check bool)
    "repeat over a codec with a fixed-size field allowed" false
    (repeat_rejects (codec scalar_bearing_codec))

let projects c =
  match render_3d c with _ -> true | exception Invalid_argument _ -> false

let arr_field elem =
  Codec.make "Arr" Fun.id Codec.[ Field.make "x" elem $ Fun.id ]

(* An [array] of floats or signed integers builds, round-trips and projects to
   3D. *)
let test_array_scalar_element_projects () =
  let yes name c =
    Alcotest.(check bool) (name ^ " array projects") true (projects c)
  in
  yes "float64be" (arr_field (array ~len:(int 2) float64be));
  yes "float32be" (arr_field (array ~len:(int 2) float32be));
  yes "int8" (arr_field (array ~len:(int 2) int8));
  yes "int16be" (arr_field (array ~len:(int 2) int16be));
  yes "int32be" (arr_field (array ~len:(int 2) int32be));
  yes "int64be" (arr_field (array ~len:(int 2) int64be));
  yes "uint64be" (arr_field (array ~len:(int 2) uint64be));
  let c = arr_field (array ~len:(int 2) float64be) in
  let v = [ 1.5; -2.25 ] in
  let buf = Bytes.create (Codec.size c v) in
  Codec.encode c v buf ~off:0;
  match Codec.decode c buf ~off:0 with
  | Ok d -> Alcotest.(check (list (float 0.0))) "float array" v d
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

(* An [array] of a [map] over a byte span projects as an array of the span. *)
let test_array_wrapped_byte_span_projects () =
  Alcotest.(check bool)
    "array over map(byte_array) projects" true
    (projects
       (arr_field
          (array ~len:(int 2)
             (map ~decode:Fun.id ~encode:Fun.id (byte_array ~size:(int 4))))))

(* A bitfield has no standalone form, so it cannot be an [optional] inner. *)
let test_optional_reject_bitfield () =
  Alcotest.(check bool)
    "optional over bits rejected" true
    (raises_invalid (fun () ->
         Field.optional "x" ~present:(Expr.bool true) (bits ~width:3 U8)));
  Alcotest.(check bool)
    "optional_or over bits rejected" true
    (raises_invalid (fun () ->
         Field.optional_or "x" ~present:(Expr.bool true) ~default:0
           (bits ~width:3 U8)))

(* A bare [all_bytes] or [all_zeros] cannot be a case body; a sub-codec that
   ends in one can. *)
let test_casetype_reject_greedy_case_body () =
  let build inner =
    casetype "Greedy" uint8
      [
        case ~index:(UInt8.of_int 1) inner
          ~inject:(fun s -> s)
          ~project:Option.some;
      ]
  in
  Alcotest.(check bool)
    "casetype with all_bytes case body rejected" true
    (raises_invalid (fun () -> build all_bytes));
  Alcotest.(check bool)
    "casetype with all_zeros case body rejected" true
    (raises_invalid (fun () -> build all_zeros))

(* A field that reads the rest of the buffer is refused anywhere but last. *)
let test_greedy_not_last_rejected () =
  Alcotest.(check bool)
    "all_zeros before another field rejected" true
    (raises_invalid (fun () ->
         Codec.make "GnlA"
           (fun a b -> (a, b))
           Codec.[ Field.make "z" all_zeros $ fst; Field.make "n" uint8 $ snd ]));
  Alcotest.(check bool)
    "all_bytes before another field rejected" true
    (raises_invalid (fun () ->
         Codec.make "GnlB"
           (fun a b -> (a, b))
           Codec.[ Field.make "b" all_bytes $ fst; Field.make "n" uint8 $ snd ]));
  let c =
    Codec.make "GnlOk"
      (fun a b -> (a, b))
      Codec.[ Field.make "n" uint8 $ fst; Field.make "rest" all_bytes $ snd ]
  in
  let v = (UInt8.of_int 5, "tail") in
  let buf = Bytes.create (Codec.size c v) in
  Codec.encode c v buf ~off:0;
  Alcotest.(check bool)
    "greedy last roundtrip" true
    (let n, rest = decode_ok (Codec.decode c buf ~off:0) in
     UInt8.equal n (fst v) && String.equal rest (snd v))

(* A casetype with a case body that reads the rest of the buffer is refused
   anywhere but last. *)
let test_casetype_greedy_case_not_last_rejected () =
  let greedy =
    Codec.make "G" (fun z -> z) Codec.[ Field.make "z" all_zeros $ Fun.id ]
  in
  let ct =
    casetype "CtG" uint8
      [
        case ~index:(UInt8.of_int 1) uint8
          ~inject:(fun v -> `U v)
          ~project:(function `U v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) (codec greedy)
          ~inject:(fun v -> `G v)
          ~project:(function `G v -> Some v | _ -> None);
      ]
  in
  Alcotest.(check bool)
    "casetype with greedy case body before another field rejected" true
    (raises_invalid (fun () ->
         Codec.make "Outer"
           (fun c t -> (c, t))
           Codec.[ Field.make "ct" ct $ fst; Field.make "tail" uint8 $ snd ]));
  Alcotest.(check bool)
    "casetype with greedy case body as last field accepted" false
    (raises_invalid (fun () ->
         Codec.make "OuterOk" Fun.id Codec.[ Field.make "ct" ct $ Fun.id ]))

(* The same with a field before the greedy tail of the case body. *)
let test_casetype_wrapped_greedy_not_last_rejected () =
  let body =
    Codec.make "GreedyCaseBody"
      (fun n z -> (n, z))
      Codec.[ Field.make "n" uint8 $ fst; Field.make "z" all_zeros $ snd ]
  in
  let payload =
    casetype "GreedyCase" uint8
      [
        case ~index:(UInt8.of_int 1) (codec body)
          ~inject:(fun v -> `Greedy v)
          ~project:(function `Greedy v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) uint8
          ~inject:(fun v -> `Byte v)
          ~project:(function `Byte v -> Some v | _ -> None);
      ]
  in
  Alcotest.(check bool)
    "casetype with wrapped greedy case can be last" false
    (raises_invalid (fun () ->
         Codec.make "WrappedGreedyLast"
           (fun n p -> (n, p))
           Codec.[ Field.make "n" uint8 $ fst; Field.make "p" payload $ snd ]));
  Alcotest.(check bool)
    "casetype with wrapped greedy case before another field rejected" true
    (raises_invalid (fun () ->
         Codec.make "WrappedGreedyNotLast"
           (fun p tail -> (p, tail))
           Codec.[ Field.make "p" payload $ fst; Field.make "tail" uint8 $ snd ]))

let test_optional_greedy_not_last_rejected () =
  let greedy =
    Codec.make "GreedyOptionalBody"
      (fun n z -> (n, z))
      Codec.[ Field.make "n" uint8 $ fst; Field.make "z" all_zeros $ snd ]
  in
  let check_rejected label field =
    Alcotest.(check bool)
      label true
      (raises_invalid (fun () ->
           Codec.make "OptionalGreedyNotLast"
             (fun body tail -> (body, tail))
             Codec.[ field $ fst; Field.make "tail" uint8 $ snd ]))
  in
  check_rejected "present optional greedy body before tail rejected"
    (Field.optional "body" ~present:(Expr.bool true) (codec greedy));
  check_rejected "dynamic optional greedy body before tail rejected"
    (Field.optional "body" ~present:Expr.(int 1 = int 1) (codec greedy));
  check_rejected "optional_or greedy body before tail rejected"
    (Field.optional_or "body" ~present:(Expr.bool true)
       ~default:(UInt8.zero, "") (codec greedy));
  Alcotest.(check bool)
    "statically absent optional greedy body before tail accepted" false
    (raises_invalid (fun () ->
         Codec.make "AbsentOptionalGreedy"
           (fun body tail -> (body, tail))
           Codec.
             [
               Field.optional "body" ~present:(Expr.bool false) (codec greedy)
               $ fst;
               Field.make "tail" uint8 $ snd;
             ]))

(* [uint] takes 1 to 7 bytes; another literal size is refused when built. *)
let test_uint_size_bounds () =
  Alcotest.(check bool)
    "uint 0 rejected" true
    (raises_invalid (fun () -> uint 0));
  Alcotest.(check bool)
    "uint 8 rejected" true
    (raises_invalid (fun () -> uint 8));
  Alcotest.(check bool)
    "uint 4 accepted" false
    (raises_invalid (fun () -> uint 4))

(* A bitfield wider than its base word or narrower than one bit is refused when
   built. *)
let test_bits_width_bounds () =
  Alcotest.(check bool)
    "9-bit field over U8 rejected" true
    (raises_invalid (fun () -> bits ~width:9 U8));
  Alcotest.(check bool)
    "0-bit field rejected" true
    (raises_invalid (fun () -> bits ~width:0 U8));
  Alcotest.(check bool)
    "17-bit field over U16 rejected" true
    (raises_invalid (fun () -> bits ~width:17 U16));
  Alcotest.(check bool)
    "8-bit field over U8 accepted" false
    (raises_invalid (fun () -> bits ~width:8 U8))

(* A bitfield's value is a native [int] and leaves its sign bit free: at most
   31 bits under js_of_ocaml and 30 under wasm_of_ocaml. A wider one is
   refused when built, with a message naming the limit. *)
let test_bits_width_platform () =
  List.iter
    (fun width ->
      let fits = width <= Sys.int_size - 1 in
      match bits ~width U32be with
      | _ when fits -> ()
      | _ ->
          Alcotest.failf "%d-bit field built on a %d-bit int" width Sys.int_size
      | exception Invalid_argument msg ->
          if fits then Alcotest.failf "%d-bit field refused: %s" width msg;
          let sub = Fmt.str "this platform's %d-bit int" Sys.int_size in
          Alcotest.(check bool)
            (Fmt.str "%d-bit refusal names the limit" width)
            true (contains ~sub msg))
    [ 29; 30; 31; 32 ]

(* A [case] without [~index] is refused when built. *)
let test_casetype_case_requires_index () =
  Alcotest.(check bool)
    "case without ~index rejected" true
    (raises_invalid (fun () ->
         casetype "NoIndex" uint8
           [ case uint8 ~inject:Fun.id ~project:Option.some ]))

(* A casetype tag must have a 3D type a [switch] dispatches on: a [uint] tag,
   an enum over a big-endian base and a tag with no integer view, bytes or a
   string, have none and are refused when built. An index the native int does
   not hold is a 3D label all the same. *)
let test_casetype_reject_unprojectable_tag () =
  let one_case ~index tag =
    casetype "CtTag" tag
      [ case ~index uint8 ~inject:(fun s -> s) ~project:Option.some ]
  in
  Alcotest.(check bool)
    "uint tag rejected" true
    (raises_invalid (fun () ->
         casetype "CtTag" (uint 2)
           [
             case ~index:(Optint.Int63.of_int 1) uint8
               ~inject:(fun s -> s)
               ~project:Option.some;
           ]));
  Alcotest.(check bool)
    "big-endian enum tag rejected" true
    (raises_invalid (fun () ->
         one_case ~index:(UInt16.of_int 1)
           (enum "TagBe" [ ("A", 0); ("B", 1) ] uint16be)));
  Alcotest.(check bool)
    "an index the native int does not hold accepted" false
    (raises_invalid (fun () -> one_case ~index:(-1L) int64));
  Alcotest.(check bool)
    "bytes tag rejected" true
    (raises_invalid (fun () -> one_case ~index:"ab" (byte_array ~size:(int 2))));
  Alcotest.(check bool)
    "string tag rejected" true
    (raises_invalid (fun () -> one_case ~index:"ab" zeroterm));
  Alcotest.(check bool)
    "little-endian enum tag accepted" false
    (raises_invalid (fun () ->
         one_case ~index:(UInt8.of_int 1)
           (enum "TagLe" [ ("A", 0); ("B", 1) ] uint8)))

(* Wire reads an unsigned or a 64-bit integer as unsigned, as 3D does, so an
   enum over one names no negative value: one that does is refused when built.
   A signed base narrower than 64 bits reads its negative values. *)
let test_enum_negative_case () =
  let check what want f = Alcotest.(check bool) what want (raises_invalid f) in
  check "int64 base refused" true (fun () -> enum "N64" [ ("A", -1) ] int64);
  check "uint8 base refused" true (fun () -> enum "NU8" [ ("A", -1) ] uint8);
  check "open enum over uint16 refused" true (fun () ->
      enum_open "NO16" [ ("A", -1) ] uint16);
  check "variants over int64 accepted" false (fun () ->
      variants "V64" [ ("A", `A) ] int64);
  check "int32 base accepted" false (fun () -> enum "N32" [ ("A", -1) ] int32)

(* 3D proves a constraint does not overflow at the field's width: [v + 1] over
   a [UINT64BE] cannot verify, and over a [UINT32BE] it is widened to 64 bits.
   3D has no signed type, so an ordering on an [int64] is refused when built
   and an equality is not. *)
let test_wide_constraint_rejected () =
  let one typ f () =
    Codec.make "Wide" Fun.id
      Codec.[ Field.make "v" ~where:(fun x -> f (Field.ref x)) typ $ Fun.id ]
  in
  let check what want f = Alcotest.(check bool) what want (raises_invalid f) in
  check "uint64 v + 1 refused" true
    (one uint64be Expr.(fun v -> v + int 1 <= int 5));
  check "uint64 (v land 255) + 1 refused" true
    (one uint64be Expr.(fun v -> (v land int 255) + int 1 <= int 5));
  check "uint32 v + 1 accepted" false
    (one uint32be Expr.(fun v -> v + int 1 <= int 5));
  check "uint64 v <= 5 accepted" false (one uint64be Expr.(fun v -> v <= int 5));
  let a = Field.make "a" uint8 in
  check "uint64 v + a refused" true (fun () ->
      Codec.make "WideCross"
        (fun a v -> (a, v))
        Codec.
          [
            a $ fst;
            Field.make "v" uint64be ~where:(fun v ->
                Expr.(Field.ref v + Field.ref a <= int 5))
            $ snd;
          ]);
  check "int64 v < 5 refused" true (one int64be Expr.(fun v -> v < int 5));
  check "int64 v = 5 accepted" false (one int64be Expr.(fun v -> v = int 5));
  check "int64 ordering in where refused" true (fun () ->
      let s =
        Field.make "s" int64be ~where:(fun s -> Expr.(Field.ref s >= int 0))
      in
      Codec.make "WideWhere" Fun.id Codec.[ s $ Fun.id ])

(* 3D reads a signed field as its unsigned bit pattern, so [a < v] with
   [a = -1] would hold in OCaml and fail in the C. A comparison with a literal
   projects in two's-complement form; any other is refused when built. *)
let test_signed_cross_constraint () =
  let cross typ f () =
    let a = Field.make "a" typ in
    Codec.make "SignedCross"
      (fun a v -> (a, v))
      Codec.
        [
          a $ fst;
          Field.make "v" uint8 ~where:(fun v -> f (Field.ref a) (Field.ref v))
          $ snd;
        ]
  in
  let check what want f = Alcotest.(check bool) what want (raises_invalid f) in
  check "int64 a < v refused" true (cross int64be Expr.(fun a v -> a < v));
  check "int8 a < v refused" true (cross int8 Expr.(fun a v -> a < v));
  check "int16 a >= v refused" true (cross int16be Expr.(fun a v -> a >= v));
  check "int8 a = v refused" true (cross int8 Expr.(fun a v -> a = v));
  check "int64 a = v refused" true (cross int64be Expr.(fun a v -> a = v));
  check "int8 a + 1 < 5 refused" true
    (cross int8 Expr.(fun a _ -> a + int 1 < int 5));
  check "int64 a < 5 refused" true (cross int64be Expr.(fun a _ -> a < int 5));
  check "int64 a = 5 accepted" false (cross int64be Expr.(fun a _ -> a = int 5));
  check "int8 a < 5 accepted" false (cross int8 Expr.(fun a _ -> a < int 5));
  check "int8 ordering against a field in where refused" true (fun () ->
      let a = Field.make "a" int8 in
      let b =
        Field.make "b" uint8 ~where:(fun b -> Expr.(Field.ref a < Field.ref b))
      in
      Codec.make "SignedWhere" (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ]);
  let c = cross int8 Expr.(fun a _ -> a < int 5) () in
  let frame a =
    let b = Bytes.make 2 '\000' in
    Bytes.set_int8 b 0 a;
    b
  in
  let ok r = match r with Ok _ -> true | Error _ -> false in
  Alcotest.(check bool)
    "a = -1 < 5" true
    (ok (Codec.decode c (frame (-1)) ~off:0));
  Alcotest.(check bool) "a = 5 < 5" false (ok (Codec.decode c (frame 5) ~off:0));
  let s =
    Private.Everparse.Raw.to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Ffi c))
  in
  Alcotest.(check bool)
    "projects in two's-complement form" true
    (Re.execp (Re.compile (Re.str "((a ^ 128) < 133)")) s)

(* 3D types a byte size as a 32-bit integer, so a size computed from a 64-bit
   field, cast or masked, is refused when built; a comparison of one that picks
   between literals projects. *)
let test_wide_size_rejected () =
  let sized typ mk () =
    let n = Field.make "n" typ in
    Codec.make "WideSize"
      (fun n d -> (n, d))
      Codec.[ n $ fst; Field.make "d" (mk (Field.ref n)) $ snd ]
  in
  let check what want f = Alcotest.(check bool) what want (raises_invalid f) in
  let bytes size = byte_array ~size in
  check "uint64 byte size refused" true (sized uint64be bytes);
  check "int64 byte size refused" true (sized int64be bytes);
  check "uint64 masked byte size refused" true
    (sized uint64be (fun n -> bytes Expr.(n land int 255)));
  check "uint64 cast byte size refused" true
    (sized uint64be (fun n -> bytes Expr.(to_uint32 n)));
  check "uint64 array length refused" true
    (sized uint64be (fun n -> array ~len:n uint8));
  check "uint64 nested size refused" true
    (sized uint64be (fun n -> nested ~size:n uint8));
  check "uint64 comparison in a size accepted" false
    (sized uint64be (fun n ->
         bytes Expr.(if_then_else (n >= int 5) (int 1) (int 0))));
  check "uint32 byte size accepted" false (sized uint32be bytes)

(* 3D refuses a subtraction that can go below zero and a product past 64 bits,
   when the codec is built; a product that fits a wider type than its operands'
   is widened, and constant arithmetic folds. *)
let test_field_sub_mul_rejected () =
  let one typ f () =
    Codec.make "SubMul" Fun.id
      Codec.[ Field.make "v" ~where:(fun x -> f (Field.ref x)) typ $ Fun.id ]
  in
  let check what want f = Alcotest.(check bool) what want (raises_invalid f) in
  check "uint8 v - 1 refused" true
    (one uint8 Expr.(fun v -> v - int 1 >= int 5));
  check "uint8 v * 2 accepted" false
    (one uint8 Expr.(fun v -> v * int 2 <= int 5));
  check "uint64 v - 1 refused" true
    (one uint64be Expr.(fun v -> v - int 1 <= int 5));
  check "uint64 v * 2 refused" true
    (one uint64be Expr.(fun v -> v * int 2 <= int 5));
  check "constant product accepted" false
    (one uint8 Expr.(fun v -> v < int 10 * int 5));
  check "field product in where accepted" false
    (one uint8 Expr.(fun a -> a * int 4 >= int 20));
  check "field subtraction in where refused" true
    (one uint8 Expr.(fun a -> a - int 4 >= int 20))

let suite =
  ( "codec_projection",
    [
      Alcotest.test_case "repeat: byte_array element roundtrip" `Quick
        test_repeat_byte_array_element;
      Alcotest.test_case "repeat: byte_array element projection" `Quick
        test_repeat_byte_array_projection;
      Alcotest.test_case "repeat: rejects unprojectable element" `Quick
        test_repeat_rejects_unprojectable;
      Alcotest.test_case "repeat: rejects zero-width byte span" `Quick
        test_repeat_rejects_zero_width_span;
      Alcotest.test_case "repeat: rejects greedy-tail sub-codec" `Quick
        test_repeat_rejects_greedy_tail_codec;
      Alcotest.test_case "repeat/array reject bitfield element" `Quick
        test_repeat_array_reject_bitfield;
      Alcotest.test_case "array/repeat reject zero-width element" `Quick
        test_reject_zero_width_element;
      Alcotest.test_case "array: rejects zero-width byte span" `Quick
        test_array_rejects_zero_width_span;
      Alcotest.test_case "array: accepts fixed-size byte span" `Quick
        test_array_accepts_fixed_byte_span;
      Alcotest.test_case "array: record element roundtrip" `Quick
        test_array_record_element;
      Alcotest.test_case "array: record element projection" `Quick
        test_array_record_projection;
      Alcotest.test_case "nested reject bitfield element" `Quick
        test_nested_reject_bitfield;
      Alcotest.test_case "nested over array roundtrip" `Quick
        test_nested_over_array;
      Alcotest.test_case "nested_at_most over array roundtrip" `Quick
        test_nested_at_most_over_array;
      Alcotest.test_case "nested exact region" `Quick test_nested_exact_region;
      Alcotest.test_case "casetype nested case body roundtrip" `Quick
        test_casetype_nested_case_body;
      Alcotest.test_case "array rejects non-projectable element" `Quick
        test_array_reject_nonprojectable_element;
      Alcotest.test_case "array/repeat reject byte-span-only sub-codec" `Quick
        test_array_repeat_reject_non_nz_codec;
      Alcotest.test_case "array over scalar element projects" `Quick
        test_array_scalar_element_projects;
      Alcotest.test_case "array over wrapped byte span projects" `Quick
        test_array_wrapped_byte_span_projects;
      Alcotest.test_case "optional rejects unprojectable inner" `Quick
        test_optional_reject_unprojectable;
      Alcotest.test_case "optional rejects bitfield inner" `Quick
        test_optional_reject_bitfield;
      Alcotest.test_case "casetype rejects greedy case body" `Quick
        test_casetype_reject_greedy_case_body;
      Alcotest.test_case "greedy field must be last" `Quick
        test_greedy_not_last_rejected;
      Alcotest.test_case "casetype greedy case body must be last" `Quick
        test_casetype_greedy_case_not_last_rejected;
      Alcotest.test_case "casetype wrapped greedy case body must be last" `Quick
        test_casetype_wrapped_greedy_not_last_rejected;
      Alcotest.test_case "optional greedy body must be last" `Quick
        test_optional_greedy_not_last_rejected;
      Alcotest.test_case "uint rejects out-of-range size" `Quick
        test_uint_size_bounds;
      Alcotest.test_case "bits rejects out-of-range width" `Quick
        test_bits_width_bounds;
      Alcotest.test_case "bits width fits the native int" `Quick
        test_bits_width_platform;
      Alcotest.test_case "casetype case requires ~index" `Quick
        test_casetype_case_requires_index;
      Alcotest.test_case "casetype rejects unprojectable tag" `Quick
        test_casetype_reject_unprojectable_tag;
      Alcotest.test_case "enum: a negative case its base never reads" `Quick
        test_enum_negative_case;
      Alcotest.test_case "constraint: wide arithmetic and signed ordering"
        `Quick test_wide_constraint_rejected;
      Alcotest.test_case "constraint: a signed field read from another" `Quick
        test_signed_cross_constraint;
      Alcotest.test_case "size: a 64-bit field" `Quick test_wide_size_rejected;
      Alcotest.test_case "constraint: field subtraction and multiplication"
        `Quick test_field_sub_mul_rejected;
    ] )
