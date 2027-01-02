(* Tests for codec.ml: variable-size elements and reads past the end. *)

open Wire
open Test_helpers

(* Field.repeat over a zeroterm element: a list of NUL-terminated strings
   within a byte budget, projected through a synthesised element struct. *)
type zt_rep = { zn : UInt16.t; names : string list }

let zt_rep_codec =
  let f_n = Field.make "n" uint16be in
  let f_names = Field.repeat "names" ~size:(Field.ref f_n) zeroterm in
  Codec.make "ZtRep"
    (fun zn names -> { zn; names })
    Codec.[ (f_n $ fun r -> r.zn); (f_names $ fun r -> r.names) ]

let test_repeat_zeroterm_element () =
  let v = { zn = UInt16.of_int 12; names = [ "abc"; "de"; "fghi" ] } in
  let sz = Codec.size zt_rep_codec v in
  Alcotest.(check int) "wire size" 14 sz;
  let buf = Bytes.create sz in
  Codec.encode zt_rep_codec v buf ~off:0;
  match Codec.decode zt_rep_codec buf ~off:0 with
  | Ok d -> Alcotest.(check (list string)) "names" v.names d.names
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

let test_repeat_zeroterm_projection () =
  let out = render_3d zt_rep_codec in
  Alcotest.(check bool)
    "zeroterm element wrapped in a struct" true
    (contains ~sub:"ZtElem names[:byte-size n]" out)

(* A gated [Field.optional] over a variable-size inner. Group A: a byte array
   sized by an earlier field. Absent and present both round-trip. *)
type opt_var = { gate : UInt8.t; len : UInt8.t; body : string option }

let opt_var_codec =
  let f_gate = Field.make "gate" uint8 in
  let f_len = Field.make "len" uint8 in
  let f_body =
    Field.optional "body"
      ~present:Expr.(Field.ref f_gate <> int 0)
      (byte_array ~size:(Field.ref f_len))
  in
  Codec.make "OptVar"
    (fun gate len body -> { gate; len; body })
    Codec.
      [
        (f_gate $ fun r -> r.gate);
        (f_len $ fun r -> r.len);
        (f_body $ fun r -> r.body);
      ]

let roundtrip codec v =
  let n = Codec.size codec v in
  let buf = Bytes.create n in
  Codec.encode codec v buf ~off:0;
  (n, decode_ok (Codec.decode codec buf ~off:0))

let test_optional_var_byte_array () =
  let n, d =
    roundtrip opt_var_codec
      { gate = UInt8.of_int 1; len = UInt8.of_int 3; body = Some "abc" }
  in
  Alcotest.(check int) "present size" 5 n;
  Alcotest.(check (option string)) "present body" (Some "abc") d.body;
  let n, d =
    roundtrip opt_var_codec
      { gate = UInt8.of_int 0; len = UInt8.of_int 0; body = None }
  in
  Alcotest.(check int) "absent size" 2 n;
  Alcotest.(check (option string)) "absent body" None d.body

(* Group B: a self-delimiting sub-codec (its own length prefix) as the optional
   inner. *)
let sub_string_codec =
  let f_slen = Field.make "slen" uint8 in
  Codec.make "OptSub"
    (fun _slen s -> s)
    Codec.
      [
        (f_slen $ fun x -> UInt8.of_int (String.length x));
        Field.make "sdata" (byte_array ~size:(Field.ref f_slen)) $ Fun.id;
      ]

type opt_sub = { g : UInt8.t; desc : string option }

let opt_sub_codec =
  let f_g = Field.make "g" uint8 in
  let f_desc =
    Field.optional "desc"
      ~present:Expr.(Field.ref f_g <> int 0)
      (codec sub_string_codec)
  in
  Codec.make "OptSubRec"
    (fun g desc -> { g; desc })
    Codec.[ (f_g $ fun r -> r.g); (f_desc $ fun r -> r.desc) ]

let test_optional_self_delimiting_codec () =
  let _, d = roundtrip opt_sub_codec { g = UInt8.of_int 1; desc = Some "hi" } in
  Alcotest.(check (option string)) "present desc" (Some "hi") d.desc;
  let n, d = roundtrip opt_sub_codec { g = UInt8.of_int 0; desc = None } in
  Alcotest.(check int) "absent size" 1 n;
  Alcotest.(check (option string)) "absent desc" None d.desc

(* An optional sub-codec carrying its own length prefix and dependent list,
   as an optional secondary header does, with a payload after it in the
   parent codec. *)
type transfer_extensions = { items_len : UInt8.t; items : UInt8.t list }

let transfer_extensions_codec =
  let f_len = Field.make "ext_items_len" uint8 in
  let f_items = Field.repeat "ext_items" ~size:(Field.ref f_len) uint8 in
  Codec.make "TransferExtensions"
    (fun items_len items -> { items_len; items })
    Codec.[ (f_len $ fun r -> r.items_len); (f_items $ fun r -> r.items) ]

type transfer_segment = {
  start : UInt8.t;
  extensions : transfer_extensions option;
  data_len : UInt8.t;
  data : string;
}

let transfer_segment_codec =
  let f_start = Field.make "start" uint8 in
  let f_extensions =
    Field.optional "extensions"
      ~present:Expr.(Field.ref f_start <> int 0)
      (codec transfer_extensions_codec)
  in
  let f_data_len = Field.make "data_len" uint8 in
  let f_data = Field.make "data" (byte_array ~size:(Field.ref f_data_len)) in
  Codec.make "TransferSegment"
    (fun start extensions data_len data ->
      { start; extensions; data_len; data })
    Codec.
      [
        (f_start $ fun r -> r.start);
        (f_extensions $ fun r -> r.extensions);
        (f_data_len $ fun r -> r.data_len);
        (f_data $ fun r -> r.data);
      ]

let test_optional_length_prefixed_group () =
  let present =
    {
      start = UInt8.of_int 1;
      extensions =
        Some
          {
            items_len = UInt8.of_int 2;
            items = [ UInt8.of_int 0xA1; UInt8.of_int 0xB2 ];
          };
      data_len = UInt8.of_int 3;
      data = "xyz";
    }
  in
  let n, decoded = roundtrip transfer_segment_codec present in
  Alcotest.(check int) "present size" 8 n;
  Alcotest.(check (list int))
    "extension items" [ 0xA1; 0xB2 ]
    (List.map UInt8.to_int (Option.get decoded.extensions).items);
  Alcotest.(check string) "following data" "xyz" decoded.data;
  let absent =
    {
      start = UInt8.zero;
      extensions = None;
      data_len = UInt8.of_int 2;
      data = "ok";
    }
  in
  let n, decoded = roundtrip transfer_segment_codec absent in
  Alcotest.(check int) "absent size" 4 n;
  Alcotest.(check bool)
    "extensions absent" true
    (Option.is_none decoded.extensions);
  Alcotest.(check string) "following data" "ok" decoded.data;
  let out = render_3d transfer_segment_codec in
  Alcotest.(check bool)
    "group is its own struct" true
    (contains ~sub:"typedef struct WireTransferExtensions" out);
  Alcotest.(check bool)
    "group-local dependent repeat" true
    (contains ~sub:"UINT8 ext_items[:byte-size ext_items_len]" out);
  Alcotest.(check bool)
    "group is gate-selected" true
    (contains ~sub:"Opt_TransferExtensions(" out);
  Alcotest.(check bool)
    "later fields stay in the parent" true
    (contains ~sub:"UINT8 data[:byte-size data_len]" out)

(* Wire.array over a fixed byte_array element, as an array of IPv4
   addresses: it projects to one [:byte-size] over bare bytes. *)
type arr_chunks = { atag : UInt8.t; addrs : string list }

let arr_chunks_codec =
  let f_tag = Field.make "tag" uint8 in
  let f_addrs =
    Field.make "addrs" (array ~len:(int 3) (byte_array ~size:(int 4)))
  in
  Codec.make "ArrChunks"
    (fun atag addrs -> { atag; addrs })
    Codec.[ (f_tag $ fun r -> r.atag); (f_addrs $ fun r -> r.addrs) ]

let test_array_byte_array_element () =
  let v = { atag = UInt8.of_int 7; addrs = [ "aaaa"; "bbbb"; "cccc" ] } in
  let sz = Codec.size arr_chunks_codec v in
  Alcotest.(check int) "wire size" 13 sz;
  let buf = Bytes.create sz in
  Codec.encode arr_chunks_codec v buf ~off:0;
  match Codec.decode arr_chunks_codec buf ~off:0 with
  | Ok d -> Alcotest.(check (list string)) "addrs" v.addrs d.addrs
  | Error e -> Alcotest.failf "decode: %a" Error.pp e

let test_array_byte_array_projection () =
  let out = render_3d arr_chunks_codec in
  Alcotest.(check bool)
    "single byte-size on the array field" true
    (contains ~sub:"UINT8 addrs[:byte-size (3 * 4)]" out)

(* A [rest_bytes] tail projects to [byte-size (total - sizeof(this))], with
   the guard [total >= sizeof(this)] on the preceding field so that EverParse
   can prove the subtraction does not underflow. *)
let rest_bytes_codec =
  let total = Param.input "msglen" uint16be in
  Codec.make "RestProj"
    (fun h t -> (h, t))
    Codec.
      [
        (Field.make "hdr" uint8 $ fun (h, _) -> h);
        (Field.make "rest" (rest_bytes total) $ fun (_, t) -> t);
      ]

let test_rest_bytes_projection_guard () =
  let out = render_3d rest_bytes_codec in
  Alcotest.(check bool)
    "rest field is sized by the subtraction" true
    (contains ~sub:"rest[:byte-size (msglen - sizeof (this))]" out);
  Alcotest.(check bool)
    "preceding field guards the subtraction" true
    (contains ~sub:"msglen >= sizeof (this)" out)

(* A [Field.repeat] budget longer than the buffer, or pushed past it by an
   earlier variable field, is a decode error and never an exception. *)
let f_rep_len = Field.make "len" uint16be

(* A sub-codec whose length field overruns the buffer puts the trailing
   [all_zeros] at an offset past the end. *)
let rep_subcodec =
  Codec.make "Rep"
    (fun n xs -> (n, xs))
    Codec.
      [
        (f_rep_len $ fun (n, _) -> n);
        ( Field.repeat "items" ~size:(Field.ref f_rep_len)
            (byte_array ~size:(int 3))
        $ fun (_, xs) -> xs );
      ]

let oversized_repeat_codec =
  Codec.make "OverRep"
    (fun r z -> (r, z))
    Codec.
      [
        (Field.make "rep" (codec rep_subcodec) $ fun (r, _) -> r);
        (Field.make "az" all_zeros $ fun (_, z) -> z);
      ]

let test_repeat_oversized_length_rejected () =
  let decodes bs =
    match Codec.decode oversized_repeat_codec (Bytes.of_string bs) ~off:0 with
    | Ok _ | Error _ -> true
    | exception Invalid_argument _ -> false
  in
  Alcotest.(check bool)
    "oversized embedded length fails cleanly, no crash" true
    (decodes "\xff\xff");
  Alcotest.(check bool)
    "length past buffer fails cleanly" true (decodes "\x00\x10abc")

(* [View.check] reaches each field through its populate, at the offset the
   layout computes. An overlong [Field.repeat] budget pushes the following
   fields past the end of the buffer; the trailing [all_zeros] makes the
   record's span the whole buffer, so the field reads have to check their
   bounds. The constrained fields make [View.check] run the populate pass. *)
let validate_overrun_codec =
  let f_a = Field.make "a" uint8 in
  let f_b =
    Field.make "b" uint8 ~where:(fun b ->
        Expr.(Field.ref f_a + Field.ref b < int 10))
  in
  let pair =
    Codec.make "Pair" (fun a b -> (a, b)) Codec.[ f_a $ fst; f_b $ snd ]
  in
  let f_total = Field.make "total" uint16be in
  let rep =
    Codec.make "Rep"
      (fun _ xs -> xs)
      Codec.
        [
          (f_total $ fun _ -> UInt16.zero);
          ( Field.repeat "items" ~size:(Field.ref f_total) (codec pair)
          $ fun xs -> xs );
        ]
  in
  let bounded =
    Codec.make "Bounded"
      (fun v -> v)
      Codec.
        [
          ( Field.make "v" uint8 ~where:(fun r ->
                Expr.(Field.ref r >= int 10 && Field.ref r <= int 100))
          $ fun v -> v );
        ]
  in
  let tail =
    Codec.make "Tail"
      (fun x y z -> (x, y, z))
      Codec.
        [
          (Field.make "bnd" (codec bounded) $ fun (x, _, _) -> x);
          (Field.make "i16" int16be $ fun (_, y, _) -> y);
          (Field.make "az" all_zeros $ fun (_, _, z) -> z);
        ]
  in
  Codec.make "Overrun"
    (fun w x y z -> (w, x, y, z))
    Codec.
      [
        (Field.make "rep" (codec rep) $ fun (w, _, _, _) -> w);
        (Field.make "i8" int8 $ fun (_, x, _, _) -> x);
        (Field.make "uv" (uint ~endian:Wire.Little 3) $ fun (_, _, y, _) -> y);
        (Field.make "tail" (codec tail) $ fun (_, _, _, z) -> z);
      ]

(* A 0xAA0F byte budget on a 64-byte buffer. *)
let validate_overrun_input =
  "\xaa\x0f\x9bFZ\x12\xef\x99\x05\xc5<\xac\xcfx\xd4Q\xfai\xf1RE\xb7S\xe6\xb0\xb8\xdfLjO\xbc\xc9\xfb\xf1\xf1\xc6\xa2\xcaS\xba\x0f\xda\x8e=/\xceC?\x8d\x0cG\x92%\xa1\xbc\xaf\xf6\x18\x9d\x90\x82:\xbd\xac"

let test_validate_overrun_field_offset () =
  let buf = Bytes.of_string validate_overrun_input in
  (match View.check validate_overrun_codec buf ~off:0 with
  | Ok _ ->
      Alcotest.fail "validate accepted a record whose fields run off the end"
  | Error _ -> ()
  | exception Invalid_argument m ->
      Alcotest.failf "validate crashed instead of failing cleanly: %s" m);
  match Codec.decode validate_overrun_codec buf ~off:0 with
  | Ok _ ->
      Alcotest.fail "decode accepted a record whose fields run off the end"
  | Error _ -> ()
  | exception Invalid_argument m ->
      Alcotest.failf "decode crashed instead of failing cleanly: %s" m

(* An end-of-input at the field that overran: its offset, the bytes it needed
   and the bytes the buffer had there. *)
let check_located_eof name ~at ~expected ~got = function
  | Ok () -> Alcotest.failf "%s: accepted a buffer its own decoder rejects" name
  | Error (e : Error.t) -> (
      Alcotest.(check int) (name ^ ": offset of the failing field") at e.at;
      match e.kind with
      | Unexpected_eof { expected = ex; got = g } ->
          Alcotest.(check int) (name ^ ": bytes the field needed") expected ex;
          Alcotest.(check int) (name ^ ": bytes the buffer had there") got g
      | k -> Alcotest.failf "%s: expected an eof, got %a" name Error.pp_kind k)

(* The outcome of a validate-style call for [check_located_eof]; a raised
   [Invalid_argument] fails the test. *)
let validating name f =
  match f () with
  | r -> Result.map ignore r
  | exception Invalid_argument m ->
      Alcotest.failf "%s: crashed instead of failing cleanly: %s" name m

(* A variable-size sub-codec can move the fixed field after it past the end of
   the buffer, while a trailing greedy field makes the record's span the whole
   buffer, so the record's bounds check does not see the overrun. *)
let dynamic_subcodec_before_fixed =
  let f_gate = Field.make "gate" uint8 in
  let inner =
    Codec.make "DynamicInner"
      (fun gate payload -> (gate, payload))
      Codec.
        [
          f_gate $ fst;
          Field.optional "payload"
            ~present:Expr.(Field.ref f_gate <> int 0)
            uint16be
          $ snd;
        ]
  in
  Codec.make "DynamicBeforeFixed"
    (fun inner value tail -> (inner, value, tail))
    Codec.
      [
        (Field.make "inner" (codec inner) $ fun (inner, _, _) -> inner);
        (Field.make "value" int32be $ fun (_, value, _) -> value);
        (Field.make "tail" all_zeros $ fun (_, _, tail) -> tail);
      ]

(* The record holds at least 5 bytes, the gate and the value. A shorter buffer
   fails the frame check at offset 0. A 5-byte one passes it and fails at the
   value, which the payload has moved. *)
let test_decode_dynamic_field_past_end () =
  let decoding buf =
    match Codec.decode dynamic_subcodec_before_fixed buf ~off:0 with
    | Ok _ -> Ok ()
    | Error e -> Error e
    | exception Invalid_argument m ->
        Alcotest.failf "decode crashed instead of failing cleanly: %s" m
  in
  let validate buf =
    validating "validate" (fun () ->
        View.check dynamic_subcodec_before_fixed buf ~off:0)
  in
  let short = Bytes.of_string "\x01\x00\x00\x00" in
  check_located_eof "decode, short" ~at:0 ~expected:5 ~got:4 (decoding short);
  check_located_eof "validate, short" ~at:0 ~expected:5 ~got:4 (validate short);
  let buf = Bytes.of_string "\x01\x00\x00\x00\x00" in
  check_located_eof "decode" ~at:3 ~expected:4 ~got:2 (decoding buf);
  check_located_eof "validate" ~at:3 ~expected:4 ~got:2 (validate buf)

(* [Wire.Private.validate_struct] runs the populate pass of [View.check]. A
   [Len] of 200 in a 5-byte buffer puts [V] at offset 201, and the greedy [Z]
   makes the struct's span the whole buffer. *)
let validate_struct_overrun () =
  let module R = Wire.Private.Everparse.Raw in
  let len = R.field "Len" uint8 in
  R.struct_ "Overrun"
    [
      len;
      R.field "Data" (byte_array ~size:(R.field_ref len));
      R.field "V" uint16be;
      R.field "Z" all_zeros;
    ]

let validate_struct_overrun_input = "\xc8\x00\x00\x00\x00"

let test_validate_struct_field_past_end () =
  let s = validate_struct_overrun () in
  let v = Wire.Private.validator_of_struct s in
  let buf = Bytes.of_string validate_struct_overrun_input in
  (* [Data], 200 bytes at offset 1 with 4 left, is the field that overruns. *)
  check_located_eof "validate_struct" ~at:1 ~expected:200 ~got:4
    (validating "validate_struct" (fun () ->
         Wire.Private.validate_struct v buf 0))

(* [Wire.Private.validate_struct] has no record bounds check before the field
   pass, so a field at a constant offset can run off the end: [B] sits at
   offset 1 in a 1-byte buffer. The constraint makes the validator populate
   [B]. *)
let validate_struct_short () =
  let module R = Wire.Private.Everparse.Raw in
  let b = Wire.Private.(of_expr (Types.ref "B")) in
  R.struct_ "Short"
    [ R.field "A" uint8; R.field "B" uint16be ~constraint_:Expr.(b < int 1000) ]

let test_validate_struct_fixed_field_past_end () =
  let v = Wire.Private.validator_of_struct (validate_struct_short ()) in
  (* [B] wants 2 bytes at 1; the 1-byte buffer has none of them. *)
  check_located_eof "validate_struct" ~at:1 ~expected:2 ~got:0
    (validating "validate_struct" (fun () ->
         Wire.Private.validate_struct v (Bytes.of_string "\x01") 0))

(* A present optional gated at run time occupies its inner's width, and its
   read is bounds-checked like any field's. A [len] of 200 in a 5-byte buffer
   puts [opt] at offset 202, [flag = 1] makes it present, and the greedy [z]
   makes the record's span the whole buffer. *)
let validate_optional_codec =
  let f_flag = Field.make "flag" uint8 in
  let f_len = Field.make "len" uint8 in
  Codec.make "OptOverrun"
    (fun flag len data opt z -> (flag, len, data, opt, z))
    Codec.
      [
        (f_flag $ fun (flag, _, _, _, _) -> flag);
        (f_len $ fun (_, len, _, _, _) -> len);
        ( Field.make "data" (byte_array ~size:(Field.ref f_len))
        $ fun (_, _, data, _, _) -> data );
        ( Field.optional "opt" ~present:Expr.(Field.ref f_flag = int 1) uint16be
        $ fun (_, _, _, opt, _) -> opt );
        (Field.make "z" all_zeros $ fun (_, _, _, _, z) -> z);
      ]

let test_validate_present_optional_past_end () =
  let buf = Bytes.of_string "\x01\xc8\x00\x00\x00" in
  (* The span before [opt], 200 bytes at offset 2 with 3 left, is the field
     that overruns. *)
  check_located_eof "validate" ~at:2 ~expected:200 ~got:3
    (validating "validate" (fun () ->
         View.check validate_optional_codec buf ~off:0))

(* The same shape and bytes as [validate_optional_codec], for
   [optional_or]. *)
let validate_optional_or_codec =
  let f_flag = Field.make "flag" uint8 in
  let f_len = Field.make "len" uint8 in
  Codec.make "OptOrOverrun"
    (fun flag len data opt z -> (flag, len, data, opt, z))
    Codec.
      [
        (f_flag $ fun (flag, _, _, _, _) -> flag);
        (f_len $ fun (_, len, _, _, _) -> len);
        ( Field.make "data" (byte_array ~size:(Field.ref f_len))
        $ fun (_, _, data, _, _) -> data );
        ( Field.optional_or "opt"
            ~present:Expr.(Field.ref f_flag = int 1)
            ~default:UInt16.zero uint16be
        $ fun (_, _, _, opt, _) -> opt );
        (Field.make "z" all_zeros $ fun (_, _, _, _, z) -> z);
      ]

let test_validate_present_optional_or_past_end () =
  let buf = Bytes.of_string "\x01\xc8\x00\x00\x00" in
  check_located_eof "validate" ~at:2 ~expected:200 ~got:3
    (validating "validate" (fun () ->
         View.check validate_optional_or_codec buf ~off:0))

(* A [uint_var] of run-time width reads its bytes without the span reader,
   so it checks its span itself. [len] is 7, so [v] claims bytes 1..8 of a
   3-byte buffer. *)
let validate_uint_var_codec =
  let f_len = Field.make "len" uint8 in
  Codec.make "UintOverrun"
    (fun len v z -> (len, v, z))
    Codec.
      [
        (f_len $ fun (len, _, _) -> len);
        (Field.make "v" (uint_var (Field.ref f_len)) $ fun (_, v, _) -> v);
        (Field.make "z" all_zeros $ fun (_, _, z) -> z);
      ]

let test_validate_uint_var_past_end () =
  let buf = Bytes.of_string "\x07\x00\x00" in
  (* The 7 bytes the field asked for against the 2 left at offset 1. *)
  check_located_eof "validate" ~at:1 ~expected:7 ~got:2
    (validating "validate" (fun () ->
         View.check validate_uint_var_codec buf ~off:0))

(* A [Field.repeat] consumes its byte budget exactly, so an 11-byte budget
   over a 2-byte element is refused however long the buffer is, as EverParse
   refuses it ("list size not multiple"). *)
let repeat_odd_budget =
  "\x00\x0b\x1a\x15\x11\x9d\x47\x90\x0d\xcf\xbd\xa9\x80\xf5\x21\x27\x44\xad\x4d\xa6\xc1\xde\xd7\xf6\x1a\x42\x1a\x51\x9d\x9d\x57\x5c\x2c\x8c\x75\xa1\xba\xfb\xaf\xe3\xd7\xaa\x2b\x1d\x90\xfb\xce\x47\xf9\xa4\x4e\x46\xbe\x2a\xa1\xbb\x18\xfc\x72\xe2\x8e\x47\xf9\x41"

let repeat_budget_codec =
  let f_total = Field.make "total" uint16be in
  Codec.make "RepBudget"
    (fun _ xs -> xs)
    Codec.
      [
        (f_total $ fun xs -> UInt16.of_int (2 * List.length xs));
        (Field.repeat "items" ~size:(Field.ref f_total) uint16be $ fun xs -> xs);
      ]

(* [repeat_seq] builds the same [Repeat] node with another sequence builder,
   and checks its budget the same way. *)
let repeat_seq_budget_codec =
  let f_total = Field.make "total" uint16be in
  Codec.make "RepSeqBudget"
    (fun _ xs -> xs)
    Codec.
      [
        (f_total $ fun xs -> UInt16.of_int (2 * List.length xs));
        ( Field.repeat_seq "items" ~seq:Wire.Private.Types.seq_list
            ~size:(Field.ref f_total) uint16be
        $ fun xs -> xs );
      ]

let test_validate_repeat_partial_element () =
  let buf = Bytes.of_string repeat_odd_budget in
  let rejects name codec =
    (* The budget runs from offset 2 to 13 and leaves one byte at 12, where a
       2-byte element needs two. *)
    check_located_eof (name ^ " validate") ~at:12 ~expected:2 ~got:1
      (validating (name ^ " validate") (fun () -> View.check codec buf ~off:0));
    check_located_eof (name ^ " decode") ~at:12 ~expected:2 ~got:1
      (validating (name ^ " decode") (fun () -> Codec.decode codec buf ~off:0))
  in
  rejects "repeat" repeat_budget_codec;
  rejects "repeat_seq" repeat_seq_budget_codec;
  (* A budget that splits into whole elements is accepted. *)
  let whole =
    Bytes.of_string ("\x00\x0a" ^ String.sub repeat_odd_budget 2 10)
  in
  let accepts name codec =
    (match View.check codec whole ~off:0 with
    | Ok _ -> ()
    | Error e ->
        Alcotest.failf "%s: validate rejected a whole budget: %a" name
          Wire.Error.pp e);
    match Codec.decode codec whole ~off:0 with
    | Ok xs ->
        Alcotest.(check int) (name ^ ": elements decoded") 5 (List.length xs)
    | Error e ->
        Alcotest.failf "%s: decode rejected a whole budget: %a" name
          Wire.Error.pp e
  in
  accepts "repeat" repeat_budget_codec;
  accepts "repeat_seq" repeat_seq_budget_codec

(* The same truncation at a nonzero base: [expected] and [got] are byte
   counts, the same wherever the frame sits, and only [at] moves. *)
let test_eof_counts_are_base_invariant () =
  let pad = 8 in
  let buf = Bytes.of_string (String.make pad '\xee' ^ "\x07\x00\x00") in
  check_located_eof "validate at base 8" ~at:(pad + 1) ~expected:7 ~got:2
    (validating "validate at base 8" (fun () ->
         View.check validate_uint_var_codec buf ~off:pad))

(* A byte_slice whose size, a [Sub] on a length field, comes out negative is a
   decode error. A large variable field ahead of it gets the record past its
   bounds check, so the negative size reaches the slice read. *)
let test_byte_slice_negative_size () =
  let f_l = Field.make "l" uint8 in
  let f_n = Field.make "n" uint8 in
  let c =
    Codec.make "SliceNeg"
      (fun l pre n sl -> (l, pre, n, sl))
      Codec.
        [
          (f_l $ fun (l, _, _, _) -> l);
          ( Field.make "pre" (byte_array ~size:(Field.ref f_l))
          $ fun (_, p, _, _) -> p );
          (f_n $ fun (_, _, n, _) -> n);
          ( Field.make "sl" (byte_slice ~size:Expr.(Field.ref f_n - int 100))
          $ fun (_, _, _, s) -> s );
        ]
  in
  let buf = Bytes.make 202 '\000' in
  Bytes.set_uint8 buf 0 200;
  Bytes.set_uint8 buf 201 1;
  match Codec.decode c buf ~off:0 with
  | Error _ -> ()
  | Ok _ ->
      Alcotest.fail "expected a parse error for a negative byte_slice size"
  | exception Invalid_argument _ ->
      Alcotest.fail
        "negative byte_slice size crashed instead of failing cleanly"

type deep = { inner : deep option; big : Bytesrw.Bytes.Slice.t }

(* [depth + 1] variable-size codecs nested in each other, each ending with a
   slice of [big] bytes. *)
let rec deep_level big k : deep Codec.t =
  let slice = Field.make "big" (byte_slice ~size:(int big)) in
  if k = 0 then
    let len = Field.make "len" uint8 in
    let data = Field.make "data" (byte_slice ~size:(Field.ref len)) in
    Codec.make "L0"
      (fun _ _ big -> { inner = None; big })
      Codec.
        [
          (len $ fun _ -> UInt8.zero);
          (data $ fun r -> r.big);
          (slice $ fun r -> r.big);
        ]
  else
    let inner = Field.make "inner" (codec (deep_level big (k - 1))) in
    Codec.make (Fmt.str "L%d" k)
      (fun inner big -> { inner = Some inner; big })
      Codec.[ (inner $ fun r -> Option.get r.inner); (slice $ fun r -> r.big) ]

let deep_top big depth =
  let body = Field.make "body" (codec (deep_level big depth)) in
  let tail = Field.make "tail" uint8 in
  Codec.make "Top"
    (fun body tail -> (body, tail))
    Codec.[ (body $ fun (b, _) -> b); (tail $ fun (_, t) -> t) ]

(* A codec that no buffer can hold is refused when it is built: past the
   largest buffer or, for a size of 2^32 bytes or more, because 3D has no type
   for it. *)
let test_nested_codecs_past_largest_buffer () =
  List.iter
    (fun depth ->
      match deep_top (Sys.max_string_length - 1) depth with
      | _ -> Alcotest.failf "%d levels: built a codec no buffer can hold" depth
      | exception Invalid_argument msg ->
          let said s = Re.execp (Re.compile (Re.str s)) msg in
          if not (said "past the largest buffer" || said "UINT64") then
            Alcotest.failf "%d levels: refused for another reason: %s" depth msg)
    [ 1; 32 ]

let sub_min_inner =
  let len = Field.make "len" uint8 in
  Codec.make "SubMinInner"
    (fun l d t -> (l, d, t))
    Codec.
      [
        (len $ fun (l, _, _) -> l);
        ( Field.make "data" (byte_slice ~size:(Field.ref len)) $ fun (_, d, _) ->
          d );
        (Field.make "tag" uint16be $ fun (_, _, t) -> t);
      ]

let sub_min_outer =
  Codec.make "SubMinOuter"
    (fun i x -> (i, x))
    Codec.
      [
        (Field.make "inner" (codec sub_min_inner) $ fun (i, _) -> i);
        (Field.make "x" uint8 $ fun (_, x) -> x);
      ]

(* A sub-codec's [min_size] counts in its parent's: the inner record holds at
   least 3 bytes, so the outer one holds at least 4. *)
let test_sub_codec_min_size () =
  Alcotest.(check int) "min_wire_size" 4 (Codec.min_size sub_min_outer);
  let buf = Bytes.of_string "\000\001" in
  check_located_eof "decode" ~at:0 ~expected:4 ~got:2
    (Result.map ignore (Codec.decode sub_min_outer buf ~off:0));
  check_located_eof "validate" ~at:0 ~expected:4 ~got:2
    (Result.map ignore (View.check sub_min_outer buf ~off:0))

(* A span sized by a field times 2^31 needs a 64-bit size, which 3D does not
   have, so the sizes of a codec's spans cannot sum past [max_int]: such a
   codec is refused when it is built. *)
let test_spans_past_max_int () =
  let x = Field.make "x" uint32be in
  match
    Codec.make "Spans"
      (fun _ a -> a)
      Codec.
        [
          (x $ fun _ -> UInt32.zero);
          Field.make "a"
            (byte_slice ~size:Expr.(Field.ref x * (int 0x4000 * int 0x2_0000)))
          $ Fun.id;
        ]
  with
  | _ -> Alcotest.fail "a span of a field times 2^31 was accepted"
  | exception Invalid_argument _ -> ()

(* A record with two faults reports the first in check order, the same from
   the walk [decode] runs and from the general path: its fields in order, each
   against its own bounds and constraint, as 3D checks it. *)
let test_error_order () =
  let len =
    Field.make "len" uint8 ~where:(fun l -> Expr.(Field.ref l <> int 3))
  in
  let c =
    Codec.make "TwoFaults"
      (fun l d -> (l, d))
      Codec.
        [
          len $ fst; Field.make "data" (byte_array ~size:(Field.ref len)) $ snd;
        ]
  in
  let answer f =
    match f () with
    | () -> "ok"
    | exception exn when Wire.Private.Types.is_parse_error exn ->
        let e = Wire.Private.Types.parse_error_of exn in
        Fmt.str "%a" Error.pp e
  in
  let answers c buf =
    [
      answer (fun () -> ignore (ok (Codec.decode c buf ~off:0)));
      answer (fun () -> ok (Result.map ignore (View.check c buf ~off:0)));
    ]
  in
  let check name buf want =
    Alcotest.(check (list string)) name [ want; want ] (answers c buf);
    Alcotest.(check (list string))
      (name ^ ", general") [ want; want ]
      (answers (Private.Testing.general c) buf)
  in
  check "span past the end, where fails" (Bytes.of_string "\003a")
    "len@0: field constraint violated (value 3)";
  check "span past the end" (Bytes.of_string "\002a")
    "@1: unexpected EOF: expected 2 bytes, got 1";
  check "where fails"
    (Bytes.of_string "\003abc")
    "len@0: field constraint violated (value 3)";
  (* A scalar in a region too short for it is measured before it is read: its
     read has no bounds check of its own. *)
  let len = Field.make "len" uint8 in
  let c =
    Codec.make "ShortScalarRegion"
      (fun l v -> (l, v))
      Codec.
        [
          len $ fst;
          Field.make "v" (nested_at_most ~size:(Field.ref len) uint16be) $ snd;
        ]
  in
  Alcotest.(check (list string))
    "scalar past its region"
    [
      "@2: unexpected EOF: expected 1 bytes, got 2";
      "@2: unexpected EOF: expected 1 bytes, got 2";
    ]
    (answers c (Bytes.of_string "\001\255"))

let refusal what f =
  match f () with
  | _ -> Alcotest.failf "%s accepted the record" what
  | exception Invalid_argument msg -> msg

(* [Codec.size] holds a repeat to the byte budget its length field declares,
   as [Codec.encode] does. *)
let budget_repeat_codec =
  let f_len = Field.make "len" uint8 in
  let f_items = Field.repeat "items" ~size:(Field.ref f_len) uint8 in
  Codec.make "BudgetRepeat"
    (fun len items -> (len, items))
    Codec.[ f_len $ fst; f_items $ snd ]

let test_size_holds_repeat_budget () =
  let items = [ UInt8.of_int 1; UInt8.of_int 2; UInt8.of_int 3 ] in
  let v = (UInt8.of_int 1, items) in
  let encoded =
    refusal "encode" (fun () ->
        Codec.encode budget_repeat_codec v (Bytes.create 64) ~off:0)
  in
  let sized = refusal "size" (fun () -> Codec.size budget_repeat_codec v) in
  Alcotest.(check string) "size refuses as encode does" encoded sized;
  Alcotest.(check int)
    "a record within its budget" 4
    (Codec.size budget_repeat_codec (UInt8.of_int 3, items))

(* A field after [s] starts where [s] ends, so it shows the size [s] took. *)
let sized_by_a_field name typ =
  let f_n = Field.make "n" uint8 in
  let s = Codec.(Field.make "s" (typ (Field.ref f_n)) $ fun (_, s, _) -> s) in
  let t = Codec.(Field.make "t" uint8 $ fun (_, _, t) -> t) in
  let c =
    Codec.make name
      (fun n s t -> (n, s, t))
      Codec.[ (f_n $ fun (n, _, _) -> n); s; t ]
  in
  (c, s, t)

let decoded c wire =
  match Codec.decode c (Bytes.of_string wire) ~off:0 with
  | Ok v -> v
  | Error e -> Alcotest.failf "decode %S: %a" wire Error.pp e

let view_of c wire =
  match View.check c (Bytes.of_string wire) ~off:0 with
  | Ok v -> v
  | Error e -> Alcotest.failf "check %S: %a" wire Error.pp e

let undecoded what c wire =
  match Codec.decode c (Bytes.of_string wire) ~off:0 with
  | Ok _ -> Alcotest.failf "%s: %S decodes" what wire
  | Error _ -> ()

(* A nested element whose size reads a field of the record takes it from the
   record, as the size of the region does: 3D sizes both in the record's
   declaration. *)
let test_nested_element_sized_by_a_field () =
  let c, _, _ =
    sized_by_a_field "NestedBytes" (fun n ->
        nested ~size:n (byte_array ~size:n))
  in
  let v = (UInt8.of_int 2, "ab", UInt8.of_int 9) in
  Alcotest.(check string)
    "byte_array: encodes" "\x02ab\x09" (Codec.to_string c v);
  let _, s, t = decoded c "\x02ab\x09" in
  Alcotest.(check string) "byte_array: the element" "ab" s;
  Alcotest.(check int) "byte_array: the field after" 9 (UInt8.to_int t);
  undecoded "byte_array" c "\x03ab\x09";
  let c, _, _ =
    sized_by_a_field "NestedZt" (fun n ->
        nested ~size:n (zeroterm_at_most ~size:n))
  in
  let _, s, t = decoded c "\x03a\x00\x00\x09" in
  Alcotest.(check string) "zeroterm_at_most: the element" "a" s;
  Alcotest.(check int) "zeroterm_at_most: the field after" 9 (UInt8.to_int t);
  Alcotest.(check string)
    "zeroterm_at_most: encodes" "\x03a\x00\x00\x09"
    (Codec.to_string c (UInt8.of_int 3, "a", UInt8.of_int 9));
  let c, _, _ =
    sized_by_a_field "NestedVar" (fun n ->
        nested_at_most ~size:(int 4) (uint_var n))
  in
  let _, s, t = decoded c "\x02\x01\x02\x00\x00\x09" in
  Alcotest.(check int) "uint_var: the element" 0x0102 (UInt63.to_int s);
  Alcotest.(check int) "uint_var: the field after" 9 (UInt8.to_int t);
  Alcotest.(check string)
    "uint_var: encodes" "\x02\x01\x02\x00\x00\x09"
    (Codec.to_string c (UInt8.of_int 2, s, UInt8.of_int 9));
  let c, _, _ =
    sized_by_a_field "NestedVarWhole" (fun n ->
        nested ~size:(int 4) (uint_var n))
  in
  undecoded "uint_var: a region the element does not fill" c
    "\x02\x01\x02\x00\x00\x09"

(* An array counted by a field holds that many elements: 3D reads the
   [n * 2] bytes its projection gives it. *)
let test_array_counted_by_a_field () =
  let c, f_xs, f_t =
    sized_by_a_field "Counted" (fun n -> array ~len:n uint16be)
  in
  let v =
    (UInt8.of_int 2, [ UInt16.of_int 1; UInt16.of_int 2 ], UInt8.of_int 9)
  in
  Alcotest.(check string)
    "encodes" "\x02\x00\x01\x00\x02\x09" (Codec.to_string c v);
  Alcotest.(check int) "measures" 6 (Codec.size c v);
  let _, xs, t = decoded c "\x02\x00\x01\x00\x02\x09" in
  Alcotest.(check (list int))
    "the elements" [ 1; 2 ]
    (List.map UInt16.to_int xs);
  Alcotest.(check int) "the field after" 9 (UInt8.to_int t);
  let _, xs, _ = decoded c "\x00\x09" in
  Alcotest.(check int) "no element" 0 (List.length xs);
  undecoded "one element short" c "\x03\x00\x01\x00\x02\x09";
  ignore
    (refusal "a count the list does not have" (fun () ->
         Codec.to_string c (UInt8.of_int 3, [ UInt16.of_int 1 ], UInt8.of_int 9)));
  let v = view_of c "\x02\x00\x01\x00\x02\x09" in
  Alcotest.(check (list int))
    "View.get: the elements" [ 1; 2 ]
    (List.map UInt16.to_int (View.get v f_xs));
  Alcotest.(check int)
    "View.get: the field after" 9
    (UInt8.to_int (View.get v f_t))

let suite =
  ( "codec_variable",
    [
      Alcotest.test_case "repeat: zeroterm element roundtrip" `Quick
        test_repeat_zeroterm_element;
      Alcotest.test_case "repeat: zeroterm element projection" `Quick
        test_repeat_zeroterm_projection;
      Alcotest.test_case "optional: variable byte_array inner roundtrip" `Quick
        test_optional_var_byte_array;
      Alcotest.test_case "optional: self-delimiting codec inner roundtrip"
        `Quick test_optional_self_delimiting_codec;
      Alcotest.test_case "optional: length-prefixed group roundtrip" `Quick
        test_optional_length_prefixed_group;
      Alcotest.test_case "array: byte_array element roundtrip" `Quick
        test_array_byte_array_element;
      Alcotest.test_case "array: byte_array element projection" `Quick
        test_array_byte_array_projection;
      Alcotest.test_case "rest_bytes projection guard" `Quick
        test_rest_bytes_projection_guard;
      Alcotest.test_case "repeat oversized length rejected" `Quick
        test_repeat_oversized_length_rejected;
      Alcotest.test_case "byte_slice negative size fails cleanly" `Quick
        test_byte_slice_negative_size;
      Alcotest.test_case "validate: field past end fails cleanly" `Quick
        test_validate_overrun_field_offset;
      Alcotest.test_case "decode: dynamic field past end fails cleanly" `Quick
        test_decode_dynamic_field_past_end;
      Alcotest.test_case "validate_struct: field past end fails cleanly" `Quick
        test_validate_struct_field_past_end;
      Alcotest.test_case "validate_struct: fixed field past a short buffer"
        `Quick test_validate_struct_fixed_field_past_end;
      Alcotest.test_case "validate: present optional past end fails cleanly"
        `Quick test_validate_present_optional_past_end;
      Alcotest.test_case "validate: present optional_or past end fails cleanly"
        `Quick test_validate_present_optional_or_past_end;
      Alcotest.test_case
        "validate: runtime-width uint_var past end fails cleanly" `Quick
        test_validate_uint_var_past_end;
      Alcotest.test_case "validate: repeat budget with a partial element" `Quick
        test_validate_repeat_partial_element;
      Alcotest.test_case "diag: eof counts do not move with the base" `Quick
        test_eof_counts_are_base_invariant;
      Alcotest.test_case "nested codecs past the largest buffer" `Quick
        test_nested_codecs_past_largest_buffer;
      Alcotest.test_case "a sub-codec's fixed bytes count in min_size" `Quick
        test_sub_codec_min_size;
      Alcotest.test_case "spans past max_int refused" `Quick
        test_spans_past_max_int;
      Alcotest.test_case "errors: fields in order, then where" `Quick
        test_error_order;
      Alcotest.test_case "size: a repeat held to its length field" `Quick
        test_size_holds_repeat_budget;
      Alcotest.test_case "nested: an element sized by a field" `Quick
        test_nested_element_sized_by_a_field;
      Alcotest.test_case "array: a count from a field" `Quick
        test_array_counted_by_a_field;
    ] )
