(* Fuzz tests of the schemas: an encode then a decode gives the value back,
   and a decode of any input returns without raising. *)

open Wire

let truncate buf =
  let max_len = 256 in
  if String.length buf > max_len then String.sub buf 0 max_len else buf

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

let test_simple_header_roundtrip version length flags =
  let version = Wire.UInt8.of_int (abs version mod 256) in
  let length = Wire.UInt16.of_int (abs length mod 65536) in
  let flags = Wire.UInt8.of_int (abs flags mod 256) in
  let original = Schema.{ version; length; flags } in
  match encode_record Schema.simple_header_codec original with
  | Error _ -> Alcobar.fail "encode failed"
  | Ok encoded -> (
      match decode_record Schema.simple_header_codec encoded with
      | Ok decoded ->
          if not (Wire.UInt8.equal original.version decoded.version) then
            Alcobar.fail "version mismatch";
          if not (Wire.UInt16.equal original.length decoded.length) then
            Alcobar.fail "length mismatch";
          if not (Wire.UInt8.equal original.flags decoded.flags) then
            Alcobar.fail "flags mismatch"
      | Error _ -> Alcobar.fail "decode failed")

let test_simple_header_crash buf =
  let buf = truncate buf in
  match decode_record Schema.simple_header_codec buf with Ok _ | Error _ -> ()

let test_constrained_packet_roundtrip pkt_type pkt_length =
  let type_ = Wire.UInt8.of_int (abs pkt_type mod 4) in
  let length = Wire.UInt16.of_int (abs pkt_length mod 1025) in
  let original = Schema.{ type_; length } in
  match encode_record Schema.constrained_packet_codec original with
  | Error _ -> Alcobar.fail "encode failed"
  | Ok encoded -> (
      match decode_record Schema.constrained_packet_codec encoded with
      | Ok decoded ->
          if not (Wire.UInt8.equal original.type_ decoded.type_) then
            Alcobar.fail "pkt_type mismatch";
          if not (Wire.UInt16.equal original.length decoded.length) then
            Alcobar.fail "pkt_length mismatch"
      | Error _ -> Alcobar.fail "decode failed")

(* A packet type past 3 or a length past 1024 breaks the constraint of its
   field, which decode reports. *)
let test_constrained_packet_refused pkt_type pkt_length =
  let type_ = 4 + (abs pkt_type mod 252) in
  let length = 1025 + (abs pkt_length mod (65536 - 1025)) in
  let packet t l =
    let b = Bytes.create 3 in
    Bytes.set_uint8 b 0 t;
    Bytes.set_uint16_le b 1 l;
    Bytes.to_string b
  in
  List.iter
    (fun (what, s) ->
      match decode_record Schema.constrained_packet_codec s with
      | Ok _ -> Alcobar.failf "%s past its bound decoded" what
      | Error _ -> ())
    [ ("pkt_type", packet type_ 0); ("pkt_length", packet 0 length) ]

let test_constrained_packet_crash buf =
  let buf = truncate buf in
  match decode_record Schema.constrained_packet_codec buf with
  | Ok _ | Error _ -> ()

let () =
  Alcobar.run "schema"
    [
      ( "schema",
        [
          Alcobar.test_case "simple_header roundtrip"
            [ Alcobar.int; Alcobar.int; Alcobar.int ]
            test_simple_header_roundtrip;
          Alcobar.test_case "simple_header crash" [ Alcobar.bytes ]
            test_simple_header_crash;
          Alcobar.test_case "constrained_packet roundtrip"
            [ Alcobar.int; Alcobar.int ]
            test_constrained_packet_roundtrip;
          Alcobar.test_case "constrained_packet refused"
            [ Alcobar.int; Alcobar.int ]
            test_constrained_packet_refused;
          Alcobar.test_case "constrained_packet crash" [ Alcobar.bytes ]
            test_constrained_packet_crash;
        ] );
    ]
