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
  let version = Wire.UInt8.v (abs version mod 256) in
  let length = Wire.UInt16.v (abs length mod 65536) in
  let flags = Wire.UInt8.v (abs flags mod 256) in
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
  let type_ = Wire.UInt8.v (abs pkt_type mod 4) in
  let length = Wire.UInt16.v (abs pkt_length mod 1025) in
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
          Alcobar.test_case "constrained_packet crash" [ Alcobar.bytes ]
            test_constrained_packet_crash;
        ] );
    ]
