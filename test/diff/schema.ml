open Wire
open Wire.Private.Everparse.Raw

type simple_header = { version : UInt8.t; length : UInt16.t; flags : UInt8.t }

let simple_header_codec =
  Codec.v "SimpleHeader"
    (fun version length flags -> ({ version; length; flags } : simple_header))
    Codec.
      [
        (Field.v "version" uint8 $ fun (h : simple_header) -> h.version);
        (Field.v "length" uint16 $ fun (h : simple_header) -> h.length);
        (Field.v "flags" uint8 $ fun (h : simple_header) -> h.flags);
      ]

let simple_header_struct =
  Private.Everparse.Raw.struct_of_codec simple_header_codec

let simple_header_module =
  module_ ~doc:"Simple header for differential testing"
    [ typedef ~entrypoint:true simple_header_struct ]

type constrained_packet = { type_ : UInt8.t; length : UInt16.t }

let constrained_packet_codec =
  Codec.v "ConstrainedPacket"
    (fun type_ length -> ({ type_; length } : constrained_packet))
    Codec.
      [
        ( Field.v "pkt_type" ~where:(fun f -> Expr.(Field.ref f <= int 3)) uint8
        $ fun (p : constrained_packet) -> p.type_ );
        ( Field.v "pkt_length"
            ~where:(fun f -> Expr.(Field.ref f <= int 1024))
            uint16
        $ fun (p : constrained_packet) -> p.length );
      ]

let constrained_packet_module =
  module_ ~doc:"Constrained packet for differential testing"
    [
      typedef ~entrypoint:true
        (Private.Everparse.Raw.struct_of_codec constrained_packet_codec);
    ]
