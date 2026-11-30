# ocaml-wire

One description of a binary format for [OCaml](https://ocaml.org),
[OxCaml](https://oxcaml.org), [Rust](https://www.rust-lang.org) and verified C
from [EverParse](https://project-everest.github.io/everparse/).

`wire` describes a binary format once, as an OCaml value called a codec. A
codec decodes and encodes records, and its views check a record once and then
read and write single fields in place. For C, the codec projects to a 3D
schema, from which EverParse writes a validator and proves it in F\*; for the
other languages, it generates a standalone module. `wire` is for code that
parses packets and frames from untrusted input, where the code in each
language must agree on every byte.

A codec is a value built with functions, so no preprocessor runs and a codec
can be built at run time. One codec serves both directions, and its encoder
refuses a record its decoder would refuse. No input makes a decoder or a
check raise. Bad bytes are an `Error.t` or a refused check, and
`Invalid_argument` means a misuse by the caller, such as a negative offset. A
layout that 3D cannot express is refused when the codec is built.

- [Install](#install)
- [Quick start](#quick-start)
- [Generated code](#generated-code)
- [Verified C with EverParse](#verified-c-with-everparse)
- [Features](#features)
- [ASN.1 DER and CBOR (experimental)](#asn1-der-and-cbor-experimental)
- [Documentation](#documentation)

## Install

```
opam install wire
```

`wire` needs OCaml 5.3 or later. The package holds several libraries:

- `wire`: codecs, values, views, folds and the projection to 3D
- `wire.ocaml` and `wire.rust`: the generators of OCaml, OxCaml and Rust
  modules
- `wire.runtime`: what a generated OCaml module links
- `wire.3d` and `wire.stubs`: run EverParse on a codec, and bind its C to
  OCaml

The package builds without EverParse. `wire.3d` looks for `everparse-3d.exe`
when it runs, in the `PATH` and then in `~/.local/everparse/bin`.

## Quick start

The running example is the CCSDS space packet primary header, six bytes that
a ground station routes by its `apid`.

```ocaml
open Wire

type packet = {
  version : int;
  type_ : int;
  sec_hdr : int;
  apid : int;
  seq_flags : int;
  seq_count : int;
  data_len : UInt16.t;
}

let apid = Codec.(Field.v "APID" (bits ~width:11 U16be) $ fun p -> p.apid)

let packet =
  Codec.v "SpacePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len ->
      { version; type_; sec_hdr; apid; seq_flags; seq_count; data_len })
    Codec.
      [
        (Field.v "Version" (bits ~width:3 U16be) $ fun p -> p.version);
        (Field.v "Type" (bits ~width:1 U16be) $ fun p -> p.type_);
        (Field.v "SecHdrFlag" (bits ~width:1 U16be) $ fun p -> p.sec_hdr);
        apid;
        (Field.v "SeqFlags" (bits ~width:2 U16be) $ fun p -> p.seq_flags);
        (Field.v "SeqCount" (bits ~width:14 U16be) $ fun p -> p.seq_count);
        (Field.v "DataLength" uint16be $ fun p -> p.data_len);
      ]
```

A field states its width on the wire (`uint16be` is two bytes,
`bits ~width:11 U16be` eleven bits of a big-endian 16-bit word) and
`Codec.( $ )` binds it to the record. `apid` has a name of its own because
the view below reads it. `Ascii.of_codec` draws the layout the codec
describes:

```ocaml
# print_string (Ascii.of_codec packet);;
  0               1               2               3
  0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
 |Versi|T|S|        APID         |Seq|         SeqCount          |
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
 |          DataLength           |
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
- : unit = ()
```

`Codec.to_bytes` encodes a record into fresh bytes (`Codec.encode` into a
buffer you own) and `Codec.decode` reads one back. Both copy the whole record:

```ocaml
# let buf =
    Codec.to_bytes packet
      { version = 0; type_ = 0; sec_hdr = 1; apid = 0x123;
        seq_flags = 3; seq_count = 42; data_len = UInt16.v 5 };;
val buf : bytes = Bytes.of_string "\t#\192*\000\005"
# Codec.decode packet buf ~off:0 |> Result.map (fun p -> p.apid);;
- : (int, Error.t) result = Ok 291
# Codec.decode packet (Bytes.sub buf 0 4) ~off:0
  |> Result.map_error (Fmt.str "%a" Error.pp);;
- : (packet, string) result =
Error "@0: unexpected EOF: expected 6 bytes, got 4"
```

A router that reads one field per packet should not copy the other six.
`View.check` checks the whole record once, against every bound and constraint
of the codec, and never raises. Once a record has passed, `View.read` and
`View.set` access its fields directly in the buffer, without checking them
again. `View.set` does not check the value it writes against the codec's
constraints either, only that the field can hold it (an `apid` wider than 11
bits raises `Invalid_argument`), so check the record again after a batch of
writes. For a codec of constant size, the check result and the view are
immediate integers, and neither allocates.

```ocaml
module View = Codec.View

let apid_f = View.field packet apid

let reroute buf ~off ~from ~to_ =
  let (Buf.Any b) = Buf.v buf in
  let c = View.check packet b ~off in
  if View.is_ok c then begin
    let v = View.get c in
    if View.read b v apid_f = from then View.set b v apid_f to_
  end
```

`View.field` resolves where a field lies in the codec: make it once per
field, not once per record. `Buf.v` gives the buffer a type that the check
and the view carry, so a view reads and writes only the buffer it was checked
in. `Codec.validate` answers the `Error.t` of a record that `View.check`
refused.

A fold checks each record of a buffer and hands the fields it names to a
function. Records lie back to back by default; `~stride` places them in fixed
slots and `~offs ~lens` takes an index of frames.

```ocaml
# reroute buf ~off:0 ~from:0x123 ~to_:0x42;;
- : unit = ()
# View.fold packet Codec.[ apid ] (Bytes.cat buf buf) ~init:[]
    ~f:(fun acc apid -> apid :: acc);;
- : (int list, Error.t * int list) result = Ok [66; 66]
```

[doc/api.mld](doc/api.mld) walks through the whole API on this example,
nested codecs and layers included.

## Generated code

All of the above is the interpreted form: `wire` alone, with nothing
generated. `Wire_ocaml` writes the generated form of a codec, an OCaml module
in which each field is a function. The module states each offset as a
constant, so a field at a constant place is one load, and it links
`wire.runtime` without `wire`.

`Wire_ocaml.v` describes the module, named `space_packet` after the codec,
and `~fold` names the fields its fold reads. A generator executable passes it
to `Wire_ocaml.main`, which writes the files its command line names, and a
dune rule runs it:

```ocaml
let gen_ocaml () = Wire_ocaml.main [ Wire_ocaml.v ~fold:[ "apid" ] packet ]
```

```
(rule
 (targets space_packet.ml space_packet.mli)
 (action (run ./gen.exe %{targets})))
```

`Space_packet` has the `check`, `is_ok` and `get` of a view, an accessor
named after each field and a `set_<field>` beside it. It meets the signatures
`Wire_ocaml` defines (`FIXED` for a codec of constant size, `FOLD` for its
fold), which a test states with `module _ : SPACE_PACKET = Space_packet`:

```ocaml
module type SPACE_PACKET = sig
  include Wire_ocaml.FIXED
  include Wire_ocaml.FOLD with type 'acc visitor := 'acc -> apid:int -> 'acc

  val apid : 'b Buf.t -> 'b view -> int
  val set_apid : 'b Buf.t -> 'b view -> int -> unit
end
```

Switching from the interpreted form is a rename. The generated `check` also
takes the buffer's length, which a loop reads once per buffer, and the
visitor of the generated fold takes each field under a label. The functor
below stands for the generated module, so that the test of this README
type-checks its body. Real code calls `Space_packet` directly.

```ocaml
module Router (Space_packet : SPACE_PACKET) = struct
  let reroute buf ~off ~from ~to_ =
    let (Buf.Any b) = Buf.v buf in
    let c = Space_packet.check b (Buf.length b) ~off in
    if Space_packet.is_ok c then begin
      let v = Space_packet.get c in
      if Space_packet.apid b v = from then Space_packet.set_apid b v to_
    end

  let apids buf =
    Space_packet.fold buf ~init:[] ~f:(fun acc ~apid -> apid :: acc)
end
```

With ``~target:`OxCaml` ``, the default on an OxCaml compiler, `Wire_ocaml.v`
writes the module for OxCaml. `Wire_rust.v` writes it as one Rust file,
`space_packet.rs`, that uses nothing but `core`, holds no unsafe code and
builds under `#![no_std]` ([lib/rust/wire_rust.mli](lib/rust/wire_rust.mli)):

```rust
mod space_packet;

fn apid(buf: &[u8], off: usize) -> Option<u16> {
    let c = space_packet::check(buf, off);
    if c.is_ok() { Some(c.get().apid()) } else { None }
}
```

Differential tests check that the interpreted form and the generated modules
answer the same on the same bytes. [bench/README.md](bench/README.md)
measures them against EverParse C and released Rust crates. Its `routing`
workload reads the APID and the data length of each space packet and counts
a route. On ARM64 with OCaml 5.4.1 that costs 100 instructions per packet in
the interpreted form and 56 in the generated module. The generated module
takes 44 on OxCaml, the generated Rust 26 and the `spacepackets` crate 27.

## Verified C with EverParse

`Everparse.project` turns a codec into an EverParse 3D schema, and `Wire_3d`
runs EverParse on it. A generator executable calls `Wire_3d.main`, whose
command line writes the `.3d` files, the C and the dune rules that keep them
current:

```ocaml
let gen_3d () =
  Wire_3d.main ~mode:`Ffi ~package:"space" [ Wire_3d.pack packet ]
```

The output holds the validator EverParse writes, `SpacePacket.c`, and a
default visitor that `wire` writes, `SpacePacket_Fields.c`, which stores each
field into a `SpacePacketFields` struct as the validator reads it. The two
files compile with the headers beside them and link no library:

```c
#include "SpacePacket.h"
#include "SpacePacket_Fields.h"

static void err(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
                uint64_t c, uint8_t *ctx, uint8_t *i, uint64_t p) {}

int apid(uint8_t *buf, uint64_t len) {
  SpacePacketFields p = {0};
  uint64_t r =
      SpacePacketValidateWireSpacePacket((WIRECTX *)&p, NULL, err, buf, len, 0);
  return EverParseIsSuccess(r) ? p.APID : -1;
}
```

The validator answers the position after the header, here 6, or an error
code. It accepts a header that more bytes follow, as `Codec.decode` does by
default.

The F\* proof covers `SpacePacket.c` against the schema `SpacePacket.3d`, and
the [EverParse documentation](https://project-everest.github.io/everparse/)
states what it guarantees. The proof stops at the schema. `wire` writes the
schema from the codec, the visitor and the OCaml stubs, and none of that code
is proved. Differential tests and fuzzers check it instead: they feed the
same bytes to the OCaml codec and to the C validator, and compare which
inputs the two accept and the fields they read.
`SpacePacket.provenance` records a hash of the schema and the EverParse
version that wrote the C.

`Wire_stubs.generate` binds the validator to OCaml: its `parse` answers the
record or the `Error.t` that `Codec.validate` answers for the same bytes.
[docs/projection.md](docs/projection.md) describes
[the visitor](docs/projection.md#the-ffi-visitor),
[custom visitors](docs/projection.md#custom-visitors) that keep fewer fields,
and [the C archive](docs/projection.md#generated-c) of the
``~mode:`Standalone` `` parser, which has no visitor.

## Features

A binary codec is built from the constructs below, and each projects to
EverParse 3D.

| Construct | Combinators |
|---|---|
| Integers of 1 to 8 bytes in either byte order, signed integers, floats | `uint8`, `uint16be`, `uint`, `int32`, `float64be` |
| Bitfields of a base word, in either bit order | `bits`, `bit` |
| Enumerations and mapped values | `enum`, `variants`, `lookup`, `map` |
| Bytes of a constant size, of a size an earlier field gives, or up to a zero byte, copied or as a slice of the buffer | `byte_array`, `byte_slice`, `zeroterm` |
| Arrays, byte-budgeted lists and nested codecs | `array`, `Field.repeat`, `nested`, `codec` |
| Optional fields and tagged unions | `Field.optional`, `casetype`, `Field.union` |
| Constraints on a field or on the record, and actions | `where`, `Field.v ~constraint_`, `Codec.v ~where`, `Action` |
| Parameters a caller passes to the codec | `Param` |

A shape that cannot project is refused when the codec is built, with an
`Invalid_argument` that names the field and the reason.
[docs/projection.md](docs/projection.md#what-3d-cannot-express) lists the
limits.

## ASN.1 DER and CBOR (experimental)

`Wire.Asn1` describes ASN.1 DER types (X.690) and `Wire.Cbor` deterministic
CBOR (RFC 8949) as CDDL rules (RFC 8610). `Asn1.codec` and `Cbor.codec` make
each a codec that decodes, encodes and checks views. A DER or CBOR value
nests in a binary codec, and a binary codec nests in either. `Wire_asn1`
(`wire.asn1`) runs everparse-asn1 on a DER codec and `Wire_cbor`
(`wire.cbor`) runs evercddl on a CBOR one. Both modules are experimental in
2.0.0, and their API will break in 2.1.0. [docs/asn1.md](docs/asn1.md) and
[docs/cbor.md](docs/cbor.md) describe them.

## Documentation

- [API reference](https://ocaml.org/p/wire/latest) on ocaml.org
- [doc/api.mld](doc/api.mld), the API on one running example
- [docs/execution.md](docs/execution.md), how a codec runs and why its reads
  are safe
- [docs/projection.md](docs/projection.md), what projects to 3D and the C
  that comes out
- [examples/](examples), codecs of space and TCP/IP protocols
- [bench/README.md](bench/README.md), the benchmarks and how to run them
- [Describing Binary Formats in OCaml](https://gazagnaire.org/blog/2026-03-31-ocaml-wire.html),
  the design behind `wire`

## Licence

ISC, see [LICENSE.md](LICENSE.md).
