# ocaml-wire

One description of a binary format for [OCaml](https://ocaml.org),
[OxCaml](https://oxcaml.org), [Rust](https://www.rust-lang.org) and verified C
from [EverParse](https://project-everest.github.io/everparse/).

`wire` is for code that parses packets and frames from untrusted input. You
describe a binary format once, as an OCaml value. The code in each language
comes from this one description, so every language reads the same bytes the
same way.

`wire` works in four steps:

1. **Describe.** A *codec* is the layout of one record: its fields, their
   widths on the wire and their constraints. A codec is bound to an OCaml
   record type.
2. **Check.** The codec checks the bytes of one record, once. A check that
   passes gives a *view* of the record. A check that fails gives no view, and
   the codec reports the error.
3. **Use.** A view reads and writes single fields in the buffer, with no more
   checks. To copy a whole record instead, decode or encode it. To visit many
   records, use a *fold*.
4. **Generate.** The same codec generates an OCaml, OxCaml or Rust module.
   With EverParse, the codec also gives verified C.

Some rules hold for every codec:

- A codec is an OCaml value built with functions. No preprocessor runs, and
  a codec can be built at run time.
- One codec decodes and encodes. The encoder raises `Invalid_argument` for a
  record that the decoder would not accept.
- Bad bytes never make a decoder or a check raise. Bad bytes give an
  `Error.t` or a failed check. `Invalid_argument` means a mistake by the
  caller, such as a negative offset.
- EverParse reads a schema language called 3D. A layout that 3D cannot
  express raises `Invalid_argument` when the codec is built.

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

- `wire`: codecs, views, folds and the translation to 3D
- `wire.ocaml` and `wire.rust`: the generators of OCaml, OxCaml and Rust
  modules
- `wire.runtime`: the library that a generated OCaml module links with
- `wire.3d` and `wire.stubs`: run EverParse on a codec, and bind its C to
  OCaml

The package builds without EverParse. `wire.3d` looks for `everparse-3d.exe`
when it runs. It looks in the `PATH` first, then in `~/.local/everparse/bin`.

## Quick start

### Describing a record

The example is the primary header of a CCSDS space packet. The header is six
bytes long. A ground station routes each packet by the `apid` field of the
header.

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

Each field states its width on the wire:

- `uint16be` is two bytes, big-endian.
- `bits ~width:11 U16be` is eleven bits of a big-endian 16-bit word.

`Codec.( $ )` binds a field to the function that reads the field from the
record. The `apid` field has a name of its own because a later example reads
it. `Ascii.of_codec` draws the layout of the codec, with a key under the
diagram for each name too long for its box:

```ocaml
# print_string (Ascii.of_codec packet);;
  0               1               2               3
  0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
 |  a  |b|c|        APID         | d |         SeqCount          |
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
 |          DataLength           |
 +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
  a: Version
  b: Type
  c: SecHdrFlag
  d: SeqFlags
- : unit = ()
```

### Decoding and encoding a record

Three functions copy a whole record:

- `Codec.to_bytes` encodes a record into new bytes.
- `Codec.encode` encodes a record into a buffer that you provide.
- `Codec.decode` checks the bytes and returns the record, or an error.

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

### Views

A router reads one field per packet and should not copy the other six. A
view avoids the copy. You get a view in three calls:

- `View.check` checks the whole record once, against every bound and
  constraint of the codec. It does not raise on bad bytes, a bad offset or a
  bad length.
- `View.is_ok` says whether the check passed.
- `View.get` gives the view of a record whose check passed.

`View.read` reads one field of a view, and `View.set` writes one. Neither
checks the record again.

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

The example uses two more functions:

- `View.field packet apid` finds where the field `apid` lies in the codec
  `packet`. Call it once per field, not once per record.
- `Buf.v buf` gives `buf` a type `'b` that no other buffer has. The pattern
  `Buf.Any b` binds the typed buffer to `b`. The types of the check and of
  the view contain `'b`, so the compiler rejects a view that is used with
  another buffer.

`View.set` checks only that the field can hold the new value. For example,
an `apid` wider than 11 bits raises `Invalid_argument`. `View.set` does not
check the constraints of the codec, so check the record again after a group
of writes.

`Codec.validate` returns the `Error.t` of a record whose check failed.

A check and a view are immediate integers, so `View.is_ok` and `View.get`
allocate nothing. `View.check` allocates nothing for a codec of constant
size.

### Folds

A fold checks each record of a buffer. For each record that passes, the fold
calls your function with the fields that you list. By default, each record
starts where the record before it ends, and a record that fails stops the
fold. Two options place the records differently:

- `~stride` puts the records in slots of a fixed size.
- `~offs` and `~lens` give the offset and the length of each record.

The example below changes the `apid` of `buf` from `0x123` to `0x42`, which
is 66. The fold then reads the `apid` of two copies of `buf`.

```ocaml
# reroute buf ~off:0 ~from:0x123 ~to_:0x42;;
- : unit = ()
# View.fold packet Codec.[ apid ] (Bytes.cat buf buf) ~init:[]
    ~f:(fun acc apid -> apid :: acc);;
- : (int list, Error.t * int list) result = Ok [66; 66]
```

[doc/api.mld](doc/api.mld) shows the whole API on this example, including a
codec nested in a field of another codec.

## Generated code

The quick start uses the codec directly. `wire` interprets the codec at run
time, and nothing is generated. `Wire_ocaml` instead generates an OCaml
module from the codec. In the generated module:

- Each field is a function.
- Each offset is a constant, so reading a field at a constant offset is one
  load.
- The module links with `wire.runtime` and does not need `wire`.

You generate the module in three steps:

1. `Wire_ocaml.v` describes the module. The module is named `space_packet`,
   after the codec. `Wire_ocaml.fold` declares a fold over the fields that
   `View.fold` takes.
2. A generator executable passes the description to `Wire_ocaml.main`.
   `Wire_ocaml.main` writes the files named on its command line.
3. A dune rule runs the executable.

```ocaml
let gen_ocaml () =
  Wire_ocaml.(main [ v ~folds:[ fold Codec.[ apid ] ] packet ])
```

```
(rule
 (targets space_packet.ml space_packet.mli)
 (action (run ./gen.exe %{targets})))
```

The generated module `Space_packet` has the `check`, `is_ok` and `get` of a
view. For each field, the module has two functions. The function named after
the field reads the field, and the `set_<field>` function writes it.

`Wire_ocaml` defines the signatures of a generated module: `FIXED` for a
codec of constant size, and `FOLD` for its fold. A test can state them with
`module _ : SPACE_PACKET = Space_packet`:

```ocaml
module type SPACE_PACKET = sig
  include Wire_ocaml.FIXED
  include Wire_ocaml.FOLD with type 'acc visitor := 'acc -> apid:int -> 'acc

  val apid : 'b Buf.t -> 'b view -> int
  val set_apid : 'b Buf.t -> 'b view -> int -> unit
end
```

Code that uses a view moves to the generated module by renaming its calls.
Two calls also change:

- The generated `check` takes the length of the buffer as one more argument.
  A loop reads this length once per buffer, with `Buf.length`.
- The function given to the generated fold takes each field as a labelled
  argument.

In the example below, a functor argument stands for the generated module.
The test that type-checks this README has no generated module to use. Real
code calls `Space_packet` directly.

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

`Wire_ocaml.v` writes the module for OxCaml with ``~target:`OxCaml` ``. This
target is the default on an OxCaml compiler.

`Wire_rust.v` writes the module as one Rust file, `space_packet.rs`. The Rust
file uses only `core` and builds under `#![no_std]`. It holds no unsafe code
([lib/rust/wire_rust.mli](lib/rust/wire_rust.mli)).

```rust
mod space_packet;

fn apid(buf: &[u8], off: usize) -> Option<u16> {
    let c = space_packet::check(buf, off);
    if c.is_ok() { Some(c.get().apid()) } else { None }
}
```

Differential tests run the interpreted codec and the generated modules on
the same bytes, and check that they give the same answers.

[bench/README.md](bench/README.md) measures the interpreted codec and the
generated modules against EverParse C and released Rust crates. Its
`routing` workload reads the APID and the data length of each space packet
and counts a route. The table gives the cost of one packet on ARM64.

| Implementation | Instructions per packet |
|---|---|
| Interpreted codec, OCaml 5.4.1 | 100 |
| Generated module, OCaml 5.4.1 | 56 |
| Generated module, OxCaml | 44 |
| Generated Rust | 26 |
| `spacepackets` crate | 27 |

## Verified C with EverParse

EverParse writes a C validator from a 3D schema and proves it in F\*. A
validator is a C function that checks the bytes of a record.
`Everparse.project` translates a codec to a 3D schema, and `Wire_3d` runs
EverParse on the schema.

A generator executable calls `Wire_3d.main`. The command line of this
executable writes the `.3d` files, the C files and the dune rules that keep
them up to date:

```ocaml
let gen_3d () =
  Wire_3d.main ~mode:`Ffi ~package:"space" [ Wire_3d.pack packet ]
```

The output holds two C files:

- `SpacePacket.c` is the validator that EverParse writes.
- `SpacePacket_Fields.c` is a visitor that `wire` writes. As the validator
  reads each field, the visitor stores the field in a `SpacePacketFields`
  struct.

The two files compile with the headers next to them and link no library:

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

The validator returns the position after the header, here 6, or an error
code. The validator accepts a header followed by more bytes, as
`Codec.decode` does by default.

The F\* proof covers `SpacePacket.c` against the schema `SpacePacket.3d`. The
[EverParse documentation](https://project-everest.github.io/everparse/)
states what the proof guarantees. The proof does not cover the code that
`wire` writes: the schema, the visitor and the OCaml stubs.

Differential tests and fuzzers check this unproved code. They give the same
bytes to the OCaml codec and to the C validator. They then compare which
inputs each one accepts and which fields each one reads.

`SpacePacket.provenance` records a hash of the schema and the version of
EverParse that wrote the C.

`Wire_stubs.generate` binds the validator to OCaml. The generated `parse`
function returns the record, or the `Error.t` that `Codec.validate` returns
for the same bytes.

[docs/projection.md](docs/projection.md) describes:

- [the visitor](docs/projection.md#the-ffi-visitor)
- [custom visitors](docs/projection.md#custom-visitors), which keep fewer
  fields
- [the C archive](docs/projection.md#generated-c) of the
  ``~mode:`Standalone` `` parser, which has no visitor

## Features

A binary codec is built from the constructs below. 3D can express each of
them.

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

Building a codec with a shape that 3D cannot express raises
`Invalid_argument`. The message names the field and the reason.
[docs/projection.md](docs/projection.md#what-3d-cannot-express) lists the
limits.

## ASN.1 DER and CBOR (experimental)

`Wire.Asn1` describes ASN.1 DER types (X.690). `Wire.Cbor` describes
deterministic CBOR (RFC 8949) as CDDL rules (RFC 8610). `Asn1.codec` and
`Cbor.codec` turn a description into a codec. This codec decodes, encodes
and gives views.

A DER or CBOR value can be nested in a binary codec. A binary codec can be
nested in a DER or CBOR value.

`Wire_asn1` (`wire.asn1`) runs everparse-asn1 on a DER codec. `Wire_cbor`
(`wire.cbor`) runs evercddl on a CBOR codec.

`Wire.Asn1` and `Wire.Cbor` are experimental in 2.0.0, and their API might
break in later releases. [docs/asn1.md](docs/asn1.md) and [docs/cbor.md](docs/cbor.md)
describe them.

## Documentation

- [API reference](https://ocaml.org/p/wire/latest) on ocaml.org
- [doc/api.mld](doc/api.mld), the API on one running example
- [docs/execution.md](docs/execution.md), how a codec runs and why its reads
  are safe
- [docs/projection.md](docs/projection.md), what 3D can express and the
  generated C
- [examples/](examples), codecs of space and TCP/IP protocols
- [bench/README.md](bench/README.md), the benchmarks and how to run them
- [Describing Binary Formats in OCaml](https://gazagnaire.org/blog/2026-03-31-ocaml-wire.html),
  the design behind `wire`

## Licence

ISC, see [LICENSE.md](LICENSE.md).
