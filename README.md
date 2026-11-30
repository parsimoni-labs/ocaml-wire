# ocaml-wire

One description of a binary format for [OCaml](https://ocaml.org),
[OxCaml](https://oxcaml.org), [Rust](https://www.rust-lang.org) and verified C
from [EverParse](https://project-everest.github.io/everparse/).

`wire` is for programs that read packets and frames from untrusted input,
such as a ground station routing space packets or a monitor classifying
network flows. You describe the format once, as an OCaml value. From it
`wire` writes an OCaml, OxCaml or Rust module in which each field is a
function and each offset a constant. On a space packet router the generated
Rust runs 26 instructions per packet, where three released Rust crates run 24
to 27. `wire` also translates the description to EverParse's 3D language,
from which EverParse writes a C validator proved in F\*. Tools and tests can
also run the same value directly as a codec, with nothing generated.
Differential tests and fuzzers run all of these on the same inputs and
compare what each accepts and reads.

A codec describes the layout of one record and binds it to an OCaml record
type. Each field states its width on the wire and the constraints its value
satisfies. You check the bytes of a record once. A check that passes gives a
view, and through the view you read and write single fields in place.
Decoding copies the whole record into an OCaml value instead, and a fold
checks many records in a row.

Bad bytes never raise. A decoder returns an `Error.t` and a check fails.
`Invalid_argument` means a mistake in the calling code, such as a negative
offset given to `Codec.decode`, or a codec whose layout 3D cannot express.

## Install

`wire` needs OCaml 5.3 or later.

```
opam install wire
```

The package installs several libraries. `wire` holds the codecs, views and
folds, and the translation to 3D. `wire.ocaml` and `wire.rust` generate the
OCaml, OxCaml and Rust modules, and `wire.runtime` is the small library that
a generated OCaml module links in place of `wire`. `wire.3d` runs EverParse
on a codec, and `wire.stubs` binds the C that EverParse writes to OCaml.

Nothing needs EverParse to build. `wire.3d` looks for `everparse-3d.exe` when
it runs, first in the `PATH` and then in `~/.local/everparse/bin`.

## Quick start

### Describing a record

The running example is the primary header of a CCSDS space packet, the six
bytes in front of every packet that a spacecraft and the ground exchange. A
ground station routes each packet by the header's 11-bit `apid` field, which
names the application on board that the packet comes from or goes to.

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

`uint16be` is a two-byte big-endian integer, and `bits ~width:11 U16be` is
eleven bits of a big-endian 16-bit word. `Codec.( $ )` binds each field to
the function that reads it from the record. The codec is an ordinary OCaml
value built with functions, so no preprocessor runs and a codec can be built
at run time. The `apid` field gets a name of its own because the examples
below read it. `Ascii.of_codec` draws the layout as a bit diagram, 32 bits to
a row, with a key below it for each name too long for its box:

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

`Codec.decode` checks the bytes and returns the record or the error.
`Codec.encode` writes a record into a buffer that you provide, and
`Codec.to_bytes` writes it into new bytes. The encoder raises
`Invalid_argument` on a record that the decoder would refuse.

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

A router reads one field of each packet, so copying the other six fields is
wasted work. A view lets it read the field where it lies. `View.check` checks the whole record once,
against every bound and constraint of the codec, and never raises on bad
bytes, a bad offset or a bad length. `View.is_ok` tells whether the check
passed, and `View.get` turns a check that passed into a view. `View.read`
then reads one field of the view and `View.set` writes one, and neither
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

`View.field packet apid` finds where the field lies in the codec, so it runs
once per field and not once per record. `Buf.v buf` gives the buffer a type
`'b` that no other buffer shares, and the pattern `Buf.Any b` binds the typed
buffer to `b`. The check and the view carry `'b` in their types, so the
compiler rejects a view used on another buffer.

`View.set` checks only that the new value fits its field: an `apid` wider
than 11 bits raises `Invalid_argument`. It does not check the constraints of
the codec, so check the record again after a group of writes. When a check
fails, `Codec.validate` gives its `Error.t`. A check and a view are immediate
integers, so `View.is_ok` and `View.get` allocate nothing, and `View.check`
allocates nothing for a codec of constant size.

### Folds

A fold checks the records of a buffer one after the other, and calls your
function with the fields you list for each record that passes. By default
each record starts where the one before it ends, and the first record that
fails stops the fold. With `~stride` the records sit in slots of a fixed
size, and with `~offs` and `~lens` you give the offset and the length of each
one.

Below, `reroute` changes the `apid` of `buf` from `0x123` to `0x42`, which is
66, and the fold then reads the `apid` of two copies of `buf`:

```ocaml
# reroute buf ~off:0 ~from:0x123 ~to_:0x42;;
- : unit = ()
# View.fold packet Codec.[ apid ] (Bytes.cat buf buf) ~init:[]
    ~f:(fun acc apid -> apid :: acc);;
- : (int list, Error.t * int list) result = Ok [66; 66]
```

[doc/api.mld](doc/api.mld) goes through the whole API on this example,
including a codec nested in a field of another codec.

## Generated code

The quick start runs the codec as `wire` interprets it, which costs 100
instructions per packet on the routing workload measured below. A module
generated from the same codec costs 56 on OCaml and 44 on OxCaml.
`Wire_ocaml` writes that module, in which each field is a function and each
offset a constant, so reading a field at a constant offset is one load. The
module links `wire.runtime` and does not need `wire`.

`Wire_ocaml.v` declares the module, named `space_packet` after the codec.
`Wire_ocaml.fold` adds a fold over the fields that `View.fold` takes. In a
generator executable, `Wire_ocaml.main` takes the declaration and writes the
files named on its command line, and a dune rule runs that executable:

```ocaml
let gen_ocaml () =
  Wire_ocaml.(main [ v ~folds:[ fold Codec.[ apid ] ] packet ])
```

```
(rule
 (targets space_packet.ml space_packet.mli)
 (action (run ./gen.exe %{targets})))
```

`Space_packet.check` answers a view of type `Space_packet.t`, or the codec's
error. Each field has a function named after it that reads the field from a
view, and a field that no check reads also has a `set_<field>` that writes
it. A generated module meets the signatures in `Wire_ocaml`, `FIXED` for a
codec of constant size and `FOLD` for its fold. A test can pin the module
down with `module _ : SPACE_PACKET = Space_packet`:

```ocaml
module type SPACE_PACKET = sig
  include Wire_ocaml.FIXED
  include Wire_ocaml.FOLD with type 'acc visitor := 'acc -> apid:int -> 'acc

  val apid : t -> int
  val set_apid : t -> int -> unit
end
```

Here is the router of the quick start over the generated module, whose fold
gives the function each field as a labelled argument. (The example takes the
module as a functor argument because the test that type-checks this README
has no generated module. Real code calls `Space_packet` directly.)

```ocaml
module Router (Space_packet : SPACE_PACKET) = struct
  let reroute buf ~off ~from ~to_ =
    match Space_packet.check buf ~off with
    | Ok v -> if Space_packet.apid v = from then Space_packet.set_apid v to_
    | Error _ -> ()

  let apids buf =
    Space_packet.fold buf ~init:[] ~f:(fun acc ~apid -> apid :: acc)
end
```

With ``~target:`OxCaml` ``, the default on an OxCaml compiler,
`Wire_ocaml.v` writes the module for OxCaml. Its accessors take a `local`
view, and those of an integer are `[@zero_alloc]`. The decoder and encoder of
a record of constant size take a `local` buffer, which can sit on the
caller's stack. Where flambda2 inlines `check` into a match on its answer, it
builds neither the view nor its `Ok`.

`Wire_rust.v` writes the same module as one Rust file, `space_packet.rs`. It
uses nothing outside `core`, so it builds under `#![no_std]`. It has no
unsafe code, and no input makes it panic
([lib/rust/wire_rust.mli](lib/rust/wire_rust.mli)).

```rust
mod space_packet;

fn apid(buf: &[u8], off: usize) -> Option<u16> {
    let c = space_packet::check(buf, off);
    if c.is_ok() { Some(c.get().apid()) } else { None }
}
```

`Wire_ocaml.fstar` writes an F\* proof that a generated fold accepts what
EverParse's parser accepts and hands its function the same values.

[bench/README.md](bench/README.md) measures the interpreted codec and the
generated modules against released Rust crates. Its `routing` workload reads
the APID and the data length of each space packet and counts a route. The
table below gives the instructions that each implementation runs per packet
on ARM64.

| Implementation | Instructions per packet |
|---|---|
| Interpreted codec, OCaml 5.4.1 | 100 |
| Generated module, OCaml 5.4.1 | 56 |
| Generated module, OxCaml | 44 |
| Generated Rust | 26 |
| `gaia-ccsds-c2a` crate | 24 |
| `spacepackets` crate | 27 |
| `ccsds_primary_header` crate | 27 |

## Verified C with EverParse

EverParse writes a C validator, a function that checks the bytes of a
record, from a schema in its 3D language, and proves it in F\*.
`Everparse.project` translates a codec to a 3D schema, and `Wire_3d` runs
EverParse on that schema. A generator executable calls `Wire_3d.main`, whose
command line writes the `.3d` files, the C files and the dune rules that keep
them up to date:

```ocaml
let gen_3d () =
  Wire_3d.main ~mode:`Ffi ~package:"space" [ Wire_3d.pack packet ]
```

Two C files come out. `SpacePacket.c` is the validator that EverParse
writes. `SpacePacket_Fields.c` is a visitor that `wire` writes, which stores
each field in a `SpacePacketFields` struct as the validator reads it. Both
compile with the headers next to them and link no library:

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
code. Like `Codec.decode` by default, it accepts a header followed by more
bytes.

The F\* proof covers `SpacePacket.c` against the schema `SpacePacket.3d`,
with the guarantees that the
[EverParse documentation](https://project-everest.github.io/everparse/)
states. It does not cover the schema, the visitor or the OCaml stubs, which
`wire` writes. Differential tests and fuzzers check that code instead. They
give the same bytes to the OCaml codec and to the C validator, and compare
which inputs each accepts and which fields each reads.
`SpacePacket.provenance` records a hash of the schema and the version of
EverParse that wrote the C.

`Wire_stubs.generate` binds the validator to OCaml. The stubs it writes have
a `parse` that returns the record, or the `Error.t` that `Codec.validate`
returns for the same bytes. [docs/projection.md](docs/projection.md)
describes [the visitor](docs/projection.md#the-ffi-visitor) and
[custom visitors](docs/projection.md#custom-visitors) that keep fewer fields.
It also describes [the C archive](docs/projection.md#generated-c) of the
``~mode:`Standalone` `` parser, which has no visitor.

## Features

A binary codec is built from the constructs in the table below, and 3D can
express each of them.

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
`Invalid_argument`, with a message that names the field and the reason.
[docs/projection.md](docs/projection.md#what-3d-cannot-express) lists the
limits.

## ASN.1 DER and CBOR (experimental)

`Wire.Asn1` describes ASN.1 DER types (X.690), and `Wire.Cbor` describes
deterministic CBOR (RFC 8949) as CDDL rules (RFC 8610). `Asn1.codec` and
`Cbor.codec` turn a description into a codec that decodes, encodes and gives
views like any other. A DER or CBOR value can sit inside a binary codec, and
a binary codec inside a DER or CBOR value. `Wire_asn1` (`wire.asn1`) runs
everparse-asn1 on a DER codec, and `Wire_cbor` (`wire.cbor`) runs evercddl on
a CBOR codec.

Both are experimental in 2.0.0, and their API might break in later releases.
[docs/asn1.md](docs/asn1.md) and [docs/cbor.md](docs/cbor.md) describe them.

## Documentation

- [API reference](https://ocaml.org/p/wire/latest) on ocaml.org
- [doc/api.mld](doc/api.mld): the whole API on one running example
- [docs/execution.md](docs/execution.md): how a codec runs, and why its reads
  are safe
- [docs/projection.md](docs/projection.md): what 3D can express, and the C
  that `wire` generates
- [examples/](examples): codecs of space and TCP/IP protocols
- [bench/README.md](bench/README.md): the benchmarks, and how to run them
- [Describing Binary Formats in OCaml](https://gazagnaire.org/blog/2026-03-31-ocaml-wire.html):
  the design behind `wire`

## Licence

ISC, see [LICENSE.md](LICENSE.md).
