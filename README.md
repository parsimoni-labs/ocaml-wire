# ocaml-wire

One description of a binary format for [OCaml](https://ocaml.org),
[OxCaml](https://oxcaml.org), [Rust](https://www.rust-lang.org) and verified C
from [EverParse](https://project-everest.github.io/everparse/).

`wire` is for programs that read packets and frames from untrusted input,
such as a ground station routing space packets or a monitor classifying
network flows. You describe the format once, as an OCaml value. `wire` runs
that value directly as a codec, and writes an OCaml, OxCaml or Rust module
from it for the loops where speed matters. It also translates the value to
EverParse's 3D language, from which EverParse writes a C validator proved in
F\*. Differential tests and fuzzers run all of these on the same inputs and
compare what each accepts and reads.

Bad bytes never raise: a decoder and a check return an `Error.t`.
`Invalid_argument` means a mistake in the calling code, such as a negative
offset to an encoder, or a codec whose layout 3D cannot express.

## Install

`wire` needs OCaml 5.3 or later.

```
opam install wire
```

Nothing needs EverParse to build. Only the `wire.3d`, `wire.asn1` and
`wire.cbor` libraries run its tools (`everparse-3d.exe`, `everparse-asn1.exe`
and `everparse-cddl.exe`), which they look for in the `PATH` and then in
`~/.local/everparse/bin`.

## Usage

### Describing a record

The running example is the primary header of a CCSDS space packet, the six
bytes in front of every packet that a spacecraft and the ground exchange. A
ground station routes each packet by the header's 11-bit `apid` field, which
names the application on board that the packet comes from or goes to.

<!-- $MDX file=test/readme/readme.ml -->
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

let apid = Codec.(Field.make "APID" (bits ~width:11 U16be) $ fun p -> p.apid)

let packet =
  Codec.make "SpacePacket"
    (fun version type_ sec_hdr apid seq_flags seq_count data_len ->
      { version; type_; sec_hdr; apid; seq_flags; seq_count; data_len })
    Codec.
      [
        (Field.make "Version" (bits ~width:3 U16be) $ fun p -> p.version);
        (Field.make "Type" (bits ~width:1 U16be) $ fun p -> p.type_);
        (Field.make "SecHdrFlag" (bits ~width:1 U16be) $ fun p -> p.sec_hdr);
        apid;
        (Field.make "SeqFlags" (bits ~width:2 U16be) $ fun p -> p.seq_flags);
        (Field.make "SeqCount" (bits ~width:14 U16be) $ fun p -> p.seq_count);
        (Field.make "DataLength" uint16be $ fun p -> p.data_len);
      ]
```

`uint16be` is a two-byte big-endian integer, and `bits ~width:11 U16be` is
eleven bits of a big-endian 16-bit word. `Codec.( $ )` binds each field to
the function that reads it from the record. The codec is an ordinary OCaml
value, so no preprocessor runs and a program can build one at run time. The
`apid` field gets a name of its own because the examples below read it.

### Reading and writing

`Codec.to_bytes` encodes a record and `Codec.decode` checks the bytes and
returns the record or the error:

```ocaml
# let buf =
    Codec.to_bytes packet
      { version = 0; type_ = 0; sec_hdr = 1; apid = 0x123;
        seq_flags = 3; seq_count = 42; data_len = UInt16.of_int 5 };;
val buf : bytes = Bytes.of_string "\t#\192*\000\005"
# Codec.decode packet buf ~off:0 |> Result.map (fun p -> p.apid);;
- : (int, Error.t) result = Ok 291
```

A router reads one field of each packet, so copying the other six is wasted
work. `View.check` checks the whole record once and returns a view of it, or
the error that `Codec.decode` returns for the same bytes. `View.get` and
`View.set` then read and write one field where it lies:

```ocaml
let reroute buf ~off ~from ~to_ =
  match View.check packet buf ~off with
  | Error e -> Error e
  | Ok v -> if View.get v apid = from then View.set v apid to_ else Ok ()
```

`View.fold` checks the records of a buffer one after the other, and calls
your function with the fields you list. Here `reroute` changes the `apid` of
`buf` from `0x123` to `0x42`, which is 66, and the fold reads it from two
copies of `buf`:

```ocaml
# reroute buf ~off:0 ~from:0x123 ~to_:0x42;;
- : (unit, Error.t) result = Ok ()
# View.fold packet Codec.[ apid ] (Bytes.cat buf buf) ~init:[]
    ~f:(fun acc apid -> apid :: acc);;
- : (int list, Error.t * int list) result = Ok [66; 66]
```

### Generating a module

The examples above run the codec as `wire` interprets it. For the loops
where speed matters, `wire` writes a module from the same codec. Each field
is a function in it and each offset a constant, so reading a field is one
load, and a shift and a mask for a bitfield.
[bench/README.md](bench/README.md) counts the instructions and cycles of
both forms on OCaml and OxCaml. A generator executable declares the module
with `Wire_ocaml.make` and the folds it needs with `Wire_gen.fold`:

<!-- $MDX file=test/readme/gen.ml,part=main -->
```ocaml
let () =
  Wire_ocaml.(main [ make ~folds:[ Wire_gen.fold Codec.[ apid ] ] packet ])
```

Here `gen.ml` holds the codec of the first section and that line. A dune
rule runs the executable, and a library holds the module it writes. The
module links `wire.runtime` and does not need `wire`.

```
(executable
 (name gen)
 (modules gen)
 (libraries wire wire.gen wire.ocaml))

(rule
 (targets space_packet.ml space_packet.mli)
 (action (run ./gen.exe %{targets})))

(library
 (name space_packet)
 (modules space_packet)
 (libraries wire.runtime))
```

The module is named `Space_packet` after the codec. Here are the router and
the fold of the previous section over it:

```ocaml
let reroute buf ~off ~from ~to_ =
  match Space_packet.check buf ~off with
  | Error e -> Error e
  | Ok v ->
      if Space_packet.apid v = from then Space_packet.set_apid v to_;
      Ok ()

let apids buf =
  Space_packet.fold buf ~init:[] ~f:(fun acc ~apid -> apid :: acc)
```

`Space_packet.set_apid` answers `unit` where `View.set` answers a result,
because the generator writes a setter only for a field that no check reads,
so a store cannot make the record invalid.

The fold reads the `apid` that `reroute` wrote above, in two copies of `buf`:

```ocaml
# apids (Bytes.cat buf buf);;
- : (int list, Error.t * int list) result = Ok [66; 66]
```

`Wire_rust.make` writes the same module as one Rust file, `space_packet.rs`. It
uses nothing outside `core`, so it builds under `#![no_std]`. It has no
unsafe code, and no input makes it panic.
[bench/README.md](bench/README.md) compares it with released Rust crates.

```rust
mod space_packet;

fn apid(buf: &[u8], off: usize) -> Option<u16> {
    let c = space_packet::check(buf, off);
    if c.is_ok() { Some(c.get().apid()) } else { None }
}
```

### Verified C with EverParse

EverParse writes a C validator, a function that checks the bytes of a
record, from a schema in its 3D language, and proves it in F\*.
`Everparse.project` translates a codec to a 3D schema, and `Wire_3d` runs
EverParse on that schema. A generator executable calls `Wire_3d.main`, whose
command line writes the `.3d` files, the C files and the dune rules that keep
them up to date:

<!-- $MDX file=test/readme/gen_3d.ml,part=main -->
```ocaml
let () = Wire_3d.main ~mode:`Ffi ~package:"space" [ Wire_3d.pack packet ]
```

Run with `dune`, the executable writes `dune.inc`, the rules that run
EverParse and build the C. Start from an empty `dune.inc` and include it:

```
(executable
 (name gen_3d)
 (modules gen_3d)
 (libraries wire wire.3d))

(rule
 (mode promote)
 (alias 3d)
 (targets dune.inc)
 (action (run %{exe:gen_3d.exe} dune)))

(include dune.inc)
```

`dune build @3d` then writes the rules again from the codecs.

EverParse proves the C validator against the 3D schema. `wire` proves its
generated code against the parser EverParse writes for the same schema:
`Wire_fstar.files` writes an F\* proof for the OCaml and OxCaml modules of a
codec, and `make prove` checks it. The proof states that each module accepts
exactly the bytes that parser accepts and reads the same values. It also
states that the module reads nothing outside the buffer, that no
integer operation wraps, and that the code terminates and raises nothing.
[proofs/fstar-gen/README.md](proofs/fstar-gen/README.md) gives the theorem
and [what it trusts](proofs/fstar-gen/README.md#what-is-trusted).

Differential tests and fuzzers check the interpreted codec and the C stubs.
They give the same bytes to the OCaml codec and to the C validator, and
compare which inputs each accepts and which fields each reads.
[docs/projection.md](docs/projection.md) shows
[how C calls the validator](docs/projection.md#the-ffi-visitor) and what
[the proof covers](docs/projection.md#scope-of-the-proof).

## Formats

A codec is built from integers of 1 to 8 bytes in either byte order, floats,
bitfields and enumerations. It holds byte spans, arrays and other codecs,
whose sizes are constants or come from an earlier field. Optional fields and
tagged unions select a layout from a value, and a field can carry a
constraint. [docs/projection.md](docs/projection.md#what-3d-can-express)
gives the combinator for each. Building a codec with a shape that 3D cannot
express raises `Invalid_argument`, with a message that names the field and
the reason.

`Wire.Asn1` describes ASN.1 DER types (X.690), and `Wire.Cbor` describes
deterministic CBOR (RFC 8949) as CDDL rules (RFC 8610). Their codecs decode,
encode and give views like any other, and are checked by everparse-asn1 and
evercddl. Both are experimental in 2.0.0, and their API might break in later
releases. [docs/asn1.md](docs/asn1.md) and [docs/cbor.md](docs/cbor.md)
describe them.

## Documentation

- [API reference](https://ocaml.org/p/wire/latest) on ocaml.org
- [doc/api.mld](doc/api.mld): the whole API on one running example
- [docs/execution.md](docs/execution.md): how a codec runs, and why its reads
  are safe
- [docs/projection.md](docs/projection.md): what 3D can express, and the C
  that `wire` generates
- [examples/](examples): codecs of space, TCP/IP and market-data protocols
- [bench/README.md](bench/README.md): the benchmarks, and how to run them
- [Describing Binary Formats in OCaml](https://gazagnaire.org/blog/2026-03-31-ocaml-wire.html):
  the design behind `wire`

## Licence

ISC, see [LICENSE.md](LICENSE.md).
