# Packet stack benchmark

Every row reads the Ethernet, IPv4 and TCP or UDP headers of each packet of
a corpus, makes the checks `etherparse::SlicedPacket::from_ethernet` makes
(`bench.ml` lists them), and folds the same fields into one checksum, which
every row must agree on.

`bench.exe run` (`bench.ml`) times the OCaml rows:

- `Wire.Codec stack decode`: `Codec.decode` of `Packet_stack.codec` (in
  `examples/net`) inside a frame of one slot, then a read of the decoded
  record.
- `Wire.Codec stack check/sub/read`: `View.check` of the same frame,
  `View.sub` into each layer present and a `View.get` per field.
- `Wire.Codec check/read, linked headers`: `View.check` of each fixed header
  codec of `headers.ml` and a `View.get` per field; the harness links the
  layers.
- `wire.ocaml View.check/view, linked headers`: the modules `Wire_ocaml`
  writes from the same fixed header codecs (`g_eth`, `g_ipv4`, `g_tcp`,
  `g_udp`), their `check`, `get` and field accessors; the harness links the
  layers.
- `wire.ocaml fold, selected fields`: the `fold` of `g_selected`, the module
  `Wire_ocaml` writes from `Packet_stack.codec` with the checksum's fields
  as its outputs, over the slots of the corpus (`selected_read.ml`). It
  makes every check of the codec and hands each accepted frame's fields to
  a closure, a field under a layer as an option, `None` where the layer is
  absent.

The two `wire.ocaml` rows are generated for the OCaml target on OCaml and
for the OxCaml target on OxCaml, whose rows say `OxCaml target`.

`wire-bench-rust` (`cargo/src/main.rs`) times the Rust rows:

- `wire.rust, linked headers`: the modules `Wire_rust` writes from the
  fixed header codecs, their `check`, `get` and accessors; the harness links
  the layers, as in the OCaml row of that name.
- `wire.rust selected outputs`: the `fold` of the module `Wire_rust` writes
  from `Packet_stack.codec` with the checksum's fields as outputs, over
  `Records::Slots`, handing each accepted frame's fields to a closure, as an
  `Option` under a layer.
- `etherparse 0.21`, `smoltcp 0.14` and `pnet_packet 0.35`: each crate
  through the API its documentation shows (`bench/README.md` lists them),
  with the checks the crate leaves out made by the harness.
- `deku 0.21` and `binrw 0.15`: a description of each header written as
  the crate's documentation shows (`cargo/src/deku_headers.rs`,
  `cargo/src/binrw_headers.rs`, binrw's bit fields through
  modular-bitfield), read per layer by `from_bytes` or `BinRead::read`. The
  checks a header makes on its own fields are `assert` attributes of the
  description; the bounds against the packet around a header are the
  harness's, as for `pnet_packet`.

`gen.exe` writes the generated modules: dune rules for the OCaml ones,
`gen.exe --rust DIR` for the Rust ones. The flow classifier of `make
bench-flow` runs in binaries of its own, `wire-bench-flow` and
`wire-bench-flow-parse`, so that no crate function a row of
`wire-bench-rust` calls has a caller there that the row does not make.

Run `make bench-rust`. It writes four corpora (64-byte packets without
options and 128-byte slots with IPv4 and TCP options and varied lengths,
each in random and in kind-sorted order; see `bench/README.md`), runs every
row on each, each row in a process of its own, and prints one table per
corpus with the best, p10, median and p90 process CPU time and the best and
median wall time per packet, ranked by best CPU time, then the best CPU time
of each row on every corpus. The OCaml rows carry the compiler that built
them. Keep validation, fragment handling and checksum work identical when
changing an implementation.

`make bench-rust BUILD_EVERPARSE=1` adds the two EverParse C rows
(`everparse/`): the validator EverParse verifies and extracts from the same
`Packet_stack.codec`, called once per slot in a C loop. `EverParse C,
default visitor` reads every field from the default `EthernetStack_Fields`
visitor, nested IPv4, TCP and UDP members and presence flags included: each
field reaches it through an out-of-line setter in another translation unit,
and the whole visitor is zeroed per slot. `EverParse C, inline visitor`
(`everparse/stack_inline.c`) reads the same members from a visitor copied
from the shipped `EthernetStack_Fields.c` and trimmed to them, its setters
`static inline` in the validator's translation unit. Both time their passes
in C, as the Rust harness does, and print the same `RESULT` lines.

## Measurements

Both harnesses read the process CPU time (`getrusage`, user and system)
around every timed pass, next to the wall clock, and the report ranks on
the best CPU time. On a loaded host the wall clock of a pass includes the
time the process waited descheduled. CPU time does not remove every effect
of load. On a host with performance and efficiency cores, the same pass
takes different CPU times on different cores and clocks. Other processes
still evict caches and train the branch predictors, so read the p10 and
median columns too.

`make bench-rust-count` counts the instructions and cycles each row spends
per packet with `bench/count.sh`, as `make bench-apps-count` does for the
applications. It runs the row alone with 1 and with 21 timed passes and
divides the difference by 20, so the process's fixed costs drop out. The cycles move
with the load and the core a row lands on, the instructions do not.

The numbers below are the median of five such counts with the defaults,
200,000 packets per corpus, on an Apple M5 Max (18 cores, macOS 27.3)
shared with other work, under a load average of 2.1 to 3.8 before and after
each run, with no other build, prover or benchmark running.
rustc 1.94.1 with etherparse 0.21.0, smoltcp 0.14.0 and pnet_packet 0.35.0,
as `cargo/Cargo.lock` pins them; OCaml 5.4.1 without flambda, with `-inline
50`, and OxCaml 5.4.0+ox with `-O4`, on every unit (`bench/README.md`,
Compiler flags). A row counted on OxCaml says so after its name. The rows on
OCaml with flambda and in EverParse C were not counted in this run. The
corpora are deterministic: `bench.exe corpus DIR 200000` writes them with
these SHA-256 digests.

| Corpus | SHA-256 |
| --- | --- |
| fixed64-random | `c1982f4d5d15777677626271e089525be14ca54d92ca5b6b304974614b0fc439` |
| fixed64-sorted | `d84afd2a272f127b7e4475d8d3db5861755a90f73c14eb0ff17706256bb47053` |
| mix128-random | `eb051b87d495915d8f64fcbc101b021cec549933bce3f31d8eb1a555fd2716f0` |
| mix128-sorted | `931fc45b7033d274f304753455284eacf77f1063d3424221c6de88041680c6d6` |

Instructions / cycles per packet, ordered by the instructions on
`fixed64-random`:

| Row | fixed64 random | fixed64 sorted | mix128 random | mix128 sorted |
| --- | ---: | ---: | ---: | ---: |
| wire.rust selected outputs | 63.3 / 17.7 | 63.3 / 13.1 | 61.9 / 19.4 | 61.9 / 8.4 |
| wire.rust, linked headers | 67.7 / 16.1 | 67.7 / 14.0 | 66.3 / 19.2 | 66.3 / 8.9 |
| wire.ocaml fold, selected fields, OxCaml | 72.2 / 18.5 | 72.1 / 13.2 | 70.8 / 20.2 | 70.8 / 9.7 |
| smoltcp 0.14 | 81.9 / 23.2 | 81.9 / 18.6 | 80.4 / 23.5 | 80.3 / 9.2 |
| pnet_packet 0.35 | 114 / 25.5 | 113 / 20.4 | 110 / 26.0 | 110 / 12.9 |
| etherparse 0.21 | 129 / 27.8 | 129 / 23.7 | 126 / 28.0 | 126 / 16.8 |
| wire.ocaml View.check/view, linked headers, OxCaml | 193 / 41.0 | 193 / 33.4 | 182 / 41.1 | 182 / 21.9 |
| wire.ocaml View.check/view, linked headers | 292 / 53.4 | 292 / 44.0 | 283 / 55.4 | 283 / 32.6 |
| wire.ocaml fold, selected fields | 341 / 71.2 | 341 / 65.4 | 329 / 70.9 | 329 / 53.5 |
| Wire.Codec check/read, linked headers, OxCaml | 935 / 133 | 935 / 122 | 884 / 121 | 884 / 103 |
| Wire.Codec check/read, linked headers | 1034 / 167 | 1034 / 156 | 970 / 153 | 970 / 139 |
| Wire.Codec stack decode, OxCaml | 1783 / 354 | 1783 / 339 | 1832 / 366 | 1832 / 335 |
| Wire.Codec stack decode | 1892 / 333 | 1892 / 310 | 1955 / 357 | 1954 / 314 |
| Wire.Codec stack check/sub/read, OxCaml | 2585 / 374 | 2585 / 359 | 2538 / 385 | 2538 / 338 |
| Wire.Codec stack check/sub/read | 2924 / 435 | 2924 / 416 | 2880 / 437 | 2880 / 399 |

Every row gave checksum `886803207481188` on both `fixed64` corpora and
`836859001324973` on both `mix128` corpora. A row spends the same
instructions on the random and the sorted order of a family; the sorted
order saves cycles where the branches on the kind of packet predict. The
five counts of a row spread over at most 0.2% of its instructions and up
to 23% of its cycles on this host.

On OxCaml, the fold of the module `Wire_ocaml` generates spends fewer
instructions per packet than each of the three crates on every corpus, and
fewer cycles on every corpus but `mix128-sorted`, where smoltcp's median is
the lower, 9.2 against 9.7, and the five cycle counts of the two rows
overlap (8.9 to 10.0, 9.5 to 10.1). The two generated Rust rows spend fewer
instructions and cycles than each crate on every corpus.

The `deku 0.21` and `binrw 0.15` rows (deku 0.21.0, binrw 0.15.2 and
modular-bitfield 0.13.1, as `cargo/Cargo.lock` pins them) were counted
later, with the other Rust rows: five rounds, each running every row on
every corpus in turn, so that the rows of a round share its conditions,
and the median of the five. The load average was 16.9 to 24.1 before and
after each round, so every row's cycles are higher than in the table above;
the instructions of the rows in both tables differ by at most 2%.

| Row | fixed64 random | fixed64 sorted | mix128 random | mix128 sorted |
| --- | ---: | ---: | ---: | ---: |
| wire.rust selected outputs | 62.6 / 21.5 | 62.9 / 15.7 | 60.7 / 23.3 | 60.6 / 12.4 |
| wire.rust, linked headers | 68.0 / 21.7 | 68.2 / 17.4 | 67.2 / 23.2 | 67.0 / 13.6 |
| smoltcp 0.14 | 82.6 / 28.4 | 81.8 / 23.7 | 81.6 / 29.4 | 80.7 / 15.7 |
| pnet_packet 0.35 | 114 / 33.2 | 114 / 26.1 | 110 / 31.5 | 110 / 18.4 |
| deku 0.21 | 127 / 39.0 | 127 / 34.3 | 114 / 38.7 | 113 / 20.3 |
| etherparse 0.21 | 130 / 31.3 | 130 / 25.4 | 126 / 30.3 | 126 / 18.5 |
| binrw 0.15 | 171 / 40.2 | 171 / 36.0 | 148 / 35.4 | 147 / 23.0 |

Both rows gave the checksums of every other row. Each spends more
instructions and more cycles per packet than smoltcp on every corpus, and
more cycles than each of the three other crates.
