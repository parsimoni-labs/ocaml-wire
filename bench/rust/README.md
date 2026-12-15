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
200,000 packets per corpus, taken one after another on an Apple M5 Max (18
cores, macOS 27.3) shared with other work, under a load average of 9 to 16.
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
| wire.rust selected outputs | 63.4 / 19.8 | 63.3 / 15.3 | 62.2 / 20.9 | 62.1 / 11.9 |
| wire.rust, linked headers | 68.0 / 22.6 | 68.0 / 16.5 | 66.2 / 19.1 | 66.6 / 13.1 |
| wire.ocaml fold, selected fields, OxCaml | 72.2 / 22.0 | 72.3 / 17.3 | 70.9 / 23.9 | 70.9 / 12.1 |
| smoltcp 0.14 | 82.4 / 26.1 | 82.2 / 20.9 | 80.5 / 28.6 | 80.1 / 13.9 |
| pnet_packet 0.35 | 113 / 30.2 | 114 / 24.7 | 110 / 30.7 | 110 / 17.1 |
| etherparse 0.21 | 129 / 29.5 | 129 / 25.0 | 126 / 31.2 | 126 / 18.1 |
| wire.ocaml View.check/view, linked headers, OxCaml | 193 / 46.5 | 193 / 42.6 | 182 / 47.0 | 182 / 24.3 |
| wire.ocaml View.check/view, linked headers | 293 / 61.5 | 292 / 52.3 | 284 / 67.7 | 283 / 45.3 |
| wire.ocaml fold, selected fields | 341 / 79.5 | 340 / 75.3 | 329 / 79.4 | 329 / 65.9 |
| Wire.Codec check/read, linked headers, OxCaml | 936 / 157 | 936 / 145 | 884 / 147 | 884 / 126 |
| Wire.Codec check/read, linked headers | 1034 / 194 | 1034 / 180 | 970 / 183 | 970 / 170 |
| Wire.Codec stack decode, OxCaml | 1785 / 406 | 1784 / 396 | 1835 / 428 | 1833 / 377 |
| Wire.Codec stack decode | 1893 / 372 | 1893 / 366 | 1956 / 414 | 1956 / 337 |
| Wire.Codec stack check/sub/read, OxCaml | 2587 / 447 | 2586 / 428 | 2540 / 446 | 2540 / 406 |
| Wire.Codec stack check/sub/read | 2925 / 507 | 2925 / 453 | 2882 / 511 | 2882 / 499 |

Every row gave checksum `886803207481188` on both `fixed64` corpora and
`836859001324973` on both `mix128` corpora. A row spends the same
instructions on the random and the sorted order of a family; the sorted
order saves cycles where the branches on the kind of packet predict. The
five counts of a row spread over at most 2% of its instructions and up to
60% of its cycles on this host, so a difference of a few instructions
between two rows is within that spread.

On OxCaml, the fold of the module `Wire_ocaml` generates spends fewer
instructions and cycles per packet than each of the three crates on every
corpus. On `mix128-sorted` the five cycle counts of the fold and of
smoltcp overlap (9.2 to 15.8, 13.0 to 14.9). In a run of the same counts
under a load average of 15 to 25, the fold's median there was the higher,
13.7 against 13.1. The two generated Rust rows spend fewer instructions and
cycles than each crate on every corpus.
