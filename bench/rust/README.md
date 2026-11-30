# Packet stack benchmark

Every row reads the Ethernet, IPv4 and TCP or UDP headers of each packet of
a corpus, makes the checks `etherparse::SlicedPacket::from_ethernet` makes
(`bench.ml` lists them), and folds the same fields into one checksum, which
every row must agree on.

`bench.exe run` (`bench.ml`) times the OCaml rows:

- `Wire.Codec stack decode`: `Codec.decode` of `Packet_stack.codec` (in
  `examples/net`) inside a frame of one slot, then a read of the decoded
  record.
- `Wire.Codec stack check/sub/read`: `Codec.View.check` of the same frame,
  `View.sub` into each layer present and a `View.read` per field.
- `Wire.Codec check/read, linked headers`: `View.check` of each fixed header
  codec of `headers.ml` and a `View.read` per field; the harness links the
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
of load: on a host with performance and efficiency cores the same pass
takes different CPU times on different cores and clocks, and other
processes still evict caches and train the branch predictors, so read the
p10 and median columns too.

`make bench-rust-count` counts the instructions and cycles each row spends
per packet with `bench/count.sh`, as `make bench-apps-count` does for the
applications: the row alone with 1 and with 21 timed passes, the difference
divided by 20 passes, so the process's fixed costs drop out. The cycles move
with the load and the core a row lands on, the instructions do not.

The numbers below are the median of five such counts with the defaults,
200,000 packets per corpus, taken one after another at commit `31a10548` (the
parent of the commit that adds them, which changes only this README) on an
Apple M5 Max (18 cores, macOS 27.3) shared with other work: a load average
of 45 to 55 for the Rust rows and 25 to 31 for the OCaml ones. rustc 1.94.1
with etherparse 0.21.0, smoltcp 0.14.0 and pnet_packet 0.35.0, as
`cargo/Cargo.lock` pins them; OCaml 5.4.1 without flambda, with `-inline 50`
on every unit (`bench/README.md`, Compiler flags). The rows on OCaml with
flambda, on OxCaml and in EverParse C were not counted at this commit. The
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
| wire.rust selected outputs | 66.1 / 23.6 | 66.4 / 17.3 | 65.1 / 24.4 | 65.0 / 15.7 |
| wire.rust, linked headers | 69.0 / 23.9 | 68.9 / 17.8 | 67.3 / 24.4 | 67.5 / 14.8 |
| smoltcp 0.14 | 82.1 / 30.4 | 82.3 / 22.7 | 80.8 / 30.5 | 80.4 / 16.9 |
| pnet_packet 0.35 | 114 / 32.7 | 114 / 25.9 | 110 / 32.6 | 110 / 21.7 |
| etherparse 0.21 | 129 / 32.4 | 129 / 26.5 | 126 / 32.8 | 126 / 21.1 |
| wire.ocaml View.check/view, linked headers | 196 / 52.0 | 197 / 45.5 | 194 / 55.0 | 194 / 39.7 |
| wire.ocaml fold, selected fields | 341 / 84.1 | 342 / 77.3 | 330 / 84.7 | 330 / 65.4 |
| Wire.Codec check/read, linked headers | 727 / 136 | 727 / 130 | 714 / 137 | 714 / 115 |
| Wire.Codec stack check/sub/read | 1692 / 337 | 1692 / 336 | 1645 / 336 | 1644 / 312 |
| Wire.Codec stack decode | 1894 / 425 | 1893 / 398 | 1952 / 454 | 1950 / 414 |

Every row gave checksum `886803207481188` on both `fixed64` corpora and
`836859001324973` on both `mix128` corpora. A row spends the same
instructions on the random and the sorted order of a family; the sorted
order saves cycles where the branches on the kind of packet predict. The
five counts of a row spread over at most 2.4% of its instructions on this
host, so a difference of a few instructions between two rows is within
that spread.
