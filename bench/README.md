# Wire Benchmarks

All benchmarks derive from the same Wire DSL definition. The field-level
demo benchmark (`bench/demo/`) compares three tiers:

1. **Pure OCaml.** `Wire.View` checks the record, then reads or writes the
   field in place, with no copy.
2. **EverParse C.** The verified C validator EverParse generates extracts
   the fields in a C loop.
3. **OCaml->C FFI.** OCaml calls the EverParse C validator.

The application benchmarks (`bench/clcw/`, `bench/routing/`, `bench/gateway/`)
compare two tiers: Pure OCaml vs EverParse C. `bench/rust/` and `bench/apps/`
compare the OCaml, OxCaml and Rust code generators across languages.

Metrics: ns/op, allocation (words), ratio vs C, throughput.

The C validator checks the schema as it extracts fields, and so does the OCaml
row: `View.check` runs every check of the record once, then
`View.get` reads the requested field from the view with no check of its
own.

## Rules

- **No hand-written C parsers.** All field extraction in C must go through
  EverParse-generated validators using the default `<Name>_Fields` visitor:
  stack-allocate `<Name>Fields`, pass `(WIRECTX *)&ctx` to the validator,
  read named struct members. No manual bitfield manipulation, no index
  arrays, no hand-rolled `WIRECTX`.
- Both tiers must operate on the same data and produce the same results.
- **Loops are what a user writes.** Every optimisation lives in the code
  generator or the runtime, never in the harness: plain checked indexing,
  no `unsafe_get`, masks, hand unboxing, inlining attributes or intrinsics,
  and SIMD only through an API the generator emits. The rows of one
  workload in one language share one loop shape and differ only in the API
  they call; a crate row calls the crate as its documentation shows. A
  harness trick is a defect: its win belongs in the generator.

## Field-level codec (`bench/demo/`)

Per-field read/write performance across all Wire DSL constructs:

- Integer types: uint8, uint16be, uint32be, uint64be
- Bitfields: bf_uint8, bf_uint16be, bf_uint32be
- Type combinators: `bit`, `map`, `lookup`, `enum`, and a field's `~where`
- Nested protocols: 3-layer Ethernet->IPv4->TCP traversal
- Real protocols: CLCW (CCSDS), TCP/IP

```
make bench-demo           # requires EverParse (everparse-3d.exe in PATH)
```

## Application benchmarks

Throughput on realistic workloads. The C loop calls the EverParse validator for
field extraction, then runs application logic. The OCaml loop does the same
work with `View.check` per header and `View.get` per field, and writes each header with `Codec.encode`.

| Target | Scenario | Protocols |
|---|---|---|
| `make bench-routing` | APID demux (10M variable-size packets) | Space Packet |
| `make bench-gateway` | TM frame reassembly (1M frames) | TMFrame + Space Packet |
| `make bench-clcw` | COP-1 CLCW polling (1M words, polled 10M times) | CLCW |

Each workload lives in `<app>_workload.ml` in its directory, with no C, so
that the cross-language rows below run the same code.

## Cross-language applications (`bench/apps/`)

Four workloads on OCaml, on OCaml with flambda, on OxCaml, in Rust, and
over released crates that read and write the same headers, each pass over
the whole input its generator writes: the routing and gateway workloads of
`bench/routing` and `bench/gateway`, frame loss, a ground station's count of
the frames it missed, over the gateway input, and ITCH. Routing and gateway
have a reading side, what a ground station does with the stream, and a
writing side, what the spacecraft or a relay does to produce it; frame loss
only reads, and ITCH writes its orders as it reads
([below](#itch-a-market-data-handler-per-message-benchitch)):

| Workload | Input | Work per item | Result |
|---|---|---|---|
| `routing` | a stream of 10M whole space packets of 14 to 262 bytes back to back, then one the end of the capture cuts | read the APID and the data length, count the APID's route, skip the packet; stop at the truncated packet | the four route counts |
| `routing_write` | the same packets | read APID and data length, then write the packet's header at the same offset of an output buffer with the next sequence count of its route: the forwarding rewrite of a router that re-numbers each route's packets | FNV-1a hash of the output |
| `gateway` | 1M TM frames of 1115 bytes, 1 in 64 idle (first header pointer 0x7FE, no packet starts in it), the master channel frame count skipping one every 1000 frames | read the frame's VCID and first header pointer, then the APID and sequence count of each 70-byte packet starting in it; fold them into an FNV-1a hash | the hash |
| `gateway_write` | none, 1M frames out | build each frame from a packet stream: write its primary header (VCID, master and virtual channel counts, first header pointer), then the header of each 70-byte packet starting in it, laid out as the `gateway` input without its idle frames | FNV-1a hash of the output |
| `frame_loss` | the `gateway` frames, each in a slot of 1115 bytes | read the master channel frame count, count the frame when it is not one past the frame's before, modulo 256 (`Space.frame_loss`, a `Wire.Reduce.count` with `Expr.previous`) | the frames lost, 999 on 1M frames |
| `itch` | 10M Nasdaq TotalView-ITCH 5.0 messages of one trading day, 3000 stocks | check the message, update the order book, write an OUCH 4.2 Enter Order on an execution of a watched stock; timed per pass and per message | the day's counts, the hashes of the book and of the orders |

| Row | Implementation | API |
|---|---|---|
| `Wire.Codec` | the OCaml workload (OCaml 5, OxCaml) | Frame loss: `View.reduce ~stride:1115` of `Space.frame_loss`. Routing: `View.iter` of `Space.whole_packet_codec`, the header then the data field, handing `f` the APID. Gateway: `View.check` per header, then `View.get` per field. Writing: `Codec.encode` of the default header with the fields that vary, one call per header |
| `wire.ocaml` | generated OCaml, the module `Wire_ocaml.make` declares for `Space.packet_codec`, `Space.whole_packet_codec` (with `~folds`, the APID) and `Space.tm_frame_codec` (with `~reduces`, the reduction `frame_loss`): default target on OCaml 5, ``~target:`OxCaml`` on OxCaml | Frame loss: `frame_loss ~stride:1115 buf`. Routing: `iter buf ~f` of the whole-packet module. Gateway: `check buf ~off` per frame header, the check of a codec of constant size, which takes no window, then an accessor per field, and `packets_hash ~stride:70 ~off ~len ~init buf` of the space packet module (with `~reduces`) over the frame's packets. Writing: `encode` of a record built per header, which tests each bitfield's range |
| `wire.rust` | generated Rust, the module `Wire_rust.make` declares for the same codecs (with `~folds` and `~reduces`) | Frame loss: `frame_loss(buf, Records::Slots(1115), None)`. Routing: `for_each(buf, Records::BackToBack, None, f)` of the whole-packet module. Gateway: `check(buf, off)` and `get` per frame header, then an accessor per field, and `packets_hash(&buf[off..end], Records::Slots(70), Some(hash))` over the frame's packets. Writing: `encode` of a `Record` literal per header |
| `spacepackets` 0.19 (routing, gateway packets) | hand-written, zerocopy-based | `SpHeader::from_be_bytes`, then `apid()`, `data_len()`, `seq_count()`. Writing: `SpHeader::new_from_fields`, then `write_to_slice` |
| `ccsds_primary_header` 0.15 (routing) | hand-written | `PrimaryHeader::from_slice`, then `control.apid()` and `length.length_field()`. Writing: the setters of its three words, then their bytes |
| `gaia-ccsds-c2a` 1.2 (routing) | `modular-bitfield` structs over zerocopy | `PrimaryHeader` through `LayoutVerified::new_unaligned_from_prefix`, as its `SpacePacket` reads it. Writing: the `with_<field>` builders, then `into_bytes` |
| `deku` 0.21 (routing, gateway packets) | generated by its `DekuRead` and `DekuWrite` derives from a description of the header (`cargo/src/deku_space.rs`), the one deku's own benchmarks write | `SpacePacket::from_bytes`, then the fields `apid`, `length`, `seq_count`. Writing: the struct, then `to_slice` |
| `binrw` 0.15 (routing, gateway packets) | generated by its `#[binrw]` derive from a description of the header (`cargo/src/binrw_space.rs`), its two bit-field words through modular-bitfield 0.13 with `map` | `BinRead::read` from a `Cursor`, then `id.apid()`, `length`, `sequence.seq_count()`. Writing: the struct, its words built by the `with_<field>` builders, then `BinWrite::write` to a `Cursor` |
| `chronus-gateway` 1.0.0-rc.1 (gateway frames, frame loss) | hand-written | `TmFrameHeader::parse`, then `mc_frame_count` for frame loss, with `spacepackets`, `deku` or `binrw` for the packets of gateway. Writing: `TmFrameHeader::to_bytes`, the header parsed once and its fields set per frame, as the type is `#[non_exhaustive]` |
| `itchy` 0.3.4 (ITCH) | nom-based | `MessageStream::from_reader`, then a match on `Message::body`; the orders through the generated OUCH module |

The `Wire.Codec` rows run `Routing_workload.route`,
`Gateway_workload.checksum`, the code the EverParse comparisons time, and
`Gateway_workload.frame_loss`, and on the writing side
`Routing_workload.restamp` and `Gateway_workload.frame`. The other rows run
the same application logic, written as a user of each library writes it,
with plain checked indexing, and every row gives the same result. A loop
over many records whose work is an expression of their fields is a
reduction, which the generators compile: frame loss, the frames in slots of
1115 bytes, and the gateway hash of the packets of each frame, in slots of 70
bytes from the offset its header gives (`Gateway_workload.packets_hash`,
handed the hash so far as `~init`). The `Wire.Codec` gateway row checks each
packet header instead, as the interpreter would evaluate the reduction's
step per packet, which costs more than its loop. A loop over records back
to back is the codec's fold, or its iter where the state lives in the
caller's references: routing, the whole
packets of the stream from offset 0, each where the one before ends, which
a crate row walks by reading each header and skipping the data field it
gives. The route table is an argument of every routing row.
`bench/apps/loops.ml` writes the loops over the generated OCaml, the same
source for OCaml 5 and for OxCaml.
`bench/apps/cargo/src/main.rs` writes them over the generated Rust, whose
`check` checks a header once before its accessors read it, and over the
crates; the crate rows of a workload share one loop and differ only in the
header reader and writer they call, as the generated row does where it
checks each header.
No EverParse row runs here: those stay in `make bench-routing` and
`bench-gateway`.

Crates: `spacepackets`, `ccsds_primary_header` and `gaia-ccsds-c2a` read
and write the space packet primary header, and so do `deku` and `binrw`
from a description of it; `chronus-gateway` the CCSDS TM transfer frame
primary header (CCSDS 132.0), with `spacepackets`, `deku` or `binrw` for
the packets it carries. Each crate row
reads exactly the fields the other rows read, through the crate's own
types. `chronus-gateway` is a gateway application whose library pulls in
its server's dependencies (tokio, axum and more): it takes `cargo/Cargo.lock`
from 27 packages to 188, of which 131 come from it and 27 from
`gaia-ccsds-c2a`. Not used: `ccsds` 0.1.0-beta.25 decodes the AOS (CCSDS
732.0) VCDU header, whose layout differs from a TM frame's, and
`spacepackets` 0.19 decodes USLP frames and keeps the operational control
field as a raw `u32`.

Timing and reporting are those of `bench/rust`: one warm-up pass, which gives
the result, then the timed passes, each reading the wall clock and the
process CPU time (`getrusage`) around the call, in `Bench_lib.measure` on the
OCaml side and in `bench/rust/cargo/src/timing.rs` on the Rust side; the
report prints a table per workload and fails unless every row agrees. Each
row runs in a process of its own (`bench/rows.sh`: the harness lists its
rows with `--list`, then runs each by name), so no row starts on the heap,
the caches or the gigabytes of address space the rows before it touched.
The cargo project has the release profile of `bench/rust/cargo`, and
`cargo/Cargo.lock` pins the crates.

```
make bench-apps-rust      # needs cargo; fetches the crates the first time
```

Instructions / cycles per item, the median of five runs of `make
bench-apps-count BENCH_SWITCHES=oxcaml:5.4.0-ox9 BENCH_APPS_COUNT=1000000`,
on inputs of 1,000,000 items. The host is an ARM64 Mac (Apple M5 Max, 18
cores), and its load average stayed between 1.7 and 7.4 before and after
each run, with no other build, prover or benchmark running. The OCaml rows
build with OCaml 5.4.1 and `-inline 50` and with OxCaml 5.4.0+ox (switch
`5.4.0-ox9`) and `-O4`, each on every unit as [the sweep](#compiler-flags)
picks them. The Rust rows build with rustc 1.94.1 and the crates
`cargo/Cargo.lock` pins. OCaml with flambda is not counted. `bench/count.sh`
runs the row alone with 1 and with 21 timed passes, each after the warm-up
pass, and divides the difference by 20 passes, which cancels starting the
process, the input read, the output allocation and the warm-up pass; it
fails unless both runs print the row's `RESULT` line with the same result
and the counters read some instructions. The cycles move with the load and
the core a row lands on, the instructions do not.

| Row | routing | gateway | frame_loss | routing_write | gateway_write |
| --- | ---: | ---: | ---: | ---: | ---: |
| wire.rust | 26.0 / 11.3 | 457 / 128 | 5.7 / 15.2 | 41.1 / 16.3 | 321 / 61.1 |
| spacepackets 0.19 | 22.0 / 11.3 | - | - | 43.3 / 17.8 | - |
| ccsds_primary_header 0.15 | 22.0 / 11.3 | - | - | 40.0 / 15.8 | - |
| gaia-ccsds-c2a 1.2 | 19.0 / 10.3 | - | - | 43.0 / 17.0 | - |
| chronus-gateway 1.0.0-rc.1 + spacepackets 0.19 | - | 355 / 128 | 5.5 / 14.6 | - | 352 / 60.3 |
| wire.ocaml, OxCaml target | 34.5 / 11.6 | 628 / 190 | 3.6 / 15.1 | 80.1 / 18.3 | 579 / 62.9 |
| wire.ocaml, OCaml | 89.0 / 19.9 | 1091 / 193 | 24.1 / 26.0 | 169 / 28.0 | 1604 / 178 |
| Wire.Codec, OxCaml | 255 / 30.9 | 2792 / 397 | 503 / 264 | 483 / 60.9 | 5076 / 677 |
| Wire.Codec, OCaml | 312 / 37.9 | 3039 / 483 | 763 / 534 | 554 / 77.3 | 6029 / 902 |

Outside `frame_loss`, the five counts of a row spread over at most 4% of its
median instructions and 44% of its median cycles, but for one count of 123
cycles on the `gateway_write` row of the OxCaml target, whose other four lie
between 62.5 and 63.2. A `frame_loss` row spends a few instructions per
frame, so its count moves most. The five runs of the OxCaml row spread from
3.4 to 7.0, those of `wire.rust` from 5.6 to 7.9, and those of
`chronus-gateway` from 4.9 to 5.6. Each frame's byte lies 1115 bytes after
the last, on a cache line of its own, and the Rust rows and the OxCaml row
spend 13 to 18 cycles a frame. The OxCaml row reads sixteen frames per NEON
register (below). Its loop, read from `objdump -d`, is 110 instructions per
32 frames, 3.44 a frame. Four frames in 32-bit lanes run 62 per 8 frames,
7.75 a frame, and the scalar loop the generator writes without `~simd` 47
per 4 frames, 11.75 a frame.

The `routing_write` and `gateway_write` cells of the `wire.ocaml` rows count
the loops of `bench/apps/loops.ml`, which write each header with `encode` of
a record. On OxCaml the record's fields are immediates `@ local`, and
`encode` costs what the labelled `write` it calls costs; on OCaml 5.4.1 the
record is allocated
([docs/execution.md](../docs/execution.md#generated-code)).

Every row gave `(hk=400000 sci=350000 diag=200000 idle=50000)` on routing,
`4525777582781931548` on gateway and 999 on frame_loss, and wrote buffers
hashing to `59a27029ac2e0ce8` (routing) and `42b48f14215237fe` (gateway).
The inputs hold one of each kind of anomaly the readers test for, so every
row takes each branch. The routing stream ends in a truncated packet, where
the reader stops and the writer wraps to offset 0. One gateway frame in 64
is idle, and the master channel frame count skips one every 1000 frames.

The `deku` and `binrw` rows (deku 0.21.0, binrw 0.15.2 and
modular-bitfield 0.13.1, as `cargo/Cargo.lock` pins them) were counted
later, with the other Rust rows of the workloads they run, on inputs of
100,000 items (`make bench-apps-count` with its default
`BENCH_APPS_COUNT`): five rounds, each running every row in turn, and the
median of the five. The load average was 16.9 to 24.1 before and after
each round, so the cycles are higher than in the table above. The
instructions of the crate rows in both tables differ by at most 5%; the
`wire.rust` gateway row, whose loop calls the reduction `packets_hash` since
the table above was counted, spends 347 instead of 457. Every row gave the
same result on each workload.

| Row | routing | gateway | routing_write | gateway_write |
| --- | ---: | ---: | ---: | ---: |
| wire.rust | 26.3 / 12.6 | 347 / 131 | 41.8 / 16.6 | 321 / 62.9 |
| spacepackets 0.19 | 22.7 / 11.9 | - | 43.6 / 18.1 | - |
| ccsds_primary_header 0.15 | 23.0 / 12.0 | - | 40.4 / 17.1 | - |
| gaia-ccsds-c2a 1.2 | 19.5 / 10.1 | - | 43.6 / 16.4 | - |
| deku 0.21 | 145 / 42.6 | - | 368 / 67.7 | - |
| binrw 0.15 | 26.6 / 11.8 | - | 192 / 31.4 | - |
| chronus-gateway 1.0.0-rc.1 + spacepackets 0.19 | - | 361 / 135 | - | 356 / 67.4 |
| chronus-gateway 1.0.0-rc.1 + deku 0.21 | - | 659 / 151 | - | 3399 / 504 |
| chronus-gateway 1.0.0-rc.1 + binrw 0.15 | - | 461 / 128 | - | 1854 / 328 |

Both crates spend more instructions than every hand-written crate on
every workload. On cycles, the `binrw` rows come close to the best crate
on routing and gateway: their five counts overlap those of `gaia-ccsds-c2a`
(10.4 to 12.3 against 10.1 to 14.2) and of `chronus-gateway` with
`spacepackets` (121 to 135 against 129 to 136).

The released crates are the reference these rows aim to beat. Against the
crate row with the fewest instructions on each workload, the OxCaml
`wire.ocaml` row spends 1.6 to 2.0 times the instructions on routing and
gateway, and 0.65 times on `frame_loss`, where its loop is the reduction's
SIMD lanes, and 0.55 times on ITCH
([below](#itch-a-market-data-handler-per-message-benchitch)). On cycles, a
crate row spends fewer than the OxCaml row on every workload. On
`frame_loss` the medians are 14.6 for `chronus-gateway` and 15.1 for the
OxCaml row, and the five counts of the two rows overlap; on `gateway_write`
they are 60.3 and 62.9. The counts below are those of the table above, so a
change of a few instructions per item is read from the loop, not from the
count. The loop lengths are read from `objdump -d` of the binaries that run
counts, `_build/oxcaml/default/bench/apps/bench.exe` (`-O4`) and
`bench/apps/cargo/target/release/wire-bench-apps`, with the Rust rebuilt
once with line tables (`CARGO_PROFILE_RELEASE_DEBUG=line-tables-only`, the
same code) to find each row's inlined loop. A loop length counts the
instructions on the path a well-formed item takes:

| Workload | Crate row | Instructions per item, crate / OxCaml | Loop, crate / OxCaml |
| --- | --- | ---: | ---: |
| `routing` | `gaia-ccsds-c2a` 1.2 | 19.0 / 34.5 | 19 / 33 and 36 by turns |
| `routing_write` | `ccsds_primary_header` 0.15 | 40.0 / 80.1 | 40 / 80 |
| `gateway` | `chronus-gateway` + `spacepackets` | 355 / 628 per frame | 22 / 39 per packet |
| `gateway_write` | `chronus-gateway` + `spacepackets` | 352 / 579 per frame | 21 / 34 per packet |
| `frame_loss` | `chronus-gateway` | 5.5 / 3.6 | 5.5 / 3.44 |

Each instruction the OxCaml loop runs beyond the crate's falls in one of
four kinds: what `Wire_ocaml` generates, what the harness writes, what the
compiler does with both, and what the OCaml 5 runtime asks of every loop
(a safepoint poll, a barrier before a store to a mutable block). The
generated reads and writes are not where the gap is: each field is one
load, a swap and a mask, or one merged store, as in the crates. The harness
loops match the Rust rows. The gateway loops take the packet size from the
module's `fixed_size`, a constant, as the Rust rows take
`space_packet::SIZE + 64`. The rest is the compiler and the runtime, with
the open OxCaml issue of each compiler item where one exists:

| Workload | Instructions per item beyond the crate's loop, and the issue |
| --- | --- |
| `routing` | the APID read with a 32-bit `ldrsw`, then `rev`, `asr` and a mask, where the crate loads its two bytes and masks one, 1; the APID tagged for its index into the table (`orr`, `add`), 2: tagging; the 11-bit APID's index into the 2048-entry table checked against the length read from the table's header (`ldur`, `lsl`, `lsr`, `cmp`, `b.hs`), 5: oxcaml/oxcaml#2436; the data length read with `ldursw`, `rev` and a mask where the crate uses `ldrh` and `rev16`, 1; the bytes left after the header computed for the data field's test (`sub`, `sub`), then the next offset tested against the last one a header fits at, which is the header's bound test, with an extra `b` on the back edge, where the crate tests the end of the data field and the next header, 3: oxcaml/oxcaml#8177 for the `b`; the count's address computed apart, 1, and the `dmb ishld` before its store, 1: the runtime; the poll (`ldr`, `cmp`, `b.ls`), 3 every second packet: the runtime |
| `routing_write` | the route table address reloaded (`adrp`, `add`, `ldr`), 3: oxcaml/oxcaml#8175; the 11-bit APID's index into the 2048-entry table checked, 3: oxcaml/oxcaml#2436; the offset untagged, then added to the buffer for the loads, 2: oxcaml/oxcaml#8171; the frame test of `check` on a signed offset, with `length - size` computed again, 5: oxcaml/oxcaml#8175 for the subtraction; the APID tagged, 1; an extra `b` on the back edge, 1: oxcaml/oxcaml#8177; the poll, 3, and the `dmb ishld` before the count's store, 1: the runtime; the output's length read again for each write's frame test (`ldur`, `lsl`, `lsr`, `lsl`, `sub`, `add`, `ldrb`, `sub`), 8, and that test, with `off < 0` tested again after the read's check of the same offset, 4: oxcaml/oxcaml#8175 and oxcaml/oxcaml#8182; the range test of the APID and the sequence count, which LLVM proves, 5: oxcaml/oxcaml#2436; the 32-bit store's swap as `rev x` then `asr #32`, 1, and `uxth` after `rev16`, 1: oxcaml/oxcaml#8184; the data length tagged then untagged for its store, 3: oxcaml/oxcaml#8173; the APID and the count untagged for the header word, 2: tagging |
| `gateway` | per packet, the FNV prime and basis rebuilt by `mov`/`movk`, 8: oxcaml/oxcaml#8183 and oxcaml/oxcaml#8175; the `ok` flag of the `while` taken through `cset` and `cbnz` twice, 4: oxcaml/oxcaml#8762; the `or #1` of `hash_int` on a tagged `int`, 2: oxcaml/oxcaml#8546; the poll, 3: the runtime |
| `gateway_write` | per packet, the range test of the APID and the count the loop masks, 5: oxcaml/oxcaml#2436; the 32-bit store's swap, 1: oxcaml/oxcaml#8184; APID and count masked and untagged from the tagged packet number, 4: tagging; `off + 70` and the frame end recomputed, 1: oxcaml/oxcaml#8175; the poll, 3: the runtime. Per frame, the range test of the four computed header fields `encode` makes, 8: oxcaml/oxcaml#2436 |
| `frame_loss` | none: the loop runs fewer instructions than the crate's. Per 32 frames, 110: each frame's byte loaded (`ldrsb`) and put in its lane (`mov.b`, `fmov` for the first of a register), 2 a frame; per register of 16, the offset untagged (`add`, `asr`), three bases four frames apart (two `add`s each, 4 times 1115 does not fit one immediate) and each added to the buffer (`add`), 12, as the loads take 1115 times 0 to 3 as their offset; `ext`, `add`, `cmeq` and `sub` on the lanes, 4, and the offset advanced by two `add`s; per two registers, a `mov.16b` for each carried register the register allocator adds, 2, the bound (`add`, `cmp`, `b.gt`, and a `mov` of the group count), the poll and the back edge, 8 |

Frame loss is the one workload where the per-record logic is data the
generator compiles, `Space.frame_loss`, a `Wire.Reduce.count` with
`Expr.previous`: the module `Wire_ocaml` writes with `~simd:true` loads the
master channel frame count of sixteen frames into the byte lanes of a NEON
register with `Vec.gather8`, compares each with the lane before
(`Vec.before8`) plus one, modulo 256 as the byte lanes compute, and
subtracts the comparison's mask from a lane accumulator, summed once per
block of 255 registers. That loop runs 3.44 instructions a frame against
7.75 for four frames in 32-bit lanes and 11.75 for the scalar loop over the
fold's walk, below the generated Rust's loop and the crate's, which LLVM
compiles alike: 11 instructions per 2 frames, 5.5 a frame, one byte load per
frame and the compare, the increment and the advance around it. Two thirds
of the lane loop is the strided loads and their lane inserts, which a load
into a lane that advances its address (`ld1 {v.b}[k], [x], x`) would fuse,
and OxCaml has no builtin for it.

On routing, LLVM reads `gaia-ccsds-c2a`'s `PrimaryHeader` with two `ldrb`
for the APID and one `ldrh` and `rev16` for the data length. The APID has
11 bits, so it indexes the 2048-entry route table unchecked, and one check
is left, `cmp x0, #0x3`, on the route. The OxCaml loop reads each field with
a 32-bit load, a `rev` and a mask, and tags the APID for its index into the
table. It checks both array indices and puts a `dmb ishld` before the
count's `int array` store. It polls for a safepoint every second packet. The
chain from one packet's offset to the next is five dependent instructions
in `gaia-ccsds-c2a` (`add`, `ldrh`, `rev16`, `add`, `add`). In OxCaml it is
six (`add`, `ldursw`, `rev`, `and #0xffff`, `add`, `add`), on an untagged
offset. The cycles are close, 11.6 per packet against 10.3. `spacepackets`
and `ccsds_primary_header` compile to the same loop of 22 instructions. It
reads the data length with `ldrh`, `rev` and `lsr`, six instructions on the
same chain, and merges a 32-bit load with that 16-bit one by `orr` for the
APID.

On writing, the crates never branch on a field's value:
`ccsds_primary_header`'s setters and `chronus-gateway`'s
`TmFrameHeader::to_bytes` mask each field (`seq_count & 0x3FFF`), and
`spacepackets`' `u11::new` and `u14::new` assert, which LLVM proves cannot
fire, so no range branch is left in their loops. The generated OCaml checks
a value against its field's width wherever the compiler cannot prove it
fits: on `gateway_write`, every field of the frame header `encode` takes; on
`routing_write`, the
APID and the sequence count, where LLVM proves the `[u16; 4]` counts stay
below 2^14 and drops `ccsds_primary_header`'s mask. Per packet of
`gateway_write`, `spacepackets` stores the data length from a register set
before the loop and addresses both stores from one base, where OxCaml stores
the constant data length with `orr` and `strh`, computes the second store's
address from the tagged offset, masks and untags the APID and count from the
tagged packet number, and polls.
Stock OCaml assembles the 32-bit word on tagged integers, with a `sxtw` on each
side of the `rev` that does nothing (`sxtw x3, w2`, `rev w4, w3`,
`sxtw x5, w4`, `str w5`), where OxCaml builds it untagged. `Wire.Codec`
writes a header with `Codec.encode` of a record. These headers are at most 6 bytes, so no row stores a 64-bit word: the
generated writes are `str w` and `strh`, and the only `dmb ishld` OxCaml puts
in a write loop is the one before the per-route sequence count's `int array`
store of `routing_write`.

On gateway, each packet costs OxCaml 39 instructions against 22: it builds
the two 64-bit constants each `hash_int` multiplies and adds with again with `mov` and `movk`
pairs inside the loop, 8 instructions per packet, and a `hash_int` on a
tagged `int` is `eor`, `orr #1` and `madd`, where LLVM's is `eor` and `mul`
with the 63-bit mask moved out to once per frame; the loop's `ok` flag goes
through `cset` and `cbnz`.

Every hash the workloads compute (the gateway checksum and the hash of a
written buffer) is FNV-1a modulo 2^63: OCaml's native `int`, whose
products wrap modulo 2^63, and in Rust and C a 64-bit word masked to its
low 63 bits after each product, so every row agrees. A 64-bit hash would be
an `int64` in OCaml, boxed wherever it crosses a call the compiler leaves
out of line, which measures the language's `int64` rather than the codec.

`BENCH_APPS_PACKETS`, `BENCH_APPS_FRAMES` and `BENCH_APPS_MESSAGES` size
the inputs (`BENCH_APPS_COUNT` and `BENCH_APPS_COUNT_MESSAGES` those `make
bench-apps-count` counts on), `BENCH_APPS_RUNS` the number of timed passes,
and `FLAMBDA_SWITCH`
and `OXCAML_SWITCH` name the switches of OCaml with flambda and of OxCaml,
as for `make bench-rust`. Each harness runs a
workload's writing side with `write` (frame loss has none, and lists no
row), and runs only the row a last argument
names exactly, failing when no row has that name, or prints its row names
with `--list`: `bench.exe (run | write) FILE ITEMS RUNS [ROW | --list]` or
`wire-bench-apps [run | write] FILE ITEMS RUNS [ROW | --list]`.
`make bench-apps-count` runs `bench/count.sh` on each row the harnesses
list, with the row's exact name.

### ITCH: a market-data handler, per message (`bench/itch`)

The latency-sensitive workload: a market-data handler turning a Nasdaq
TotalView-ITCH 5.0 feed around, message by message, as a trading desk does,
where a packet answered in under 100 ns is what it takes to compete. For
each message, every row checks it, dispatches on its type and updates an
order book: the side, price, shares and stock locate of each resting order
by order reference, the stock each locate names from its Stock Directory,
and on each execution (Order Executed, or with Price) of a watched stock,
one locate in eight, an OUCH 4.2 Enter Order on the other side, written into
a ring of 4096 orders. The result is the day's counts and the FNV-1a hashes
of the book, slot by slot, and of the ring, which every row gives.

The codecs are `Itch.codec` and `Ouch.enter_order` (`examples/finance`):
ten ITCH 5.0 messages (S, R, A, F, E, C, X, D, U, P), each framed in the
2-byte length of Nasdaq's binary files, a union on the type byte, which
projects to one 3D casetype, and a constraint holding the length to the size
of the message its type names. The input is `Itch_workload.generate`, one
trading day of 3000 stocks: their Stock Directories, then adds (42%),
deletes (32%), replaces (8%), executions (13%, above a real day's 2 to 3% so
that orders go out often), cancels (3%) and trades (2%), at most 30,000
orders resting. No Nasdaq sample stands in for it: the files of
emi.nasdaq.com are a day of the whole market, 4.8 GB compressed for
`01302019.NASDAQ_ITCH50.gz`, and hold the types `Itch.codec` does not
decode (H, L, I and others).

The book is the same open-addressing table of 2^17 slots in every row. It
probes linearly from a multiplicative hash of the order reference and
deletes by backward shift, with one column per field, as wide as the field
in every row (an 8-byte key, a 1-byte used flag and side, a 4-byte price and
shares, a 2-byte locate), 20 bytes a slot: Bigarrays in the OCaml rows, `Vec`s
in the Rust ones. The OCaml rows share `Itch_workload`, the Rust rows
`cargo/src/market.rs`, and a row differs only in how it reads a message and
writes an order:

| Row | API |
|---|---|
| `Wire.Codec` | `View.iter` of `Itch.codec` over `Itch.f_message`, whose case it matches, and `Codec.encode` of an `Ouch.enter_order` record |
| `wire.ocaml` | the generated `iter`, which hands `f` the case of each message (a variant of the views of the cases), the accessors of the case's view, and `encode` of the generated OUCH module |
| `wire.rust` | `for_each(buf, Records::BackToBack, None, f)`, which hands `f` the case of each message, the accessors, and `encode` of an `ouch::Record` |
| `itchy 0.3.4 + wire.rust OUCH` | `itchy::MessageStream::from_reader` over the bytes, as its documentation reads a file, matching `Message::body`, and the generated OUCH `encode` |

`itchy` 0.3.4 is the most used crate that parses ITCH 5.0 (138k downloads,
43k recent, where `itch5` and `lunary` have under 200); `cargo/Cargo.lock`
pins it. No released crate writes OUCH 4.2 (`ouch_model` and `slouch` are
OUCH 5.0), so its row writes the orders with the generated module. `itchy`
skips the length field: it reads a message by its type byte alone, and
panics on a type it does not know, where `Itch.codec` refuses a frame whose
length disagrees with its type.

The messages lie back to back, so every row but `itchy` walks them with
the codec's iteration, which owns the loop; `itchy` walks them with its
`MessageStream`. Each row runs the timed passes of the other workloads,
which give its throughput, then one pass more that reads the monotonic clock
around the handling of each message, in the function the iteration calls
for it or in the body of the `MessageStream` loop, so a message's check is
outside the stamp in every row (`Bench_lib.measure_latency`, `measure_latency` in
`bench/rust/cargo/src/timing.rs`), the clock Rust's `Instant` reads
(`CLOCK_UPTIME_RAW` on macOS, `CLOCK_MONOTONIC` elsewhere), from OCaml
through a stub that allocates nothing. Its `LATENCY` line has the median,
p99, p99.9, max and mean nanoseconds per message, and the clock's floor, the
median of two reads with nothing between them. On Apple silicon the clock
ticks every 41.67 ns, so a median or a p99 is a multiple of a tick and only
the mean resolves below one; `bench/count.sh` runs a row with 1 and 21 timed
passes, so the stamped pass cancels and its instructions are the handler's.

Measured on the ARM64 macOS host of the tables above. The latency is that
of 10M messages and 21 timed passes, each row in a process of its own, in
one run of `make bench-apps-rust BENCH_SWITCHES=oxcaml:5.4.0-ox9` under a
load average of 1.4 to 3.1. The instructions and cycles per message are those
`bench/count.sh` gives on 1M messages, in the five counts of the application
table (`make bench-apps-count`). OCaml with flambda is not measured.

| Row | median ns | p99 ns | p99.9 ns | best CPU ns/message (throughput) | instructions / cycles per message |
| --- | ---: | ---: | ---: | ---: | ---: |
| wire.rust | 0 | 42 | 42 | 12.6 | 122 / 47.2 |
| itchy 0.3.4 + wire.rust OUCH | 0 | 42 | 42 | 21.0 | 361 / 83.5 |
| wire.ocaml, OCaml 5.4.1 | 41 | 84 | 125 | 24.7 | 254 / 101 |
| wire.ocaml, OxCaml target | 42 | 125 | 209 | 27.4 | 201 / 119 |
| Wire.Codec, OCaml 5.4.1 | 42 | 208 | 250 | 202 | 5205 / 889 |
| Wire.Codec, OxCaml | 42 | 167 | 250 | 195 | 4702 / 935 |

Every row gave `messages=10000000 events=6 live=29998
book=1054d269ccb98f54 orders=151232 out=0dcfd2997b34bf1b trades=200292
volume=73139011` on the 10M messages, and `messages=1000000 events=6
live=27122 book=37dc572f5cb3a809 orders=15270 out=3a9780dc208a9849
trades=20065 volume=7314430` on the 1M messages counted. The clock's floor
read 0 on every row. A median of 41 or 42 ns is one tick. A median of 0
means that the two stamps around most messages read the same tick: the
generated Rust and `itchy` handle the median message between two ticks of
the clock, and the generated OCaml on both compilers and `Wire.Codec` across
one, under the 100 ns of the reference. The maxima (21 to 145 µs per row)
and the means they pull up (15 to 42 ns) are not reported here.

The generated Rust spends 3.0 times fewer instructions per message than
`itchy`, which copies each 8 KiB of the stream into its own buffer, parses
with nom, builds a `Message` of 72 bytes and validates each alpha field as
UTF-8. The generated OCaml spends 2.1 times the generated Rust's
instructions on OCaml 5.4.1 and 1.65 times on OxCaml. `Wire.Codec` spends 39
to 43 times as many: `View.get`
of a union decodes the case into an OCaml record, its stock a fresh string
and its order reference a boxed `int64`, where the generated module's
accessors read the view in place. Against `itchy`, the generated module
spends 0.55 times the instructions and 1.4 times the cycles on OxCaml, and
0.70 times the instructions and 1.2 times the cycles on OCaml 5.4.1: the
OxCaml row runs fewer instructions than the OCaml one and more cycles, 119
against 101.

The extra cycles are the stores'. OCaml 5's memory model orders a store to a
mutable field or an array element after the loads before it. On arm64,
OxCaml 5.4.0+ox emits that as a `dmb ishld` before the `str`, where OCaml
5.4.1 on macOS emits a store-release `stlr`
([ocaml/ocaml#14074](https://github.com/ocaml/ocaml/pull/14074); for OxCaml,
the draft [oxcaml/oxcaml#7790](https://github.com/oxcaml/oxcaml/pull/7790)).
A `dmb ishld` holds every later load until the earlier ones complete, so a
store into the book, after probes that miss the cache, keeps the next
message's loads from overlapping them. Counted as above on copies of the
binaries, five runs each, interleaved, at a load average of 2.3 to 3.3, the
OxCaml row spends 120.6 cycles per message; with each `dmb ishld; str`
rewritten to `add x16; stlr`, the same number of instructions, 98.9; with the
barriers removed, 67.5. The OCaml 5.4.1 row spends 104.5, and 76.4 with its
`stlr` made plain stores. One of the stores is the generated fold's, the
view's offset, once a message
([docs/execution.md](../docs/execution.md#generated-code)); the others are
the harness's, into the book's arrays and the handler's counters.

## Cross-language headers (`bench/rust/`)

The code generators against released Rust parsers: Ethernet, IPv4 and TCP or
UDP headers, read from the corpora below. Each row uses the API a user would
pick for exactly this work:

| Row | Implementation | API |
|---|---|---|
| `Wire.Codec stack decode` | interpreted codec (OCaml 5, OxCaml) | `Codec.decode` of one bounded stack codec |
| `Wire.Codec stack check/sub/read` | interpreted codec (OCaml 5, OxCaml) | `View.check` of the same bounded stack codec, which builds nothing, then `View.sub` of each layer present (`Codec.layer` or `Codec.opt_layer` of each sub-codec field) and a `View.get` per field |
| `Wire.Codec check/read, linked headers` | interpreted codecs of the fixed headers (OCaml 5, OxCaml) | `View.check` per header, then a `View.get` per field; the harness links the layers |
| `wire.ocaml fold, selected fields` | generated OCaml, default target on OCaml 5, ``~target:`OxCaml`` on OxCaml, of the stack with the checksum's fields as its outputs | `fold ~stride` over the slots, handing each accepted frame's fields to the closure that adds them to the checksum, a field under a layer as an option |
| `wire.ocaml View.check/view, linked headers` | generated OCaml record modules of the fixed headers | `check b len off`/`ok`/`get` per fixed header, then an accessor `<field> b v` per field; the harness links the layers, as the `wire.rust, linked headers` row does |
| `wire.rust selected outputs` | generated Rust, `Wire_rust.make` of the same stack and outputs | `fold(buf, Records::Slots(slot), ...)`, handing each accepted frame's fields to a closure, an `Option` under a layer |
| `wire.rust, linked headers` | generated Rust modules of the fixed headers | `check(buf, off)`/`get` per header, then the accessor of each field; the harness links the layers |
| `EverParse C, default visitor` (`BUILD_EVERPARSE=1`) | the verified validator EverParse generates from `Packet_stack.codec` | `EthernetStackValidateWireEthernetStack` per slot, then the members of the default `EthernetStack_Fields` visitor, zeroed per slot |
| `EverParse C, inline visitor` (`BUILD_EVERPARSE=1`) | the same validator, compiled with a custom visitor | the validator per slot, then the same members of a visitor copied from `EthernetStack_Fields.c` and trimmed to them, its setters `static inline` in the validator's translation unit |
| `etherparse` 0.21 | hand-written | `SlicedPacket::from_ethernet`, its one-call path |
| `smoltcp` 0.14 | hand-written | `new_checked` per layer (`EthernetFrame`, `Ipv4Packet`, `TcpPacket`/`UdpPacket`) |
| `pnet_packet` 0.35 | generated by its `#[packet]` derive | `new` per layer, then the field accessors |
| `deku` 0.21 | generated by its `DekuRead` derive from a description of each header (`cargo/src/deku_headers.rs`), bit fields by their width | `from_bytes` per layer, then the fields of the struct it returns; the version, the header lengths, the total length against the header length and the UDP length against 8 asserted by the description |
| `binrw` 0.15 | generated by its `#[binrw]` derive from a description of each header (`cargo/src/binrw_headers.rs`), the bits of a word through modular-bitfield 0.13 with `map` | `BinRead::read` from a `Cursor` per layer, then the fields and the bit field getters; the same checks asserted by the description |

The crates are the most used maintained crates on crates.io for parsing
these headers, one per implementation style (hand-written zero-copy slices,
hand-written `wire` module of a network stack, derive-generated accessors),
and two crates that derive a reader and a writer from a description of the
format, as `wire` does, `deku` and `binrw`.

Every row does the work `SlicedPacket::from_ethernet` does on each packet:

1. the Ethernet header is checked to fit and its EtherType read; a packet
   that is not IPv4 stops there;
2. the IPv4 header: version 4, a header length of at least 5 words, a total
   length that covers the header and lies inside the packet, so the payload
   is bounded by the total length; addresses, TTL, protocol and total length
   read;
3. unless the packet is a fragment (more fragments, or a fragment offset),
   the TCP or UDP header at the header length: a TCP data offset of at least
   5 words inside the payload, or a UDP length of at least 8 inside it; ports
   and the other fields read.

The stack rows use `examples/net/packet_stack.ml`: one codec owns Ethernet
and protocol dispatch, fragment handling, options, and the nested payload
bounds. The folds of `Wire_ocaml` and `Wire_rust` write those rules out
from one plan as a fused scanner; the harness only folds returned scalar
fields into the checksum. The fold checks each frame in its slot alone,
even inside a larger corpus buffer.
`Codec.decode` uses the same stack inside a framing region of one corpus
slot and constructs its ordinary nested values. Byte fields are zero-copy
slices.

The fold `Wire_ocaml` generates walks the slots four frames per iteration,
so that it polls for signals once per four frames. Each iteration first
computes where its four frames start and loads the field their transport
header is chosen on, the IPv4 protocol, then walks the frames: a
mispredicted branch of one frame does not hold back the next frame's
dispatch by a load. The fold `Wire_rust` generates walks the slots one frame
at a time, with `chunks_exact`.

The `linked headers` rows, OCaml and Rust, use the
fixed header codecs in `headers.ml` with a harness that links the layers. The crate adapters apply the same
checks (`smoltcp` checks the bounds itself; `pnet_packet`'s adapter supplies
checks beyond its minimum header lengths; the `deku` and `binrw`
descriptions assert the checks a header makes on its own fields, and their
adapters bound each header by the packet around it, reading the TCP or UDP
header from the IPv4 payload and testing the total length, the TCP data
offset and the UDP length against the bytes they must fit in). A packet
counts only when every header it has passes, as with `etherparse`. Every
row folds the same fields into a checksum, and the report fails if they
disagree.

The existing `test/ocaml` and `fuzz/diff/ocaml` suites compare scanner
acceptance and scalar fields with `Codec`, including truncation at every
byte, nonzero frame offsets, IPv4/TCP options and arbitrary mutations. With
`BUILD_EVERPARSE=1`, the same differential driver compiles the projected
3D schemas through EverParse and compares C acceptance, consumed length and
the scalar members of the default visitor, nested fields included.
Selected-output and validation-only scanners retain every validation check
([execution model](../docs/execution.md#generated-code)).

`bench.exe corpus DIR N` writes four corpora of N packets in fixed-stride
slots:

| Corpus | Slots | Packets |
|---|---|---|
| `fixed64-random` | 64 bytes | three in four: 20-byte IPv4 and TCP or UDP headers without options, the packet filling the slot; the others one of the cases below; kinds in random order |
| `fixed64-sorted` | 64 bytes | the same packets grouped by kind |
| `mix128-random` | 128 bytes | IPv4 and TCP headers of 20, 24, 32 or 40 bytes (options), IPv4 total lengths from the headers to the end of the slot (packets of 54 to 128 bytes, then Ethernet padding); kinds in random order |
| `mix128-sorted` | 128 bytes | the same packets grouped by kind |

The packets of `fixed64` that are not well formed are spread evenly over
these cases, so each check meets packets that pass it and packets that fail
it, and the rows agree only if each makes every check:

| Check | Rejected | Accepted besides the well-formed |
|---|---|---|
| EtherType | | another EtherType, counted alone |
| IPv4 version | version 6 | |
| IPv4 header length | 4 words | 6 words, with options |
| IPv4 total length | 19; 22 under a 24-byte header; one byte past the packet | 6 bytes short of the packet |
| Fragment | | more fragments, or a fragment offset: IPv4 counted, no transport header read |
| Protocol | | neither TCP nor UDP: IPv4 counted alone |
| TCP data offset | 4 words; 15 words, past the payload | 6 words, with options |
| UDP length | 7; one byte past the payload | shorter than the payload |

The kind of a packet is what the parsers must decide: in `fixed64`, its case
above; in `mix128`, not IPv4, valid TCP, valid UDP, a fragment, a total
length past the slot, a TCP data offset past the payload or a UDP length past
it. In random order the branches on the kind mispredict as they would on
mixed traffic; in sorted order they are predictable, which isolates the
parsing work. The checksum is a sum, so both orders of a family give the
same one, and the report fails unless every row on every corpus of a family
agrees.

Both harnesses do the same thing, each row in a process of its own
(`bench/rows.sh`): one warm-up pass, which gives the checksum, then the
timed passes. Each pass reads the wall clock and the
process CPU time (user and system, `getrusage(RUSAGE_SELF)`: `Unix.times` in
OCaml, `libc::getrusage` in Rust) around the call. The report prints one
table per corpus, ranked by the best CPU time per packet, with its 10th
percentile, median and 90th percentile and the best and median wall time,
then the best CPU time of every row on every corpus. CPU time leaves out the
time the process waits descheduled, which on a loaded machine dominates the
wall time of the slower rows; it does not remove the cache and branch
predictor state other processes leave behind, so compare rows measured in
the same conditions. Every row takes the slot's stride at run time, from
the command line, as a reader of fixed-size frames that learns their size
from its input does: the Rust rows read the corpus with
`chunks_exact(slot)`, and no loop carries an inlining attribute. The Rust
side builds with `opt-level = 3`, `lto = true`, `codegen-units = 1` and
`panic = "abort"`, and without `target-cpu=native`, which the OCaml
compilers have no equivalent of. The OCaml side builds with
dune's `bench` profile (`dune-workspace`): the `release` profile with the
flags [the sweep](#compiler-flags) picks for each compiler on every unit,
the libraries the harness links (`wire`, `wire.runtime`, the workloads) as
well as the harness, so the compiler optimises the code a row calls as it
optimises the row.

```
make bench-rust           # needs cargo; fetches the crates the first time
```

`FLAMBDA_SWITCH` and `OXCAML_SWITCH` name the opam switches the runs on
OCaml with flambda and on OxCaml use (default `5.4.1-flambda` and
`5.4.0-ox9`; each skipped when absent), `BENCH_RUST_PACKETS` and
`BENCH_RUST_RUNS` size the corpora and the number of timed passes, and
`BENCH_RUST_CORPORA` lists the corpora to run as `name:stride`. Each harness
also takes a row's exact name last, so one row can run alone, and fails when
no row has that name; `--list` in its place prints the row names. On macOS,
`/usr/bin/time -l` then gives the instructions retired and the cycles of
that row, as `bench.exe run FILE 64 RUNS 'wire.ocaml fold, selected fields'` or
`wire-bench-rust FILE 64 RUNS 'smoltcp 0.14'`; `bench/count.sh` does the
subtraction that leaves out the process's fixed costs, and `make
bench-rust-count` runs it on every row of every harness and corpus, as
`make bench-apps-count` does for the applications.

With `BUILD_EVERPARSE=1` (`make bench-rust BUILD_EVERPARSE=1`), the two
EverParse C rows run too. `EverParse C, default visitor` links the validator and
default visitor that `gen_stubs.exe` archives with the other benchmark schemas
(compiled at `-O2`, as dune compiles C stubs), and its C loop calls the
validator once per slot, bounded by the slot, reads the IPv4, TCP and UDP
fields as named visitor members (`ipv4_src`, `ipv4_tcp_present`, ...; see
[the FFI visitor](../docs/projection.md#the-ffi-visitor)) and folds them into the
same checksum. Every field reaches the default visitor through an out-of-line
setter call in another translation unit, 30 for a TCP packet.
`EverParse C, inline visitor` (`bench/rust/everparse/stack_inline.c`) compiles
the same generated validator in one translation unit with a custom visitor,
copied from the shipped `EthernetStack_Fields.c` and trimmed to the members
the checksum reads: its setters are `static inline` and write into a local
struct, so the compiler inlines each into the validator and folds its switch
on the constant field index, and the row measures the validator itself. Both
loops read the same members and fold them the same way, and time their
passes in C as the Rust harness does.

These corpora hold fixed-stride slots, so a real capture, with frames of
every length, is measured by the flow benchmark below.

## A real trace through a flow classifier (`make bench-flow`)

The corpora above are synthetic: their mix of options, fragments and kinds
of packet is the one `bench.exe corpus` draws, and the branch predictors
learn it as such. This benchmark runs the first packets of a real backbone
trace, held in memory, through a flow classifier on one core, so every row
meets the trace's own mix of IPv4 and IPv6, ports, flows and lengths.

### The trace

[MAWI](https://mawi.wide.ad.jp/mawi/) samplepoint-F, the public 15-minute
daily trace of the WIDE backbone (CAIDA's traces need an agreement and are
not used):

| | |
|---|---|
| URL | `http://mawi.wide.ad.jp/mawi/samplepoint-F/2025/202511151400.pcap.gz` |
| SHA-256 | `a99b91648ec296c1611558878f11828d2cb02d434e77f05153fa0020a6ce266c` |
| Size | 4,636,631,468 bytes compressed; 180,654,520 packets over 900 s (MAWI's summary) |
| Link type, snap length | Ethernet, 96 bytes |

`make bench-flow` downloads it into `_build/bench-flow` once, checks the
SHA-256 on every run, and cuts its first `BENCH_FLOW_PACKETS` packets
(default 1,000,000) into `_build/bench-flow/mawi.pcap` (71.6 MB for the
default). Each harness reads that file whole into one buffer and indexes the
offset and captured length of each frame before timing; the flow table has
the least power of two at least twice the packets in slots of 64 bytes, 128
MiB for the default. Nothing of the trace is committed.

`bench.exe flow-mix FILE` counts the mix byte by byte, independently of the
parsers; on the default 1,000,000 packets:

| | Packets | Share |
|---|---:|---:|
| IPv4 | 820,260 | 82.03% |
| IPv6 | 178,454 | 17.85% |
| neither (ARP and others) | 1,286 | 0.13% |
| IPv4 fragments | 393 | 0.04% |
| IPv4 with options, IPv4 AH, IPv6 extension headers, VLAN tags | 0 | 0% |
| captured length under the wire length | 776,000 | 77.60% |
| IPv4 total length past the capture | 617,735 | 61.77% |
| IPv6 payload length past the capture | 156,836 | 15.68% |

Captured lengths run from 34 to 96 bytes: MAWI keeps the headers and drops
every payload, so a TCP packet stops after its TCP header (54 bytes, 66 with
the usual 12 bytes of options) and a UDP packet after its UDP header (42
bytes). With no extension header in these packets, the IPv6 rows read the
fixed header and the TCP or UDP header its next header names; an extension
header ends the walk with no transport header, as in `Packet_stack.ipv6`.

### Truncated captures

On this trace the IPv4 total length runs past the bytes captured in 62% of
the packets, so the checks of the header benchmark, which bound the payload
by the total length, would reject most of them. etherparse's API for
truncated captures, `LaxSlicedPacket`, takes the payload to be what was
captured when a length runs past it. Every row here does the same, with the
checks of `Packet_stack.capture` (`examples/net`):

1. Ethernet: 14 bytes captured; EtherType `0x0800` is IPv4 and `0x86dd`
   IPv6, any other ends the packet without a flow;
2. IPv4: version 4, a header length of at least 5 words, the header and its
   options captured, a total length covering the header; IPv6: version 6 and
   the 40-byte header captured;
3. unless the packet is an IPv4 fragment, the TCP header (a data offset of at
   least 5 words, the header and options captured) or the UDP header (8
   bytes captured, a length of at least 8);
4. a packet counts only when every header it has passes, as in the header
   benchmark.

The IP and UDP length fields are read and bound nothing. Lax slicing also
cuts the payload at the IP length when that length ends before the capture;
`Packet_stack.capture` cannot, because a Wire codec cannot name the bytes
left in its input (3D has no such expression either: the validator would
have to take the captured length as a parameter, which the scanner
generators do not accept). The two rules differ only on a packet whose IP
length ends before the capture and whose transport header runs past that
length: `flow-mix` counts them, and there are none in the default packets,
so the etherparse row runs its lax API unchanged and agrees with the others.
Its adapter drops a packet whose TCP or UDP header stopped the slicing, and
makes the two checks lax slicing leaves out (a total length covering the
IPv4 header, a UDP length of at least 8; neither fails on these packets).

### The classifier

Per packet, every row parses the frame, builds the 5-tuple (both addresses,
IPv4 or IPv6, the protocol or next header, and the ports when a TCP or UDP
header was read, 0 otherwise), hashes it and counts the packet and its IP
length (the IPv4 total length, or 40 plus the IPv6 payload length) in an
open-addressing table with linear probing. The hash mixes the key's 32-bit
words, `h = (h xor w) * 0x9E3779B97F4A7C15`, and takes the slot from bits 32
and up; OCaml's 63-bit `int` keeps the low 63 bits of the same product, so
the OCaml, OxCaml, Rust and C tables (`flow_table.std.ml`,
`flow_table.ox.ml`, `cargo/src/flow.rs`, `everparse/stack_c.c`) fill the
same slots. A slot belongs to the pass whose epoch it carries, so no
pass clears the table. Each row prints the number of flows and a checksum of
every live slot (its place, key, packets and bytes), read after the timed
passes and not timed; the report fails unless every row agrees. The default packets hold 342,506 flows.

| Row | Implementation | Parse |
|---|---|---|
| `Wire.Codec capture decode` | interpreted codec (OCaml 5, OxCaml) | `Codec.decode` of the pcap record around the frame, its `incl_len` bounding `Packet_stack.capture`, then the nested values |
| `wire.ocaml View.check/view, linked headers` | generated OCaml record modules of `headers.ml`, IPv6 included | `check b len off`/`ok`/`get` per fixed header, an accessor `<field> b v` per field; the harness links the layers and checks each header ends inside the capture |
| `wire.ocaml fold, selected fields` | generated OCaml fold of `Packet_stack.capture` | `G_flow.fold` over the index, handing the classifier's fields to `classify` of `flow_rows.ml` by name, with `Flow_sum` in place of the table for the parse |
| `wire.ocaml check/view, accessors` | the views the generated OCaml scanner of `Packet_stack.capture` writes | `check` per frame, then the accessor of each field, each sub-record (`ipv4`, `ipv6`, `tcp`, `udp`) entered through the accessor of its field, which tests its presence and places it again |
| `wire.rust scanner, selected outputs` | generated Rust module of `Packet_stack.capture` | the fold `classify` per frame, handing the classifier's fields to the visitor `Classify` of `flow.rs` |
| `wire.rust, linked headers` | generated Rust modules of `headers.ml` | `check(buf, off)`/`get` per header, then the accessor of each field; the harness links the layers |
| EverParse C (`BUILD_EVERPARSE=1`) | the verified validator of `Packet_stack.capture` | `CapturedStackValidateWireCapturedStack` per frame, then the members of the default `CapturedStack_Fields` visitor, zeroed per frame |
| `etherparse 0.21, lax` | hand-written | `LaxSlicedPacket::from_ethernet` |
| `smoltcp 0.14` | hand-written | `EthernetFrame::new_checked`, `TcpPacket::new_checked`; the IPv4, IPv6 and UDP layers through `new_unchecked` after the adapter's checks, because `new_checked` bounds them by their length fields and rejects a header-only capture |
| `pnet_packet 0.35` | generated by its `#[packet]` derive | `new` per layer, then the field accessors; the adapter makes the checks beyond the minimum header lengths, as in the header benchmark |

The IPv6 fixed header of `Packet_stack.ipv6` and `Headers.ipv6` is that of
RFC 8200, with each address as four 32-bit words because the scanners hand out
scalars of at most 32 bits.

Each row runs in a process of its own, one warm-up pass then
`BENCH_FLOW_RUNS` (default 21) timed passes, timed as the header benchmark
times them (process CPU time and wall time around each pass). ns/packet is
the CPU time of a pass over the packets; packets per second is its inverse.

The methodology follows ixy, the user-space driver for Intel's ixgbe NICs
(P. Emmerich et al., "The Case for Writing Network Drivers in High-Level
Programming Languages", ANCS 2019): the paper writes it in Rust, Go, C#,
Java, OCaml, Haskell, Swift, JavaScript and Python, each "from scratch in
idiomatic style" and following "the same basic architecture" as the
reference C driver it compares them with
([ixy-languages](https://github.com/ixy-languages) adds C++). Every test is
"restricted to a single CPU core", forwards packets while modifying one byte
of each, and counts packets per second, since "the limiting factor for
network drivers is the number of packets per second, not the bandwidth".
Here too: one core, packets per second, and the same design in every
language, so the rows differ in the parser and not in the work around it.
ixy swept the batch size, because each batch received or sent needs a
synchronisation with the NIC, at 3.3 GHz and at 1.6 GHz, and read CPU
counters per forwarded packet (Rust spends 65% more instructions than C at a
batch of 32, and 6% more cycles); here the packets are already in memory and
every row walks them one frame at a time, which is the batch the whole
buffer gives, so there is no batch size to sweep.

```
make bench-flow                       # needs cargo, curl and the network the first time
make bench-flow BUILD_EVERPARSE=1     # adds the EverParse C row
```

`BENCH_FLOW_PACKETS` sets how many packets are cut from the trace and
`BENCH_FLOW_RUNS` the timed passes; `FLAMBDA_SWITCH` and `OXCAML_SWITCH` are
read as for `make bench-rust`.

### The parse and the table apart

Two more corpora split each row into its parse and its table. On `mawi
parse`, every row but EverParse C parses as on `mawi` and hands each key (the
arguments of `add4` or `add6`) to a fold of a few instructions instead of the
table (`flow_sum.ml`, `Sum` in `cargo/src/flow.rs`); the row `keys from an
array, parse only` folds the keys of the pass from an array, with no parse.
On `mawi table`, the row `flow table, keys from an array` hands the same keys
from that array to the table of the classifier. The keys are recorded once
before timing, 12 ints per key (`flow_keys.ml`, `Keys`), by the record modules
in OCaml and by the generated scanner in Rust; every row of a corpus gives
the same result, and the table row the result of `mawi`.

The OCaml rows that hand their keys to a sink are written once, in
`flow_rows.ml`, and copied by dune for the other sinks, so that every
compiler calls the sink directly (a functor over the sink would call it
through a closure on OCaml without flambda). The Rust rows run in binaries
of their own, the classifier in `wire-bench-flow` and the parse in
`wire-bench-flow-parse`, apart from the packet-stack rows of
`wire-bench-rust`: a binary that builds a row for two sinks gives a crate
function, `Ipv6Packet::get_source` for one, two callers, and LLVM then
leaves it out of line, which costs `pnet_packet` 28 instructions per packet
in its row of `mawi`. Built into `wire-bench-rust`, the classifier gave
smoltcp's `Ipv4Packet::next_header` a second caller there, and the smoltcp
row of `make bench-rust` spent 94.4 instructions per packet on
`fixed64-random` instead of 82.1.

### Results

Measured with the default 1,000,000 packets and 21 timed passes, each row
in a process of its own. The host is an Apple M5 Max (18 cores, 128 GiB,
macOS 27.3) shared with other work, at a load average of 2.7 to 6.8 before
and after the run. The CPU time
leaves out the time a row waited descheduled, not the caches and predictors
other processes share; compare rows of one run. OCaml 5.4.1 (`-inline 50`),
OCaml 5.4.1 with flambda (`-O2`) and OxCaml 5.4.0+ox (`-O4`) with dune's
`bench` profile; rustc 1.94.1 at `opt-level = 3` with LTO; EverParse 3d
v2026.10.27 with Apple clang 21.0.0 at `-O2`. The command is `make
bench-flow BUILD_EVERPARSE=1`. Packets per second is the inverse of the best
CPU time.

| Row | CPU ns/packet, best | median | Mpackets/s, best |
| --- | ---: | ---: | ---: |
| pnet_packet 0.35 | 13.64 | 13.80 | 73.3 |
| wire.rust, linked headers | 13.76 | 13.88 | 72.7 |
| wire.rust scanner, selected outputs | 13.97 | 14.17 | 71.6 |
| smoltcp 0.14 | 14.05 | 14.21 | 71.2 |
| wire.ocaml fold, selected fields, OxCaml | 29.26 | 29.55 | 34.2 |
| wire.ocaml View.check/view, linked headers, OxCaml | 35.84 | 36.56 | 27.9 |
| wire.ocaml fold, selected fields, OCaml flambda | 36.59 | 37.11 | 27.3 |
| wire.ocaml check/view, accessors, OxCaml | 39.48 | 39.80 | 25.3 |
| EverParse C, default visitor | 41.23 | 43.64 | 24.3 |
| etherparse 0.21, lax | 41.34 | 47.51 | 24.2 |
| wire.ocaml View.check/view, linked headers, OCaml | 50.04 | 51.00 | 20.0 |
| wire.ocaml View.check/view, linked headers, OCaml flambda | 52.22 | 53.14 | 19.1 |
| wire.ocaml check/view, accessors, OCaml | 55.00 | 65.66 | 18.2 |
| wire.ocaml check/view, accessors, OCaml flambda | 55.03 | 55.75 | 18.2 |
| wire.ocaml fold, selected fields, OCaml | 66.67 | 67.76 | 15.0 |
| Wire.Codec capture decode, OxCaml | 361.77 | 364.80 | 2.8 |
| Wire.Codec capture decode, OCaml | 386.14 | 390.91 | 2.6 |
| Wire.Codec capture decode, OCaml flambda | 413.26 | 418.03 | 2.4 |

Every row counted 342,506 flows and gave checksum `3901415651386128532`.

### Instructions per packet

`bench/count.sh` runs a row
with 1 and with 21 timed passes and divides the difference by 20 passes of
the 1,000,000 packets, which cancels the start of the process, the read of
the capture, the recording of the keys and the warm-up pass:

```
sh bench/count.sh 1000000 ROW HARNESS flow _build/bench-flow/mawi.pcap RUNS ROW
sh bench/count.sh 1000000 ROW wire-bench-flow _build/bench-flow/mawi.pcap RUNS ROW
sh bench/count.sh 1000000 ROW wire-bench-flow-parse _build/bench-flow/mawi.pcap RUNS ROW
```

Counted on the machine above, five times each row, the median, at a load
average of 1.4 to 3.8 before and after each of the five runs, with no other
build, prover or benchmark running. Parse is the row
on `mawi parse`, which folds its keys instead of counting them; table is the
row on `mawi` less its parse.

| Row | Total | Parse | Table | Cycles, total | Cycles, parse |
| --- | ---: | ---: | ---: | ---: | ---: |
| wire.rust scanner, selected outputs | 112.6 | 70.2 | 42.4 | 62.2 | 22.5 |
| wire.rust, linked headers | 109.0 | 65.6 | 43.4 | 61.1 | 22.7 |
| pnet_packet 0.35 | 108.4 | 66.7 | 41.7 | 63.4 | 22.5 |
| smoltcp 0.14 | 109.7 | 62.7 | 47.0 | 64.9 | 22.3 |
| etherparse 0.21, lax | 473.0 | 427.6 | 45.4 | 188.3 | 84.3 |
| wire.ocaml View, OxCaml | 305.7 | 225.4 | 80.3 | 166.0 | 51.5 |
| Wire.Codec, OxCaml | 8287.0 | 8215.9 | 71.1 | 1699.4 | 1330.0 |
| wire.ocaml View, OCaml flambda | 417.8 | 318.1 | 99.7 | 237.3 | 63.1 |
| Wire.Codec, OCaml flambda | 10267.2 | 10168.0 | 99.2 | 1852.5 | 1474.8 |
| wire.ocaml View, OCaml | 386.9 | 300.3 | 86.6 | 229.7 | 61.1 |
| Wire.Codec, OCaml | 8903.3 | 8814.4 | 88.9 | 1708.1 | 1374.6 |

The parse of the generated fold and of the generated views on every
compiler is counted in the table of
[The generated views](#the-generated-views).

The table alone is `flow table, keys from an array` less the fold of `keys
from an array, parse only`. It costs 44.1 instructions per packet in Rust
(63.9 less 19.8), 99.7 on OCaml flambda (178.4 less 78.7) and 92.6 on
OCaml (161.3 less 68.7). The five counts of each of these rows spread over
at most 1.4 instructions.

The OCaml table is what a user writes for the Rust one's `Vec<Slot>`: an
array of slot records with mutable fields, one checked index per probe, the
fields then read through the record. Both tables hash, probe and compare
alike. One `int array` per field instead costs 139.2 instructions on OCaml,
154.5 on flambda and 172.9 on OxCaml, and about 400 cycles, as each probe
touches 13 arrays. The Rust `Slot` is `#[repr(C)]` and padded to 64 bytes, to
match the C table's layout; that is all it does beyond plain Rust.

What the OCaml tables spend beyond the Rust one, read in the disassembly:

1. calls: no compiler inlines `add4` or `add6` into the loop over the keys,
   and the probe is a function of its own, entered by a tail call with 9
   arguments on OxCaml (one through the domain state) and a closure on OCaml
   and flambda, where Rust inlines `add4` and the probe;
2. the hash constant, on OxCaml: the tagged multiplication by
   `0x1E37_79B9_7F4A_7C15` builds the constant and its tag correction, 8
   instructions per mix, 32 for an IPv4 key, where Rust keeps the constant in
   a register;
3. the stores: each write of a mutable field is a `dmb ishld` and a `str` on
   OxCaml and an `add` and a `stlr` on OCaml 5.4.1, and a claimed slot writes
   13 fields one at a time, where Rust writes its 64 bytes with paired and
   128-bit stores in 8 instructions; counting a packet writes 2 fields;
4. the layout: a slot is a pointer in the array to a record of 14 words
   (112 bytes) where Rust's slots lie in the vector itself, so each probe
   loads the record's address first, and the cycles count the extra cache
   line;
5. tagging: the slot index and the counters stay tagged, a word more per
   arithmetic step.

On OxCaml the table is `flow_table.ox.ml`: each word of a slot an `int64#`
stored flat in its record, an address two words in the order of Rust's
`[u32; 4]`, the probe a `while` loop over a `let mutable` index in each of
`add4` and `add6`, indexing plain and checked. The constant is then built
once per mix with no tag correction, nothing in a slot is tagged and an IPv4
slot writes 9 words. The table alone costs 75.6 instructions per packet
(149.6 less 74.0). An array of unboxed records `#{ ... }`, the layout of
Rust's `Vec<Slot>`, read and written through the stdlib's checked array
primitives declared at any layout, costs 192 instead: reading an element loads its 9 words
before any is compared, each with its own address, and each bound check
divides the array's size by 9.

What the OxCaml table spends beyond Rust's 44 is the compiler's and
the memory model's: `add4` is still called, not inlined, and reloads the
table on every key; the constant is built four times per key
([oxcaml#8183](https://github.com/oxcaml/oxcaml/issues/8183)); the bound
check decodes the array's header on every probe
([oxcaml#8175](https://github.com/oxcaml/oxcaml/issues/8175)); the index is
tagged and each load computes its address apart
([oxcaml#8171](https://github.com/oxcaml/oxcaml/issues/8171),
[oxcaml#8178](https://github.com/oxcaml/oxcaml/issues/8178)); the loop's
exit tests its flag again and polls; and every store of a mutable field
follows a `dmb ishld`, 2 per counted packet and 9 per claimed slot, which no
compiler pass removes under OCaml 5's memory model.

The fold row hands `G_flow.fold` the classifier `classify` of
`flow_rows.ml` as its `~f`. The fold's walks are those of
[docs/execution.md](../docs/execution.md#generated-code). On OxCaml `f` is
inlined into the walk. On OCaml and OCaml flambda each record the fold
accepts is one indirect call of `f`, and each present optional field a
`Some` allocated for it.

The loop over the index reads the lengths of the buffer and of the arrays of
offsets and lengths once per pass, and reads the two arrays with no bound
check. Before it walks a frame, it loads the next frame's offset, length and
dispatch fields, one frame an iteration, so the walk is written once. After
a mispredicted branch, the next frame's walk then waits for no load of its
offset or of its Ethernet type before its first choice. Mispredicted
branches are about half of what every row spends on the parse. The same
packets sorted by kind (Ethernet type, then IPv4 protocol or IPv6 next
header) take about half the cycles, with the same instructions.

The code `Wire_ocaml` writes for OxCaml tests an indexed frame's bounds on
its untagged offset and length, as the sign of one `logor`. The IPv4 version
and header length are one unsigned comparison of their byte, which one shift
takes from the word already loaded. A field inside a loaded word is taken
out with two shifts, and the TCP data offset is read with the 16-bit load
that ends on its byte.

On OxCaml the flow key is computed on `int64`, as Rust computes it on `u64`.
`Flow_sum` folds it on `Flow_int`, which `bench/rust/dune` makes `int64`
there, so the values the fold hands out stay unboxed. On OCaml and OCaml
flambda `Flow_int` is `int`, the type a user of those compilers folds the
key in, because an `int64` handed to a call is boxed there.

With the table, the parse does not bound the row. The table's `add4` and
`add6` are called out of line, and the frame the loop carries is spilled
around each call. What the OxCaml parse spends beyond `pnet_packet` is
mostly the compiler's. The key's constant part is built again for each key,
the loop over the index computes the address of each tagged index and
untags the offset and the length, and the IPv6 key folds 8 words one by one
where LLVM folds them as vectors. The parse-only counts of each row are in
the table of [The generated views](#the-generated-views).

`Wire.Codec` spends 8215.9 instructions and 1330.0 cycles per packet on the
parse on OxCaml. macOS `sample` took 10 s of the parse row, 7519 samples at
the top of a stack. It puts 26.3% of the time in `Codec_seal` (`apply_fwd`, the
record constructors, 11.2%), 18.5% in closure application (`caml_apply4`
15.2%), 18.5% in `Codec_compile` (the optional nested sections and the
variable-length fields), 12.0% in `Codec_repr` (`read_slot`, the field
values read again for the constraints, 10.3%), 11.7% in the compiled
constraint expressions, 6.5% in `Codec_layout` (offsets computed per
decode) and 6.5% elsewhere. Allocation costs little: 48.3 minor words (386
bytes) per packet on OCaml 5.4.1, none promoted, and no GC function of the
runtime reaches 5 samples.

### The generated views

The row `wire.ocaml check/view, accessors` reads the frames through the
views the scanner of `Packet_stack.capture` writes (docs/execution.md,
Generated code): one `check` per frame, which makes every check of the
frame once, then an accessor per field, `ipv4 b len v` answering a check
of `Captured_ipv4` and `Captured_ipv4.tcp` one of `Stack_tcp`, each
testing again the presence of its record and placing it. The loop is
`flow_rows.ml`'s, as the other rows': no unchecked array read, the IPv4
and IPv6 keys in a function each. It is compared below with the fold row
and with the linked headers row.

Counted with `bench/count.sh` on `mawi parse`, each row five times, the
median of its instructions and of its cycles per packet, in the counts of
[Instructions per packet](#instructions-per-packet):

| Row, parse only | OCaml | OCaml flambda | OxCaml |
| --- | ---: | ---: | ---: |
| check/view, accessors | 355.1 / 66.6 | 345.8 / 65.1 | 253.0 / 50.0 |
| fold, selected fields | 392.1 / 75.0 | 155.7 / 31.6 | 96.8 / 23.7 |
| `View.check`, linked headers | 300.3 / 61.1 | 318.1 / 63.1 | 225.4 / 51.5 |

`pnet_packet 0.35` takes 66.7 / 22.5, `smoltcp 0.14` 62.7 / 22.3 and the
Rust scanner 70.2 / 22.5, counted alike. On OxCaml the fold spends 96.8
instructions, 1.45 times `pnet_packet`'s, and 23.7 cycles. Its five cycle
counts spread from 20.4 to 26.6 and overlap those of the crates, so the
counts do not order them on cycles. In the run of the
[Results](#results), the fold's best CPU time on `mawi parse` was 5.40 ns
a packet, `pnet_packet`'s 5.12 and `smoltcp`'s 5.11.

On OxCaml the views spend 28 instructions more than the linked headers,
and about the same cycles. The check is the walk of the fold on `int64#`,
and each accessor's tests read `int64#` too: a bitfield through its word
with one masked test, fields sharing a 64-bit word from one load of it, and
a span and the record after it with one bound test. They spend 156
instructions and 26 cycles more than the fold. The fold's loop over the
index walks two frames an iteration and inlines every cut of its walk
([docs/execution.md](../docs/execution.md#generated-code)). What the views pay per IPv4 TCP packet, read in
the disassembly, includes the re-read by design (the EtherType again for `ipv4`,
the IPv4 word and protocol again for `tcp`, about 20 instructions), the
answer of each check joined from its failures then tested by `ok` and
`get` (about 4 per record), the IHL tested again not to make the options
negative (2), positions and returned fields tagged at the accessor's
boundary, and the call of the IPv4 or IPv6 function with its spills
around the walk. On OCaml and flambda a bitfield word is also masked to 16
bits before its test, and `ok` and `get` test the answer twice, which only
flambda2 merges.

An accessor returns its field's carrier, a `UInt16.t` for a port, which the
row reads as `(x :> int)`, and a `UInt32.t` for an address, read with
`UInt32.to_int`. The 16-bit and 8-bit carriers type the accessor's `int` with
their `unsafe_of_int`, the `%identity` primitive, so OCaml without flambda
keeps no binding that tags each port and untags it again to shift it.

### One loop, interpreted or generated (`make bench-flow-swap`)

Code written against a generated module's views runs on the interpreted
form once a module gives `View` the generated module's names, as
doc/api.mld shows. `bench/rust/flow_swap.ml` is one flow counter written
so: its header modules are those of `swap.ml`, and its one line
`module H = Swap.Generated` picks them; the dune rules build the interpreted
rows from the same file with that line replaced by
`module H = Swap.Interpreted`, and the parse-only rows by making `Flow_sum`
the sink. On the generated side each header is one line,
`module Ipv4 = G_ipv4`; on the interpreted side a module of `check`,
`is_ok`, `get` and the same accessors (`ihl`, `src_addr`, ...), each a
`View.get` of its field, reading the types the codec declares.

Per frame the loop checks Ethernet, IPv4 (its options skipped by IHL) and
TCP or UDP with the checks of the classifier above, and hands the IPv4
5-tuple (no ports for a fragment) and total length to the table; IPv6, VLAN
tags and every other frame are counted, not parsed, as is an IPv4 packet
failing a check. `smoltcp 0.14, IPv4 flows` makes the same checks in Rust.
The rows run on corpora of their own, `mawi swap` and `mawi swap parse`, and
`make bench-flow` runs them with the others; `make bench-flow-swap` times
and counts them alone, into `_build/bench-flow/swap/`. On the default
packets every row counts 314,998 flows, checksum `1215103043457353650`, and
IPv6 178,454, VLAN 0, other 1,286, IPv4 rejected 1 (parse only: 820,259
keys, `4332859610784037926`).

Measured on the machine above. The ns columns are the best CPU time per
packet of 21 passes, in one run of `make bench-flow-swap` at a load average
of 2.2 to 2.7. The other columns are `bench/count.sh` per packet, the median of
the five counts of [Instructions per packet](#instructions-per-packet):

| Row | ns | ns, parse | Instructions | Instructions, parse | Cycles | Cycles, parse |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| swap=interpreted, OCaml 5.4.1 | 75.9 | 26.7 | 809.5 | 743.9 | 353.5 | 115.1 |
| swap=generated, OCaml 5.4.1 | 42.7 | 12.5 | 324.5 | 258.8 | 196.6 | 54.7 |
| swap=interpreted, OCaml 5.4.1 flambda | 80.6 | 29.9 | 922.7 | 847.1 | 370.8 | 130.4 |
| swap=generated, OCaml 5.4.1 flambda | 44.2 | 12.7 | 346.9 | 271.6 | 202.1 | 56.6 |
| swap=interpreted, OxCaml | 65.3 | 26.9 | 837.6 | 787.8 | 299.0 | 117.0 |
| swap=generated, OxCaml | 31.5 | 10.2 | 257.8 | 202.4 | 143.7 | 45.5 |
| smoltcp 0.14, IPv4 flows | 11.2 | 4.6 | 81.5 | 55.9 | 53.0 | 20.7 |

## Compiler flags

The `bench` profile of `dune-workspace` adds the flags of
`bench/flags.sexp` to every unit, the libraries a row calls as well as the
row; `bench/dune` writes that file for the compiler that builds. The flags
are measured with `bench/flags-sweep.sh`, which builds `bench/apps` and
`bench/rust` once per candidate and counts every row of both, the six
application workloads and the `fixed64-random` and `mix128-random` corpora,
three times with `bench/count.sh`:

```
sh bench/flags-sweep.sh - '' -O3 -unboxed-types '-inline 25' '-inline 50' \
  '-inline 100' '-inline 200'
sh bench/flags-sweep.sh 5.4.1-flambda '' -O2 -O3 '-O3 -unbox-closures' \
  '-O3 -inline 200' '-O3 -remove-unused-arguments' -Oclassic \
  -unbox-closures -remove-unused-arguments
sh bench/flags-sweep.sh 5.4.0-ox9 '' -O3 -O4 '-O3 -cfg-block-layout' \
  '-O3 -regalloc irc' '-O3 -regalloc ls' '-O3 -regalloc gi' '-O3 -vectorize' \
  '-O4 -cfg-block-layout' '-O4 -regalloc irc' \
  '-O4 -cfg-block-layout -regalloc irc' \
  '-O4 -cfg-block-layout -regalloc irc -vectorize'
sh bench/flags-sweep.sh cargo '' '-C target-cpu=native'
```

A row's count is the median instructions per item of its three counts. A
candidate is adopted over the flags already adopted when every row gives the
same result, the geometric mean over the rows falls, and no row rises by more
than 1%; `-O3` on stock OCaml, which ignores it, moves no row by more than
0.4%. The mean is against the build without flags; the verdict names the
rows that rise by more than 1% against the flags adopted before:

| Compiler | Candidate | Mean | Verdict |
| --- | --- | ---: | --- |
| OCaml 5.4.1 | `-inline 50` | -2.1% | adopted |
| | `-inline 25` | -1.9% | `Wire.Codec stack decode` +2% |
| | `-inline 100`, `-inline 200` | -2.0% | the two `fold` rows +4% |
| | `-unboxed-types` | | `wire` does not build |
| OCaml 5.4.1 flambda | `-O2` | -1.7% | adopted |
| | `-O3`, alone or with `-unbox-closures`, `-inline 200` or `-remove-unused-arguments` | -2.8% | routing `Wire.Codec` +2% |
| | `-Oclassic` | -0.8% | four `Wire.Codec` rows, up to +6% |
| | `-unbox-closures`, `-remove-unused-arguments` | +0.2% | mean rises |
| OxCaml 5.4.0 | `-O3` | -12.1% | `-O4` counts fewer |
| | `-O4` | -12.3% | adopted |
| | `-O4 -regalloc irc` | -12.3% | mean unchanged |
| | `-O4 -cfg-block-layout`, with or without `-regalloc irc` or `-vectorize` | -12.5% | gateway `wire.ocaml` +2% |
| | `-O3 -vectorize` | -12.0% | mean rises |
| | `-O3 -regalloc ls` | -7.6% | 16 rows, up to +26% |
| | `-O3 -regalloc gi` | -4.0% | 24 rows, up to +49% |
| Rust 1.94 | `-C target-cpu=native` | -0.0% | mean unchanged |

The flags adopted are `-inline 50` on OCaml, `-O2` on OCaml with flambda
and `-O4` on OxCaml, which over `-O3` spends 0.2% fewer instructions and
2.4% fewer cycles with no row up by more than 0.7%. Rust keeps its release
profile: `target-cpu=native` leaves the instructions unchanged and saves
cycles only within noise, and the OCaml compilers have no such flag on
arm64.

## Profiling

```
make prof                 # CPU profile with Instruments (macOS)
make memtrace             # allocation hotspots via memtrace
```

## EverParse pipeline

`make bench` triggers the EverParse code generation pipeline:

1. `gen_stubs.exe` generates `.3d` files from Wire DSL definitions
2. EverParse (`everparse-3d.exe`) compiles `.3d` to verified C validators
3. `Wire_stubs` generates C/OCaml FFI stubs
