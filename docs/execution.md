# Codec execution

A codec is compiled on its first use into a plan for one record in a
buffer. Domains that use a new codec at the same time may each compile it:
the compile is pure and one plan is kept. Every operation runs part of that
plan, and the plan reads untrusted bytes, so the rules below say which reads
are checked and why the others cannot go wrong.

## The three phases

`decode c buf off` runs three phases in order, and the other operations run
a prefix of them.

1. **Frame.** Check `0 <= off` and `off + min_size <= input_end`, where
   `min_size` is the sum of the bytes each field always holds and
   `input_end` is the end of the buffer at the top level, and the end of the
   region that holds a nested record. A fixed-size field counts for its size
   and a sub-codec for its own `min_size`; an optional field and a span sized
   by the input count for nothing. After the frame, every byte at a fixed
   offset below `min_size` is in the input. A record that does not fit
   reports what the validator 3D generates reports, which checks each field
   as it reaches it: the first field in order that fails its checks within
   the input, else the end of input. Only then are its checks run again,
   each field read once it fits, and its `where` clause with the last field
   it reads, or before every field when it reads none, so a record that fits
   pays for none of it.
2. **Check.** Evaluate each field in field order: its bounds (a span, a
   region and a sub-codec, each against `input_end`, a sub-codec against its
   own frame first), its constraints, closed enum membership and `map`
   refusals; then the `where` clause. The first failure is the one reported.
   A casetype selects its case by its tag's value on the wire, which it
   compares with the label 3D's switch gives each case, the case's index on
   the wire, computed when the codec is built. A map over the tag is not
   called to select the case: `decode` calls its decoder only to hand a
   default case its tag.
   A variable-size record last checks that its end, from its length fields,
   lies inside the input, which only fails for a field the checks do not
   read. A scalar inside the frame is read into its slot only when a
   constraint, an action or the `where` clause uses it, and a comparison of a
   field with a literal or another field is tested directly. On a target
   whose `int` holds 63 bits, the tests of fields that one 8-byte word of the
   frame holds are one test of that word. Exact values may lie anywhere in
   it and a range below them, since the range's subtraction cannot borrow
   from them unless it fails. The IPv4 version and header length are
   therefore one range test, and the TCP gate of IPv4 one masked comparison. Any other field runs its general
   validator, so the choice is made field by field.
3. **Read.** The read builds the value. A field at a fixed offset inside `min_size` is
   read with no bounds check; any other field is read with one. A size that
   reads an output parameter gets the value the check pass left, which is the
   one the check used when every field that assigns an output parameter comes
   before every field that reads one. In any other order the read keeps the
   caller's values and each sub-codec checks itself where it is read.

`View.check` runs the frame and the checks and answers the error `decode`
answers for the same bytes, or the view of the record, which holds its
buffer, codec, offset and parameters. `encode` writes the fields and, when the codec has
constraints, runs the checks on what it wrote. On a target whose `int` holds
63 bits, a record of at most 7 bytes whose fields are all big-endian
integers and bitfields is put together in one `int`, a getter call and a few
operations a field with no dispatch, and stored once; a bitfield value too
wide for its field is reported by the general encoder before any byte is
written.

`View.get` finds a field in the view's codec by the definition it binds:
where its bytes lie in the record and how to read them. A read of a view
tests that the field's bytes lie in the
buffer and answers the field's zero where they do not, so it never leaves the
buffer. On a target whose `int` holds 63 bits, an unsigned big-endian
integer or bitfield in a frame of at least 4 bytes is read inline, one test,
one 8-byte load, a shift and a mask. In a frame of 4 to 7 bytes the 8 bytes
are those from the record's offset, which run past the frame into the
buffer; for a record whose 8 bytes run past the buffer, near its end, the
field is read from a 4-byte word by one call. Any other field is one call.

A field and a view are indexed by their record type, not by their codec, so
a field bound in one codec is accepted with a view of another codec of the
same record type. The view finds the field in its own codec by the
definition it binds, so the field reads its place in this codec, and a field
the codec does not hold raises `Invalid_argument`. A type-level brand per
codec, `('c, 'r) Codec.t`, would refuse the misuse when the program is
compiled, and makes every codec be named before its views are used. The case
arises in tests only. In the 279 `.cmt` files of `dune build` at `ed6be0fc`,
488 of the 821 applications of `Codec.make` fall in 65 groups of two or more
codecs of one record type. All of them are in test/ and fuzz/ or share a
tuple type with a test (scripts/fstar-gen/proved.ml, bench/rust/headers.ml).
No file of examples/, bench/, lib/ or scripts/ holds two codecs of one record
type, and the 34 codecs of examples/ have 34 record types. A codec `Codec.rename` makes keeps the id and the layout of its
source, so its fields and views agree.

`View.fold` hands `f` a field under an absent optional layer as `None`, so
each present value costs a `Some`. The alternative, a presence `bool` beside
a zero value, costs more, since its `bool` and its value are two fields and
each enters the layers. Counted by `bench/count.sh 1000000 ROW q6.exe
mawi.pcap RUNS ROW`, a harness that folds `Packet_stack.codec` over the
index (`~offs ~lens`) of the first 1,000,000 packets of the MAWI trace,
refused frames passed to `~invalid`, built with `--profile=bench`, the
alternatives added to a scratch copy of the library; instructions (cycles)
per packet, OCaml 5.4.1:

| Fold over | `option` | presence `bool` and zero | zero only |
|---|---:|---:|---:|
| `ipv4 / protocol` | 722.3 (178.5) | 799.1 (200.3) | 721.2 (177.2) |
| `ipv4 // tcp / dst_port` | 763.4 (192.7) | 880.7 (214.1) | |

and OxCaml 5.4.0-ox9:

| Fold over | `option` | presence `bool` and zero | zero only |
|---|---:|---:|---:|
| `ipv4 / protocol` | 678.2 (166.7) | 751.9 (180.8) | 678.3 (171.2) |
| `ipv4 // tcp / dst_port` | 722.3 (170.4) | 834.1 (193.0) | |

The `Some` costs about one instruction per packet over a zero on OCaml 5.4.1
and none on OxCaml.

A codec of variable size, or one whose checks are more than word tests, is
checked by its walk in check mode. That walk runs the plan of the walk that
decodes it, with the same frame, tests, spans, gates and regions in field
order, but builds no value and reads only the fields a check, a size or a
gate reads. `View.sub` then reaches a sub-record of a view without checking
it again. The walk of the record around it finds where the sub-record
starts, or that its gate leaves it absent, and `sub` tests only that the
sub-record's frame lies in the buffer, so its fields read in place as those
of any view. The walk goes
past a span or a region by its size, with no test of its bounds, which the
check made, and walks only a sub-codec that measures itself. A record whose
bytes changed after its check can move a sub-record, never out of the
buffer: a negative size refuses it, and a sum past `max_int` is `max_int`.

A view answers for the bytes its check accepted, as an EverParse validator
does. `View.get`, `View.sub` and `View.fold`, and the accessors of a
generated view, read what `decode` of the window reads. A
caller that writes those bytes other than through a setter checks them again
before reading; until then a read stays in the buffer, and nothing more is
promised of what it answers.

The window is the `len` bytes the check was given at its offset, or the rest
of the buffer; the frame of an index or the slot of a fold for `View.fold`.
`View.sub` gives the view of a record that a sized region holds the end of
that region as its window, and answers no record whose frame does not lie
there. A field that takes the rest of its bytes ends
where its window does, whatever bytes follow it in the buffer. A field at a
constant offset in the frame is read with no test, since the check found
the frame in the window.

## Invariants

These are what the unchecked reads rely on. Each one is enforced where the
codec is built, so no input can break it.

- **Unchecked reads stay in the frame.** A read without a bounds check is
  created only for a field whose offset and width are constants of the
  schema, with `0 <= offset` and `offset + width <= min_size` at the point
  the field is added (`Codec_repr.field_read`). A view is made only of a
  record whose frame lies in the buffer (`View.check`, `View.sub`).
- **The frame only grows.** `min_size` never decreases as fields are added,
  and never exceeds `Sys.max_string_length`, so the frame check cannot
  overflow (`Codec_seal.add_min_size`). A codec whose fields, sub-codecs
  included, always hold more bytes than a buffer can is refused when it is
  compiled. A negative or oversized literal size is
  refused when its type is built (`Dsl.literal_size`).
- **Bytes never choose an unchecked offset.** An offset that depends on the
  data (after a variable-size field, or set by a parameter) is always read
  with a check.
- **Offsets do not wrap.** The start of a field after a variable-size one
  and the end of the record are sums of sizes read from the input. They are
  added with saturating arithmetic (`Codec_repr.offset_add`), so a sum past
  `max_int` is `max_int`, past the end of any buffer, and the frame check
  rejects it. A span is tested as `first > len - size`, which cannot
  overflow.
- **Input never raises `Invalid_argument`.** Bad bytes give a parse error;
  `Invalid_argument` is for misuse of the API (a negative offset to
  `encode`, a missing `env`, a field the codec does not hold). A check and
  a decoder take their record's offset from the caller and refuse a
  negative offset and a record the buffer cuts (`View.check`,
  `Codec.decode`, the generated `check` and `decode`): a negative offset is
  the end of input at that offset, and a buffer that cuts the record the
  end of input of the first field cut.
- **Bytes rewritten after a check are input.** A read of a checked record
  (a view's accessor, `View.get`) reads its bytes again with no check
  of their own, and never raises on them.
  A field those bytes move out of the buffer, placed again after a span,
  reads as absent: 0 for an integer, `false` for a bit, an empty slice or
  string for bytes, and `None` for an optional field, which bytes that
  turn it off make absent too. The accessor keeps its type, in the
  generated views and through `View` alike, so a generated view still
  reads a field that is not optional with no allocation.
  `View.get` answers a field whose bytes no longer decode the same way, with
  the zero of its type, and every type has a zero. The zero of a casetype or a
  union is its first case, that of a sub-record holds the zero of each
  field, and that of a lookup is its first entry, as an ASN.1 or CBOR
  component has its own zero. It is the default
  instance Protocol Buffers and Cap'n Proto readers answer for a message
  they cannot read, and it keeps one read, `View.get : 'r t -> ('a, 'r)
  Codec.field -> 'a`, where an error would need a second, result-returning
  read of every field. The read decides it on the error a bounded read or a
  check raises, never on an exception of the standard library. A map's
  decode is the caller's code. The read hands it the value the bytes hold,
  or the zero of its wire type, and what it raises on them reaches the
  caller.
  `View.sub`, and the generated `sub_<field>` of a field that holds a
  record, refuse a sub-record those bytes move.
- **Field order.** Reads and checks run in declaration order, so the error
  names the first bad field. The walk `decode` runs on a record without
  parameters reports the same error as the check pass: it checks the frame,
  then the fields in order, then the `where` clause, and leaves a failed
  constraint of a fixed-offset field to the record's check pass, which names
  the first one.
- **One answer.** `decode` fails exactly when `View.check` does, and both agree
  with the EverParse C validator; the differential fuzzer checks this.

The `paranoid` build profile swaps the unchecked reads for checked ones, so
the test suite and the fuzzers report any read outside the frame as an
exception instead of reading past the buffer.

## Generated code

`Wire_ocaml` writes a codec out as OCaml with the same three phases. It reads
the codec once into a plan, over variables unique in the plan. The plan
holds, in the order the codec checks them, runs of fields at constant
offsets (prefixes), spans whose size an expression gives, optional fields
(gates), sized windows (regions) and where clauses. One walk over the plan
writes every function that checks a record, for a codec of any shape in
scope. These are `check`, the decoders, `refused` (the function that finds
the codec's error) and the folds the module declares (`Wire_gen.fold`).

One lowering (`Wire_gen.Lower`) puts them in one module per codec, whatever
its shape, as the typed tree `Wire_gen.Ir` that `Print_ocaml` prints. The
module holds the walks, and the check and the views of every codec the walk
covers. Where the codec is a fixed record of named scalars, it also holds
that record, its decoder and `encode`. The views read the fields, with no
second check nor second read beside them. The walk reads a field under a
map `~maps` names as its value on the wire, in a record of any size, in a
case of a casetype or a union and in the elements of an array: `check`,
`refused` and the reductions call none of the map's functions, which are the
caller's code. Its accessor and the decoders pass that value to the map's
decoder, a fold calls the decoder only where it calls its function, and
`encode` writes what the map's encoder gives. A field under a map `~maps`
does not name is read by the walk as its value on the wire, in OCaml and in
Rust. The module calls none of the map's functions, and checks the bound of
a `lookup` and the cases of `variants` on the wire value, as it checks an
enum. One under `bit` is the `bool` the codec decodes, its value
tested against zero where it is returned, and is written as 1 for `true`, as
the codec writes it.
`Wire_ocaml.make` declares the module, `Wire_ocaml.main` writes it, one dune
rule per module.

Every failure of `check` answers `-1`, so the order of its tests is not
seen, and its walk moves the checks of a field that a union dispatches on,
its enum and a where clause on it, after the dispatch, into each case. There
the tag is the constant the case fixes, and each check folds to what it
tests for that tag. ITCH's length check compares the length against a chain
of ten `if`s on the message type, and is `length = 36` in the case of an Add
Order. The enum check disappears there, and the branch on the message type
is the first test after the loads. A `match` on the message type in place of
the chain, which OxCaml compiles to a jump table, counted 9.4 instructions
more per message on the ITCH feed of `bench/apps` (208.2 against 198.8),
where the chain's first two tests, Add Order and Order Delete, select 72% of
the messages. Only the default case, which no constant fixes, keeps both
checks as the codec states them. The walks that name the failing field keep
the codec's order.

A fold takes its consumer as an argument, `~f`, and hands it the fields of
its `Wire_gen.fold`, the list `View.fold` takes, each labelled by its
path and in its accessor's type, an option where the field may be absent. A
module declares as many folds as it names, `fold` by default and the others
by `Wire_gen.fold ~name`. Its walks, `fold_step` for one record,
`fold_step_frames` for slots and `fold_step_index` for an index of frames
(`<name>_step` and so on for a fold named otherwise), are `[@inline always]`
and `fold` itself `[@inline]`; they hold the fields as `int64` (`int64_u` on
OxCaml) and convert each to its accessor's type only where they call `f`.
OCaml without flambda never inlines a function passed as an argument, nor a
function whose body defines a closure: on stock OCaml each record the fold
accepts is one indirect call of `f`, and each present optional field a
`Some` allocated for it. OxCaml inlines `f` where it inlines `fold`. The
runtime's loads are inlined across units by the release profile.

Closure, the middle end of OCaml without flambda, inlines a function by
substituting its arguments in its body, and an application of a parameter
stays the application of an unknown function: a walk inlined in `fold` and
given `f` calls `f` through `caml_applyN`, which on arm64 passes the
arguments past the eighth through the domain state (`caml_apply23` for the
22 fields of `g_flow`, about 70 instructions a call). A reduction's step is
the module's own code, so where the compiler does not inline a closure
passed to a walk (`Target.inlines_closures`, false on OCaml) the walks run
the step in place, its state in `ref`s they bind, where they applied a
closure over those `ref`s at each record. Counted by `sh bench/count.sh` on
the frame-loss reduction of `bench/apps`, 100,000 frames, seven runs each,
interleaved, the load average between 4.5 and 7.5: 24.1 instructions and
9.3 cycles per frame on OCaml 5.4.1, from 45.9 and 15.5; 18.5 instructions
with flambda, from 18.3. OxCaml, which inlines the closure, keeps it, and
its module is unchanged.

An iter runs its fold from `()` with a closure that passes the fields on to
the caller's `f`, so on stock OCaml each record it accepts is two indirect
calls, the closure's then `f`'s. Walks of the iter's own, the fold's written
again to call `f`, made it one: on the routing iter of `bench/apps`,
100,000 packets, nine runs each, interleaved, the load average between 3.2
and 5.5, 67.2 instructions and 18.7 cycles per packet against 89.1 and
19.8, and on the ITCH handler 232.4 instructions per message against 254.4,
its cycles unchanged at 101 to 106. They wrote every walk twice: the folds
of 8 to 64 nested optional fields took 1077 to 7237 lines against 552 to
3632, `ocamlopt` compiled `g_flow.ml` in 1.9 s against 1.0 s, its text 325
KB against 194 KB, and F* proves no walk of such an iter, whose visitor
takes no accumulator. 1.1 cycles per packet on one workload does not pay
for that, so the iter keeps the adapter and the fold's walks.

What generated OCaml allocates and calls indirectly per record on stock
OCaml, read from `otool -tV` of the loops of `bench/apps` and `bench/rust`
and of the modules they call, each a cost the API, or the trade above,
asks for:

| Loop | Per record | Why |
|---|---|---|
| routing, `iter` | two calls: the adapter through `caml_apply2`, then `f` | `f` is the caller's closure; the iter runs the fold's walks |
| routing_write, `check` then `encode` | 5 words, the view and its `Ok`; 8 words, the record | the view holds its buffer; `encode` takes a record |
| gateway, `check` per frame and per packet | 5 words each | the view and its `Ok` |
| gateway_write, `encode` | 12 words per frame, 8 per packet | the record |
| frame_loss, the reduction | nothing | |
| ITCH, `iter` | two calls, the adapter then `f`; 5 words, the case's view and constructor | as routing; `f` takes `Body.t`, and OCaml has no `local` (below) |
| flow, `fold` of 22 fields | one call of `f`, through `caml_apply23`; 2 words, the `Some`, per present optional field | `f` is the caller's closure and takes `option`s |

Taking `f` makes one fold API for both forms and both compilers, at a cost on
stock OCaml only. Counted by `bench/count.sh` on the first 1,000,000 packets
of the MAWI trace, on branches that each wrote one form, instructions per
packet:

| Row | OCaml 5.4.1 classify | OCaml 5.4.1 parse | OxCaml classify | OxCaml parse |
|---|---:|---:|---:|---:|
| fused fold, visitor module named in the dune rule | 240 | 164 | 203 | 77 |
| fused fold taking `~f`, fields positional | 503 | 409 | 205 | 88 |
| `fold ~f` where `f` gets a view and re-reads its fields | 359 | 261 | 258 | 172 |
| check/view loop | 326 | 238 | 259 | 174 |

On OxCaml the closure is inlined, and the fold costs what the fused fold with
a named visitor costs. On stock OCaml 5.4.1 `f` is never inlined, so each
record is an indirect call (`caml_apply29`, 22 arguments through the domain state),
and the fold takes about twice the instructions. A visitor given a view loses
fusion on both compilers, so `f` gets the fields.

`f` takes them labelled by their paths, the accessor names joined with `_`
(`~ipv4_protocol`, `~ipv4_tcp_dst_port`), and `Wire_ocaml.make` refuses two
fields that give one label. Positional fields of one type swap silently, and
two of the three folds of examples/ and bench/ hand several fields of one
type (`g_selected` in bench/rust 16 fields, `g_flow` 22, among them
`UInt16.t option` and `UInt32.t option`). The labels cost nothing: on the row
`wire.ocaml fold, selected fields, parse only` (the fold of `g_flow` over an
index), counted by `sh bench/count.sh 1000000 ROW
_build/default/bench/rust/bench.exe flow _build/bench-flow/mawi.pcap RUNS
ROW`, two runs each, `f` taking its fields positionally counts 397.0 and
396.6 instructions per packet on OCaml 5.4.1 and 92.4 and 94.0 on OxCaml
5.4.0-ox9, and labelled 397.1 and 396.6, and 94.0 and 93.6. The interpreted
fold's fields are a list, a value, which cannot carry labels; the Rust
closure takes them positionally, as Rust has no labels.

`f` takes a casetype's case as the constructor of its variant, with the view
of the case's record inside, as `~body:(Body.Add_order v)` in the module of
an ITCH message. On OCaml the walk allocates the constructor and the view for
each record it accepts, five words. On OxCaml `f` takes the case `local`
(`f:('a -> body:Body.t @ local -> 'a)`), so that it keeps neither: `fold`
makes one view and the constructor of each case around it once a call, and
the walk sets the view's offset and hands `f` the constructor of the case
the record selects, allocating nothing per record. The views of those cases
are of one type with a mutable offset, each case module's `t` the first
one's in the implementation and abstract in the interface. On the ITCH feed
of `bench/apps` the OxCaml row spends 201.3 instructions per message, from
209.6 with the views allocated (`bench/count.sh`, 1,000,000 messages, five
runs each, interleaved). A view on the stack instead, `stack_` allocated for
each message, counted 217.4: OxCaml keeps the stack's pointer in the domain
state, so each allocation loads and stores it, and the loop saves it before
the handler's call, reloads it after, and restores it at its back edge.
Setting the offset is a store to a mutable field, which OxCaml on arm64
precedes with a `dmb ishld`
([bench/README.md](../bench/README.md#itch-a-market-data-handler-per-message-benchitch)):
a copy of the binary without that barrier counts 112.5 cycles per message
against 118.0. The view on the stack, whose stores initialise it and take
no barrier, now counts 216.4 instructions and 116.8 cycles against 200.5 and
118.8, within the spread of the counts; with every barriered store made a
store-release `stlr`, as OCaml 5.4.1 emits it, the shared view counts 96.0
cycles and the view on the stack 99.5.

The interpreted form has the same concepts under the same names, so code
written against a generated module's views runs on `View` once a
module gives `View` those names, as [doc/api.mld](../doc/api.mld)
shows; `bench/rust/swap.ml` does so for the headers of the flow benchmark
(`make bench-flow-swap`).

The fold's loop over slots is unrolled four times, then walks the remaining
frames one by one. OCaml polls for signals and other domains once per loop
iteration, so the unrolled loop polls once per four frames. An iteration
computes where its four frames start and loads, for each, the fields in its
leading bytes that choose a nested optional field (the IPv4 protocol of a
packet stack), before the first frame's checks. On input whose kind varies
from frame to frame, the branch on that field mispredicts often, and the
next frame's choice then waits for no load. The loop over frames that hold
the leading prefixes comes last in the function, where the compiler closes
it with one branch. On OCaml the loop over frames too short for it is a
function of its own, called once per batch, so that its variables take no
register from the main loop.

The fold over an index of frames (`fold_step_index`) cannot compute where a
frame starts: each start is a load
from the index, and only the frame's length says which of its bytes may be
read. Its loop is pipelined one frame deep instead. On OCaml it walks one
frame an iteration, so that it writes the walk of a frame once and the
function it is inlined into holds one copy of the walk. On OxCaml it walks
two frames an iteration, then the frames left one an iteration, three copies
of the walk: the fold of `g_flow` spends 97.0 instructions per packet on the
first 1,000,000 packets of the MAWI trace, from 106.3 one frame an
iteration, and 25.5 cycles, from 25.7 (`bench/count.sh`, nine runs each,
interleaved). Four frames an iteration spend 94.2, but the largest fuzz
shard of the OxCaml lane (`fuzz/diff/ocaml-ox`, dev profile) then takes
2,927 MB to compile, at the 3 GB each of two jobs at a time gets on an 8 GB
CI runner, against 2,300 MB at two frames and 1,568 MB at one.
Before it walks a frame, it loads the next frame's offset and length, tests
that the next frame lies in the buffer and holds the bytes the frame loop
above knows. If so, it loads the fields in those bytes that choose an
optional field. These are the fields the frame loop reads ahead, and those
of the leading prefixes too, such as the Ethernet type and the IPv4
protocol of a packet stack. OCaml reads ahead only the fields of one byte. A frame
so tested is walked as the frame loop walks one, knowing those bytes, with
those fields as variables; any other goes through the walk of one frame. On
a trace whose kind of packet changes from frame to frame, a mispredicted
branch of one frame then leaves the next frame's choices waiting for no load
of the index or of the frame.

The fold over records back to back (`fold_step_seq`) walks a record where
the last one ended, two records an iteration. On OxCaml, where the walk of a
record starts with the bound test of its first bytes, the loop runs while
that many bytes are left, and the walk takes the test as made: a whole
packet stream is tested once per record for its header, not once for the
loop and once for the header. Bytes left that are fewer are the record the
walk refuses at the cursor.

The module also has the views of its codec. `check buf ~off` answers `Ok`
of a view, the record's buffer and offset, for a record it accepts, and the
codec's error otherwise, as `View.check` does. Its walk, `check'`, is
the walk of the fold with no output: it answers `off` for a record it
accepts and a negative `int` otherwise, so the check accepts exactly what
the fold accepts. A codec of variable size checks a record in a window,
`check ~len buf ~off`, the bytes to the end of `buf` by default; a codec of
constant size takes none, and its bounds fold into one test of `off`
against `length - size`. The error is found off the hot path, by `refused`
on the window's bytes; a negative `off` or a window the buffer does not hold
is an `Unexpected_eof` at `off`, and the check never raises. `check'` stays
inside the module, with the buffer's length an argument, as `fold`,
`decode`, `refused` and `encode` read it once; only the view leaves the
module.

The view holds its buffer, so a program checks a record and reads its
fields with one value, as with `View`, where the view of the walk is
an `int` that every accessor takes with its buffer. The answer is a global
`result` on both targets, so a program prints, returns or keeps the error on
OxCaml as on OCaml. The error is found by `refused`, out of line, from the
buffer, the offset and the window alone, and `check` builds both answers
itself, `Ok` of the view and `Error` of what `refused` answers, so that
flambda2, inlining `check` where its answer is matched, builds neither block
on the path that accepts the record: on OxCaml the routing loop allocates
nothing. Where `check` answered the whole `Error` from its out-of-line
function, flambda2 could not see into the joined answer and allocated the
view and its `Ok` per record (62.8 instructions per packet). On OxCaml each
accessor takes its view `local`, and that of an integer is
`[@zero_alloc]`; a check flambda2 does not inline, as across modules in
dune's dev profile, allocates its view. On stock OCaml the view and its `Ok`
are two blocks allocated per check, five words. Closure removes a block
only where a field read takes it in place, never through the join of
`check`'s two answers, and writes the same machine code for a `check`
marked `[@inline always]` as for `[@inline]`. One view and its `Ok`
allocated once and updated by each check would hand out a view the next
check moves, and store the buffer through `caml_modify`: the routing loop
that writes counted 258.1 instructions and 35.2 cycles per packet with it,
against 169.3 and 27.8 (`bench/count.sh`, 100,000 packets, five runs each,
interleaved, the load average between 2 and 4.4). Counted by `sh bench/count.sh` on the
routing workload, 100,000 packets (`bench/apps/bench.exe run FILE 100000
RUNS ROW`), and on the 200,000 packets of the `mix128-random` corpus of
`bench/rust` (`bench.exe run FILE 128 RUNS ROW`), `--profile=bench`,
instructions per item, before (the `int` view taking its buffer) and after
(the view holding it):

| Row | OCaml 5.4.1 | flambda 5.4.1 | OxCaml 5.4.0-ox9 |
|---|---:|---:|---:|
| routing run, `wire.ocaml` | 43.8, 77.5 | 48.7, 80.9 | 34.9, 41.9 |
| `wire.ocaml View.check/view, linked headers` | 187.4, 286.0 | 202.7, 308.5 | 150.5, 183.1 |
| `wire.ocaml fold, selected fields` | 330.5, 330.6 | 102.6, 101.4 | 71.6, 70.7 |

The fold, which keeps the `int` walk inside, counts the same before and
after. The 7 more instructions of the OxCaml routing loop are the call to
`refused`: the loop's `Error _` drops the error, but the call stays on the
path back into the loop, and since arm64 OCaml saves no register across a
call, the loop's buffer, count and length live in stack slots that the path
which accepts a record reloads (`otool -tV` of `Loops.routing`). With a
constant error in place of the call, a loop of the same shape, whose view
and answer were `local`, counted 7.2 instructions fewer (40.5 against
47.7). Marking `refused` `[@cold]` costs 2.4 more. An error found only where a
program reads it would need a lazy value in `Error`, which is not the
interpreted API's type.

A record only its frame refuses has no such call. Its size is constant and
no field has a constraint, an enum or a map, so the one error `refused`
can answer is the end of input. `check` builds that error in place from
`off` and the buffer's length, and a program that drops it keeps nothing of
it. The frame is one test,
`off lor (length - size) lor (length - size - off) < 0`: `off`, the room
for a record in the buffer and the room after the record are all
non-negative or the record is refused. The last subtraction cannot
overflow once the first two are non-negative; without `length - size`, an
`off` near `max_int` in a buffer shorter than the record wraps it to a
positive number. The walk's answer joined a `-1` with `off` before the
test of its sign, three moves and a branch on the path that accepts
(oxcaml/oxcaml#8182); the one test has no join. `check'` is written
only where a fold or a decoder of the module reads it. The space packet,
the TM frame and the CLCW of bench/apps are such records. The OxCaml
routing loop goes from 50 instructions on the path of an accepted packet to
44 (`objdump -d` of `Loops.routing`), and counts, by `sh bench/count.sh`
as above, median of five runs, 44.1 instructions per packet against 49.9
where it reads and 82.2 against 92.1 where it also writes each header. On
OCaml 5.4.1 the same rows count 79.0 against 85.1 and 132.8 against 134.2.
A record with a check keeps `check'` and `refused`.

On OxCaml `write` stores each word of more than one byte at an `int64_u`
distance from the offset it untags once (`set_u32be_at`,
`Int64_u.add o #4L`), as the accessors load, so the second store of a record
is the first one's address and a constant, where an `int` offset is added,
then untagged, for each store (oxcaml/oxcaml#8171): 79.7 instructions per
packet against 82.2 on the routing loop that writes.

A record is written by `encode`, the one record write; the labelled
`write buf ~off ~f1 ... ~fn` it calls is not public. On OxCaml `encode`
takes a record whose fields are all immediates `@ local`, and costs what the
labelled `write` cost. Counted by `sh bench/count.sh` on inputs of 100,000
items, median [range] of five runs, instructions per item, the bench/apps
loops that build the record where they write it count, against the same
loops calling the labelled `write`, on OxCaml 5.4.0-ox9 81.2 [80.1, 81.9]
against 81.0 [79.9, 81.0] per packet on `routing_write` and 593.3 [589.2,
601.9] against 590.7 [588.3, 593.5] per frame on `gateway_write`; on OCaml
5.4.1, which allocates the record, 168.5 [167.9, 169.2] against 131.4
[129.7, 134.6], and 1603.8 [1598.2, 1606.7] against 965.0 [961.6, 967.8].
An OUCH order holds strings and 32-bit fields, so its record is on the heap
on both compilers. The ITCH loop, which encodes one for 15,270 of 1,000,000
messages, counts 208.7 [208.5, 208.9] against 207.2 [207.1, 207.6] per
message on OxCaml, and 257.3 [256.7, 257.8] against 254.5 [254.2, 255.2] on
OCaml.

An optional field's accessor answers an option, as `View.get` does, and is
`[@inline always]` with no `[@zero_alloc]`: a call that is not inlined
allocates its `Some`, and flambda2, inlining it where the caller matches the
option at once, builds no block. A CLCW loop reading an optional field
through such an accessor, counted by `bench/count.sh` on OxCaml 5.4.0-ox9
with `--profile=bench`, spends 62.0 instructions and 8.5 cycles per word,
against 62.6 to 63.1 and 8.2 to 8.7 where the accessor read 0 beside a
presence `bool`; stock OCaml spends about 14 instructions more per read, for
the `Some`.

Each named integer field is an accessor named after
it, an optional one answering an option, `None` where it is absent, as
`View.get` does, and each field that holds a record an accessor that answers the record,
copied as `View.get` copies it, and `sub_<name>`, which answers the view of
that record's module as `View.sub` does, each `None` where the record is
absent, one module per codec, named after it (`CapturedIPv4` is
`Captured_ipv4`, written once for the IPv4 and IPv6 fields that hold
`StackTCP`). Each record is planned on its own (`Wire_gen.Plan.apart`), each
record a field holds kept as a span of a variable for its size, so an
accessor walks its record's own nodes only. A field at a constant offset
inside the bytes a view of its record is known to hold, the leading prefix of
its plan, is one load from the view. Anything else is placed again. The
accessor reads the fields that place it, tests the conditions of the
optional fields around it, and checks each span not to be negative and each
read to lie in the buffer. It makes none of the record's own checks, which
the check that gave the view made. Bytes written after the check are input
the accessors read again, and no accessor raises on them. A sub-record they
move is refused, and an optional field they turn off is absent (`None`). A
field they move out of the buffer reads as absent too, `None` for an
optional field and otherwise 0, `false`, an empty slice or string. No read leaves
the buffer, and `View.get` answers the same.
The conditions read their bitfields through the bitfield's word, so that
tests of bits of one word are one masked test, as in the check; fields that
share a 64-bit word at a constant offset are read from one load of it, and
an unsigned 32-bit field is the top half of the word that starts on it when
that word is known to be there. A span followed by a read tests its size
against the room the read needs, so one test covers both. On OxCaml the
values the tests read are `int64_u`, as in the check, and the value an
accessor returns is read as an `int`. A record placed after a record of
variable size is placed by that record's `end_at`, the walk of its spans to
its end. The views of a run of optional fields, or of optional fields nested
inside each other, cost about 130 lines and 750 to 880 words of code per
field, on either target: a module per level, each accessor walking only
its record.
The walk that finds the error is cut the same way. The module of each
record a field holds has a member `refused buf off room`. It answers where
the record at `off` ends in the `room` bytes after it, or else the first
error in it with its path from that record. The walk of the record that
holds it calls it where the record starts and names the error through its
field, so the error walk grows with the records, not with how deep they
nest.
An accessor returns the field's value as the codec decodes it. A 16-bit
integer is a `UInt16.t`, typed at the accessor's end from the `int` it reads
by `cast` and the carrier's `int_eq`, which the compilers inline to nothing.
A 32-bit integer is a `UInt32.t`, through a proof the module binds once
where ints have more than 32 bits. A bitfield is an `int`. A named field
of bytes is a slice of the buffer or a copy. An integer or a bitfield in the
leading prefix that no constraint, enum, size, presence or where clause
reads also has `set_<field>`. It is one store, or a load and a store of a
bitfield's word. Since no check reads the field, the record still passes its
check, as in the one-store case of `View.set`. Any other field is written by `encode`.

A field of 64 bits, an integer or a float, is held as the word its load
gives, an `int64` (`int64_u` on OxCaml), in every walk, since no `int` holds
its values. This includes the check's walk, which holds its other values as
`int`. A constraint, a condition or a where clause that reads one is
computed on 64 bits, as unsigned integers, as the codec computes it
(`Expr_compiler.wide_of`). 3D proves it within 64 bits and types a size as a
32-bit integer, so a size reads one only under a cast 3D proves, and the
integer is then narrowed with no test. Its accessor answers the codec's
carrier, `Wire_runtime.UInt64.t`, `int64` or `float`, which is boxed where it
is returned: such an accessor is not `[@zero_alloc]`, and allocates nothing
where flambda2 inlines it into code that reads the word. A 32-bit float is
held as its bits, an `int`, and made a `float` and back by
`Wire_runtime.Float32`, as the codec does, so a signalling NaN keeps its bits. A `uint` of 1 to 7 bytes is an `int` too, read by
the loads of 4, 2 and 1 bytes that make it, and typed
`Wire_runtime.UInt63.t`, which is `Optint.Int63.t`. A `uint_var` whose size
the record gives is a span, read by `Wire_runtime.UInt63.be` or `le`, the loop
the codec reads it with, so it answers what the codec answers for any size. A
fold holds each of them as an `int64`, a float as its bits, and hands `f` the
accessor's type. In Rust they are `u64`, `i64`, `f32` and `f64`, held in the
walks as the `i64` of their bits.

A field that takes the rest of its window (`all_bytes`, `all_zeros`) or ends
at a zero byte (`zeroterm`, `zeroterm_at_most`) is a node of its own in the
plan, a tail. A tail takes the bytes its window has left, or those up to
the first that is zero, and `all_zeros` requires each of them to be zero. A `zeroterm_at_most` is
such a tail in a region of its size, which it may leave some of, as 3D reads
it. The walk checks no bound of a tail. The check before a tail is never
left to the code after it, so its position lies in the window, and it takes
no more than the window has left. `Wire_runtime.Unchecked`'s `zeros` and
`nul_end` scan its bytes, one 8-byte load at a time while 8 remain. A word holds a
zero byte exactly when `(w - 0x01..01) land lnot w land 0x80..80` is not
zero. Its accessor answers a `string`, as `View.get` does, a copy
of the bytes up to the end of the view's window or of the region of its
record around it, and `""` where a byte that must be zero is not, or none is.
A view of a record that has such a field, or holds a record that has one,
holds the end of its window beside its buffer and its offset. That end is
the end of the `len` bytes `check` was given. For the view an accessor
answers of a record a field holds, it is the end of the region around that
record, or else the end its own view holds. No accessor reads a byte past that end, so a view reads what
`decode` of its window gives, whatever bytes follow. A view of any other
record holds its buffer and its offset alone. In Rust the view borrows the
bytes of its window, the accessor answers a `&[u8]` of them, and the walk
scans its slice with `position` and `all`.

An array or a repeat is a node of its own too, which holds its elements.
Their bytes are a span, checked as any is: an array's count times the bytes
of an element, or a repeat's budget. The node also holds the nodes of one
element over variables no node outside reads. These are the element's
fields at constant offsets from its start, the arrays of a constant size it
holds and its where clauses. The generators read
elements of a constant size, which `Wire.array` requires, and refuse a
repeat of elements of variable size (`zeroterm`, a record of variable size,
a record holding a repeat its own field sizes, a `casetype`): each element
is the slot of `stride` bytes after the one before. The walk tests that a
repeat's budget is a whole number of elements, unless the sizes prove it,
and where an element has a check, a constraint, an enum or a where clause,
runs them in one loop over the elements, a local function of the buffer and
two positions that closes over nothing, so neither compiler allocates it and
OxCaml's check stays `[@zero_alloc]`; it answers at the first element that
fails. Elements with no check cost the span alone. The accessor answers the
list `View.get` answers, built from the last element down by a loop of the
same kind. Each element is its value in its carrier, a slice or a string of
its bytes, or, for an element that is a record, the view of its module. It finds the elements' bytes again, a size not negative and an
end inside the buffer, so bytes written after the check give some elements
of the buffer and no read past it. The values read a record's list through
its accessor, `encode` refuses a list whose elements do not fill their bytes,
and the walk that finds the error names the field for a budget its window
does not hold and for an element its bytes do not, and the element's own
field under it for a record's failed check, as the codec does. In Rust the
walk checks the chunks of exactly an element's bytes and the accessor answers
a `Vec`.

A codec the walk covers whose record is not one of named scalars at
constant offsets has its values written beside the views (`Lower_values`).
Each record its module holds has a record type and a printer, and `of_view`
reads each field through its accessor. `encode_at ~write` walks the plan
from the values, writing them with `write`, and refuses a record whose
values break a size, a presence or a check. `size` is the same walk with no
write. The codec's own adds `decode` and `encode` (and Rust's
`validate`).
Each optional field of a record is a function of its own in `encode_at` and
in the walk that finds the error, named with a prime that no accessor's
name has, so each function stays small. `decode` is the check, then `of_view`; where the check fails,
`error_at` walks the plan as the codec walks the record and answers the
codec's error, field path and offset included. The checks of the fields at
constant offsets of the record decoded, through optional fields and records
held there, come before its fixed bytes. A record entered at a variable
offset checks its bitfields before its fixed bytes. A short field is named
only when it is checked, and a short span names the record that holds it.
A region is measured first. Each record's check pass calls those of the
records it holds, so the code stays linear in them; the views and values of
a level of nested optional fields cost about 133 lines.

The invariants above hold for the generated code as follows.

- **Unchecked reads stay in the frame.** A prefix is read only after one
  check that the bytes it spans, and those of the prefixes and where clauses
  right after it, lie in the current window: the record's frame, or the
  window a region gives its contents, whose size is itself checked to lie in
  the enclosing one. A span's size is checked against the window too, and
  checked not to be negative unless a range or a passed check proves it.
  When every case of a dispatch starts with the same span, its size is
  checked once before the dispatch. The check is remembered with its window,
  so a region, which opens a new window, checks its own spans. The window
  holds at least the bytes the range of its size proves, so a region of
  constant size checks no bound for the prefixes it holds, nor, when it is
  exact and they fill that size, where they end.
  A span's check, or that of a region whose contents load no byte, is dropped
  when the next check, which runs before any read, covers its bytes too. This
  needs ranges to prove the size not negative and its end inside the native
  int. A bound is compared with the terms shared by its position and its size
  cancelled, so the IPv4 payload check is `total_length <= stop - 14`.
  Positions are relative to the window, so adding the window's offset to
  reach a byte cannot overflow, and a short frame in `fold_step_frames` cannot
  borrow bytes from the next. The generator adds the codec's constant
  offsets and sizes with saturating arithmetic, capped at
  `Sys.max_string_length + 1`. No buffer is that long, so a prefix that ends
  there fails its bound check, and no sum wraps. The entry of `fold` and
  `decode` checks `off` and `len` against the buffer. With `len` not
  negative, `len > Bytes.length buf - off` rejects an `off` past the buffer,
  so no entry tests `off > Bytes.length buf`. Where the walk starts with the
  bound check of a prefix, that check rejects a negative `len`, so the entry
  tests `off < 0` and that bound only; the frame loops test `len < 0` too,
  and raise `Invalid_argument` instead of rejecting. `fold_step_index` makes
  the same test for each frame of its index, against the buffer's length read
  once before its loop, and checks once that its two arrays have the same
  length, so that the loop reads both without a bound check. It loads a
  frame's fields ahead only once that test, and a length of at least the
  bytes those fields end in, has passed.
  An accessor of a view reads with no check only the leading prefix of its
  record, which the check, or the accessor that placed the record, tested
  to lie in the buffer; a field it places again is read after a test of
  its position against the buffer's length, and positions stay at or after
  the view, since a span that may be negative is tested.
- **Arithmetic agrees with the codec.** An addition, subtraction or product
  whose operands' ranges keep it inside the native int is written as plain
  arithmetic; any other is checked, and an overflow rejects the record, or
  in the error-finding function raises the codec's error at the same place.
  The codec refuses a divisor that can be zero where its checks run in
  order, so a division or a remainder divides as written when the ranges
  prove its divisor positive, and otherwise tests it: a zero, which only
  bytes changed after their check give an accessor, makes the quotient 0, and
  no code divides by it. `sizeof` and `sizeof_this` are the constants 3D
  gives them, in the plan.
  Code that holds a value of more than 31 bits refuses to load where ints
  have 32 bits or fewer; the rest runs on js_of_ocaml and wasm_of_ocaml as
  written.
- **Branches only drop what they decide.** A run of optional fields whose
  conditions exclude each other, the cases of a tag, is one decision tree
  that tests each atom of their conditions at most once on a path. What a
  branch learns (a tag's value, a passed check) simplifies only the code on
  that branch. The code after an optional field is copied into its
  branches only while it is short, holds no optional field and the copies
  along a path stay under 16; otherwise it is written once, in a local
  function the compiler turns into a jump.
- **Outputs are bound once.** An output under at most four optional fields
  nested inside each other (`Plan.slot_depth`) is immutable: bound where its
  field is read, to its absent value where the field is absent, and passed
  to the function after the field. Realistic codecs nest no deeper, and
  OCaml without flambda specialises each path over such bindings. A deeper
  output is a mutable local: bound once to its absent value where the walk
  starts, in each frame for `fold_step_frames`, and assigned where its field is
  present, so an absent field writes nothing for it and the function after
  one does not take it. An output is thus written by at most four optional
  fields, and the code grows linearly with their number, nested or not,
  whatever outputs it hands out: `n` of them nested inside each other that
  hand out every output give about 1,400 lines at 32 and 2,700 at 64.
- **Parameters and actions are values of the walk.** An input parameter is
  an argument of the walk, as an `int`, held as the walk holds values from
  its start, and a variable of the plan, so its range bounds the arithmetic
  over it as a field's does. An action is two kinds of expressions over the
  plan's variables, written in place once its field is checked: one that
  holds where the action succeeds, tested as a check is, and one for each
  output parameter it sets, bound to a variable that shadows the output's
  last binding. A statement after an `If` is copied into both branches, and
  a variable the action binds is read as the expression it was last bound to,
  so no local function, join or mutable variable holds an action, the code
  after it is written once and nothing is allocated. An output's accessor
  writes the same expressions from the fields they read and the inputs the
  view holds.
- **Mutable locals are never allocated.** The generated code only reads and
  assigns such a local in place, in the walk or in one of its local
  functions, and only applies those in tail position. OCaml without flambda
  then makes the `ref` a mutable variable, in a register or a stack slot,
  and the function a jump. On OxCaml an `int64_u` has no `ref` and a `let
  mutable` cannot be read in a local function, so the local is a one-field
  record of `Wire_runtime.Target`, which flambda2 unboxes; `[@zero_alloc]`
  checks it.
- **Selecting outputs keeps every check.** A field is read when an output
  needs it or a check, a size or a condition reads it; every check runs
  either way. A scanner names no failed field, so it merges an equality on
  the top bits of a word and a lower bound on the bits right below into one
  range test of the word: the IPv4 version and header length are one byte in
  `[0x45, 0x4f]`.

On OCaml, the fold's walks hold each field value as an
`int64` and each position as an `int`. The other functions hold both as
`int`, and on OxCaml every function holds both as `int64_u` but `refused`
and the members `refused` of the records a field holds. That walk runs
once, on a record already refused, and allocates the error it answers, so
it holds both as `int` on every target. Written with `int64_u`, the error
walk of 32 nested optional fields takes 6,502 words, 1,795 more than on
OCaml. A function takes its positions as `int`, and a load
answers one, so a walk that holds `int64_u` widens them. The tree drops
a conversion that changes nothing. A constant converted is the constant,
and an `int` widened and narrowed back is the `int`. A signed comparison
of `int`s widened, or of one and a constant, compares the `int`s, as sign
extension keeps their order. The fold's walks keep their comparisons as
they hold them, since compared as `int`s the OxCaml fold of the stack counts
0.3 more instructions a packet (`bench-rust-count`, `fold, selected
fields`, 75.5 against 75.2 on `fixed64-random`).

The stock compiler tags an `int`, so each field taken out of a word and each
operation on it costs an instruction or two for the tag. An `int64` that is
bound with `let` and passed only to primitives and inlined functions stays
in a register, neither boxed nor tagged. No `int64` crosses the call to `f`,
which takes each field in its accessor's type. A word the runtime loads is
unboxed where the load is inlined. Dune's dev profile compiles
`wire.runtime` with `-opaque`, which prevents that, so each word allocates
there.

A position stays an `int` because a load takes one. A size stays the `int64`
it is computed as, and so does a window whose length is a size. Only the end
of a span narrows it to an `int`. The `int64` holds the codec's 63-bit value
sign-extended, with the arithmetic of the `int64_u` on OxCaml, so the fold
accepts, rejects and hands out what the codec does.

Where ints have 32 bits or fewer (js_of_ocaml, wasm_of_ocaml), an `int64` is
a heap value. The fold's walks allocate at each operation there and run
slower than on a 64-bit target, with the same answers, which the node tests
check.

The fold's walks on OCaml also share one word load between prefixes. A
64-bit word loaded at a constant offset of the window serves every later
prefix whose fields it holds, such as the Ethernet type and the start of the
IPv4 header. A word is loaded only inside the bytes the last bound check
covered, so the check that covers the fields covers the word too.

A region that starts at one term plus a constant, such as the TCP header at
`ihl * 4 - 20` bytes from 34, takes the term as its base and the constant in
each of its loads, so the term reaches a load by one addition. A load that
reads a byte through a wider one never starts before the region's first byte.

The check and the fold of the module `Wire_rust` writes walk the same
plan in Rust, from `Wire_ocaml.Plan`, which hands them the same decisions.
A window is a slice of exactly its bytes. A prefix is checked by
`split_first_chunk`, whose array its loads index at constant offsets. A
size is compared as `u64` with the slice's length, which also rejects a
negative one. The slice's length is the room left, so
a bound needs no cancelling and every span keeps its check. Two bitfields of
one word are one range test where `Plan.word_range` finds one. An operation
the plan checks returns
`None` where the 63-bit int overflows, which rejects the record. A run of
optional fields binds the tail it leaves and its immutable outputs in one
`let`, so the code after it is written once; an output under more than
`Plan.slot_depth` optional fields is a `let mut` bound to its absent value
where the walk starts and assigned where its field is present, so the code is
linear in the number of optional fields, as the OCaml is.

The differential tests compare every generated module with the codec on
random bytes. They compare the fixed records' members on the sampled fixed
records, and the walks and views on every sampled shape and on hand-written
structured cases. The values of the modules with no fixed record are
compared on the same frames, decode written back by encode, and check and
its error exactly. With `BUILD_EVERPARSE=1`, those cases are also run
through the EverParse C validators of their standalone and FFI projections,
compared on acceptance and the bytes consumed. They are compared with every
scalar member of the FFI projection's default visitor too, nested fields
and presence flags included ([the FFI visitor](projection.md#the-ffi-visitor)), an
absent field read as zero. The sampled shapes are compared with those validators
too, on acceptance, the bytes consumed and their top-level integer members.
On OxCaml the scanners hold integers as `int64_u`; the
paranoid profile checks each of their loads too, on the full 64-bit index.

With `BUILD_EVERPARSE=1` and z3, `test/verify/` executes the packet-stack
scanner symbolically and has Z3 prove every unchecked read in bounds and,
in `@test/verify/equivalence`, every answer equal to the EverParse
specification's. It also shows that the scanner makes no check it could do
without. Each check is taken out in turn, and the code without it must read
out of bounds or raise on some input (the check is needed for safety), or
answer differently from the code with it (needed for semantics).
`fold_step` and `fold_step_index_frame`, the walk of a frame whose header
the loop has bounded, answer accept or reject;
`fold_step_frames`, given any arguments, answers whether it raises
`Invalid_argument`, as its argument checks decide. Runtest
classifies every check of these three on OCaml, and fails if one is
redundant or undecided, or if it finds none. `@test/verify/classify` does the
same on OxCaml for `fold_step` and `fold_step_index_frame`; the argument checks
of the OxCaml frame loop, written by the same code as on OCaml, are not
classified there. The classifier does not show that a loop ends, so
`stride <= 0` is needed because a negative stride must raise, not because
a zero one would loop.
