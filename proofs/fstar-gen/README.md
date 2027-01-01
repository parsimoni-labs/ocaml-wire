# The scanner, proved against 3d.exe

For each codec opted in, F* proves that the fold with a visitor of the
module Wire_gen lowers for it, `fold_step` and its `fold_step_within`, and
the walk of a frame of its frame loop answer what the parser EverParse
writes for the codec's 3D projection answers, on the same bytes, and
states its writers, checks and round trips (`WriteProof`, `CheckProof`,
`RoundTrip`). The F* is not a model: it is the code tree (`Wire_gen.Ir`)
the OCaml and the Rust are printed from, printed by `Wire_fstar`, its
operations and loads written as calls into the primitives `WireGen.OCaml`.

```
make prove     # needs EverParse in ~/.local/everparse (or EVERPARSE)
```

## The theorem

The fold holds each value as an `int64` and calls its visitor by name.
`<M>.StepProof.fold_step_is_3d`, for every `buf`, `off`, `len` and `init`,
and every module `S` it may call (`<M>.Visitor` declares its `t`,
`invalid` and `valid` and defines none):

```
fold_step buf off len init ==
  (if off < 0 || len < 0 || off + len > P.length buf then S.invalid init
   else Flat.answer (fun () -> S.invalid init) (visit init)
          (Flat.spec (Seq.slice buf off (off + len))))
```

`Flat.spec s` is `LP.parse (<M>.parser____Wire<S> ()) s`, the LowParse
parser that 3d.exe's own F* output, `<M>.fst`, denotes for the schema, its
value dropped of the bytes it consumed: the record is the prefix of the
window the parser accepts. `Flat.answer invalid valid` calls `invalid ()`
where the parser fails and otherwise `valid` with each output of the
scanner read from the parser's value: a field as an `int`, a bitfield as
`P.bits` of its word, the presence of an optional field as whether its
casetype holds its second case (`WireGen.Lib3d.ite_case`), whose value
holds the field's codec, or the region it lies in; a field under an
optional field that is absent is 0. `visit init` is `S.valid init` on the
same outputs, each `int` as the `int64` that holds it (`P.int64_of_int`, a
bitfield `P.bits64` of its word's pattern). `fold_step_within_is_3d` states
the same of `fold_step_within buf length off len init`, which
`fold_step_index` calls once per frame, for the `length` its callers pass:
the type of `fold_step_within` requires it to be `P.length buf`.

Hence, for the code F* checks:

- the fold accepts exactly the windows the 3D parser accepts, and hands
  out the values it reads;
- its answer depends on the window's bytes only, so a short frame cannot
  read the next one;
- no load leaves the buffer: each unchecked load of `WireGen.OCaml`
  requires its bytes to lie in the buffer, so the code is typable only if
  they do;
- no `+`, `-` or `lsl` wraps: each requires its exact result to fit an
  OCaml `int`, and each `int64` operation is the one of `WireGen.OCaml`,
  an `int64` comparison signed, as OCaml's on `int64` is;
- the code terminates and raises nothing: it is `Tot`.

### The OxCaml scanner

The module lowered for the OxCaml target holds values and
positions as `int64_u`. Its step functions are rendered by the same walk as
`M.OxStep`, each `int64_u` as its 64-bit pattern, an F* `int64`, and each
OxCaml primitive as the primitive of `WireGen.OCaml` that means the same
(`U.add` as `P.int64_add`, `L.u16le_at` as `P.u16le_at`, `B.offset` as
`P.offset`, the literal `#5L` as `5`). `M.OxStepProof.fold_step_is_3d` is
the theorem above, word for word, of the OxCaml code, whose step functions
hand `S.valid` each output as an `int64` (`U.to_int64`). So the OxCaml
scanner too accepts exactly what 3d.exe's parser accepts, hands out the
same values and loads nothing outside the buffer (its loads at an
`int64_u` position require the bytes there); its `int64_u` arithmetic is
modulo 2^64, so where it would wrap the answer would differ from the
parser's, which the proof excludes. The sign of one `logor` that tests
`off` and `len` in its `fold_step_within` rejects exactly the windows that
leave the buffer.

### Every width of `int`

A generated module that holds no integer of more than 31 bits loads where
an `int` has 63 bits, on a 64-bit host, 32, under js_of_ocaml, and 31,
under wasm_of_ocaml and on a 32-bit host; any other refuses to load where
`Sys.int_size <= 32`, so its `int` is the one of a 64-bit host, which
`WireGen.OCaml` states. `WireGen.Width.int_size` is that width, declared
as 31, 32 or 63 and never defined, and `WireGen.Narrow` is OCaml's `int`
at it: its range, `Sys.max_string_length` of that host (2^57 - 9 at 63
bits, `max_int - 4` at 31 and 32, which also bounds the buffers of a 32-bit
native host), `+`, `-`, `*` and `lsl` that require their exact result to
fit, and `land`, `lsr` and `Int64.to_int` on patterns of that many bits.
`WireGen.NarrowRuntime` states the same of the operators of
`WireGen.Runtime` that answer an `int`.

For a module that loads on every width, `M.NarrowStep` is `M.Step` again,
each `int`, buffer and operation the width decides taken from
`WireGen.Narrow`, and each bound on a position stated from its
`max_string_length`. That it is typable is the proof, at 31, 32 and 63
bits at once, that no `+`, `-`, `*` or `lsl` of the module wraps, that no
load leaves a buffer of that host, and that each function ends.

That typing states no equation: `Int64.to_int` keeps the low bits of its
width, so a walk that hands out a value of more than 31 bits types at each
width and answers another value at 31 and 32. `M.NarrowStepProof` is
`M.StepProof` again of `M.NarrowStep`: `fold_step_within_is_3d` and
`fold_step_is_3d`, word for word, of the walks with the `int` of the width,
so at 31, 32 and 63 bits the fold accepts what 3d.exe's parser accepts and
hands out its values, none truncated. `M.NarrowFramesProof` is
`M.FramesProof` again, `frame_is_within` of the narrow walk of a frame, and
`M.NarrowFold` the theorems of the loops (below) of the narrow loops. The
reading `M.Flat`, its `answer` and the visitor are the same at every width:
their `int` is the one of `WireGen.OCaml`, which an `int` of any width is.

### The walk of a frame of the frame loops

The loops of `fold_step_frames` (over slots) and `fold_step_index` (over
an index) walk each frame with one function of `M.Step`,
`fold_step_index_frame buf length known base stop current`, given the
fields its loop read ahead for it (the IPv4 protocol, a tag): where
`known`, the frame at `base` lies in the buffer and holds the `need` bytes
before its first variable offset, which the walk reads with no test, and
its `stop` bytes lie in the buffer; otherwise it calls `fold_step_within`
on the frame's window. Its type in `M.Step` states those facts under
`known`, and each field read ahead in the range its load holds.
`M.FramesProof.frame_is_within` (and `M.OxFramesProof` of the OxCaml
walk), for every frame and every field read ahead as the loop loads it,
`fold_step_index_ahead buf known base`:

```
fold_step_index_frame buf length known base stop current f1_tag ==
  fold_step_within buf length base stop current
```

so, by `fold_step_within_is_3d`, the walk of a frame the loop knows
answers what 3d.exe's parser answers on the frame's bytes, and reads no
byte outside the buffer. Its proof unfolds the walk of the known frame
against `Flat.flat` of the frame's bytes, as `fold_step_within`'s does.

`M.Step` holds the loops over frames as they are written:
`fold_step_frames` and its `fold_step_frames_short` (over slots),
`fold_step_back` (records of a constant size back to back) and
`fold_step_index` (over an index, `offs` and `lens`). Each `while` is a
recursive function of the variables its body assigns, and F* proves of it,
at each width of `int` the module loads on:

- it ends: the bytes left before the end of the region, or the frames
  left in the index, which the generator states as the loop's measure, are
  fewer each iteration;
- the cursor stays between the start of the region and its end, and the
  index between the first frame and one past the last, the invariant the
  generator states with the measure, so no sum of a cursor, a stride or an
  index wraps;
- each `Array.unsafe_get` of `fold_step_index` reads an index both arrays
  hold;
- each frame it hands `fold_step_index_frame` as known lies in the buffer
  and holds the bytes the walk reads with no test, and each field it read
  ahead lies in the range of its load, which that function's type
  requires: the loop over an index keeps both of the frame it carries from
  one iteration to the next;
- `fold_step_frames` raises `Invalid_argument` only where its test of the
  bounds and the stride fails, and `fold_step_index` only where `offs` and
  `lens` differ in length: their preconditions `fold_step_frames_pre` and
  `fold_step_index_pre`.

`Wire_gen.Ir.wf` checks at each call, when the module is lowered, that a
caller of `fold_step_back` or of `fold_step_frames_short` passes a region
that lies in the buffer.

The loop over slots answers the walk of each slot, folded in order
(`fold_step_frames_is_3d` in `M.Fold`, for the OCaml module on an `int`
of 63 bits, and in `M.NarrowFold` on an `int` of each width): `slots buf stride (off + len) off init`, the walk
`fold_step_within` of the `stride` bytes at `off`, at `off + stride` and
so on while a whole slot ends by `off + len`. That walk is what 3d.exe's
parser answers on the slot's bytes, handed to the visitor
(`fold_step_within_is_3d` in `M.StepProof`): its fields to `valid` where
the parser accepts them, the accumulator to `invalid` where it does not.
The two theorems are not yet written as one term over `Flat.spec`.
`M.Step` states the fold beside each loop, `fold_step_slots` of the walk
the frame loops call and `fold_step_slots_short` of the one the loop over
short frames calls, and types the loop against it: each iteration keeps
the fold of the slots left equal to the fold of all of them, and the loop
ends with none left. `M.NarrowStep` types the same loops against the same
folds on an `int` of 31 and 32 bits, and `M.NarrowFold` states the theorem
of them, the walk of a slot `M.NarrowStep`'s, which `M.NarrowStepProof`
proves is 3d.exe's parser on the slot's bytes. The queries of the frame loops leave out the body of
`fold_step_index_frame` (`--using_facts_from`), which they do not read.
The OxCaml loop over slots is one function, the loop over short frames
inside it: `M.OxStep` types it against the same two folds, the stride the
`int64_u` of its `int` where the walk of a frame takes it, and `M.OxFold`
states `fold_step_frames_is_3d` of it, as `M.OxNarrowFold` does at each
width.

The loop over an index answers the walk of each of its frames, folded in
order (`fold_step_index_is_3d` in `M.Fold`, for the OCaml module on an
`int` of 63 bits): `frames buf offs lens 0 init`, the walk
`fold_step_within` of the `lens.(i)` bytes at `offs.(i)` for each `i` from
the first frame to the last. `M.Step` states the fold beside the loop,
`fold_step_indexed`, of the walk the loop calls: `fold_step_within`, or
`fold_step_index_frame` of the frame, of whether `fold_step_index_known`
knows it and of the fields `fold_step_index_ahead` reads ahead for it. The
loop keeps the fold of the frames left equal to the fold of all of them;
where it carries a frame from one iteration to the next, it keeps that
the frame it carries is the one before its index, as its offset, its
length, whether it is known and each field read ahead. `M.Fold` then
replaces the walk of a frame by the walk of its window
(`frame_is_within`). `M.NarrowStep` types the loop against the same fold
on an `int` of 31 and 32 bits, and `M.NarrowFold` states
`fold_step_index_is_3d` of it. The OxCaml loop, which walks two frames an
iteration and the last ones one at a time, is typed against the same fold
in `M.OxStep`, each position the `int64_u` of its `int`
(`P.int64_of_int`), and `M.OxFold` states `fold_step_index_is_3d` of it,
as `M.OxNarrowFold` does at each width: `Target.offset` of the `int64_u` of
an `int` is that `int`.

The loop over records of a constant size back to back answers the walk of
each record, folded in order (`fold_step_back_is_3d` in `M.Fold`):
`slots buf size whole 0 init`, the walk `fold_step_within` of the `size`
bytes of each record of the first `whole` bytes. Every copy of the walk in
the loop, unrolled or not, is a call of one function,
`step_back_record buf base current`, which the loop inlines: it reads the
record its loop measured without a test. `M.Step` states the fold of that
function beside the loop, `fold_step_back_records`, and types the loop
against it; `M.BackProof` proves `record_is_within`, that the walk of a
record answers what `fold_step_within` answers on its bytes, by unfolding
it against `Flat.flat` as the walk of a frame is; `M.Fold` then replaces
one by the other. `M.NarrowBackProof` and `M.NarrowFold` state both at an
`int` of 31 and 32 bits, and `M.OxBackProof` and `M.OxFold` of the OxCaml
module.

The three theorems are of a visitor whose `invalid` returns. A fold with no
`~invalid` passes a closure that raises, which leaves the loop at its
first call: that exit has no model yet, so nothing is proved of `fold`
and `iter` themselves. The loop over slots of a codec with no
`fold_step_index_frame`, which walks each slot in place, has no such
theorem yet: it holds the walk of a slot in the loop's body, where no
function names it for the fold to be stated of.

The loop over records of variable size, `fold_step_seq`, and `fold` and
`iter` are not rendered yet: F* has no model here of a reference a callee
assigns, or of the exception `fold` leaves a loop with. `Plan.Frames` and
`Plan.Loop` prove of the plan model of `fold_frames`' control that it
visits the frames `len / stride` counts, in order, each in the buffer,
and that a field it loads ahead lies in its frame. What the frame's
theorem leaves to the loops is that each field read ahead is what
`fold_step_index_ahead` loads (the loop over slots loads it with the same
term, `known` being `true`). The theorem the loops call for, their result
as the fold of the frames' answers in order, is not stated here.

## What is generated

`scripts/fstar-gen/gen.exe` declares each codec with `Wire_gen.make`, a fold
of every scalar its views reach, and writes the files `Wire_fstar.files`
prints of it with `M.3d` (``Wire.Everparse.write ~layout:(`Merged "M")``)
and `M.modules`, the files in the order `Wire_fstar` lists them, each after
those it reads, which `prove.sh` checks in that order:

| module | what it holds |
|--------|---------------|
| `M.Flat.fsti`, `M.Flat.fst` | per 3D type `T` of the projection (the entry, a nested codec, an optional one, the struct of the region it lies in): `read_T`, its record read field by field, the value of each type it holds read by that type's reading, and `node_T`, the lemma that `read_T` answers as `T`'s parser, with the parsers of the types it holds left folded; `flat`, the same record read field by field down to its leaves, which the step proofs unfold; and `flat_is_3d`: `flat` is `answer` of 3d.exe's parser. It depends on the schema alone |
| `M.Visitor.fsti` | the module the step functions call by name: an abstract `t`, `invalid` and `valid` (an `int64` per output, a `bool` per presence), none defined, so the proof holds of every module |
| `M.Step.fst` | the functions of the OCaml module F* has a model of, `fold_step_within` and `fold_step` with each function the walk is cut into among them, values held as `int64` in the walks: F* checks a function on its own, without the tests on the path to its call |
| `M.NarrowStep.fst` | `M.Step` with the `int` of `WireGen.Narrow`, for a module that loads on every width of `int` |
| `M.NarrowStepProof`, `M.NarrowFramesProof`, `M.NarrowFold.fst` | `M.StepProof`, `M.FramesProof` and the theorems of the loops of `M.Fold` again, of `M.NarrowStep`: each is checked after the module it states again |
| `M.StepProof.fsti`, `M.StepProof.fst` | `visit`; one lemma per value of the walk that reads bytes, stating it in bytes of the buffer; then `fold_step_within_is_3d` and `fold_step_is_3d` |
| `M.FramesProof.fsti`, `M.FramesProof.fst` | one lemma per value the walk of a known frame and the loads ahead read; then `frame_is_within`, of `fold_step_index_frame` in `M.Step` |
| `M.WriteProof.fst`, `M.CheckProof.fst`, `M.RoundTrip.fst` | the theorems of the setters and writers, of `check`, `validate` and `decode`, and of their round trip, for the codecs whose module has them |
| `M.Fold.fst` | `fold_step_frames_is_3d` and `fold_step_index_is_3d`, that the loop over slots and the loop over an index answer the walk of each slot, or frame, folded in order; `window_error`, `slot_error` and `frame_error`, the errors of a window, a slot and a frame a fold refuses, which call `validate` on any bytes and so are checked after `M.CheckProof` |
| `M.Ox...` | the same of the OxCaml module |

The library in `lib/` is written once: `WireGen.OCaml` (the primitives,
those whose meaning is more than linear arithmetic opaque to Z3, so that
`M.Step` is checked with their types alone), `WireGen.Defs` (the meaning
of each opaque primitive as a rewrite rule, which each proof loads),
`WireGen.Lib` (big-endian reads and the LowParse equations of the
combinators 3d.exe builds from, as SMT patterns), `WireGen.Lib3d` (a
casetype's value, 3D's bitfields most significant bit first, shifts and
masks of its unsigned words), `WireGen.Ints` (3D's little-endian and
64-bit integers and its byte arrays read as an integer, which a reading
opens only where it reads one, so that the rules of the others stay out
of Z3's context), `WireGen.Tables` (the
rules of `WireGen.OCaml` at the literals the generator prints, which
`scripts/fstar-gen/tables.exe` writes) and `WireGen.Tac` (the tactics
that unfold a 3D denotation and a walk, and split the walk's proof at
each of its tests and of the reading's, so that Z3 checks one path at a
time, each output of a path that accepts a query of its own, with no fuel
and linear arithmetic only). `WireGen.Compose` holds what a reading
proved one 3D type at a time needs: the reading of an optional field, a
read in a window of a window as a read of the buffer, the tactics that
write out the value of one type and unfold its parser with the types it
names folded, and the one that splits the reading of the entry against
`flat` at each test of either. `WireGen.Runtime` holds what the members of a
module call beyond its scanner, which `Wire_fstar` prints from the code
tree: the carriers' ranges, the operators and loads the scanner does not
use, the stores of `Wire_runtime.Unchecked` as functions from the bytes
before to the bytes after, with their rules, and the codec's error as a
value. It uses
`Plan.Word` from `../fstar`, and `Plan.Values`, whose `int64` operations
`WireGen.Defs` proves those of `WireGen.OCaml` (`int64_add_is_plan` and
the others), so what is assumed of `Int64` is stated once; a value of the
63-bit `int` held as an `int64` is itself by `Plan.Values.signed_of_int`.
`WireGen.Vectors.fst` is written by `scripts/fstar-gen/vectors.exe`, which
runs the OCaml primitives (`Wire_runtime.Unchecked` loads,
`Int64.to_int`, `Int64.shift_right_logical`, `Int32.to_int`, `land`,
`lsr`, `lsl`, `+`, `-`, `*`, the comparisons, and the `Int64` operations
of the step walk: `of_int`, `of_int32`, `add`, `sub`, `mul`, `shift_left`, `logand` by
a mask, the comparisons on `int64`) on boundary and random operands and
states each
result of the primitive of `WireGen.OCaml`: F* checks the arithmetic by
normalisation and the loads and masks by Z3. `WireGen.VectorsOx.fst` does
the same for the OxCaml primitives the F* of the OxCaml scanner reads as
those of `WireGen.OCaml` (`Int64_u`'s operations and comparisons,
`Target.offset`, `Target.unsigned_compare`, the sign of `Int64_u.logor`,
the loads at an `int64_u` position of `Target.Local`), on the same
operands (`scripts/fstar-gen/operands.ml`): `vectors_ox.exe` runs them on
an OxCaml compiler, and the file is committed, since `make prove` runs on
the stock one. On an OxCaml compiler `dune runtest` (and `make
test-oxcaml`) checks the committed file is what OxCaml computes; `dune
promote` writes it again.

## What is trusted

- F*, Z3 and LowParse as EverParse ships them, and the 3D interpreter's
  `as_parser`.
- ocamlopt, with or without flambda, for the OCaml target, and the OxCaml
  compiler, flambda2 and its backend, for the OxCaml target. The proof is
  of the code tree the module is printed from, so the machine code is
  trusted to do what that source means.
- `Wire_runtime.Unchecked` (`lib/runtime/unchecked.mli`): that each load
  reads, and each store writes, the bytes at its offset as `WireGen.OCaml`
  and `WireGen.Runtime` state, with no bounds check. The proof shows that
  those bytes lie in the buffer; `WireGen.Vectors` checks the loads on the
  operands it lists.
- 3d.exe's front end: that `M.fst` is the meaning of `M.3d`, the trust the
  verified C validator already asks for.
- `WireGen.OCaml`: that each primitive means what the OCaml function means
  on a 64-bit host (an `int` is 63-bit two's complement, an `int64` a 64-bit
  pattern, `Int64.to_int` keeps its low 63 bits, `Int32.to_int`
  sign-extends, `Int64.of_int` and `Int64.of_int32` sign-extend,
  `Int64.add`, `sub` and `mul` are modulo 2^64, a comparison of two
  `int64` is signed). `WireGen.Vectors` checks it on the operands it
  lists, not for all.
- `WireGen.Narrow` and `WireGen.NarrowRuntime`: that an `int` has 31, 32
  or 63 bits where a module loads, that a buffer there is no longer than
  `max_string_length`, and that each operation is OCaml's on two's
  complement patterns of that width.
- `WireGen.Runtime.window` and `WireGen.NarrowRuntime.window`: that they
  are `Wire_runtime.Errors.window`, read by hand, its copy of the window's
  bytes a slice of the buffer.
- That an `int array` is no longer than `Sys.max_string_length`
  (`Sys.max_array_length` is less on every host), and that
  `Array.unsafe_get` of an index the array holds answers its element.
- The OxCaml primitives' meaning, read as `WireGen.OCaml`'s on the 64-bit
  pattern of an `int64_u`: that `Int64_u`'s operations, conversions and
  comparisons are those of `Int64` on the same pattern, `Target.offset`
  keeps its low 63 bits, `Target.unsigned_compare` compares two patterns
  as unsigned, `Int64_u.logor` is negative exactly where an operand is,
  and the loads of `Target.Local` at an `int64_u` position read the bytes
  there, a 16-bit or 32-bit little-endian one included.
  `WireGen.VectorsOx` checks it on its operands, as computed on OxCaml.
- The token table: `M.Step.fst` and the OCaml `fold_step_within` and
  `fold_step`, the walk of a frame and the OCaml `fold_step_index_frame`,
  and the same of the OxCaml scanner, are one tree up
  to it, which `test/fstar` checks (below), so of the printer only the
  table is trusted.

- `answer`, which is part of the statement: it reads each output out of the
  3D value as the 3D language lays out a bitfield (from the least
  significant bit for `UINT8` and little-endian words, from the most
  significant for big-endian ones).

## The OCaml and the F* are one tree

`test/fstar` (part of `dune runtest`, no F* needed) reads the module
`Wire_ocaml.to_ml` writes with the fold `fold_step`, whose visitor is a
module `S`: its `fold_step` and the functions it calls, and `M.Step.fst`,
with `fold_step_index_frame` among them, then the same
of the module for `` ~target:`OxCaml `` and the `M.Ox*.fst`, with
the OCaml parser: the bodies of the F* functions keep to the F* that is
also OCaml (`let x = e in`, a local function `let f () = e in`,
`if then else`, application, `&&`, `||`, `not`). It requires the same
functions in the same order, each with the same parameters and the same
body once the OCaml is read through this table, in
`test/fstar/test_tree.ml`:

| OCaml | F* |
|-------|----|
| `a + b`, `-`, `*` | `P.add a b`, `P.sub`, `P.mul` |
| `land`, `lsr`, `lsl` | `P.land`, `P.lsr`, `P.lsl` |
| `<`, `<=`, `>`, `>=`, `=`, `<>` | `P.lt`, `P.le`, `P.gt`, `P.ge`, `P.eq`, `P.ne` |
| `Int64.to_int`, `Int64.shift_right_logical` | `P.to_int`, `P.shift_right_logical` |
| `Int32.to_int`, `Bytes.length` | `P.int32_to_int`, `P.length` |
| `Int64.of_int`, `of_int32`, `add`, `sub`, `mul`, `logand` | `P.int64_of_int`, `P.int64_of_int32`, `P.int64_add`, ... |
| `Int64.shift_left` | `P.shift_left` |
| `(a : int64) < b`, `<=`, `>`, `>=`, `=`, `<>` | `P.int64_lt a b`, `P.int64_le`, ... |
| `S.invalid`, `S.valid` | `S.invalid`, `S.valid` |
| `U.add`, `sub`, `mul`, `logand`, `logor`, `of_int`, `of_int32_u` | `P.int64_add`, ..., `P.int64_of_int32` |
| `U.shift_right_logical`, `shift_left`, `to_int`, `to_int64` | `P.shift_right_logical`, ..., `P.to_int64` |
| `U.compare a b < 0`, `<=`, `>`, `>=`, `=`, `<>` | `P.int64_lt a b`, ... |
| `B.unsigned_compare a b > 0`, `B.offset` | `P.int64_unsigned_gt a b`, `P.offset` |
| `L.f` | `P.f` |
| `#5L`, `(-#5L)` | `5`, `18446744073709551611`: a literal is the decimal of its 64-bit pattern |
| `e [@nontail]`, `(buf @ local)` | `e`, `buf` |
| `Wire_runtime.Unchecked.f` | `P.f` |
| an `int64` literal `0xFFFF_FFFFL` | `0xFFFFFFFF` |
| `(e : int)` | `e` |
| `f ~x:e` | `f e` |
| `let[@local] f () = e in` | `let f () = e in` |
| `f ~x ~y`, `f` a function the F* does not define | the body of `f` |

A labelled argument becomes positional only where the labels are those
the callee declares, in order: a cut's parameters, or the outputs
(`Wire_ocaml.outputs`) after the accumulator for `S.valid`. A
function the generator cuts out
of the walk, so that merlint accepts the OCaml, is `[@inline always]`
and applied to its parameters, which the call names alike: the F* writes
its body in place, and the test reads it there, after checking that it
reads no variable but its parameters and the definitions around it.
Headers differ and are not compared beyond the parameter names:
`[@inline always]` against none, and the F* parameter types, which F*
checks.

The stock parser reads the OxCaml text once each unboxed literal `#5L`
is `5L` and each `@ local` is dropped, one definition at a time: a
definition it cannot read (an unboxed record, a frame loop's `let
mutable`) is one the walks compared never reach.

The test runs on every codec of the test corpora the F* rendering accepts:
the proved ones, the packet stack of `examples/net`, the headers of
`bench/rust` and `examples/space`, the schemas of `test/ocaml`, the
fuzzers' registry and the codecs the differential fuzzer samples. Five
mutants of the IPv4 step walk (a mask, an operator, a shift, an `int64`
comparison, two labels swapped) and three of the OxCaml one (a literal, a
comparison, an output given another field's value) must fail it.

## The properties, member by member

What F* proves of each member of a generated module, and what it does
not yet. `all`: at 31, 32 and 63 bits for a module that loads on every
width, at 63 for one that requires a 64-bit host. `63`: with the `int` of
a 64-bit host alone. `open`: not stated in F*. A blank: the property does
not apply to the member.

The properties: (1) no load or store leaves the buffer; (2) no `int`
operation wraps; (3) the member answers what 3d.exe's parser answers, with
its values; (4) each byte is read once, as a trace of the loads; (5) the
error names the field and the reason the parser fails for; (6) the bytes
accepted are the only encoding of the value read; (7) the member ends; (8)
it raises nothing but the `Invalid_argument` its interface documents; (9)
it makes no test another test on its path implies; (10) what a writer
writes reads back; (11) an accessor answers the field of the parser's
value; (12) a loop answers `f` folded over the parse of each frame in
order; (13) the work is linear in the bytes read; (14) the OxCaml member
allocates nothing.

| member | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 |
|--------|---|---|---|---|---|---|---|---|---|----|----|----|----|----|
| `fold_step`, `fold_step_within` and the functions the walk is cut into | all | all | all | open | | open | all | all | open | | | | open | open |
| `fold_step_index_frame`, the walk of a frame a loop knows | all | all | all | open | | open | all | all | open | | | | open | open |
| `check`, `validate`, `decode`, `refused` | all | all | 63 | open | open | open | all | 63 | open | | | | open | open |
| the accessors of a view | all | all | open | open | | | all | all | open | | open | | open | open |
| the setters, `write`, `encode` | all | all | 63 | open | | | all | 63 | open | 63 | | | open | open |
| `fold_step_frames`, `fold_step_frames_short`: the loops over slots | all | all | all | open | | open | all | all | open | | | all | open | open |
| `fold_step_index`: the loop over an index | all | all | all | open | | open | all | all | open | | | all | open | open |
| `step_back_record`, the walk of a record a loop measured | all | all | all | open | | open | all | all | open | | | | open | open |
| `fold_step_back`: the loop over records of a constant size | all | all | all | open | | open | all | all | open | | | all | open | open |
| `fold_step_seq`: the loop over records of variable size | open | open | open | open | | open | open | open | open | | | open | open | open |
| `fold`, `iter` | open | open | open | open | open | open | open | open | open | | | open | open | open |
| `window_ok`: whether a fold accepts a window | all | all | 63 | open | | | all | all | open | | | | open | open |
| `refused_slot`, `refused_frame`: the search of the first slot or frame a fold refuses | all | all | | | | | all | all | | | | | open | open |
| `window_error`: the error of a refused window | 63 | open | | | open | | 63 | 63 | | | | | | |
| `slot_error`, `frame_error`: the error of the first refused slot or frame | 63 | open | | | open | | 63 | open | | | | | | |
| `of_view`, `encode_at`, `size`, `decode`, `encode` of a module whose record holds a nested codec's | open | open | open | | open | | open | open | | open | | | | |

A row is `all` for (1), (2) and (7) because `M.NarrowStep` types it, and
for (3) and (12) because `M.NarrowStepProof`, `M.NarrowFramesProof` and
`M.NarrowFold` state its theorem of `M.NarrowStep`; (8)
is `63` where the member raises under a precondition, `check_pre` or
`write_pre`, that `M.CheckProof` and `M.WriteProof` prove of every input
with the `int` of `WireGen.OCaml` only. `test/fstar/lowered.expected`
lists, per codec and target, each member that is not printed and the
node of the tree that keeps it out; the loops not rendered and the
members that call them are `fold_step_seq`, `fold` and `iter`.

`window_ok`, the test the search of a refused window makes, accepts the
windows 3d.exe's parser accepts (`window_ok_is_3d` in `M.CheckProof`).
`window_error` runs `validate` on a copy of the window's bytes: (8) is
`M.CheckProof`'s `validate_safe`, that `validate` finds an error in every
buffer its check refuses, so `M.Fold` is checked after it. `slot_error` and
`frame_error` raise `Invalid_argument` where the search finds no refused
window: each requires that it finds one (`slot_error_pre`,
`frame_error_pre`), which is not yet proved of `fold`, their caller, so
their (8) is open. The position of the error `window_error` answers is a
sum F* reads as wrapping, so its (2) is open.

## Scope

The F* rendering covers records of integers of up to 64 bits, signed or
not, big- or little-endian, floats, bitfields, byte arrays of any size,
strings a zero byte ends, the bytes or the zeros to the end, lists of
elements with their checks, casetypes, nested codecs, optional codecs of a
variable size (3D reads them as a casetype on their condition), optional
integers, codecs in a region of a size the record gives, with their
constraints. `Wire_fstar.files` refuses anything else, naming it; the
reasons are those `fuzz/diff/fstar/refused.expected` lists for the fuzzed
codecs: an optional codec of a fixed size, which 3D reads as a list of
elements, an optional field inside another, a parameterised struct, a
union, a region of other than a codec, an expression the reading does not
state (a mask of other than the low bits, `sizeof`, a cast), and an output
no `int`, float or `bool` holds. A member of the module whose code F* has
no model of (a string, a slice, a closure but the visitor, checked
arithmetic, a `Join` that assigns a mutable local) is refused alone, with
the reason `test/fstar/lowered.expected` lists.
Of the loops, those over slots, over an index and over records back to
back have a theorem of what they answer (above). Outside the rendering stay
the views, the record module, and the Rust Wire_rust writes, which has a
walk of its own and stays under `make fuzz-rust`.

## Opting a codec in

Add it to `scripts/fstar-gen/proved.ml` and a `prove.sh codec gen M` rule
to `dune`, with its `used.M` in the `prove` alias. `make prove` then runs
3d.exe on `M.3d` and F* on each module `M.modules` lists. The proved set is
Tiny (two fields and a constraint), the Ethernet and IPv4 headers of
`bench/rust/headers.ml` (shared 64-bit loads, bitfields, a constraint
across two bitfields tested as one range of their word), the CLCW of
`examples/space` (fourteen bitfields of a 32-bit word), Span (a field read
at a position a variable-size one gives), the space packet primary header
of `examples/space` (`SpacePacket`), Gate (an optional codec),
Dispatch (two on one tag, which the scanner tests as one tree), Region
(an optional codec in a region of at most a field's bytes) and Folded (two
fields whose names lower-case alike, `X` and `x`, which the module and the
reading label `x` and `x_2`).

The mutants are the trees of one target with one node changed
(`scripts/fstar-gen/gen.ml`), printed by `Wire_fstar` as the codecs are;
gen.exe fails where the change applies to no node. `prove.sh refused gen
M` requires the modules `M.modules` lists before the one `M.refused`
names to verify, and that one to fail. `IPv4Mutant` is the IPv4 step walk
with `ihl` masked with three bits instead of four, and `ClcwStepMutant`
the CLCW step walk with `vcid` shifted out of its word by 17 bits instead
of 18: their `StepProof` fails. `TinyOxMutant` is Tiny's OxCaml step walk
with `a` read from the byte after it: its `OxStepProof` fails.
`TinyNarrowMutant` is Tiny's step walk handing the visitor `b`, a 16-bit
field, times 2^16, which fits an `int` of 63 bits and none of 31 or 32:
its `Step` verifies and its `NarrowStep` does not.
`RegionFramesMutant` is Region's OxCaml `fold_step_index_frame` with the
16-bit load whose high byte is `len` moved two bytes on, past the two the
frame knows: its `OxStep` does not verify, as the load's type refuses it
at that line. `RegionSwapMutant` is Region's OCaml `step_index_x`, the
step the frame's walk calls, handing the visitor `tag` and `len` in each
other's place: it type-checks and its `FramesProof` fails.
`TinyIndexMutant` is Tiny's loop over an index ended one iteration early,
before it walks the last frame: it reads nothing outside the buffer or its
arrays and ends, and its `Step` does not verify, as what it answers is not
the fold of every frame.
`TinyBackMutant` is Tiny's loop over records back to back with each of its
loops ended one record early: its `Step` does not verify, as what it
answers is not the fold of every record. `TinyRecordMutant` is the walk of
a record of that loop handing the visitor `a` and `b` in each other's
place: it type-checks and its `BackProof` fails.

## Cost

`prove.sh` keeps F*'s checked modules in `WIRE_FSTAR_CACHE` (default
`_build/fstar-cache`, one directory per F* version) and 3d.exe's output
there by digest of the `.3d`, so a run checks again only what changed.
The default is inside the tree's build directory, beside `_build/default`,
so each worktree has its own cache and prunes only that one; dune leaves
it alone and `dune clean` removes it.
Each run lists the entries it read or wrote, and once all have run the
`@prove` alias removes the rest: other F* versions, the output of a `.3d`
that changed, modules no codec has any more. The cache so holds what the
current sources need and nothing else.
Each module gets `WIRE_PROVE_TIMEOUT` seconds of CPU (default 900) for F*
and the Z3 it runs together, which a loaded runner does not stretch as it
does the wall time; a module that runs out fails, so the mutant refused by
a timeout counts as refused and the job stays bounded. It also gets `WIRE_PROVE_MEMORY` megabytes for F*
and the Z3 it runs together, by default three quarters of the machine's
memory split between the `WIRE_PROVE_JOBS` modules checked at a time
(`prove.exe share`): a module that grows past them is killed and fails
with `memory`, its name on its line, instead of exhausting the machine,
which on a hosted runner loses the whole job with no word of the module.
`prove.exe` reads the group's memory each second, from `/proc` where the
system has it and from `ps` otherwise; a module whose memory cannot be
read fails. CI runs `make prove` in the `prove` job of
`.github/workflows/ci.yml`, with the cache kept by `actions/cache`.

Measured on a loaded Mac with EverParse v2026.10.27 and two F* at once:
from an empty cache the library takes about 4 minutes (`WireGen.Tables`
99 s, `WireGen.Vectors` 113 s) and IPv4's `Flat`, the costliest module,
269 s; from a full cache a run checks again the mutants' proofs, which
fail and so are never cached. An F* process peaks at 740 MB.

The CPU each module takes is steadier than its wall time on a loaded
machine. Measured with EverParse v2026.10.27 on a Mac whose load stood
between 200 and 470, so that wall time ran ten times the CPU: the `Flat`
of each codec takes 3 to 37 s of CPU (IPv4 181 s).

The step functions take, measured the same way with the load between 110
and 200: a `StepProof` of 10 to 23 s of CPU per codec (IPv4 64 s), a
`Step` and a `Visitor` under 1 s each, and the step mutant's failing
`StepProof` 50 s on every run; `WireGen.Vectors` takes 81 s with the
`Int64` vectors and `WireGen.Tables` 98 s with the `int64` masks. An F*
process peaks at 860 MB.

The OxCaml scanner adds, with the load between 60 and 150: an
`OxStepProof` of 11 to 22 s of CPU per codec (IPv4 56 s), an `OxStep`
under 1 s, and `WireGen.VectorsOx` 103 to 141 s; `WireGen.Tables` stays
near 100 s with the rules of a field shifted out of a word, and an F*
process peaks at 920 MB. IPv4's `Flat` takes 360 to 410 s of CPU against
this library and 160 s against a library of the step walk alone: its one
large query is that sensitive to the rules in scope, here
those of the OxCaml loads, which `WireGen.OCaml` carries because the
OxCaml scanner needs them where it is checked (a size read through a byte
of a 16-bit load is bounded by them). `WireGen.Tac.unfold_step` splits a
path that accepts through the reading's tests and its equation into one
query per output, with no fuel and linear arithmetic only, as are the
facts of every proof module: a path of all thirteen outputs of IPv4 as
one query took 98 s, 209 s with `--query_stats` and past 900 s in CI,
where with every `--z3seed` from 0 to 5 its split queries take 23 to 27 s
of Z3 in all, none over 3 s or over 2 units of rlimit. IPv4's `Flat` is
not split: its one query uses 359 of its 400 units of rlimit, and took
1110 s on a Mac loaded to 540.

The walk of a frame adds a proof per scanner, `FramesProof` and
`OxFramesProof`, measured with the load near 7: 6 to 33 s of CPU each
(Ethernet 6 s, Span 7 s, Tiny 9 s, Gate 13 s, Clcw 16 and 18 s, Region
22 s, IPv4 28 s, Dispatch 32 and 33 s). `RegionFramesMutant` is refused
in 5 s, its `OxStep` failing to type-check, and `RegionSwapMutant` in
22 s, its `FramesProof` failing.

A writer's theorem splits every path through the reading after its
stores (`WireGen.Tac.split_writes`), one query per output on the path
that accepts. A writer whose body only calls another, as `encode` calls
`write`, takes that writer's theorems instead. Before the split, a
writer asserts once that each value it shifts left as an int fits
shifted, with each `pow2 k` as its literal and, on OxCaml, `2^64`:
otherwise Z3 derives those bounds again at the type of each shift on
every path, 8 to 14 s each in IPv4's `write`. Measured with the load
near 9: Clcw's `WriteProof` 146 s of CPU (323 s with neither) and
`OxWriteProof` 169 s, Tiny's 3 and 5 s, Ethernet's 2 s each.

A writer that packs several fields into one 64-bit word, as IPv4's
`write` packs version to fragment offset into its first eight bytes,
is read back through its stores rather than through the bit-vector terms
of the word. `WireGen.Pack` proves once that a word built from disjoint
shifted values by `lor` gives back each value at its bytes, and that the
same holds of an `int` packed by `lsl` and `lor`; the writer module
states, with no fuel, a lemma per store of the bytes each value lands in
(`<w>_store<i>`), one that its tests pass and its shifts fit (`<w>_path`),
one that the bytes it leaves are its stores in order (`<w>_bytes`), and
one reading each field back from them (`<w>_stored`), each read its own
query. The theorem then splits the reading with the writer folded, so
that no query holds the word's terms. Measured with the load between 7
and 30, IPv4's `WriteProof` takes 221 s of CPU and `OxWriteProof` 402 s.
`write_stored`'s reads take 10 to 13 s in all with no fuel, and 26 to 175 s
each with fuel 1, where a read's offset is typed by unrolling `be`.
