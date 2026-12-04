# The generated code, proved against 3d.exe

For every codec `Wire_ocaml` accepts, F* proves each function of the
module it writes, on OCaml and on OxCaml, against the parser EverParse
writes for the codec's 3D projection. That covers the check, the accessors
and setters of the views, the values (`decode`, `encode`, `size` and the
function that finds the error) and the folds, with their loops, reductions
and vector lanes. The F* is not a model. It is the tree of code that the
walk over the plan builds (`Code`,
[docs/execution.md](../../docs/execution.md#generated-code)), written by
the F* printer, its operations and loads written as calls into the
primitives `WireGen.OCaml`. The OCaml and the OxCaml are the same tree
written by their own printers.

```
make prove     # needs EverParse in ~/.local/everparse (or EVERPARSE)
```

## The theorems

### The fold of one record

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

The same holds of every function below. Its loads and stores require their
bytes to lie in the buffer, its operations their results to fit, and it is
`Tot`.

### The check

`check` answers a view exactly where the 3D parser accepts a prefix of the
window, and the view's size is the bytes the parser consumed; it answers an
error everywhere else, a window that leaves the buffer included. `validate`
answers the same as a `result` with no view.

### The accessors

For a view `check` answered, on the bytes it checked, each accessor answers
its field's value in the parser's value, read as `Flat.answer` reads it,
and a presence whether the field's casetype holds its second case. On any
bytes, the bytes changed after the check included, each accessor reads only
inside the buffer and raises nothing, as
[docs/execution.md](../../docs/execution.md#generated-code) requires.

### The setters

A store is state passing over the buffer's `Seq`, so `set_<f> v` on the
bytes `s` gives the bytes `s'`. `s'` differs from `s` only in the bytes of
`f`, the accessor of `f` on `s'` answers `v` for every `v` its carrier
holds, and no store leaves the buffer. The labelled `write` of a fixed
record is the setters of its fields in one store: the parser reads the
values it was given back from the bytes it writes.

### The values

Where `encode v` answers bytes, the parser accepts them whole and reads `v`
back (`Flat.spec (encode v) == Some (v, size v)`), and `size v` is their
length. `encode` refuses exactly the values that break a size, a presence or
a check. `decode` answers the parser's value where the parser accepts and an
error where it fails. The function that finds the error reads only inside
the window and terminates; which field and offset it names is the
interpreted codec's, as 3D has no error of that form, and the differential
tests compare it.

### The folds and their loops

A fold answers the fold of its records' answers, in order, over the records
3D's parser of a list of records reads: the frames `len / stride` counts
for `fold_step_frames`, the frames of the index for `fold_step_index`. The
printer writes a loop as a recursive function with a measure, the bytes
left, so F* proves it ends. The unrolled frame loop and the pipelined index
loop are the trees the walk builds for them and are proved as they are,
not as the simple loop they replace. A reduction (`Reduce.sum`, `min`,
`max`, `count`, `any`, `all` and `pair`) answers its operation folded over
the fields the parser reads. On OxCaml a vector loop holds its lanes as a
tuple of `int64`, each vector operation a primitive of `WireGen.OCaml`
applied to each lane, and answers the same as the scalar loop.

### OxCaml

The module `Wire_ocaml.to_ml` writes for `` ~target:`OxCaml `` holds
values and positions as `int64_u`. Each of its functions is written by the
F* printer from its own tree; its step functions are `M.OxStep`, each
`int64_u` as its 64-bit pattern, an F* `int64`, and each OxCaml primitive
as the primitive of `WireGen.OCaml` that means the same (`U.add` as
`P.int64_add`, `L.u16le_at` as `P.u16le_at`, `B.offset` as `P.offset`, the
literal `#5L` as `5`). `M.OxStepProof.fold_step_is_3d` is the theorem
above, word for word, of the OxCaml code, whose step functions hand
`S.valid` each output as an `int64` (`U.to_int64`). So the OxCaml scanner
too accepts exactly what 3d.exe's parser accepts, hands out the same
values and loads nothing outside the buffer (its loads at an `int64_u`
position require the bytes there); its `int64_u` arithmetic is modulo
2^64, so where it would wrap the answer would differ from the parser's,
which the proof excludes. The sign of one `logor` that tests `off` and
`len` in its `fold_step_within` rejects exactly the windows that leave the
buffer.

### The walks of the frame loops

The loops of `fold_step_frames` and `fold_step_index` walk a frame that
holds the bytes they test (`need`, the leading prefixes) with a walk of
their own, which the OCaml cuts out as `step_frames_record` and
`step_index_record`: it knows those bytes, so it checks none of their
bounds, and on the index loop it reads the fields the loop loaded ahead
(the IPv4 protocol, a tag) from variables instead of the buffer. `M.Frames`
and `M.Index`, and `M.OxFrames` and `M.OxIndex` on OxCaml, render each as
a function of the same name and parameters, printed by the same walk, each
parameter typed with what the loop ensures of it: the frame at `base`
lies in the buffer and holds `need` bytes, its length `stop` at least
those, and each field loaded ahead is its load at `base`.
`M.FramesProof.frame_is_3d` (and `M.IndexProof`, `M.OxFramesProof`,
`M.OxIndexProof`), for every such frame:

```
step_frames_record buf base stop current ==
  Flat.answer (fun () -> S.invalid current) (visit current)
    (Flat.spec (Seq.slice buf base (base + stop)))
```

so the walk of a frame answers what 3d.exe's parser answers on the
frame's bytes, reads no byte outside the buffer, and reads none before
it is known. A walk that reads none of `stop` is stated for every frame
length `stride` of at least `need` bytes.

The loops around them (the cursor, `last`, four frames an iteration, the
batch too short for the loop, the index's offsets and lengths, the test
`known` and the loads ahead it guards) are proved with the folds above.
Each premise of a frame's theorem is a fact the loop's proof establishes:
the frame lies in the buffer and holds `need` bytes when walked with this
walk, and a field passed in was loaded at the frame's start.

## What is generated

`Wire_ocaml.fstar ~codec:M c` returns the modules below, each function
group with its proof and its OxCaml twin (`M.Ox...`), which
`scripts/fstar-gen/gen.exe` writes with `M.3d` (`Wire.Everparse.write
~mode:`Standalone ~name:M`):

| module | what it holds |
|--------|---------------|
| `M.Flat.fsti`, `M.Flat.fst` | `flat`, the record read field by field as the 3D projection lays it out (a nested codec, an optional one as the casetype on its condition, a region as a window of its own), and `flat_is_3d`: `flat` is `answer` of 3d.exe's parser. It depends on the schema alone |
| `M.Visitor.fsti` | the module the step functions call by name: an abstract `t`, `invalid` and `valid` (an `int64` per output, a `bool` per presence), none defined, so the proof holds of every module |
| `M.Step.fst` | `fold_step_within` and `fold_step`, as the emitter writes them for the visitor `S`, values held as `int64`, with in place each function the OCaml walk is cut into: F* checks a function on its own, without the tests on the path to its call |
| `M.StepProof.fsti`, `M.StepProof.fst` | `visit`; one lemma per value of the walk that reads bytes, stating it in bytes of the buffer (`be buf (o + k) n`, `P.bits64` of a word) for every position `o` it reads at, as the emitter chose it, which Z3 applies where the value occurs; then `fold_step_within == flat` on the buffer's length, `fold_step_within_is_3d` and `fold_step_is_3d` |
| `M.OxStep.fst`, `M.OxStepProof.fsti`, `M.OxStepProof.fst` | the same as `M.Step` and `M.StepProof`, of the OxCaml scanner's step functions, which call the same `M.Visitor` |
| `M.Frames.fst`, `M.FramesProof.fsti`, `M.FramesProof.fst` | `step_frames_record`, the walk of a frame of the loop of `fold_step_frames`, typed with what the loop ensures, and `frame_is_3d` |
| `M.Index.fst`, `M.IndexProof.fsti`, `M.IndexProof.fst` | the same of `step_index_record`, of the loop of `fold_step_index`, with the fields it reads ahead; only for a codec whose frames need bytes, as only then has the loop a walk of its own |
| `M.Check.fst`, `M.CheckProof...` | `check` and `validate`, and the theorem of the check |
| `M.View.fst`, `M.ViewProof...` | the accessors of the views, and the theorems of the accessors |
| `M.Set.fst`, `M.SetProof...` | the setters and the labelled `write`, and the theorems of the setters |
| `M.Value.fst`, `M.ValueProof...` | `decode`, `encode`, `size` and the function that finds the error, and the theorems of the values |
| `M.Loop.fst`, `M.LoopProof...` | the loops of the folds and of the reductions, the vector loops on OxCaml, and the theorems of the folds |
| `M.OxFrames...`, `M.OxIndex...`, `M.OxCheck...` and the others | the same of the OxCaml module |

The library in `lib/` is written once: `WireGen.OCaml` (the primitives,
those whose meaning is more than linear arithmetic opaque to Z3, so that
`M.Step` is checked with their types alone), `WireGen.Defs` (the meaning
of each opaque primitive as a rewrite rule, which each proof loads),
`WireGen.Lib` (big-endian reads and the LowParse equations of the
combinators 3d.exe builds from, as SMT patterns), `WireGen.Lib3d` (a
casetype's value, 3D's bitfields most significant bit first, shifts and
masks of its unsigned words), `WireGen.Tables` (the
rules of `WireGen.OCaml` at the literals the emitter prints, which
`scripts/fstar-gen/tables.exe` writes) and `WireGen.Tac` (the tactics
that unfold a 3D denotation and a walk, and split the walk's proof at
each of its tests and of the reading's, so that Z3 checks one path at a
time, each output of a path that accepts a query of its own, with no fuel
and linear arithmetic only). It uses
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
- 3d.exe's front end: that `M.fst` is the meaning of `M.3d`, the trust the
  verified C validator already asks for.
- `WireGen.OCaml`: that each primitive means what the OCaml function means
  on a 64-bit host (an `int` is 63-bit two's complement, an `int64` a 64-bit
  pattern, `Int64.to_int` keeps its low 63 bits, `Int32.to_int`
  sign-extends, `Int64.of_int` and `Int64.of_int32` sign-extend,
  `Int64.add`, `sub` and `mul` are modulo 2^64, a comparison of two
  `int64` is signed). `WireGen.Vectors` checks it on the operands it
  lists, not for all.
- The OxCaml primitives' meaning, read as `WireGen.OCaml`'s on the 64-bit
  pattern of an `int64_u`: that `Int64_u`'s operations, conversions and
  comparisons are those of `Int64` on the same pattern, `Target.offset`
  keeps its low 63 bits, `Target.unsigned_compare` compares two patterns
  as unsigned, `Int64_u.logor` is negative exactly where an operand is,
  and the loads of `Target.Local` at an `int64_u` position read the bytes
  there, a 16-bit or 32-bit little-endian one included.
  `WireGen.VectorsOx` checks it on its operands, as computed on OxCaml.
- The printers' clauses: the OCaml, OxCaml and F* printers write each node
  of the tree as the operations of the table below, so a proof of the F*
  holds of the OCaml and the OxCaml as far as each pair of clauses means
  the same. Of the printers, only the table is trusted.

- `answer`, which is part of the statement: it reads each output out of the
  3D value as the 3D language lays out a bitfield (from the least
  significant bit for `UINT8` and little-endian words, from the most
  significant for big-endian ones).

## The OCaml and the F* are one tree

The OCaml, the OxCaml and the F* are printed from one tree, so they have the
same functions in the same order, with the same parameters, and each body
holds the same nodes. Where they differ is the clause each printer writes
for a node, listed in this table. `test/fstar` (part of `dune runtest`, no
F* needed) prints every kind of node with each printer and checks each pair
against it:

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

A labelled argument is positional in F*, in the order the callee declares.
A function cut out of the walk is `[@inline always]` in the OCaml and an
ordinary function in the F*; F* checks the types of its parameters.

The Rust printer's clauses are a third column. A proof of the tree holds of
the Rust as far as each Rust clause means its F* one, which `make
fuzz-rust` tests on the codecs it samples.

A mutant of a clause of each kind (a mask, an operator, a shift, an
`int64` comparison, a literal, two labels swapped), in the OCaml, the
OxCaml or the F* printer, must fail `test/fstar`.

## Scope

The proofs cover every codec `Wire_ocaml` accepts and every function of
its module, on OCaml and on OxCaml. `Wire_ocaml.fstar` refuses no shape
the generator accepts: a shape the F* printer cannot write is a defect of
the printer, shown by a codec of the corpora that `make prove` fails on.

## Which codecs are proved

`make prove` proves every codec of the test corpora. These are the examples, the
headers of `bench/rust` and `bench/apps`, the schemas of `test/ocaml` and
the fuzzers' registry. Each is listed once in
`scripts/fstar-gen/proved.ml`, from which a rule writes the dune stanzas of
its modules. A user proves a codec of their own with `Wire_ocaml.fstar` and
`scripts/fstar-gen/prove.sh codec M`.

`IPv4Mutant` is the IPv4 step walk with `ihl` read with three bits instead
of four, and `ClcwStepMutant` the CLCW step walk with `vcid` shifted out
of its word by 17 bits instead of 18: `prove.sh refused ... Step` requires
the Step and Flat of each to verify and its StepProof to fail.
`TinyOxMutant` is Tiny's OxCaml step walk with `a` read as the low byte of
the 16-bit load one byte on, the byte after `a`: `prove.sh refused ...
OxStep` requires its OxStep and Flat to verify and its OxStepProof to
fail.
`RegionIndexMutant` is Region's OxCaml `step_index_record` given its tag
as read ahead one byte on, a 16-bit load ending one byte past the two
bytes the loop knows: `prove.sh refused ... OxIndex walk` requires the
walk itself not to verify, as the load's type refuses it.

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
Each module gets `WIRE_PROVE_TIMEOUT` seconds (default 900); a module that
runs out fails, so the mutant refused by a timeout counts as refused and
the job stays bounded. CI runs `make prove` in the `prove` job of
`.github/workflows/ci.yml`, with the cache kept by `actions/cache`; the job
splits the codecs into shards that run in parallel, so its time is that of
the slowest shard.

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
this library where it took 160 s against the library of the step walk
alone: its one large query is that sensitive to the rules in scope, here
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

The walks of a frame add four proofs per codec, `FramesProof`,
`IndexProof` and their OxCaml twins, of 9 to 19 s of CPU each (IPv4 50 to
65 s), their walks under 1 s each; the index mutant is refused in 1 s, its
walk failing to type-check.
