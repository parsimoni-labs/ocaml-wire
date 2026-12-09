# F* proofs that compose per construct: plan

Scope: lib/fstar, proofs/fstar-gen, test/fstar, fuzz/diff/fstar*. Base:
origin/rel/api-core 848e4b0f; measurements of the lane fix/fstar-tip
(8e88686c) and of the spike on branch fstar/compose
(proofs/fstar-gen/spike, run on the build host by spike/run.sh, F* 2026.10.25~dev of
EverParse v2026.10.27). Every number below is a build-host run; none is from
this host.

## 0. What is settled, and stays

proofs/fstar-gen/README.md, "The theorem":

> `<M>.StepProof.fold_step_is_3d`, for every `buf`, `off`, `len` and `init`,
> and every module `S` it may call [...]:
> `fold_step buf off len init == (if off < 0 || len < 0 || off + len >
> P.length buf then S.invalid init else Flat.answer (fun () -> S.invalid
> init) (visit init) (Flat.spec (Seq.slice buf off (off + len))))`
> `Flat.spec s` is `LP.parse (<M>.parser____Wire<S> ()) s`, the LowParse
> parser that 3d.exe's own F* output, `<M>.fst`, denotes for the schema

and "Hence, for the code F* checks": the fold accepts exactly the windows
the 3D parser accepts, "no load leaves the buffer", "no `+`, `-` or `lsl`
wraps", "the code terminates and raises nothing: it is `Tot`". The same of
`fold_step_within_is_3d`, of `M.OxStepProof`, of `frame_is_within`, and the
WriteProof, CheckProof and RoundTrip statements. "The F* is not a model: it
is the code tree (`Wire_gen.Ir`) the OCaml and the Rust are printed from".

This plan changes no statement. `Flat.answer` and `Flat.spec` are `val`s of
`<M>.Flat.fsti`; their definitions, the lemmas between them and the code, and
the modules those lemmas live in change. `answer` stays "part of the
statement" (README, "What is trusted"): section 3.4 says how its new
definition is read.

CLAUDE.md, "Feature shippability": "A feature that decodes/encodes on the
OCaml side but has no checked verified projection is **not shipped**", and a
shape no backend can express "is rejected when it is built". A refusal of
`Wire_fstar` is not such a rejection: the codec projects to 3D and is
checked there; F* declines to prove the generated code. Each one is a gap in
proof coverage, listed in fuzz/diff/fstar*/refused.expected, and
gen-restructure.md Invariant 6 holds here too: "Proof coverage never falls".

.claude/plans/gen-restructure.md (rev 4): section 1 keeps "Cut budgets kept |
lower_walk_cuts.ml:54-68"; Invariant 2 keeps generated OCaml and Rust
byte-identical through T16c except where a task lists the change; T2 exports
`Ir.Context` ("cuts' `requires` from it"); TF owns lib/fstar/code.ml and
print_fstar.ml in wave 1 (merged: gen-restructure 87efceb3 is past wave 2's
T13). Section 6 says where each slice below fits those waves. Nothing here
contradicts it; one need is new (5.3).

No agreed document says how a proof is structured below the top theorem:
README's "Written once" modules (`WireGen.Lib`, `Lib3d`, `Loop`, `Tac`) state
the LowParse equations once and each codec "only unfolds its 3D parser to
those combinators". That sentence is the gap this plan fills: what is
unfolded, and how much at a time.

## 1. The problem, measured

Per codec, three terms are built whole and compared whole:

| What | Where | C254 (Ethernet > IPv4 > TCP or UDP, 28 outputs) |
|---|---|---|
| the value type of the whole parser, normalised | `Flat.value`, `answer` | `answer` 966 to 1042 s (fy-s.log, fq-s.log); 10.9 GB before `value_nf` |
| the whole 3D parser unfolded (`delta_namespace ["C254"]`) | `flat_is_3d` | past 3600 s (`Flat.fst` timeout, fq-s.log) |
| the reading `Flat.flat`, the tail after an optional written once per case | `Flat.fsti` | 5 leaves of 28 arguments for 3 optionals; 2^k leaves for k optionals in a row |
| the fold, every function it calls unfolded, against that reading | `StepProof`, `OxStepProof`, `FramesProof` | 57 GB / 926 s rc 1, 56 GB / 554 s rc 1 (base-c254.log, fy-e1.log) |
| the scanner module itself | `Step`, `OxStep` | 138 GB / 1650 s, 142 GB / 1697 s; `stack_tcp__refused` alone 1407 s (fy-step.log) |

The last row is not a proof cost: the fold's four functions copied alone
(spike `C254.Fold.fst`) check in 15 s and 239 MB; fix/fstar-tip's typed lets
bring the module to 87 to 132 s and 37 GB, the rest being its other functions.

fix/fstar-tip 0ad778c4 refuses "an optional field inside another" for F*.
That is the stopgap this plan removes.

## 2. The decision: boundaries kept, at three places that already exist

**Boundaries are kept; no fusion rule is proved.** The lemmas attach to:

1. **a 3D type** on the parser's side. 3d.exe already writes one
   `parser____T`, `def'____T`, `type____T` and `dtyp____T` per `typedef` and
   `casetype` of the `.3d` (C254.fst: 9 of them), and `Wire.Everparse`
   already projects each nested codec, each optional and each region to a
   type of its own (`StackTCP`, `OptRegion_..._StackTCP`, `_Opt_..._StackTCP`).
   EverParse checks a 3D program the same way: `as_parser (T_denoted _
   (DT_App ...))` is `parser_of_binding`, the parser of the named type, never
   its body (EverParse3d.Interpreter.fst:354-360, :1077).
2. **a function of the code tree** on the code's side. The tree already has
   them: `Lower_walk_cuts.mark ?record label e` marks "a point the walk may
   be cut at" and "where [record] holds [...] a record starts there and the
   walk is cut there whatever the size of the function before it"
   (lower_walk_cuts.mli:5-18). C254.Step has `step_ipv4`, `step_udp_checksum`
   and `step_opaque`; today's `StepProof` unfolds them back into one term.
3. **a load** inside a function: the fused part. A wide load, its shifts and
   its masks are already proved one at a time, "each a lemma Z3 proves on
   its own" (lib/fstar/facts.ml:1-5; C254.StepProof: 35 `fact` lemmas, under
   2 s together). That is the per-construct lemma of the scalar and of the
   bitfield, and it stays as it is.

Why not prove the fusion rules once: the scanner is not the parser's shape.
C254's `step_ipv4` tests `bw < 69 || bw > 79` for `version == 4 && ihl >= 5`,
dispatches on `protocol` once where 3D has two independent casetypes, reads
`total_length`, `ihl`, `flags` and `identification` from one 8-byte load,
and checks `total_length <= len - 14` once for three regions. A fusion rule
would be a theorem about `Plan` (dispatch trees, wide loads, bound
subsumption) for all codecs: proofs/fstar holds that work for a model
(`Plan.Word`, `Plan.Expr`, `Plan.Loop`) and the README is explicit that the
generated proof "is not a model". Inside one function the fusion was small
enough for Z3 where the function holds one type (`l_tcp` 20 to 46 s, `l_udp`
15 to 31 s) and was not for `step_ipv4`, whose lemma did not end in 1800 s
(section 6): the answer the spike supports is a smaller function, not a
general rule. Nothing is gained by proving fusion in general, and a rule proved for the model would not be about the tree the
printers print.

## 3. The lemmas

Three layers. Each lemma is about one type or one function; what it names
below itself stays folded and stands for its own lemma.

```
3D parser of T  ==L1==  reading of T  ==L2==  reading at the buffer  ==L3==  code
(per 3D type)           (N.read_T)            (walk_f, spec_f)             (step_f)
```

### 3.1 Written once (proofs/fstar-gen/lib/WireGen.Compose.fst{,i})

```fstar
(* [read] is what the parser's answer [r] reads as. *)
let refines (#t #o:Type) (r:option (t & nat)) (read:option (o & nat))
  (outs:t -> GTot o) : prop =
  match r with
  | None -> read == None
  | Some (v, c) -> read == Some (outs v, c)

val parsed (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type)
  (p:EP.parser k t) (s:LP.bytes) : GTot (option (t & nat))

(* optional: 3D's casetype on a presence bit *)
let opt_read (#o:Type) (present:bool) (r:option (o & nat))
  : option (option o & nat) =
  if present then (match r with None -> None | Some (x, c) -> Some (Some x, c))
  else Some (None, 0)

val optional_is_3d (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (e:bool)
    (#a:squash e -> Type) (#b:squash (not e) -> Type)
    (p1:squash e -> EP.parser k (a ())) (p2:squash (not e) -> EP.parser k (b ()))
    (#o:Type) (read:option (o & nat)) (outs:(squash (not e) -> b () -> GTot o))
    (s:LP.bytes)
  : Lemma
    (requires (e ==> (match parsed (p1 ()) s with Some (_, c) -> c == 0 | None -> False)) /\
              (not e ==> refines (parsed (p2 ()) s) read (outs ())))
    (ensures refines (parsed (EP.parse_ite e p1 p2) s) (opt_read (not e) read)
                     (opt_outs outs))
```

Proved in the spike (`friend EverParse3d.Prelude`, body `if e then () else
()`, 0.17 s). The others, same form, one per constructor of
`EverParse3d.Interpreter.typ` that `Wire.Everparse` emits:

```fstar
(* casetype with a value in both cases (3D's switch): T_cases *)
val cases_is_3d (e:bool) p1 p2 read1 read2 outs1 outs2 s
  : Lemma (requires (e ==> refines (parsed (p1 ()) s) read1 (outs1 ())) /\
                    (not e ==> refines (parsed (p2 ()) s) read2 (outs2 ())))
          (ensures refines (parsed (EP.parse_ite e p1 p2) s)
                     (if e then read1 else read2) (ite_split' outs1 outs2))

(* region: T_at_most, T_exact *)
let region_read (#o:Type) (read:LP.bytes -> option (o & nat)) (n:nat) (s:LP.bytes) =
  if Seq.length s < n then None
  else match read (Seq.slice s 0 n) with None -> None | Some (x, _) -> Some (x, n)
val at_most_is_3d (n:U32.t) p read outs s
  : Lemma (requires refines (parsed p (Seq.slice s 0 (U32.v n))) (read (Seq.slice s 0 (U32.v n))) outs)
          (ensures refines (parsed (EP.parse_t_at_most n p) s)
                     (region_read read (U32.v n) s) (fun v -> outs (fst v)))
val exact_is_3d (n:U32.t) p read outs s   (* as at_most, the value consumed whole *)

(* sequence, dependent sequence, refinement: T_pair, T_dep_pair, T_refine *)
val pair_is_3d p1 p2 read1 read2 outs1 outs2 s
  : Lemma (requires refines (parsed p1 s) read1 outs1 /\
                    (forall c. refines (parsed p2 (Seq.slice s c (Seq.length s))) (read2 c) outs2))
          (ensures refines (parsed (EP.parse_pair p1 p2) s) (seq_read read1 read2)
                     (fun v -> (outs1 (fst v), outs2 (snd v))))
val dep_pair_is_3d ...   (* p2, read2, outs2 take the first value *)
val filter_is_3d p f read outs s
  : Lemma (requires refines (parsed p s) read outs /\ (forall v. f v == g (outs v)))
          (ensures refines (parsed (EP.parse_filter p f) s) (filter_read g read) outs)

(* scalars and bitfields: the equations of WireGen.Lib (u8_eq ... u32_eq and
   their little-endian forms), restated as refines; bitfield8_eq ... of Lib
   and Lib3d unchanged *)
(* byte array: T_nlist of UINT8: nlist_u8 of today's Flat.fst, moved here *)
(* array of elements with checks: WireGen.Loop.fldata_all, restated *)
(* a named type: T_denoted (DT_App ...): the lemma of that type, 3.2 *)

(* bytes after two prefixes; a value read in a window *)
val slice_tail (s:LP.bytes) (a b:nat) : Lemma ... [SMTPat ...]
val be_in (s:LP.bytes) (a b o w:nat) : Lemma
  (requires a <= b /\ b <= Seq.length s /\ o + w <= b - a)
  (ensures be (Seq.slice s a b) o w == be s (a + o) w) [SMTPat ...]
```

On the code's side nothing new is written once: `WireGen.OCaml` (each
primitive's type), `WireGen.Tables`, `WireGen.Defs` (`be_low`, `be_high`)
and `WireGen.Tac.congruence` are the lemmas of a load, a mask, a shift and of
the visitor call. `WireGen.Tac` gains the leaf of 3.3 (`via`).

### 3.2 L1, per 3D type: `<M>.Flat` (spike: C254.Nodes)

For each type `T` of the `.3d`, with its parameters `ps`:

```fstar
(* in Flat.fsti: total, over bytes and ints only; names the readings of the
   types T names, unfolds none *)
type t_o = { ... }                       (* T's outputs; a child's as its record, an optional's as an option *)
let read_T (ps:int...) (s:bytes) : option (t_o & nat)

(* in Flat.fst (friend <M>, friend EverParse3d.Prelude) *)
let value_T ps : Type0 = norm [delta_only [interp types; `%M.def'____T; `%M.def____T; `%M.dtyp____C ...]; ...]
                           (as_type (M.def'____T ps ()))
let outs_T (#ps) (v:as_type (M.def'____T ps ())) : t_o      (* destructures one level; calls outs_C *)
let node_T ps (s:bytes)
  : Lemma (requires ranges of ps)
          (ensures (match (M.parser____T ps () <: LP.bare_parser _) s with
                    | None -> read_T ps s == None
                    | Some (v, c) -> read_T ps s == Some (outs_T v, c)))
          [SMTPat ((M.parser____T ps () <: LP.bare_parser _) s)]
  = assert (...) by (WireGen.Compose.unfold_node
        [`%M.parser____T; `%M.def'____T; `%M.def____T; `%M.dtyp____C ...; `%outs_T; `%value_T; `%read_T])
```

`unfold_node` is `unfold_flat` with `delta_only` of the interpreter and of
T's own four names in place of `delta_namespace [M]`: `dtyp____C` unfolds to
`parser____C args` and `type____C args`, which stay folded; Z3 gets the
equations of `WireGen.Lib` and `node_C` by its pattern. `requires` holds the
ranges of the parameters the parent can prove (C254: `ihl < 16`,
`total_length < 65536`), which `Wire_gen.Ranges` already computes. The
reading joins after an optional (`match read_opt ... with Some (x, c) -> let
p1 = p0 + c in ...`): its size is the number of fields, not of paths.

Top of the composition, the only exported lemma (the type of the entry
point is the only one `<M>.fsti` exports, so all nodes share one `.fst`):

```fstar
val spec (s:bytes) : GTot (option (as_type (M.def'____WireS ())))
val answer (#r:Type) (invalid:unit -> r) (valid:s_o -> r) (o:option ...) : r
val flat_is_3d (#r:Type) (invalid:unit -> r) (valid:s_o -> r) (s:bytes)
  : Lemma (answer invalid valid (spec s) ==
           (match read_S s with None -> invalid () | Some (o, _) -> valid o))
```

### 3.3 L3, per function of the code tree: `<M>.StepProof`

For each function `step_f` cut at the start of a type's walk (the entry of
an optional's codec, of a case's body, of a region's codec, of an element):

```fstar
(* what step_f answers: the reading of its type at its window, the outputs
   read before it as parameters *)
let spec_f (buf:P.buf) (init:S.t) (c0 ... ck:P.int) (g n:int) : S.t =
  if g < 0 || n < 0 || g + n > Seq.length buf then S.invalid init else
  match Flat.read_T ps (Seq.slice buf g (g + n)) with
  | None -> S.invalid init
  | Some (t, _) -> S.valid init c0 ... (Some ck) (Some t.f1) ... None ...

val l_f (buf) (init) (ctx: as step_f's parameters) (g) (n)
  : Lemma (requires what step_f's caller established of its window)
          (ensures step_f buf init ctx g n == spec_f buf init (P.to_int ctx)... g n)

(* for the callers of step_f *)
val via_f ... (x:S.t)
  : Lemma (requires side /\ spec_f buf init (P.to_int ctx)... g n == x)
          (ensures step_f buf init ctx g n == x)
```

`l_f` is proved by today's path split (`WireGen.Tac.split`) over `step_f`,
`spec_f` and `read_T` only. Where a path ends in a call of `step_g`, the
leaf applies `via_g` and then `congruence`: one query per argument, the
callee never unfolded. A cut that is not at the start of a type (C254's
`step_udp_checksum`, `step_opaque`: a budget cut or a join) is unfolded into
the function that calls it; it holds no type, so the cost stays per type.

A function that holds fields of its own before its calls (C254's
`step_ipv4`) is proved against a reading at the buffer of the same shape:

```fstar
let walk_f (buf:P.buf) (init:S.t) (ctx:P.int...) (off len:int) : S.t =
  ...own fields as [be buf (off + k) w]...
  if present_1 then spec_g1 buf init ctx' (p + p0) n
  else if present_2 then spec_g2 ...
  else S.valid init ...
val l_f : step_f ... == walk_f ...        (* code against reading: paths, facts, via *)
```

### 3.4 L2, per function: reading at the buffer against reading of the type

```fstar
val w_f (buf) (init) (ctx) (off len:int)
  : Lemma (walk_f buf init ctx off len ==
           (match Flat.read_T (Seq.slice buf (off + k) (off + len)) with
            | None -> S.invalid init
            | Some (i, _) -> S.valid init ctx (Some i.f1) ...))
```

No code and no LowParse in it: positions and slices (`slice_tail`, `be_in`)
and options. Then, as today:

```fstar
let fold_step_within_is_3d buf length off len init =
  l_top buf off len init; w_top buf init off len;
  if bad window then () else Flat.flat_is_3d (fun () -> S.invalid init) (visit init) (Seq.slice ...)
```

`visit init o` is `S.valid init` on the fields of the record `o`, an
optional's as `Some`/`None` (or 0 where absent, as the tip states it);
`answer invalid valid o` is `valid (outs_S v)`. What a reader of the
statement must check is then: `outs_T` of each type, one pattern of the
type's own fields each, in place of one expression per output over the whole
value (C254.Flat.fst: 28 lines of up to 900 characters).

## 4. What the generator emits

| File | Today | Change |
|---|---|---|
| lib/fstar/flat.ml (1,779) | `layout` to items (`Word`, `Flag`, `Const`, `Scan`, `Elems`, `Opt`, `Sub`, `Region`, `Cases`), then one `value`, `answer`, `flat`, `flat_is_3d` | per item that is a 3D type (`Opt`, `Region`, `Cases` arm, `Sub`, `Elems` element, the entry): `t_o`, `read_T`, `value_T`, `outs_T`, `node_T`; `flat` and the per-output `answer` paths go. The item tree is already the node tree; the 3D names come from `Wire.Everparse` as today |
| lib/fstar/print_fstar.ml (1,897) | `StepProof`: facts, `step_is_flat` over all names; `FramesProof` likewise | per function: `spec_f` or `walk_f`, `l_f`, `via_f`, `w_f`; the theorem's three lines. The reading at the buffer is `read_T` printed with `be buf (off + k)` for `be s k` and `spec_g` for a child, by the printer flat.ml already has for `flat` |
| lib/fstar/facts.ml (409) | a fact per load of every function unfolded | unchanged; the facts a function needs are those of its own body |
| lib/fstar/code.ml (1,992) | prints each `Ir.fn` | prints the tree resolved with a cut at each type's start (5.3) |
| lib/fstar/refusal.ml | refusals of the tree | unchanged |
| proofs/fstar-gen/lib | `Lib`, `Lib3d`, `Loop`, `Tac`, ... | + `WireGen.Compose.fst{,i}`; `Tac`: `unfold_node`, `leaf` with `via` |
| proofs/fstar-gen/prove.sh, dune | module lists | `WireGen.Compose` in `used.lib`'s list; no new module per codec (`Flat` and `StepProof` keep their names, so `.modules`, `lowered.expected` and CI shards are unchanged) |
| test/fstar/test_tree.ml | token table | one row, only if 5.3 takes its second form |

## 5. The other proofs

### 5.1 OxCaml (`OxStep`, `OxStepProof`, `OxFramesProof`)
Same walk, same cuts, values as `int64` patterns. L1 and L2 are shared with
the stock proof: they hold no code. L3 is printed from the OxCaml tree with
its own facts, per function. The spike's code is the stock tree's; its
functions already hold values as `P.int64` (C254.Step `step_ipv4`), which is
the OxCaml rendering's carrier, so the measured L3 is representative.

### 5.2 Frames (`FramesProof.frame_is_within`)
`fold_step_index_frame ... == fold_step_within ...`: both sides are code.
Per function: `step_index_f ... == step_f ...` under the read-ahead
hypothesis, callee by `via`. No reading, no L1 or L2. C254: `step_index_ipv4`
against `step_ipv4`, `step_index_udp_checksum` against `step_udp_checksum`.

### 5.3 What the tree must give (the one need from gen-restructure)
A function at each type's start. Today a mark is cut where "the function
holds `Lower_walk.size` enough, or where a record starts"; C254's TCP and
UDP walks are inlined in `step_ipv4`. Two forms, in order of preference:

- (a) `Lower_walk_cuts.items` is called for the tree `Wire_fstar` prints
  with `cut` true at every mark that starts a type, and the OCaml and Rust
  printers keep today's cuts. test/fstar/test_tree.ml gains the mirror of
  its last row: "`f x y`, `f` a function the OCaml does not define | the
  body of `f`". Generated OCaml and Rust do not change (Invariant 2 holds
  with no listing). Needs: every optional's codec, case body, region codec
  and element marked (`mark ~record:true` or a second flag); if a start is
  not marked today, the mark is added in lower_walk.ml, which resolves to
  its code for OCaml and Rust.
- (b) the same cuts for every target, `[@inline always]` as cuts under the
  budget already are. One tree, no new row; generated text changes, so it
  can only land after T16c with G8.

The parameters of a cut function are the free variables at the mark, which
`Ir.Context` (T2) gives; `l_f`'s `requires` is the window fact its caller's
guard established, which `Context.kind = Window { of_; at; guard }` holds.
No new Ir constructor ("Out of scope: [...] new Ir constructors").

### 5.4 Writer, check, round trip
- `CheckProof` (`check'`, `window_ok` against the parser's acceptance): the
  walk without the visitor. L1 as is; L3 per `check_f` function
  (C254.Step: `check_ipv4_version`, `check_udp_checksum`, ...), `spec_f`
  answering the end position `Flat.read_T` gives in place of `S.valid`.
- `WriteProof` (the bytes a writer leaves read back as the value written,
  `WireGen.Pack`, `stores.ml`): per record type, already split per store
  ("each read a goal of its own", `Tac.split_stores`). The composition is
  per sub-record: a nested value's writer is a function; its lemma states
  `read_T (written bytes) == Some (value's outputs, size)`; the parent
  applies it for the window it hands over, by `via`.
- `RoundTrip`: follows from `WriteProof` and `CheckProof`/`flat_is_3d` per
  type by the same chaining; no new lemma kind.
`refused`, `encode_at`, `decode` and the frame loops are outside F*'s model
today (C254.Step's header lists them) and stay so here.

## 6. Cost model, against the spike

A codec with T types, F cut functions, f fields and o outputs:

| Layer | Queries | Size of each |
|---|---|---|
| L1 `node_T` | T | T's own fields; children opaque |
| L3 `l_f` | paths of f's own body x arguments at its leaves | f's own loads |
| L2 `w_f` | paths of the reading's own tests | positions and slices |
| top | 3 lemma calls | - |

Linear in the size of the `.3d` and of the code tree; an optional inside an
optional adds one type and one function, never a factor.

Spike, C254 (build host, one module at a time unless said):

| Module or lemma | Wall | Peak RSS | Result | Today's counterpart |
|---|---|---|---|---|
| `WireGen.Compose.fsti` / `.fst` (`optional_is_3d` 0.17 s) | 1.9 s / 3.3 s | 328 / 347 MB | proved | none |
| `C254.Nodes.fsti` (records, readings, statement) | 3.9 to 7.2 s | 344 MB | checked | `Flat.fsti` |
| L1 `node_udp` | 34 s | under 0.85 GB (whole variant) | proved | `Flat.fst`: past 3600 s, 8.9 GB (`answer` alone 1042 s) |
| L1 `node_region_udp`, `node_region_tcp` | 39 s, 80 s | same | proved | same |
| L1 `node_tcp` (z3rlimit 100) | 194 s | 0.80 GB | **failed**: SMT timeout | same |
| L1 `outs_tcp` (one type's value normalised) | 33 s | same | checked | `answer` 1042 s |
| L1 `node_opt_udp`, `node_opt_tcp`, `node_ipv4`, `node_opt_ipv4`, `node_eth` | - | - | **not measured**: `outs` of an optional did not elaborate (implicit `e` of `ite_case`); the fix (bff5af7e..tip, outputs by the presence test) was sent three times and each run was terminated (exit 143, after 690 to 940 s) before a variant reported | same |
| `C254.Fold.fst` (generated functions, as they are) | 15 s | 239 MB | checked | `Step.fst` 87 to 1709 s, 37 to 138 GB |
| `C254.Cut.fst` (TCP and UDP walks as functions) | 7.7 to 9.8 s | 242 MB | checked | same |
| L3 `l_tcp`, `l_udp` (a function that holds one type) | 20 to 46 s, 15 to 31 s | within 2.1 GB | proved | - |
| L3 `l_eth` (calls `step_ipv4` by `via_ipv4`) | 26 s | same | proved | - |
| L2 `w_ipv4`, `w_eth` | 117 s, 30 s | same | proved | - |
| top `fold_step_within_is_3d` from `l_eth`, `w_eth`, `Nodes.eth_is_3d` | in the 289 s below | same | proved, `l_ipv4` admitted, on `Nodes.fsti`'s statement | `StepProof` + `OxStepProof` 926 s, 57 GB, rc 1 |
| `C254.CutProof.fst`, `l_ipv4` admitted (105 leaves, 4 by `via`) | 289 s | 2.1 GB | rc 0 | same |
| L3 `l_ipv4` (`step_ipv4` against `walk_ipv4`, callees by `via`) | past 1800 s | 1.6 GB | **failed**: timeout | same |
| `C254.FoldProof.fst`: no cut, today's `unfold_step` against the node readings | past 1800 s | 12.8 GB | **failed**: timeout, goal 28 unproved | same |

What the spike shows: the boundaries hold memory (2.1 GB against 12.8 GB
for the same statement without them, and against 57 GB today) and every
lemma about one type or about a call ends in under two minutes. What it
does not show: C254's Step proved by composition. Two lemmas are missing,
`node_tcp` and `l_ipv4`, and five nodes are unmeasured. Both failures are
one function or type with many fields of its own (TCP: 17 outputs from 20
bytes, a filter and a sized tail; `step_ipv4`: 13 fields, three guards and
two calls), not a product of paths: the per-node model holds, the node is
too large. Hence S2b and S4b below: a node's own fields are cut again, at
the marks the walk already has (`step_udp_checksum`, `step_opaque` are such
cuts), each segment its own lemma in place of being unfolded into its
caller. That is not measured.

## 7. Slices, in order

Each lands alone; each gate is run on the build host as the build host's brief says
(`BUILD_EVERPARSE=1 ... @fuzz/diff/fstar/runtest @fuzz/diff/fstar-ox/runtest`
by shard, `proofs/fstar-gen/used.*` one at a time with wall and peak RSS).

| # | Slice | Files | Gate | Fits |
|---|---|---|---|---|
| S0 | `Step.fst` holds no untyped long value: land fix/fstar-tip's e285ecd6 and d44de017 as they are | lib/fstar/code.ml | C254.Step, OxStep under 1 GB and 120 s | now |
| S1 | `WireGen.Compose` in the library, with the lemmas of 3.1 and `unfold_node` | proofs/fstar-gen/lib, dune, prove.sh | `used.lib` rc 0; each module under 5 s | now (no generator change) |
| S2 | L1: `Flat` per 3D type; `flat_is_3d` states `read_S`; `StepProof` unfolds `read_*` where it unfolded `flat` | lib/fstar/flat.ml, print_fstar.ml (the names it unfolds) | every `used.*` of proofs/fstar-gen rc 0, each `Flat` at or under its `$BL/fstar.tsv` time; fuzz/diff/fstar verdicts: no `ok -> failed`; refused.expected loses the lines of 8.1 | now: flat.ml "depends on the schema alone" and no restructure task owns it |
| S2b | a type with many fields: `node_T` by segments (a lemma per run of fields between two tests), or by `pair_is_3d`, `filter_is_3d` applied by name | lib/fstar/flat.ml, WireGen.Compose | C254 `node_tcp` and `node_ipv4` proved, each under 120 s | with S2; its need is measured, its fix is not |
| S3 | the F* tree cut at each type's start (5.3 a) and the mirror row | lib/gen/lower_walk.ml (marks only), lib/fstar/code.ml, test/fstar/test_tree.ml | `dune runtest` (test/fstar one-tree, lowered.expected lists the new functions as `printed`); G6 empty (no generated OCaml or Rust changes) | after T16c (lower_walk.ml is T16a-c's); before it only if no mark is missing |
| S4 | L3 and L2 per function: `spec_f`, `walk_f`, `l_f`, `via_f`, `w_f`; `Tac.leaf` | lib/fstar/print_fstar.ml, facts.ml (facts per function), proofs/fstar-gen/lib/WireGen.Tac.fst | as S2 for `StepProof`; C254 `StepProof` under the bound of section 6; drop the refusal of 8.2 | after S3 |
| S4b | a budget cut or a join is a lemma of its own (`l_f` for `step_udp_checksum`, `step_opaque`, and for cuts added inside a long type's walk), not unfolded into its caller | print_fstar.ml, lower_walk cuts for the F* tree | C254 `l_ipv4` proved under 300 s | with S4; its need is measured, its fix is not |
| S5 | the same for `OxStepProof` | print_fstar.ml | fuzz/diff/fstar-ox verdicts; C254 `OxStepProof` | after S4 |
| S6 | `FramesProof`, `OxFramesProof` per function (5.2) | print_fstar.ml | C254 `FramesProof`, IPv4 `OxFramesProof` (the 78 s case of Tac.unfold_step_known) | after S4 |
| S7 | `CheckProof`, `WriteProof`, `RoundTrip` per type (5.4) | print_fstar.ml, stores.ml | G5 Tiny, Ethernet, IPv4, Clcw (Check, Write, RoundTrip) at or under `$BL/fstar.tsv` | after T16b (it moves fixed records through the walk; its G5 is these modules) |
| S8 | the per-module bound in CI lowered to what S2-S6 measure | .github/workflows/ci.yml, prove.sh | fstar-diff shards green on an 8 GB runner with `WIRE_PROVE_JOBS=2` | last |

S2 alone removes the measured hour (`answer`, `flat_is_3d`). S2 leaves
`StepProof` as today's single split, over a reading that no longer doubles
per optional: not measured (the spike's `FoldProof` is that shape
without S4 and timed out, at 12.8 GB).

## 8. Refusals it removes (fuzz/diff/fstar/refused.expected and fstar-ox)

1. With S2, by construction of L1 (a type's lemma takes parameters, a
   casetype is a node): "the F* reading of a parameterised struct" (2
   lines), "the F* reading of a parameterised codec" (flat.ml:270), "the F*
   reading of the field body, a union" (3) where the union's cases are
   codecs, "the F* reading of an optional codec of a fixed size, which 3D
   reads as a list" (2). Each is removed only with its codecs proved: the
   line leaves refused.expected in the commit whose build-host run shows them
   `ok`. Not measured by the spike; C254's `OptRegion` and `_Opt` types are
   parameterised types and prove (section 6).
2. With S4 and S4b proved on C254, not before: "the F* reading of an optional field inside another" (0ad778c4;
   1 line in each file), and `nested_optional` goes from flat.ml.
3. Not removed by this plan (reading gaps of a single field, not of
   structure): "the optional field <f>, an integer" (17), "the optional
   output <f>" (10), "a region of other than a codec" (7), "the field <f>, a
   byte string" (10), `sizeof`, casts, shifts. With L1 each becomes a local
   addition to one `read_T`; they are follow-ups, one per shape.

## 9. Risks

| Risk | Sign | Mitigation |
|---|---|---|
| **Measured.** A node with many own fields does not prove as one lemma | `node_tcp` SMT timeout at 194 s; `l_ipv4` past 1800 s | S2b, S4b: cut again inside the node. If `l_ipv4` still fails cut by segment, the split tactic itself (it normalises the whole remaining term at each test) is the cost, and L3 needs a tactic that rewrites one load at a time; the plan stops at S2 until that is measured |
| The spike did not prove any lemma about an optional's node (5 unmeasured) | - | first act of S1/S2: rerun `only/opt_*` and `only/ipv4` of the spike at its tip; `optional_is_3d` itself is proved |
| The section 3.3 remark that a non-type cut "is unfolded into the function that calls it" is contradicted by `l_ipv4` | - | S4b replaces it |
| A type with many optionals in a row: `node_T` is one Z3 query over k opaque children | `node_T` past its rlimit for k > 2 (C254's IPv4 has 2 and a conditional tail) | apply `optional_is_3d` and `pair_is_3d` by name in place of Z3's search (3.1 is written for that); the statement does not change |
| `unfold_node` leaves a term Z3 cannot see through (a kind, a `coerce`) on a shape the spike did not hold (`T_exact`, `T_nlist` of a type, `T_if_else`) | `node_T` fails on Clcw, ITCH, the fuzz codecs | S2's gate is every codec of proofs/fstar-gen and all four fuzz shards, not C254 |
| The mirror row of test_tree widens what "one tree" trusts | review | it is the existing row read the other way; fallback 5.3 (b) |
| A start of a type the walk does not mark | S3: a function missing from lowered.expected | add the mark; it is its code for OCaml and Rust |
| `w_f` holds all outputs of a type in one query at a child's leaf | `w_f` slow on a type with many outputs and a child | split per argument after destructing the child's reading (a `Tac` change, no statement change) |
| Cuts differ between stock and OxCaml trees | S5 | L1, L2 shared; L3 per tree |
| The spike hand-cut `step_tcp`/`step_udp`; the generator's cut may pass other parameters (a loaded word, as `step_udp_checksum`'s `w0`) | S4 on C254 | a type-start cut passes the window, not words: marks at a type's start come before its loads |
