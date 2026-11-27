# ASN.1 DER

`wire` describes ASN.1 DER (X.690) in the same description as binary
formats. A wire codec projects each part to the verified parser technology
that expresses it, and is checked there: EverParse 3D for binary layouts,
everparse-asn1 for DER (CLAUDE.md, Feature shippability). 3D has no base-128
tags or OID arcs, no OPTIONAL decided by peeking at a tag and no SET OF
ordering; everparse-asn1 is EverParse's verified front end for exactly those.

EverParse paths are from its root at `49875441c`, with `README` for
`src/ASN1/tool/README.md`, `asn1.rst` for `doc/asn1.rst` and `spec/` for
`lib/everparse/asn1/spec/`; `asn*.ml*` are asn1-combinators' `src/`, `x509/`
ocaml-x509's `lib/`.

## Concepts

- An ASN.1 type `'a Asn1.t` describes the DER bytes of OCaml values `'a`, once.
- A SEQUENCE or SET is a record: its components are `Field.t` values bound with `Codec.( $ )`, as in `Codec.v`, and `Asn1.codec` gives its `Codec.t`.
- Values: `Codec.decode` and `Codec.encode` copy the whole value; bad bytes are an `Error`, never an exception.
- Views: `Codec.View.check` runs the DER validator once (never raises, allocates nothing), then `ok` and `get`; a component is read in place with `checked_field`, a SEQUENCE OF folded with `Asn1.fold`. DER lengths move every offset, so nothing is set in place.
- One description, two backends: a DER part nests in a binary codec, and a binary part in DER, as a byte region the other backend validates.
- A shape no backend expresses is refused when it is built, with `Invalid_argument`.

## Running example: RFC 5280 SubjectPublicKeyInfo

```ocaml
open Wire
type params = Null | Curve of Asn1.Oid.t | Absent
type alg = { oid : Asn1.Oid.t; params : params }
type spki = { alg : alg; key : int * string }
let rsa = Asn1.Oid.(base 1 2 <|| [ 840; 113549; 1; 1; 1 ])
let ec = Asn1.Oid.(base 1 2 <|| [ 840; 10045; 2; 1 ])
let ed25519 = Asn1.Oid.(base 1 3 <|| [ 101; 112 ])
let f_oid = Asn1.required "algorithm" Asn1.oid
let f_params =
  Asn1.(defined_by "parameters" ~on:f_oid [
    case rsa null ~inject:(fun () -> Null) ~project:(function Null -> Some () | _ -> None);
    case ec oid ~inject:(fun c -> Curve c) ~project:(function Curve c -> Some c | _ -> None);
    absent ed25519 ~inject:Absent ~project:(function Absent -> true | _ -> false) ])
let alg_id =
  Asn1.sequence "AlgorithmIdentifier" (fun oid params -> { oid; params })
    Codec.[ (f_oid $ fun a -> a.oid); (f_params $ fun a -> a.params) ]
let f_alg = Asn1.required "algorithm" alg_id
let f_key = Asn1.required "subjectPublicKey" Asn1.bit_string
let spki =
  Asn1.sequence "SubjectPublicKeyInfo" (fun alg key -> { alg; key })
    Codec.[ (f_alg $ fun s -> s.alg); (f_key $ fun s -> s.key) ]
let codec = Asn1.codec spki
```

`Asn1.project "SPKI" codec` prints the module everparse-asn1 reads, in the
`--#DEFINED-BY` form of `README:286-326`, the shape of
`share/everparse/tests/asn1/tool/X509Lite.asn:11-31`:

```
SPKI DEFINITIONS EXPLICIT TAGS ::= BEGIN
--#DEFINED-BY AlgorithmIdentifier.parameters {
--#  rsa : NULL, ec : OBJECT IDENTIFIER, ed25519 : ABSENT
--#} FALLBACK NONE
rsa OBJECT IDENTIFIER ::= { 1 2 840 113549 1 1 1 }
ec OBJECT IDENTIFIER ::= { 1 2 840 10045 2 1 }
ed25519 OBJECT IDENTIFIER ::= { 1 3 101 112 }
AlgorithmIdentifier ::= SEQUENCE {
  algorithm OBJECT IDENTIFIER, parameters ANY DEFINED BY algorithm OPTIONAL }
SubjectPublicKeyInfo ::= SEQUENCE {
  algorithm AlgorithmIdentifier, subjectPublicKey BIT STRING }
END
```

ocaml-x509 writes it with `sequence2` and a recursive `fix` over a `choice4`
of parameters (`x509/algorithm.ml:439-456`, `x509/public_key.ml:91-100`);
everparse-asn1 rejects recursion (`README:494`), so wire keys the parameters
by the OID, as RFC 5280 does.

## Where the DSL lives

In `wire`, as `Wire.Asn1`, not in a separate library. A DER value is a field
of a binary record (`Field.v "cert" (nested ~size (codec (Asn1.codec cert)))`)
and a binary record is the content of a DER OCTET STRING
(`Asn1.containing`), so the combinators must produce the `typ`, `Field.t` and
`Codec.t` that `Codec.decode`, `Codec.View` and `Everparse.project` consume.
`typ` is abstract, so a separate library could not extend it, and a DSL that
cannot nest in a wire codec would contradict the rule. `'a Asn1.t` stays a
type of its own because tagging, OPTIONAL and CHOICE need the tag set of their
argument, which an arbitrary `typ` (`uint16be`) does not have: the type rules
that out statically. `wire.asn1` (`Wire_asn1`) is to `everparse-asn1.exe`
what `wire.3d` is to `everparse-3d.exe`: it runs the tool and writes the dune
rules and C harnesses, so it will link `unix`, which `wire` does not.

Names are asn1-combinators' (`asn.mli:80-342`: `required`, `optional`,
`sequence`, `set`, `sequence_of`, `set_of`, `choice`, `implicit`, `explicit`,
the primitives, `cls`, `Oid.base`, `<|`, `<||`), but a record binds fields as
`Codec.v` does rather than as `sequence2..6` tuples, so a view addresses each
component by its field, and `map` is `Wire.map`'s `~decode ~encode`. The
rest are X.680's or EverParse's: `default`, `size`, `alternative` (X.680),
`bounded_integer` (`spec/ASN1.Syntax.fst:224`), `defined_by`, `fallback`
(`README:286-320`), `keep_bytes` (`README:207`), `containing` (`README:271`).

## Constructs and their projections

| `Wire.Asn1` | `.asn` | interpreted OCaml |
|---|---|---|
| `bool` | `BOOLEAN` | `0x00`/`0xFF` only |
| `integer` | `INTEGER` | minimal content octets, as a string |
| `bounded_integer ~min ~max` | `INTEGER (min..max)`, C `int64_t` (`README:254`) | `int64` in range |
| `enumerated ns` | `ENUMERATED { n(i), ... }` | `int` in `ns` |
| `null`, `oid`, `octet_string` | `NULL`, `OBJECT IDENTIFIER`, `OCTET STRING` | `()`, arcs below 2^32, bytes |
| `bit_string` | `BIT STRING` | unused count, octets (`spec/ASN1.Spec.Content.BITSTRING.fst:32`) |
| `utf8_string` ... `bmp_string` | the string type | content octets, alphabet checked |
| `utc_time`, `generalized_time` | `UTCTime`, `GeneralizedTime` | characters, format checked |
| `any` | `ANY` | one whole TLV |
| `size ~min ~max t` | `t (SIZE (min..max))` | length in characters |
| `implicit`/`explicit ?cls n t` | `[cls n] IMPLICIT/EXPLICIT t` | tag replaced / wrapped |
| `required`, `optional`, `default v` | component, `OPTIONAL`, `DEFAULT v` | absent if the next tag is not its own |
| `sequence n make fields` | `n ::= SEQUENCE { ... }` | record |
| `set n make fields` | `n ::= SET { ... }` | record, components in tag order |
| `sequence_of`/`set_of ?non_empty t` | `SEQUENCE/SET [SIZE (1..MAX)] OF t` | list, SET OF in DER order |
| `choice alts` | `CHOICE { name t, ... }` | the alternative whose tag is next |
| `defined_by n ~on cases` | `ANY DEFINED BY on` + `--#DEFINED-BY` table | type chosen by the key |
| `keep_bytes t` | `--#KEEP-BYTES T` (`README:207-240`) | value and its DER bytes |
| `containing t` | `OCTET STRING (CONTAINING T)` if `t` is DER, else `OCTET STRING` | content decoded by `t` |
| `map` | the type mapped | converted |

An anonymous type that `.asn` must name is named by its path, as
everparse-asn1 names C types (`README:244-245`); every tag carries its keyword.

## Backend selection

A codec built by `Asn1` is a DER codec; any other is a binary codec. Each
projects to its own backend, and a codec of one kind nested in the other is
handed over as a byte region:

- **DER in binary.** A field `codec (Asn1.codec t)` of a `Codec.v` record
  must sit under `nested ~size:e` (else `Codec.v` raises): 3D sees
  `UINT8 f[:byte-size e]` whose `:on-success` action passes `field_ptr` and
  `e` to an extern (`doc/3d-lang.rst:558,587-597`) that `Wire_asn1` writes as
  `validate_T(slice, &off) && off == e`, the full-consumption idiom of
  `share/everparse/tests/asn1/tool/small_test.c:139-143`.
- **Binary in DER.** `containing c` projects to `OCTET STRING`, since
  everparse-asn1 has no extern hook (`README:437-481` lists none). The
  generated check runs `validate_T`, then the 3D validator of `c` on exactly
  the content slice of each such component (reached with `T_seq_*`,
  `README:174-205`), and accepts iff all accept.
- **Interpreted.** `Codec.validate` on the outer codec calls the inner
  codec's own validator on the region; one answer either way.

`Everparse.project c` is a binary codec's 3D schema, DER regions handed over;
it raises `Invalid_argument` on a DER codec. `Asn1.project m c` is the ASN.1
module of a DER codec, or of the DER types a binary codec holds;
`Asn1.contained c` is the 3D schemas of the binary codecs a DER codec holds.
3d.exe and F* check each 3D schema (`make 3d`), everparse-asn1's F* proofs
each ASN.1 module, tag ambiguity included (`README:8-27`). The handover glue
is unverified C, which the differential test covers.

## DER rules and who enforces them

The interpreted codec enforces what the everparse-asn1 specification does,
no more, so `decode` fails exactly when `validate_T` does (docs/execution.md,
Invariants, "One answer"). Encoders write DER only.

| X.690 rule | everparse-asn1 | asn1-combinators `der` |
|---|---|---|
| definite, minimal length (10.1) | `spec/ASN1.Spec.LengthU32.fst:9-18` | `asn_ber_der.ml:70,102` |
| minimal tag number (8.1.2) | `spec/ASN1.Spec.IdentifierU32.fst:16` | `asn_ber_der.ml:55,91` |
| primitive strings only (10.2) | `spec/ASN1.Syntax.fst:26-35` | `asn_ber_der.ml:185` |
| minimal INTEGER (8.3.2) | `spec/ASN1.Spec.Content.INTEGER.fst:682-692` | `asn_prim.ml:98-99` |
| BOOLEAN `00`/`FF` (11.1) | `spec/ASN1.Spec.Content.BOOLEAN.fst:13-22` | not checked (`asn_prim.ml:64-68`) |
| BIT STRING unused 0-7, zero (11.2.1) | `spec/ASN1.Spec.Content.BITSTRING.fst:13-24` | range only (`asn_prim.ml:168-172`) |
| named bits, no trailing 0 (11.2.2) | not checked (`asn1.rst:622-625`) | n/a |
| DEFAULT omitted (11.5) | parser refuses (`spec/ASN1.Spec.Sequence.fst:32-36`), writer omits (`README:105-106`) | no DEFAULT |
| SET components in tag order (10.3) | `spec/ASN1.Spec.SetComponents.fst:4-10` | sorts on encode (`asn_ber_der.ml:422-431`) |
| SET OF sorted (11.6) | `spec/ASN1.Spec.Raw.fst:13-14,655-668` | sorts on encode (`asn_ber_der.ml:433-441`), not on decode (`:222`) |
| minimal OID subidentifiers (8.19) | `spec/ASN1.Spec.Content.OIDU32.fst:20-21` | `asn_prim.ml:230` |

Wire does not check 11.2.2 either, so it agrees with the C; it offers no
named-bit type until that is settled (Q6).

## The C API the stubs bind

Per root `T` (`README:83-126`): `validate_T(slice, &off)` succeeds exactly
when the spec parser does; `parse_T` copies nothing; `write_T(x, out, &pos)`
writes right to left, answering `JIT_OK`, `JIT_INVALID` or `JIT_NO_SPACE`;
`size_T` (`src/ASN1/tool/ocaml/everparse-asn1/Gen.ml:580-581`, not in the
README). Lists: `L_iter_start`, `L_iter_next`, `L_length`, `L_nth`
(`README:128-166`); components: `T_seq_start`, `T_seq_next`, `T_c_get`
(`README:174-205`). The stubs bind `Codec.View.check` to `validate_T`,
`checked_field` to `T_seq_*`, `Asn1.fold` to `L_iter_*`, `Codec.decode` to
`parse_T`, `Codec.encode` to `write_T`.

## The differential oracle

Three readers of one input: wire's interpreted codec, the everparse-asn1 C
(through `Wire_asn1.generate_agree`) and asn1-combinators' `der` codec over
the ocaml-x509 grammar. Wire and the C must agree exactly: verdict, consumed
length, value, and the bytes of re-encoding. Wire and asn1-combinators must
agree on every input both accept; a reject only asn1-combinators misses is
allowed in the classes the table above marks (BOOLEAN, BIT STRING padding,
SET OF order, DEFAULT present), each with a vector proving it. Inputs: the
certificates of ocaml-x509's tests; the corpus EverParse ran (14620
certificates and 6154 CRLs, `asn1.rst:688-689`), likely
`src/ASN1/evaluation/data.zip`, not opened here; and EverParse's vectors in
`share/everparse/tests/asn1/difftest/vectors/`, whose verdicts cite X.690 and
never come from a parser (`src/ASN1/difftest/README.md:16-26`).

## Refused when built

The combinators raise `Invalid_argument`, each refusal unit-tested, on:

- recursion: no `fix` (`README:494`, `asn1.rst:619-621`);
- `implicit` on a CHOICE or ANY (`spec/ASN1.Syntax.fst:136`); asn1-combinators
  silently makes it explicit (`asn.mli:124-129`), wire does not;
- a CHOICE with two alternatives of one tag (`spec/ASN1.Syntax.fst:149`) or an
  ANY alternative (`README:493`); a SET with two components of one tag
  (`spec/ASN1.Syntax.fst:281`) or over 64 (`README:463`);
- a run of OPTIONAL/DEFAULT components whose tags meet each other or the next
  (`spec/ASN1.Base.fst:479-496`), which everparse-asn1 only finds in F*
  (`README:502-504`);
- DEFAULT on a non-primitive, an OID or under a constrained EXPLICIT INTEGER
  (`README:464-467,496-498`);
- SIZE on a SEQUENCE OF other than `1..MAX`, which `?non_empty` is
  (`README:499-500`); SIZE that is not one range or reaches 65536
  (`README:460-461,487`);
- a `defined_by` key that is OPTIONAL, constrained, after its component, in
  another SEQUENCE, or a second table in one SEQUENCE (`asn1.rst:648-652`);
- an OID arc or tag number of 2^32 or more (`spec/ASN1.Spec.Content.OIDU32.fst`,
  `spec/ASN1.Spec.IdentifierU32.fst`), a UNIVERSAL 0 tag
  (`spec/ASN1.Syntax.fst:10-12`);
- `keep_bytes` on a CHOICE alternative, a DEFAULT component or a
  `defined_by` key or component (`README:234-240`);
- a DER codec in a binary record outside `nested ~size`.

REAL, extension markers and BER have no combinator at all.

## Building everparse-asn1

Not built here. `make asn1-tool` at the EverParse root builds
`bin/everparse-asn1.exe` (`README:31-34`, `Makefile:117-119`) with OCaml and
dune from EverParse's opam switch (`src/ASN1/tool/Makefile:2`). Running it
also needs F*, Z3 5.3.0 (`lib/everparse/z3-version.Makefile:1`), `cc`, and
the verified ASN.1 and LowParse libraries under `$EVERPARSE_HOME`
(`README:69-78`), which `make asn1` verifies, Pulse included
(`Makefile:104-115`). The release in `~/.local/everparse` (v2026.10.27) has
F*, Z3 5.3.0 and LowParse, checked, but not the ASN.1 library, and its
LowParse lacks `LowParse.Spec.UTF8`, which `spec/ASN1.Spec.IRI.fst:51` opens.

## Proofs

The binary side proves three properties of the code that runs
(docs/execution.md, the paragraph on `verify/`): every read is in bounds,
every answer is the verified specification's, and every check is needed,
for safety (without it a read leaves the buffer or the code raises) or for
semantics (without it some answer changes). This section is the plan to
prove the same of the DER validator, `lib/der.ml` and the checks
`lib/asn1.ml` composes from it, against everparse-asn1's F* specification
(`spec/`), and the spike that tried it on a BOOLEAN. An answer here is
accept or reject, where the value ends and the value read; which parse
error a rejection raises is not part of it.

### Which code is proved

The binary side proves generated code. proofs/fstar-gen proves in F* the
F* that the walk printing the OCaml prints ("The F* is not a model",
proofs/fstar-gen/README.md), and `verify/` executes the generated OCaml
itself, Z3 deciding the bounds, the answers against 3d.exe's SMT encoding,
and the class of each check. The DER validator is not generated: it is
interpreted OCaml, closures that `Asn1` builds from an `'a Asn1.t` around
the functions of `Der`. Three routes prove the code that ships.

- **(a) One description printing both.** der.ml and the checker half of
  asn1.ml (lines 860-1878) rewritten as a description that a printer renders
  to OCaml and to F*, as `Wire_ocaml` renders a scanner. It rewrites all 468
  lines of der.ml and about 1000 of asn1.ml and adds a printer the size of
  `lib/ocaml/fstar_module.ml` (1206 lines); the validator becomes generated
  code, and classifying its checks still needs `verify/` on the printed
  OCaml. Rejected: the largest cost, it changes the code it sets out to
  prove, and it collides with every lane that edits der.ml.
- **(b) `verify/` alone.** Its symbolic executor walks lib/der.ml as it is,
  for the bounds and the classes. The answers would be compared with an SMT
  encoding of the ASN.1 specification, and everparse-asn1 writes none:
  3d.exe's `--emit_smt_encoding` has no ASN.1 counterpart, `spec/` is F*. The
  encoding would be written by hand, a model of the specification, which
  property 2 excludes. The walk also unrolls recursion, so a loop over
  contents of the attacker's length (strings, OID arcs, SET OF order, ANY)
  is covered only for windows of a bounded size. Rejected for property 2.
- **(c) Chosen: the binary side's split.** F* proves properties 1 and 2 of
  an F* rendering of der.ml's functions, against `spec/` itself; `verify/`
  walks lib/der.ml itself for property 1 again and for property 3. The
  classifier compares the code without a check with the code with it, so it
  needs no specification: that the code with every check answers as the
  specification is property 2, from F*. The rendering is the OCaml written
  with the primitives of `WireGen.OCaml` (proofs/fstar-gen), in the F* that
  is also OCaml, and test/fstar's tree test, given a table for the DER
  idioms, holds it to lib/der.ml: a parse error raised is `None`,
  `if c then rule_broken ~at:p; e` is `if c then None else e`, a `let` of a
  call that may reject binds its `Some`, `Char.code (Bytes.get b i)` is
  `P.u8 b i`, a local `let rec` takes the variables it reads as
  parameters. Of the F* only that table is trusted, as for fstar-gen. Cost:
  der.ml and asn1.ml unchanged but for `any_end` (below); per rule an F*
  module of code and one of proof; the tree test's DER table, an estimated
  200 lines beside test/fstar/test_tree.ml's 842; the walk's
  extension, done in the spike (records, tuples, local `let rec` to a depth,
  `Bytes.get`, `Char.code`, `max`, the parse errors as the answer reject:
  about 310 lines of verify/'s OCaml).

### The specification

`spec/` verifies with the release's F* and Z3, without Pulse and without
writing under the EverParse tree: the modules are copied into a directory
of their own with `lowparse/LowParse.Spec.UTF8.fst`, and the release's
checked LowParse serves the rest. `ASN1.Spec.LengthU32`,
`.IdentifierU32`, `.Content.BOOLEAN` and `.Content.INTEGER` need, besides
each other, `ASN1.Bytes`, `ASN1.Spec.Time`, `ASN1.Spec.IRI` and `ASN1.Base`
(`fstar.exe --dep full`), and no Pulse module. Each command is

```
fstar.exe --z3version 5.3.0 --smt $EP/lib/fstar/z3-5.3.0/bin/z3 \
  --include $EP/lib/everparse/lowparse --include lowparse-extra \
  --include asn1/spec --cache_checked_modules --cache_dir cache \
  --warn_error @241 --already_cached 'Prims,FStar,LowStar,LowParse,-LowParse.Spec.UTF8' \
  --ext context_pruning asn1/spec/MODULE.fst
```

on a Mac whose load average stood between 75 and 87:

| module | exit | wall |
|---|---|---|
| `ASN1.Bytes` | 0 | 2 s |
| `ASN1.Spec.Content.INTEGER` | 0 | 28 s |
| `ASN1.Spec.Time` | 0 | 19 s |
| `LowParse.Spec.UTF8` | 0 | 33 s |
| `ASN1.Spec.IRI` | 0 | 2 s |
| `ASN1.Base` | 0 | 33 s |
| `ASN1.Spec.LengthU32` | 0 | 3 s |
| `ASN1.Spec.IdentifierU32` | 0 | 49 s |
| `ASN1.Spec.Content.BOOLEAN` | 0 | 1 s |

`ASN1.Spec.IRI` first failed (exit 1, "Module name LowParse.Spec.UTF8 could
not be resolved") until UTF8 was copied in. The proofs need `spec/` from an
EverParse source tree at 49875441c, named by `EVERPARSE_SRC`; the release
does not ship it.

### The spike: a BOOLEAN

The spike proves the three properties of the length check of `Der.header`
(lib/der.ml:61-89) and the BOOLEAN contents check (lib/asn1.ml:928-931).

- **F*.** `proofs/asn1/WireDer.Boolean.fst` renders the second half of
  `Der.header`, from the identifier's end on, as `header_length`, its local
  `go` as `length_go`, and the BOOLEAN check as `check_content`. Its types
  are those of WireGen.OCaml: each read requires its byte in the buffer,
  each `+` its result in an `int`, so that the module checks is the proof
  of property 1, with termination and no raise (`Tot`).
  `WireDer.BooleanProof.length_spec` proves that `header_length` finds the
  contents `ASN1.Spec.LengthU32` gives (through LowParse's
  `parse_bounded_der_length32 0 (2^32 - 1)`), or rejects exactly when there
  is no such length or the contents do not fit the window; `boolean_lc_spec`
  that the length then the contents accept exactly what `parse_asn1_LC`
  (`spec/ASN1.Spec.ILC.fst:18-22`) of `parse_asn1_boolean`
  (`spec/ASN1.Spec.Interpreter.fst:110`) accepts, end where it ends and read
  its value. The spike's rendering is written by hand: the tree test that
  holds it to lib/der.ml is not written yet. `parse_asn1_LC`'s body is
  stated in the proof rather than imported, since `ASN1.Spec.ILC` opens
  `ASN1.Spec.Value` and with it every contents module.
- **`verify/`.** `main.exe` takes `FILE:der:DER:BOUND`: it reads lib/der.ml
  itself as `Der` and FILE, here `verify/der/boolean.der`, which holds
  `expect`, the BOOLEAN branch of `check_prim` and `tagged`'s `check`, copied
  from lib/asn1.ml (asn1.ml is not walked: its GADTs and records of closures
  are outside the subset). The entry `Der.header` answers the identifier and
  the contents it finds; `check` answers where the BOOLEAN ends. Windows hold
  up to 16 bytes, enough for an identifier of 11 octets, so that a `let rec`
  goes at most 17 calls deep.

Results, at a load average of 75 to 87 (wall times):

- `BUILD_EVERPARSE=1 EVERPARSE_SRC=... dune build @proofs/asn1/prove`
  exits 0. From an empty cache: `Plan.Word` 77 s, `WireGen.Lib` 22 s,
  `WireGen.OCaml` 68 s, the `spec/` modules as above, `WireDer.Boolean`
  40 s, `WireDer.BooleanProof` 78 s (261 s in an earlier run under more
  load); no `admit` or `assume`. The rule then refuses a mutant whose
  `header_length` rejects the lengths of four octets (`P.gt c 0x84` made
  `0x83`): its code checks (27 s) and its proof fails at `long_form`.
- `main.exe --bounds-only . der/boolean.der:der:lib/der.ml:16` exits 0 in
  208 s: 916 properties proved over 800 paths of `Der.header` and 908 of
  `check`, every `Bytes.get` inside the buffer and the window, and no input
  raising but by rejecting.
- `main.exe --classify-checks` classifies the 12 checks of `Der.header`,
  each needed, with its witness window:

| check | class | witness | time |
|---|---|---|---|
| `der.ml:35` `pos >= lim` | safety: reads past the buffer | empty window | 41 s |
| `der.ml:41` `p >= lim` | safety | `1f` | 56 s |
| `der.ml:43` `i = 0 && (c = 0x80 \|\| c < 31)` | semantics: accepts tag number 0 in the long form | `1f 00 00` | 268 s |
| `der.ml:48` `Int64.compare acc max_u32 > 0` | semantics: accepts a tag number above 2^32 | `1f cf ff ff ff 7f 02 ...` | 279 s |
| `der.ml:50` `i = 4` | semantics: an 11-octet tag number wraps `int64` and is accepted | `1f 81 80 80 80 80 80 e0 e0 e0 60 03 ...` | 1345 s |
| `der.ml:64` `p >= lim` | safety | `00` | 17 s |
| `der.ml:68` `c = 0x80` | safety: reads past the window | `00 80` | 22 s |
| `der.ml:68` `c > 0x84` | semantics: an 8-octet length wraps, the end is negative | `00 88 dc 15 64 35 ed a1 a4 10 ...` | 148 s |
| `der.ml:71` `p + 1 + n > lim` | safety | `00 84` | 13 s |
| `der.ml:72` `byte buf (p + 1) = 0` | semantics: accepts a length with a leading zero | `00 82 00 00` | 102 s |
| `der.ml:82` `n = 1 && len < 128` | semantics: accepts `81 08` | `00 81 08 ...` | 76 s |
| `der.ml:85` `len > lim - cstart` | semantics: accepts contents past the window | `00 02 00` | 79 s |

  and the 2 checks of the BOOLEAN's `check`, each needed for semantics:
  the tag test (`boolean.der:10`; without it `a0 01 00`, a context tag,
  is accepted) in 179 s, and the contents test (`boolean.der:19`; without
  it `01 00`, a BOOLEAN of no contents, is accepted) in 126 s. The run
  exits 0 under `--expect safety,semantics`.
- The positive control: `boolean.der` with `if h.cstart > h.cend then
  Der.rule_broken ~at:pos;` added after `expect`, which `Der.header`
  already ensures. `--classify-checks --only check --check "h.cstart >
  h.cend" --expect redundant` prints `REDUNDANT` (863 s) and exits 0.

All 14 checks are needed: the identifier's, the length's, the tag's and the
contents', so `Der.header` and the BOOLEAN make no check they could do
without.

The classes and the control were run with `main.exe` by hand, before
`eval` and `prims` in verify/symex.ml were split into smaller functions
for merlint, a change that keeps the walk the same. Through dune,
`BUILD_EVERPARSE=1 dune build @verify/der` was run once after that change:
its bounds rule passed (916 properties proved, none refuted), and the run
was stopped during the classes when the lane was paused for the 2.0.0
release, so the alias has not been seen to pass end to end.

### The plan, per check

Each row is an F* module of code, rendered from the OCaml it names, and one
of proof against the `spec/` definition it names, then the classes of its
checks by `verify/`. The times are estimates scaled from the spike's (the
length rule, one bounded loop and five branches: 40 s to check the code,
78 to 261 s to prove it, at a load of 75 to 87; classes below) by the loops and
branches each rule has; none is measured. A rule whose contents loop has
the attacker's length gets an F* proof by induction for every length, and
classes on windows of up to 16 bytes.

| check | wire | `spec/` | F* (estimate) | classes |
|---|---|---|---|---|
| length | `der.ml:61-89` (`header`) | `ASN1.Spec.LengthU32.fst:13-16`, LowParse `parse_bounded_der_length32` | done: 5 min | done |
| identifier | `der.ml:34-53` | `ASN1.Spec.IdentifierU32.fst:912` (`parse_asn1_identifier_U32`; rules `:239-248,503-522`) | 10 min: a base-128 loop of at most 5 octets, as `length_go` | done, with `Der.header` |
| tag of a type | `asn1.ml:873-887` (`expect`) | `ASN1.Spec.ILC.fst:24-35` (`parse_asn1_ILC`, its filter on the identifier) | 2 min | done for BOOLEAN |
| BOOLEAN | `asn1.ml:928-931` | `ASN1.Spec.Content.BOOLEAN.fst:21-63` | done | done |
| INTEGER | `der.ml:291-297`, `asn1.ml:932-934` | `ASN1.Spec.Content.INTEGER.fst:682-692,978-984` | 5 min: two bytes | 10 min |
| bounded INTEGER, ENUMERATED | `der.ml:279-289`, `asn1.ml:935-956` | `ASN1.Spec.Content.INTEGER.fst:885-947`; `ASN1.Syntax.fst:250-253` | 10 min: an `int64` of up to 8 bytes | 15 min |
| NULL | `asn1.ml:957` | `ASN1.Spec.Content.NULL.fst:7` | 1 min | 2 min |
| BIT STRING | `asn1.ml:959-966` | `ASN1.Spec.Content.BITSTRING.fst:13-24,34-52` | 5 min: a mask by the unused count | 15 min |
| OID, RELATIVE-OID | `der.ml:100-118`, `asn1.ml:958` | `ASN1.Spec.Content.OIDU32.fst:18,55-60` (`parse_list` of base-128 arcs) | 20 min: induction over the contents | bounded windows |
| character strings | `der.ml:123-187`, `asn1.ml:895-904,967-968` | `ASN1.Base.fst:115-180`, the `ASN1.Spec.Content.*STRING` modules, `LowParse.Spec.UTF8` | 5 to 15 min each, UTF-8 the longest | needs `Bytes.sub_string` walked as a view of the buffer |
| UTCTime, GeneralizedTime | `der.ml:190-246` | `ASN1.Spec.Time.fst`, `ASN1.Spec.Content.TIME.fst:11-14` | 15 min each: digits and the calendar | as strings |
| DATE, TIME-OF-DAY, DATE-TIME, IRIs | `der.ml:247-269,301-349`, which the checkers lane is changing | `ASN1.Spec.Time.fst:191-210`, `ASN1.Spec.IRI.fst`, `ASN1.Spec.Content.IRI.fst` | after that lane lands | as strings |
| SEQUENCE, OPTIONAL, DEFAULT | `asn1.ml:1287-1330` (`locate_sequence`), `1611-1653` | `ASN1.Spec.Sequence.fst:38-150`; DEFAULT absent `:32-36` | hours: once per combinator, for any components whose checks each refine their parser, as `ASN1.Spec.Interpreter` builds them | per schema |
| SET | `asn1.ml:1331-1374` (`locate_set`) | `ASN1.Spec.SetComponents.fst:4-10,131` (`tags_sorted`) | hours, as SEQUENCE | per schema |
| SET OF order | `asn1.ml:1153-1195` (`list_node`), `der.ml:454-462` (`lex_le`) | `ASN1.Spec.Set.fst:335` (`parse_asn1_set_of`), `ASN1.Spec.Raw.fst:13-14,655-668` | hours: induction over the elements and their order | bounded windows |
| CHOICE | `asn1.ml:1654-1695` | `ASN1.Spec.Choice.fst:89-98` (`make_asn1_choice_parser`) | 1 hour | per schema |
| ANY | `der.ml:351-393` (`any_id_ok`, `any_end`), `leaf_ok` | `ASN1.Spec.Value.fst:87-115` (`parse_asn1_value`), `ASN1.Base.fst:440-457` | hours, once `any_end` is a tail-recursive function | bounded nesting |
| `containing` | `asn1.ml:1127-1152` | OCTET STRING (`ASN1.Spec.Content.OCTETSTRING.fst:7`) for the region | the region only (below) | the region only |

### What this route does not prove

- **The tree test is not written.** The spike's F* is the rendering by
  hand; until test/fstar compares it with lib/der.ml through the DER table,
  it is a copy, and the proof is of the copy.
- **`any_end`'s loop.** It walks the nesting with a `while`, a stack of ends
  in a `ref` and a local `close`: F* has no `while` or `ref` the OCaml's tree
  maps to (proofs/fstar-gen/README.md says the same of the frame loops), and
  the walk tracks no list in a reference. Written as a tail-recursive
  function over the position and the stack, which OCaml runs in constant
  stack as it runs the loop, it is rendered and proved like the others;
  that is a change to der.ml, out of this phase.
- **The interpreter's composition, beyond one schema.** asn1.ml compiles a
  record of closures per `'a Asn1.t`, with GADTs the walk does not read
  (`verify/der/boolean.der` copies the three functions of a BOOLEAN for
  that reason). The F* side proves each combinator once for all schemas,
  as `ASN1.Spec.Interpreter` is written; the classes are per schema, so
  they cover the schemas a rule lists, not all.
- **`containing`'s inner codec.** Its contents are checked by a binary
  codec's interpreted validator (`Codec.embed_validate_ctx`), which neither
  side proves: proofs/fstar-gen and `verify/` prove the code `Wire_ocaml`
  generates, not `Codec`'s interpreter. The DER proof stops at the region.
- **Redundancy beyond the window.** A check found needed has a witness,
  which holds at any size. A check called redundant is redundant on windows
  of up to 16 bytes: the walk unrolls `let rec` that far.
- **Other hosts.** As for fstar-gen, an `int` is 63 bits: the proofs do not
  cover js_of_ocaml or wasm_of_ocaml, where it is 31 or 32.
- **Which error.** The answer is accept or reject, the end and the value;
  the parse error a rejection raises and its position are not compared.
- **Writers.** `Der.tlv` and the `content` functions write DER; the three
  properties are of the validator. `ASN1.Spec.Serializer` is the
  specification a later proof of the writers would meet.

### Running the proofs

As `make prove` and `make verify`, gated on `BUILD_EVERPARSE=1`:

```
BUILD_EVERPARSE=1 EVERPARSE_SRC=<EverParse tree at 49875441c> \
  dune build @proofs/asn1/prove     # F*: WireDer.Boolean, WireDer.BooleanProof
BUILD_EVERPARSE=1 dune build @verify/der    # z3: bounds, classes, the control
```

`proofs/asn1/prove.sh` copies `spec/` and `LowParse.Spec.UTF8` out of
`EVERPARSE_SRC`, checks `Plan.Word`, `WireGen.Lib` and `WireGen.OCaml`, the
`spec/` modules the proofs open, then the proofs, with
`scripts/fstar-gen/prove.exe run` timing and bounding each module
(`WIRE_PROVE_TIMEOUT`), into a cache of its own (`WIRE_ASN1_CACHE`, default
`_build/fstar-cache-asn1`), which `make prove`'s prune does not touch. The
next phase adds `@proofs/asn1/prove` to `make prove` and `@verify/der` to
`make verify`, and to CI's prove job a checkout of EverParse at the commit
`.github/ci-dependencies.env` pins, beside the release it installs.

## Open questions

- **Q1** `Asn1.fold` hands each element as a value; the model's fold hands a
  view. Settled by allocations per certificate on the x509 corpus walking
  extensions, against `L_iter_next`'s zero-copy element parse.
- **Q2** Whether a 3D byte array's `:on-success` can call a `UINT8` extern on
  `field_ptr`; if not, DER-in-binary uses post-validation glue too. Settled by
  a ten-line `.3d` through 3d.exe.
- **Q3** Time carriers: strings here, Ptime in asn1-combinators
  (`asn.mli:304-307`). Settled by whether `wire` may depend on ptime under
  `make test-wasm`, and by what `spec/ASN1.Spec.Content.TIME.fst` accepts.
- **Q4** The `--#DEFINED-BY` syntax of a typed or OPTIONAL `FALLBACK`:
  `README:302` shows only `FALLBACK NONE`. Settled by the front end's parser
  (`src/ASN1/tool/ocaml/everparse-asn1/`) or one run of the tool.
- **Q5** Whether `Wire_ocaml` and `Wire_rust` generate DER modules. Settled by
  the bench of the interpreted codec against the C through the stubs.
- **Q6** Named-bit BIT STRINGs (`asn.mli:342`, X.509 KeyUsage): neither side
  checks 11.2.2, so KeyUsage decodes through `bit_string`. Settled when
  everparse-asn1 checks 11.2.2 (`asn1.rst:622-625` lists it as not checked).
- **Q7** OID arcs are `int` in `Oid.base` and `<|`, narrower than 2^32 on
  wasm. Settled by `make test-wasm` with a 2^31 arc through `Oid.of_string`.
- **Q8** Per-key OPTIONAL (`README:314`) and same-length in-place `set`
  wait for a protocol that needs them.
