# ASN.1 DER

`wire` describes ASN.1 DER (X.690) in the same description as binary
formats. A wire codec projects each part to the verified parser technology
that expresses it, and is checked there: EverParse 3D for binary layouts,
everparse-asn1 for DER (CLAUDE.md, Feature shippability). 3D has no base-128
tags or OID arcs, no OPTIONAL decided by peeking at a tag and no SET OF
ordering; everparse-asn1 is EverParse's verified front end for exactly those.

EverParse files link to its commit `49875441c`. Files of asn1-combinators and
ocaml-x509 are named from their project's root, as
`asn1-combinators/src/asn.mli`.

## Concepts

- An ASN.1 type `'a Asn1.t` describes the DER bytes of OCaml values `'a`, once.
- A SEQUENCE or SET is a record: its components are `Field.t` values bound with `Codec.( $ )`, as in `Codec.v`, and `Asn1.codec` gives its `Codec.t`.
- Values: `Codec.decode` and `Codec.encode` copy the whole value; bad bytes are an `Error`, never an exception. Bytes that break a DER rule ([DER rules](#der-rules-and-who-enforces-them)) are `Wire.Error.Encoding_rule`, naming the rule, as `"length not minimal"`.
- Views: `Codec.View.check` runs the DER validator once and never raises (the everparse-asn1 C allocates nothing; the interpreted check allocates), then `is_ok` and `get`; a component is read in place with `View.read` of a field made once by `View.field`, a SEQUENCE OF folded with `Asn1.fold`. DER lengths move every offset, so nothing is set in place.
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
`--#DEFINED-BY` form of [`src/ASN1/tool/README.md:286-326`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L286-L326), the shape of
[`share/everparse/tests/asn1/tool/X509Lite.asn:11-31`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/share/everparse/tests/asn1/tool/X509Lite.asn#L11-L31):

```
SPKI DEFINITIONS EXPLICIT TAGS ::= BEGIN

--#DEFINED-BY AlgorithmIdentifier.parameters {
--#  oid-1-2-840-113549-1-1-1 : NULL,
--#  oid-1-2-840-10045-2-1 : OBJECT IDENTIFIER,
--#  oid-1-3-101-112 : ABSENT
--#} FALLBACK NONE

oid-1-2-840-113549-1-1-1 OBJECT IDENTIFIER ::= { 1 2 840 113549 1 1 1 }
oid-1-2-840-10045-2-1 OBJECT IDENTIFIER ::= { 1 2 840 10045 2 1 }
oid-1-3-101-112 OBJECT IDENTIFIER ::= { 1 3 101 112 }

AlgorithmIdentifier ::= SEQUENCE {
  algorithm OBJECT IDENTIFIER,
  parameters ANY DEFINED BY algorithm OPTIONAL
}

SubjectPublicKeyInfo ::= SEQUENCE {
  algorithm AlgorithmIdentifier,
  subjectPublicKey BIT STRING
}

END
```

An `Asn1.Oid.t` carries no name, so an OBJECT IDENTIFIER value is named by
its arcs, and everparse-asn1 names the case of each key after it
([`src/ASN1/tool/ocaml/everparse-asn1/Elab.ml:1210-1214`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Elab.ml#L1210-L1214)). Every other name is the description's, made an ASN.1
name (letters and digits with single hyphens) and unique in its scope: a
type of a reserved word or of a name already taken gets `-2`, `-3`, ... A
type with no name of its own that the module must name (a root other than a
SEQUENCE or SET, a `keep_bytes` off a component) takes its path, the name
everparse-asn1 would give it (`T-c`, `T-c-elt`); a `keep_bytes` component
keeps its bytes as `--#KEEP-BYTES T.c`. `test/asn1/test.ml` pins the module
of this example and of a type using every construct of the table below.

ocaml-x509 writes it with `sequence2` and a recursive `fix` over a `choice4`
of parameters (`ocaml-x509/lib/algorithm.ml:439-456`, `ocaml-x509/lib/public_key.ml:91-100`);
everparse-asn1 rejects recursion ([`src/ASN1/tool/README.md:494`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L494)), so wire keys the parameters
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
what `wire.3d` is to `everparse-3d.exe`: it runs the tool, so it links
`unix`, which `wire` does not. The dune rules and C harnesses it will write are
planned for after 2.0.

Names are asn1-combinators' (`asn1-combinators/src/asn.mli:80-342`: `required`, `optional`,
`sequence`, `set`, `sequence_of`, `set_of`, `choice`, `implicit`, `explicit`,
the primitives, `cls`, `Oid.base`, `<|`, `<||`), but a record binds fields as
`Codec.v` does rather than as `sequence2..6` tuples, so a view addresses each
component by its field, and `map` is `Wire.map`'s `~decode ~encode`. The
rest are X.680's or EverParse's: `default`, `size`, `alternative` (X.680),
`bounded_integer` ([`ASN1.Syntax.fst:224`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L224)), `defined_by`, `fallback`
([`src/ASN1/tool/README.md:286-320`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L286-L320)), `keep_bytes` ([`src/ASN1/tool/README.md:207`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L207)), `containing` ([`src/ASN1/tool/README.md:271`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L271)).

## Constructs and their projections

| `Wire.Asn1` | `.asn` | interpreted OCaml |
|---|---|---|
| `bool` | `BOOLEAN` | `0x00`/`0xFF` only |
| `integer` | `INTEGER` | minimal content octets, as a string |
| `bounded_integer ~min ~max` | `INTEGER (min..max)`, C `int64_t` ([`src/ASN1/tool/README.md:254`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L254)) | `int64` in range |
| `enumerated ns` | `ENUMERATED { n(i), ... }` | `int` in `ns` |
| `null`, `oid`, `octet_string` | `NULL`, `OBJECT IDENTIFIER`, `OCTET STRING` | `()`, arcs below 2^32, bytes |
| `bit_string` | `BIT STRING` | unused count, octets ([`ASN1.Spec.Content.BITSTRING.fst:32`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.BITSTRING.fst#L32)) |
| `utf8_string` ... `bmp_string` | the string type | content octets, alphabet checked |
| `videotex_string`, `graphic_string`, `general_string`, `object_descriptor` | the string type | content octets, unchecked |
| `utc_time`, `generalized_time` | `UTCTime`, `GeneralizedTime` | characters, format checked |
| `relative_oid` | `RELATIVE-OID` | one or more arcs below 2^32 ([`ASN1.Spec.Content.OIDU32.fst:59-61`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.OIDU32.fst#L59-L61)) |
| `date` | `DATE` | `YYYYMMDD`, year 1582 to 9999 ([`ASN1.Spec.Time.fst:197-200`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Time.fst#L197-L200)) |
| `time_of_day` | `TIME-OF-DAY` | `hhmmss`, local ([`ASN1.Spec.Time.fst:202-205`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Time.fst#L202-L205)) |
| `date_time` | `DATE-TIME` | `YYYYMMDDhhmmss` ([`ASN1.Spec.Time.fst:207-210`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Time.fst#L207-L210)) |
| `oid_iri` | `OID-IRI` | UTF-8, `/` then labels ([`ASN1.Spec.IRI.fst:54-58`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.IRI.fst#L54-L58)) |
| `relative_oid_iri` | `RELATIVE-OID-IRI` | UTF-8 labels ([`ASN1.Spec.IRI.fst:50-52`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.IRI.fst#L50-L52)) |
| `any` | `ANY` | one whole TLV |
| `size ~min ~max t` | `t (SIZE (min..max))` | length in characters |
| `implicit`/`explicit ?cls n t` | `[cls n] IMPLICIT/EXPLICIT t` | tag replaced / wrapped |
| `required`, `optional`, `default v` | component, `OPTIONAL`, `DEFAULT v` | absent if the next tag is not its own |
| `sequence n make fields` | `n ::= SEQUENCE { ... }` | record |
| `set n make fields` | `n ::= SET { ... }` | record, components in tag order |
| `sequence_of`/`set_of ?non_empty t` | `SEQUENCE/SET [SIZE (1..MAX)] OF t` | list, SET OF in DER order |
| `choice alts` | `CHOICE { name t, ... }` | the alternative whose tag is next |
| `defined_by n ~on cases` | `ANY DEFINED BY on` + `--#DEFINED-BY` table | type chosen by the key |
| `keep_bytes t` | `--#KEEP-BYTES T` ([`src/ASN1/tool/README.md:207-240`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L207-L240)) | value and its DER bytes |
| `containing t` | `OCTET STRING (CONTAINING T)` if `t` is DER, else `OCTET STRING` | content decoded by `t` |
| `map` | the type mapped | converted |

An anonymous type that `.asn` must name is named by its path, as
everparse-asn1 names C types ([`src/ASN1/tool/README.md:244-245`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L244-L245)); every tag carries its keyword.

## Backend selection

A codec built by `Asn1` is a DER codec; any other is a binary codec. Each
projects to its own backend, and a codec of one kind nested in the other is
handed over as a byte region, which each backend checks for its part:

- **DER in binary.** A field `codec (Asn1.codec t)` of a `Codec.v` record
  must sit under `nested ~size:e` (else `Codec.v` raises). `Everparse.project`
  emits it as `UINT8 f[:byte-size e]`, so 3D checks the framing: the `e`
  bytes are there and the record's other fields hold around them.
  `Asn1.project m c` is the module of `t`, so everparse-asn1 checks that the
  region is one DER value of `t`. For `test/asn1`'s `Framed`, a `UINT16BE len`
  then the SubjectPublicKeyInfo of the running example under it, 3D sees

  ```
  entrypoint
  typedef struct WireFramed
  {
     UINT16BE len;
     UINT8 key[:byte-size len];
  } Framed;
  ```

  and everparse-asn1 the module of `SubjectPublicKeyInfo`. In the `` `Ffi ``
  mode the visitor receives the region's position, from which a caller runs
  `validate_T(slice, &off) && off == e`, the full-consumption idiom of
  [`share/everparse/tests/asn1/tool/small_test.c:139-143`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/share/everparse/tests/asn1/tool/small_test.c#L139-L143). Under
  `Field.optional` the region sits behind the optional's gate, as in
  `test/asn1`'s `OptFramed`. A `where true` between `nested` and the DER
  codec constrains nothing and projects to nothing; any other `where` there
  is refused when the codec is built.
- **Binary in DER.** `containing c` projects to `OCTET STRING`, since
  everparse-asn1 has no extern hook ([`src/ASN1/tool/README.md:437-481`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L437-L481) lists none), so
  everparse-asn1 checks the DER around the content and its length.
  `Asn1.contained` is the 3D schema of each such `c`, projected on its own,
  so 3D checks the content. A caller runs `validate_T`, then the 3D validator
  of `c` on exactly the content slice of each such component (reached with
  `T_seq_*`, [`src/ASN1/tool/README.md:174-205`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L174-L205)), and accepts iff all accept.
- **Interpreted.** `Codec.validate` on the outer codec calls the inner
  codec's own validator on the region; one answer either way.

`Everparse.project c` is a binary codec's 3D schema, DER regions as byte
regions; it raises `Invalid_argument` on a DER codec. `Asn1.project m c` is
the ASN.1 module of a DER codec, or of the DER types a binary codec holds;
`Asn1.contained c` is the 3D schemas of the binary codecs a DER codec holds.
3d.exe and F* check each 3D schema (`make 3d`; `test/3d` verifies `Framed`'s,
`OptFramed`'s and that of the binary codec `Wrapped` holds), everparse-asn1's
F* proofs each ASN.1 module, tag ambiguity included ([`src/ASN1/tool/README.md:8-27`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L8-L27)).

Not generated yet: the C that joins the two verdicts into one. For DER in
binary it is the `:on-success` action of Q2, which passes `field_ptr` and `e`
to an extern (EverParse's
[doc/3d-lang.rst](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/3d-lang.rst),
lines 558 and 587-597) that `Wire_asn1` writes as the call to `validate_T`
above; for binary in DER, the walk over the contents. Until then each
backend's validator runs on its own part, and the caller composes them. The
glue will be unverified C, which the differential test covers.

## DER rules and who enforces them

The interpreted codec enforces what the everparse-asn1 specification does,
no more, so `decode` fails exactly when `validate_T` does (docs/execution.md,
Invariants, "One answer"). Encoders write DER only.

| X.690 rule | everparse-asn1 | asn1-combinators `der` |
|---|---|---|
| definite, minimal length (10.1) | [`ASN1.Spec.LengthU32.fst:9-18`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.LengthU32.fst#L9-L18) | `asn1-combinators/src/asn_ber_der.ml:70,102` |
| minimal tag number (8.1.2) | [`ASN1.Spec.IdentifierU32.fst:16`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.IdentifierU32.fst#L16) | `asn1-combinators/src/asn_ber_der.ml:55,91` |
| primitive strings only (10.2) | [`ASN1.Syntax.fst:26-35`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L26-L35) | `asn1-combinators/src/asn_ber_der.ml:185` |
| minimal INTEGER (8.3.2) | [`ASN1.Spec.Content.INTEGER.fst:682-692`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.INTEGER.fst#L682-L692) | `asn1-combinators/src/asn_prim.ml:98-99` |
| BOOLEAN `00`/`FF` (11.1) | [`ASN1.Spec.Content.BOOLEAN.fst:13-22`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.BOOLEAN.fst#L13-L22) | not checked (`asn1-combinators/src/asn_prim.ml:64-68`) |
| BIT STRING unused 0-7, zero (11.2.1) | [`ASN1.Spec.Content.BITSTRING.fst:13-24`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.BITSTRING.fst#L13-L24) | range only (`asn1-combinators/src/asn_prim.ml:168-172`) |
| named bits, no trailing 0 (11.2.2) | not checked ([`doc/asn1.rst:622-625`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/asn1.rst#L622-L625)) | n/a |
| DEFAULT omitted (11.5) | parser refuses ([`ASN1.Spec.Sequence.fst:32-36`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Sequence.fst#L32-L36)), writer omits ([`src/ASN1/tool/README.md:105-106`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L105-L106)) | no DEFAULT |
| SET components in tag order (10.3) | [`ASN1.Spec.SetComponents.fst:4-10`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.SetComponents.fst#L4-L10) | sorts on encode (`asn1-combinators/src/asn_ber_der.ml:422-431`) |
| SET OF sorted (11.6) | [`ASN1.Spec.Set.fst:308-339`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Set.fst#L308-L339) | sorts on encode (`asn1-combinators/src/asn_ber_der.ml:433-441`), not on decode (`:222`) |
| minimal OID subidentifiers (8.19) | [`ASN1.Spec.Content.OIDU32.fst:20-21`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.OIDU32.fst#L20-L21) | `asn1-combinators/src/asn_prim.ml:230` |
| RELATIVE-OID non-empty (8.20.2) | [`ASN1.Spec.Content.OIDU32.fst:59-61`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.OIDU32.fst#L59-L61) | no RELATIVE-OID |
| IRI labels (8.21, 8.22; X.660 7.5) | [`ASN1.Spec.IRI.fst:34-58`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.IRI.fst#L34-L58) | no IRI types |
| DATE, TIME-OF-DAY, DATE-TIME basic format (8.26.2) | [`ASN1.Spec.Time.fst:191-210`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Time.fst#L191-L210) | no such types |

Wire does not check 11.2.2 either, so it agrees with the C; it offers no
named-bit type until that is settled (Q6).

## The C API the stubs bind

`Wire_asn1` runs everparse-asn1 and leaves its C uncompiled. The stubs, the
dune rules that compile the C, and the corpus and C program of the
differential oracle below are planned for after 2.0. The design they follow:

Per root `T` ([`src/ASN1/tool/README.md:83-126`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L83-L126)): `validate_T(slice, &off)` succeeds exactly
when the spec parser does; `parse_T` copies nothing; `write_T(x, out, &pos)`
writes right to left, answering `JIT_OK`, `JIT_INVALID` or `JIT_NO_SPACE`;
`size_T` ([`src/ASN1/tool/ocaml/everparse-asn1/Gen.ml:580-581`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Gen.ml#L580-L581), not in the
README). Lists: `L_iter_start`, `L_iter_next`, `L_length`, `L_nth`
([`src/ASN1/tool/README.md:128-166`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L128-L166)); components: `T_seq_start`, `T_seq_next`, `T_c_get`
([`src/ASN1/tool/README.md:174-205`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L174-L205)). The stubs bind `Codec.View.check` to `validate_T`,
`View.read` to `T_seq_*`, `Asn1.fold` to `L_iter_*`, `Codec.decode` to
`parse_T`, `Codec.encode` to `write_T`.

## The differential oracle

Three readers of one input: wire's interpreted codec, the everparse-asn1 C
(through a generated C program) and asn1-combinators' `der` codec over the
ocaml-x509 grammar. Wire and the C must agree exactly: verdict, consumed
length, value, and the bytes of re-encoding. Wire and asn1-combinators must
agree on every input both accept; a reject only asn1-combinators misses is
allowed in the classes the table above marks (BOOLEAN, BIT STRING padding,
SET OF order, DEFAULT present), each with a vector proving it. Inputs: the
certificates of ocaml-x509's tests; the corpus EverParse ran (14620
certificates and 6154 CRLs, [`doc/asn1.rst:688-689`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/asn1.rst#L688-L689)); and EverParse's vectors in
[`share/everparse/tests/asn1/difftest/vectors/`](https://github.com/project-everest/everparse/tree/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/share/everparse/tests/asn1/difftest/vectors/), whose verdicts cite X.690 and
never come from a parser ([`src/ASN1/difftest/README.md:16-26`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/difftest/README.md#L16-L26)).

Today wire's codec alone reads them: `test/test_asn1.ml` runs all 325 of
EverParse's vectors and two of ocaml-x509's certificates. The C and
asn1-combinators readers are planned for after 2.0.

## Refused when built

The combinators raise `Invalid_argument`, each refusal unit-tested, on:

- recursion: no `fix` ([`src/ASN1/tool/README.md:494`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L494), [`doc/asn1.rst:619-621`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/asn1.rst#L619-L621));
- `implicit` on a CHOICE or ANY ([`ASN1.Syntax.fst:136`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L136)); asn1-combinators
  silently makes it explicit (`asn1-combinators/src/asn.mli:124-129`), wire does not;
- a CHOICE with two alternatives of one tag ([`ASN1.Syntax.fst:149`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L149)) or an
  ANY alternative ([`src/ASN1/tool/README.md:493`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L493)); a SET with two components of one tag
  ([`ASN1.Syntax.fst:281`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L281)) or over 64 ([`src/ASN1/tool/README.md:463`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L463));
- a run of OPTIONAL/DEFAULT components whose tags meet each other or the next
  ([`ASN1.Base.fst:479-496`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Base.fst#L479-L496)), which everparse-asn1 only finds in F*
  ([`src/ASN1/tool/README.md:502-504`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L502-L504));
- DEFAULT on a non-primitive, an OID, a RELATIVE-OID or under a constrained
  EXPLICIT INTEGER ([`src/ASN1/tool/README.md:464-467,495-498`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L464-L467));
- a DATE, TIME-OF-DAY, DATE-TIME, OID-IRI or RELATIVE-OID-IRI DEFAULT or key
  that is not a DER value of its type, which has no literal
  ([`src/ASN1/tool/README.md:431-434`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L431-L434));
- SIZE on a SEQUENCE OF other than `1..MAX`, which `?non_empty` is
  ([`src/ASN1/tool/README.md:499-500`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L499-L500)); SIZE that is not one range or reaches 65536
  ([`src/ASN1/tool/README.md:460-461,487`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L460-L461));
- a `defined_by` key that is OPTIONAL, constrained, after its component, in
  another SEQUENCE, or a second table in one SEQUENCE ([`doc/asn1.rst:648-652`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/asn1.rst#L648-L652)), and
  a RELATIVE-OID key, which has no literal ([`src/ASN1/tool/README.md:308-309,435`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L308-L309));
- an OID arc or tag number of 2^32 or more ([`ASN1.Spec.Content.OIDU32.fst`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.OIDU32.fst),
  [`ASN1.Spec.IdentifierU32.fst`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.IdentifierU32.fst)), a UNIVERSAL 0 or 15 tag
  ([`ASN1.Syntax.fst:10-12`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Syntax.fst#L10-L12), [`ASN1.Base.fst:444-452`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Base.fst#L444-L452));
- a UNIVERSAL tag on an encoding of the other form than DER gives its type
  (constructed only for 8, 11, 16, 17, 29 and above 36), or IMPLICIT on a
  terminal type other than the one it numbers: F* refuses the
  implementation module of such a schema, whose writers require well-formed
  identifiers (Error 228 on its `ok_` obligation,
  [`ASN1.Spec.Conformance.fst:351-394`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Conformance.fst#L351-L394), [`ASN1.Base.fst:440-457`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Base.fst#L440-L457));
- `keep_bytes` on a CHOICE alternative, a DEFAULT component or a
  `defined_by` key or component ([`src/ASN1/tool/README.md:234-240`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L234-L240));
- a DER codec in a binary record outside `nested ~size`;
- a number of magnitude 2^61 or more in an INTEGER bound, an ENUMERATED value,
  an INTEGER DEFAULT or key, which everparse-asn1's lexer does not read
  ([`src/ASN1/tool/ocaml/everparse-asn1/Lexer.mll:63`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Lexer.mll#L63));
- a DEFAULT or a key with no `.asn` literal: a string with a control
  character ([`src/ASN1/tool/ocaml/everparse-asn1/Lexer.mll:82`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Lexer.mll#L82)), a PrintableString, IA5String, NumericString,
  VisibleString, TeletexString or time outside printable ASCII
  ([`src/ASN1/tool/README.md`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md),
  "IMPORTS and values"), a BMPString or UniversalString that is not code
  points, a BIT STRING whose unused bits are not zero;
- a `defined_by` with no case and no fallback ([`src/ASN1/tool/ocaml/everparse-asn1/Elab.ml:1226`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Elab.ml#L1226)).

REAL, extension markers and BER have no combinator at all.

## Checking with everparse-asn1

EverParse's binary package holds `bin/everparse-asn1.exe` with the F*, Z3
5.3.0 and the verified ASN.1, LowParse and Pulse libraries it needs under
`$EVERPARSE_HOME` ([`src/ASN1/tool/README.md:69-78`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L69-L78)), which defaults to the package's own
prefix. For each module it writes two F* modules, has F* verify both, then
extracts the C of the second ([`src/ASN1/tool/ocaml/everparse-asn1/Main.ml:145-173`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Main.ml#L145-L173)); `--fstar_only` stops before
F*. `Wire_asn1.run` runs it that way on each schema, in parallel, F* given a
larger Custard budget as for 3d.exe (the C extraction of `Constructs` stops on
the default one, Error 365), and fails unless F* reports "All verification
conditions discharged" for both modules.

`make asn1`, that is `BUILD_EVERPARSE=1 dune build @test/asn1/runtest` with
the tool in `PATH`, does so for every module of `test/asn1`, then compiles
each extracted `.c` with the flags of EverParse's own e2e test (`-std=c11
-Wall -Wextra -Werror -Wno-type-limits -Wno-unused-variable -O1`). With
everparse-asn1 v2026.11.13, three modules at a time:

| Module | Types | Verdict | Wall time |
|---|---|---|---|
| `SPKI` | the running example | verified, C compiles | 109 s |
| `Constructs` | every construct of the table above | verified, C compiles | 1935 s |
| `Names` | a root that is not a SEQUENCE or SET | verified, C compiles | 30 s |
| `KeptRoot` | a root keeping its bytes | verified, C compiles | 32 s |
| `Clash` | names to sanitise | verified, C compiles | 137 s |
| `X509Lite` | EverParse's `X509Lite.asn` | verified, C compiles | 464 s |
| `Times` | the times, IRIs and RELATIVE-OID | verified, C compiles | 94 s |
| `Wrapped` | DER under `containing` | verified, C compiles | 53 s |
| `Framed` | the DER a binary codec holds | verified, C compiles | 95 s |
| `Rfc5280Spki` | `examples/x509` SubjectPublicKeyInfo | verified, C compiles | 112 s |
| `Rfc5280` | `examples/x509` Certificate | verified, C compiles | 1022 s |

The whole run took 1948 s. F* verifies each pair of modules in seconds to
minutes; the C extraction takes most of the time.

## Open questions

- **Q1** `Asn1.fold` hands each element as a value; the model's fold hands a
  view. Settled by allocations per certificate on the x509 corpus walking
  extensions, against `L_iter_next`'s zero-copy element parse.
- **Q2** Whether a 3D byte array's `:on-success` can call a `UINT8` extern on
  `field_ptr`; if not, DER-in-binary uses post-validation glue too. Settled:
  it can. The pointer is bound with `var` first, as EverParse's
  [doc/GetFieldPtr.3d](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/GetFieldPtr.3d)
  does, and the length passed is a `UINT32` (a `UINT32BE` field is refused,
  "Argument type mismatch, expected UINT32 whereas len has type UINT32BE",
  and so is its cast; a `UINT16BE` field cast with `(UINT32)` is accepted):

  ```
  extern UINT8 CheckDer(PUINT8 content, UINT32 length)

  entrypoint
  typedef struct _DerHold {
    UINT32 len;
    UINT8 der[:byte-size len]
    {:on-success
       var p = field_ptr;
       var ok = CheckDer(p, len);
       return (ok == 1);
    };
  } DerHold;
  ```

  `everparse-3d.exe --batch DerHold.3d` (v2026.10.27) answers "Verified
  module: DerHold", "All verification conditions discharged successfully",
  "EverParse succeeded!", and the extracted validator calls the extern on
  the array's first byte:

  ```
  uint8_t *hd = SlBase + startPosSz;
  uint8_t hd1 = CheckDer(hd, len);
  BOOLEAN actionSuccessDer = hd1 == 1U;
  ```
- **Q3** Time carriers: strings here, Ptime in asn1-combinators
  (`asn1-combinators/src/asn.mli:304-307`). Settled by whether `wire` may depend on ptime under
  `make test-wasm`, and by what [`ASN1.Spec.Content.TIME.fst`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/lib/everparse/asn1/spec/ASN1.Spec.Content.TIME.fst) accepts.
- **Q4** The `--#DEFINED-BY` syntax of a typed or OPTIONAL `FALLBACK`:
  [`src/ASN1/tool/README.md:302`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L302) shows only `FALLBACK NONE`. Settled by the parser,
  [`src/ASN1/tool/ocaml/everparse-asn1/Parse.ml:695-701,736-739`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Parse.ml#L695-L701): a fallback is a case body,

  ```
  --#DEFINED-BY Type.field [BY key] { value : body, ... } [FALLBACK (NONE | body)]
     where body is ABSENT, CONTAINING T, or T [OPTIONAL]
  ```

  so a typed fallback is `FALLBACK T`, an OPTIONAL one `FALLBACK T OPTIONAL`.
  With no `FALLBACK`, another key takes the declared component
  (`FbDeclared`, [`src/ASN1/tool/ocaml/everparse-asn1/Elab.ml:1221-1224`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Elab.ml#L1221-L1224)). A body `T` replaces the dependent
  component under its declared tags, OPTIONAL only if the body says so
  ([`src/ASN1/tool/ocaml/everparse-asn1/Elab.ml:1197-1203`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/ocaml/everparse-asn1/Elab.ml#L1197-L1203)), so `Asn1.project` declares the component `ANY
  DEFINED BY key` and gives every case its whole type, `FALLBACK NONE`
  without a `fallback`. everparse-asn1 accepts the printed
  `FALLBACK [1] EXPLICIT ANY OPTIONAL`, `FALLBACK ANY OPTIONAL` and
  `FALLBACK OCTET STRING` (`make asn1`, modules Constructs and X509Lite).
- **Q5** Whether `Wire_ocaml` and `Wire_rust` generate DER modules. Settled by
  the bench of the interpreted codec against the C through the stubs.
- **Q6** Named-bit BIT STRINGs (`asn1-combinators/src/asn.mli:342`, X.509 KeyUsage): neither side
  checks 11.2.2, so KeyUsage decodes through `bit_string`. Settled when
  everparse-asn1 checks 11.2.2 ([`doc/asn1.rst:622-625`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/doc/asn1.rst#L622-L625) lists it as not checked).
- **Q7** OID arcs are `int` in `Oid.base` and `<|`, narrower than 2^32 on
  wasm. Settled by `make test-wasm` with a 2^31 arc through `Oid.of_string`.
- **Q8** Per-key OPTIONAL ([`src/ASN1/tool/README.md:314`](https://github.com/project-everest/everparse/blob/49875441c3215aa3712529dbfbbe7b6ac1c36c0b/src/ASN1/tool/README.md#L314)) and same-length in-place `set`
  wait for a protocol that needs them.
