# Deterministic CBOR

`Wire.Cbor` is experimental in 2.0.0, and its API might break in later
releases.

`wire` describes deterministic CBOR (RFC 8949 section 4.2.1) in the same
description as binary formats and ASN.1 DER. Each part projects to the
verified parser technology that expresses it and is checked there. Binary
layouts go to EverParse 3D, DER to everparse-asn1 (docs/asn1.md), and CBOR
to evercddl, EverParse's CDDL front end. 3D reads a CBOR head, but
not a map whose entries come in any order, nor the bytewise key order of
deterministic encoding. evercddl takes a CDDL description (RFC 8610) and
produces C validators, parsers and serialisers verified against a
specification of deterministic CBOR.

EverParse files link to its tag `v2026.11.13` (`3eaa0aa22`). Files of
ocaml-cbor, ocaml-cose and ocaml-suit are named from their project's root,
as `ocaml-cbor/lib/codec.mli`.

## Concepts

- A CBOR type `'a Cbor.t` describes the deterministic CBOR bytes of OCaml values `'a`, once, as a CDDL rule does.
- A map record or an array record is a record. Its members are `Field.t` values bound with `Codec.( $ )`, as in `Codec.make`, and `Cbor.codec` gives its `Codec.t`.
- `Codec.decode` and `Codec.encode` copy the whole value, and bad bytes are an `Error`. A well-formed but non-deterministic encoding is bad bytes. Its error is `Wire.Error.Encoding_rule`, naming the rule the bytes break ([Deterministic encoding](#deterministic-encoding-and-who-enforces-it)), as `"map keys out of order"`.
- `View.check` runs the CBOR validator once, never raises, and answers the view. A member is read in place with `View.get`. Heads move every offset, so nothing is set in place.
- A CBOR part nests in a binary or DER codec, and a binary part in CBOR, as a byte region that the other backend validates. A DER part in CBOR is refused ([Backend selection](#backend-selection)).
- A shape evercddl does not express is refused when it is built, with `Invalid_argument`.

## Running example: COSE_Sign1 (RFC 9052 section 4.2)

```ocaml
open Wire
type label = Int of Cbor.integer | Text of string
type iv = Iv of string | Partial_iv of string
type header = {
  alg : label option;
  crit : label list option;
  content_type : label option;
  kid : string option;
  iv : iv option;
  others : (label * string) list;
}
type sign1 = {
  protected : (header * string) option;
  unprotected : header;
  payload : string option;
  signature : string;
}
let label =
  Cbor.(choice [
    alternative "int" int ~inject:(fun i -> Int i) ~project:(function Int i -> Some i | _ -> None);
    alternative "tstr" text ~inject:(fun s -> Text s) ~project:(function Text s -> Some s | _ -> None) ])
let f_alg = Cbor.optional_mem "alg" (`Int 1) label
let f_crit = Cbor.optional_mem "crit" (`Int 2) (Cbor.array ~non_empty:true label)
let f_cty = Cbor.optional_mem "content_type" (`Int 3) label
let f_kid = Cbor.optional_mem "kid" (`Int 4) Cbor.bytes
let f_iv =
  Cbor.(exclusive "iv" [
    member (`Int 5) bytes ~inject:(fun s -> Iv s) ~project:(function Iv s -> Some s | _ -> None);
    member (`Int 6) bytes ~inject:(fun s -> Partial_iv s)
      ~project:(function Partial_iv s -> Some s | _ -> None) ])
let f_others = Cbor.keep_unknown "others" label Cbor.any
let header_map =
  Cbor.record "header_map"
    (fun alg crit content_type kid iv others -> { alg; crit; content_type; kid; iv; others })
    Codec.[ (f_alg $ fun h -> h.alg); (f_crit $ fun h -> h.crit);
            (f_cty $ fun h -> h.content_type); (f_kid $ fun h -> h.kid);
            (f_iv $ fun h -> h.iv); (f_others $ fun h -> h.others) ]
let protected =
  Cbor.(choice [
    alternative "serialized" (keep_bytes (encoded header_map)) ~inject:Option.some ~project:Fun.id;
    alternative "empty" (size ~min:0 ~max:0 bytes) ~inject:(fun _ -> None)
      ~project:(function None -> Some "" | Some _ -> None) ])
let f_protected = Cbor.elem "protected" protected
let f_unprotected = Cbor.elem "unprotected" header_map
let f_payload = Cbor.elem "payload" (Cbor.nullable Cbor.bytes)
let f_signature = Cbor.elem "signature" Cbor.bytes
let cose_sign1 =
  Cbor.tuple "COSE_Sign1"
    (fun protected unprotected payload signature -> { protected; unprotected; payload; signature })
    Codec.[ (f_protected $ fun s -> s.protected); (f_unprotected $ fun s -> s.unprotected);
            (f_payload $ fun s -> s.payload); (f_signature $ fun s -> s.signature) ]
let codec = Cbor.codec (Cbor.tag 18 cose_sign1)
```

`Cbor.project "COSE_Sign1_Tagged" codec` prints the module evercddl reads; the
unnamed root takes the module name. It is [`src/cose/cose-sign.cddl:1-52`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl#L1-L52) with
`Generic_Headers` inlined into `header_map`, and the mutual exclusion of keys
5 and 6 written the way [`src/cose/cose-sign.cddl:21-30`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl#L21-L30) writes it, with
`everparse-no-match` ([`CDDL.Spec.AST.Driver.fst:86-89`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Driver.fst#L86-L89)):

```
header_map = {
  ? 1 => int / tstr,
  ? 2 => [+ int / tstr],
  ? 3 => int / tstr,
  ? 4 => bstr,
  ((5 => bstr, ? 6 : everparse-no-match) //
   (6 => bstr, ? 5 : everparse-no-match) //
   (? 5 : everparse-no-match, ? 6 : everparse-no-match)),
  * (int / tstr) => any
}
COSE_Sign1 = [
  protected : bstr .everparse-det-cbor header_map / bstr .size 0,
  unprotected : header_map,
  payload : bstr / nil,
  signature : bstr
]
COSE_Sign1_Tagged = #6.18(COSE_Sign1)
```

The printer names a rule for a tuple, a record and the root, and for no
other type. `label`, a choice, is written out where it is used, in
parentheses as the key of `* k => v`, which the grammar reads as a `type1`
([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:309-327`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L309-L327)). `test/cbor/test.ml` pins this text, and evercddl
verifies it ([Running everparse-cddl](#running-everparse-cddl-from-the-prefix)).

RFC 9052 writes the protected bucket as `bstr .cbor header_map`; evercddl has
no `.cbor` ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:289-296`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L289-L296), "TODO: (non-injective) cbor") and offers
`.everparse-det-cbor` instead, which [`src/cose/cose-sign.cddl:14-19`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl#L14-L19) justifies by RFC
9052 section 9 requiring deterministic encoding. `Cbor.encoded` projects to it.

ocaml-cose reads the same structure through `Cbor.Value.t` and hand-written
matches (`ocaml-cose/lib/sign1.mli:177-210`, `ocaml-cose/lib/header.mli:51-63`); the protected
bytes it signs over are what `keep_bytes` keeps.

## `Wire.Cbor` in the core library

The CBOR DSL is `Wire.Cbor`, in `wire` itself, for the reason `Wire.Asn1`
is there ([docs/asn1.md](asn1.md#wireasn1-in-the-core-library)). A CBOR
value is a field of a binary or DER record
(`Field.make "msg" (nested ~size (codec (Cbor.codec t)))`), and a binary record
is the content of a CBOR byte string (`Cbor.containing`). The combinators
must therefore produce the `typ`, `Field.t` and `Codec.t` that
`Codec.decode`, `View` and the projections consume, and `typ` is abstract.

`'a Cbor.t` is a type of its own because a record needs the key of each
member, and a choice needs the major types and literals of its alternatives
to decide disjointness. A map key needs a CBOR type too, and an arbitrary
`typ` carries none of these. `wire.cbor` (`Wire_cbor`, `lib/cbor/`) runs
`everparse-cddl.exe` as `wire.asn1` runs `everparse-asn1.exe`, and links
`unix` to do so.

Names are ocaml-cbor's where it has one (`ocaml-cbor/lib/codec.mli`: `uint` 39, `int` 54,
`bytes` 66, `text` 84, `array` 89, `assoc` 115, `mem` 135,
`tag` 219, `null` 236, `bool` 239, `nullable` 259). An entry marked with
CDDL's `?` occurrence indicator ([RFC 8610 section 3.2](https://www.rfc-editor.org/rfc/rfc8610#section-3.2))
is `optional_elem` or `optional_mem`, after `Field.optional` and
`Asn1.optional`, where ocaml-cbor writes `mem_opt`. `record` and `tuple` are
the two record shapes ocaml-cbor names ("Records as text-keyed maps",
`ocaml-cbor/lib/codec.mli:124`; `tuple2` to `tuple5`, `ocaml-cbor/lib/codec.mli:95-105`), taking fields as
`Codec.make` does rather than a curried pipeline, so a view addresses each member
by its field. A CDDL map refuses a key no member matches, where ocaml-cbor
skips it by default (`ocaml-cbor/lib/codec.mli:158`). The open case is
therefore the member that keeps those entries, jsont's `keep_unknown`
(`jsont.mli:1188`, 0.4.0).
`alternative`, `choice`, `containing` and `keep_bytes` are `Wire.Asn1`'s, `map` is
both libraries'. `encoded` is RFC 8949's name for a byte string holding one
CBOR item (section 3.4.5.1, tag 24), which RFC 8610 section 3.8.4 writes
`.cbor`; `Cbor.cbor` would repeat the module name. The rest are CDDL's: `nint`,
`range` (`min..max`), `size` (`.size`), `literal`, `any`, `elem` (an array
entry). Two names depart from ocaml-cbor, whose `uint` and `int` are
`int t`, narrower than the 64-bit argument. Here `uint` and `nint` are
`UInt64.t t` and `int` is `integer t`, the tag and argument evercddl's C
carries ([`src/cose/c/COSE_Format.h:340-349`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/c/COSE_Format.h#L340-L349)). `exclusive` has no precedent
(Q5).

## Constructs and their projections

| `Wire.Cbor` | `.cddl` | interpreted OCaml |
|---|---|---|
| `uint`, `nint` | `uint` (`#0`), `nint` (`#1`) | the argument, `UInt64.t`; `nint` stands for `-1 - n` |
| `int` | `int`, `uint / nint` | `Uint n` or `Nint n` |
| `range ~min ~max` | `min..max` ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:282-287`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L282-L287)) | `int64` in range |
| `bytes`, `text` | `bstr` (`#2`), `tstr` (`#3`) | octets; text valid UTF-8 |
| `bool`, `null` | `bool`, `nil` | `true`/`false`, `()` |
| `literal v` | the literal `1`, `-1`, `"Signature"` | `()` |
| `any` | `any` (`#`) | the bytes of one data item |
| `size ~min ~max t` | `t .size (min..max)` | length in bytes |
| `tag n t` | `#6.n(t)` | `t`'s value under tag `n` |
| `array ?non_empty t` | `[* t]`, `[+ t]` | list |
| `elem n t`, `optional_elem n t` | `n : t`, `? n : t` in an array | value, option |
| `tuple n make fields` | `n = [ ... ]` | record |
| `assoc k v` | `{ * k => v }` | pairs in deterministic key order |
| `mem n k t`, `optional_mem n k t` | `k => t`, `? k => t` | value, option |
| `exclusive n members` | `(k1 => t1, ? k2 : everparse-no-match) // ... // (? k1 : everparse-no-match, ...)` | at most one member |
| `keep_unknown n k v` | `* k => v` | the entries no other member matches |
| `record n make fields` | `n = { ... }` | record |
| `choice cases` | `t1 / t2 / ...` | the one case that matches |
| `nullable t` | `t / nil` | option |
| `encoded t` | `bstr .everparse-det-cbor t` | content decoded by `t` |
| `containing c` | `bstr` | content decoded by the binary codec `c` |
| `keep_bytes t` | `t` | value and its bytes |
| `map` | the type mapped | converted |

An anonymous type that `.cddl` must name is named by its path, as evercddl
names C types after the rule ([`src/cddl/tool/CDDL.Tool.Gen.fst:36-56`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/CDDL.Tool.Gen.fst#L36-L56): lower-cased, filtered to
`[A-Za-z0-9_]`, `evercddl_` before a reserved name).

A record reads a map as the C evercddl generates from [`src/cose/cose-sign.cddl`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl)
does. The probes of `test/test_cbor.ml` that "COSE: vectors" replays hold
that C's verdict on each case:

- an entry under the key of a `mem` whose value does not match the member's
  type is not refused there. As for `k => t` in a CDDL group, it falls
  through to `keep_unknown`, which takes it if its key and value match
  `* k => v`, and otherwise the map is refused. `{ 4: 7 }` (`kid_int`) and
  `{ 1: h'' }` (`alg_bstr`) are accepted as COSE headers, with no `kid` and
  no `alg`;
- an entry under a key of an `exclusive` must match that member, since the
  `? k : everparse-no-match` of the other alternatives leaves it nowhere
  else to go. `{ 5: 7 }` (`iv_int`) is refused, although `keep_unknown`
  would take `5 => any`.

## Backend selection

A codec built by `Cbor` is a CBOR codec. Each codec projects to its own
backend, and one of one kind nested in another is handed over as a byte
region, as DER is ([docs/asn1.md](asn1.md#backend-selection)):

- **CBOR in binary.** A field `codec (Cbor.codec t)` of a `Codec.make` record
  sits under `nested ~size:e` (else `Codec.make` raises). `Everparse.project`
  emits it as `UINT8 f[:byte-size e]`, as it does DER, so 3D checks the
  framing. `Cbor.project` of the binary codec is the module of `t`, so
  evercddl checks the region. A `where true` between `nested` and the CBOR
  codec constrains nothing and projects to nothing, and any other `where`
  there is refused when the codec is built. The caller joins the two: it
  runs `M_validate_and_parse_T(slice)` and requires `Some` with an empty
  remainder, the full-consumption check. A 3D extern can carry that call
  ([docs/asn1.md](asn1.md#an-extern-on-a-byte-array)).
- **CBOR in DER.** `Asn1.containing (Wire.codec (Cbor.codec t))` is an OCTET
  STRING to everparse-asn1. `Cbor.project` of the DER codec is the module of
  the CBOR types under its containings, each named by its path,
  `Cbor.contained` of it the 3D schemas under those, and `Asn1.contained`
  leaves the CBOR codec to them. The caller runs the CBOR validator on the
  content slice.
- **Binary in CBOR.** `Cbor.containing c` projects to `bstr`, since CDDL has
  no extern hook ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:289-296`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L289-L296) lists the two controls). The check runs
  `M_validate_and_parse_T`, then the 3D validator of `c` on exactly the
  content of each such byte string, reached through the parsed C struct, and
  accepts iff all accept.
- **DER in CBOR** is refused when built: `Cbor.containing` raises on a DER
  codec. evercddl sees a `bstr`, and `Asn1.project` would have to read a
  CBOR codec, which it cannot. `Cbor` reads DER codecs through `Asn1`, so
  `Asn1` reading `Cbor` would make the two modules depend on each other. A
  CBOR codec under `Cbor.containing` is refused too, since `Cbor.encoded` is
  that byte string, which evercddl checks.
- **CBOR in CBOR.** `Cbor.encoded t` projects to `.everparse-det-cbor`, which
  evercddl checks itself ([`CDDL.Spec.AST.Elab.fst:1246-1256`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1246-L1256)).
- **Interpreted.** `View.check` on the outer codec calls the inner codec's
  validator on the region; one answer either way.

x5chain (RFC 9360 section 2, label 33) crosses all three backends:
`COSE_X509 = bstr / [ 2*certs: bstr ]`, each `bstr` a DER certificate. It
would be

```ocaml
let cert = Cbor.containing (Wire.codec (Asn1.codec certificate))
let x5chain =
  Cbor.(choice [
    alternative "one" cert ~inject:(fun c -> [ c ]) ~project:(function [ c ] -> Some c | _ -> None);
    alternative "chain" (array ~non_empty:true cert) ~inject:Fun.id ~project:Option.some ])
```

so that evercddl checks the CBOR, and everparse-asn1 each certificate.
`cert` raises, as DER in CBOR does, so a certificate is a `Cbor.bytes` that
the DER codec decodes afterwards (Q11). evercddl has no bounded occurrence ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:269-270`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L269-L270) accepts `*` only with no bounds), so
`2*` cannot be stated: the array accepts one certificate, which RFC 9360 says
is written as a bare `bstr` (`ocaml-cose/lib/header.mli:132-134` writes it so). Q4.

`Everparse.project ~mode c` raises on a CBOR codec, as on a DER one. `Cbor.project
m c` is the CDDL module of a CBOR codec, or of the CBOR types a binary or DER
codec holds. `Cbor.contained c` is the 3D schemas of the binary codecs under
the containings of those types. `wire` writes no C that joins the verdicts,
and the caller composes them.

## Deterministic encoding and who enforces it

evercddl's generated parsers sit on EverCBOR's deterministic API only.
[`src/cddl/tool/CDDL.Tool.Gen.fst:157,218`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/CDDL.Tool.Gen.fst#L157) instantiate every validator and parser with
`Det.cbor_det_impl`, [`src/cddl/tool/ocaml/evercddl-gen/Main.ml:233-238`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-gen/Main.ml#L233-L238) roots the extraction at
`CBOR.Pulse.API.Det.C`, and
[`CDDL.Pulse.AST.Det.C.fst:21`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/pulse/CDDL.Pulse.AST.Det.C.fst#L21) binds
`cbor_det_parse_full` with "TODO: support mixtures where non-deterministic
CBOR objects contain .det-cbor deterministically serialized CBOR objects".
EverCBOR also has a non-deterministic API (`CBORNondet.h` in the prefix,
[`CBOR.Pulse.API.Nondet.C.fsti`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/pulse/CBOR.Pulse.API.Nondet.C.fsti)) that evercddl does not use. The
validator accepts exactly the prefixes that are `cbor_det_serialize` of some
value ([`CBOR.Pulse.API.Base.fst:5363-5370`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/pulse/CBOR.Pulse.API.Base.fst#L5363-L5370)), and `cbor_det_parse`
is the raw parser followed by the optimal-heads and sorted-keys checks
([`CBOR.Spec.API.Format.fst:28-32`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/CBOR.Spec.API.Format.fst#L28-L32)).

The interpreted codec enforces what EverCBOR does, so `decode` fails exactly
when the C does (docs/execution.md, Invariants, "One answer"). Encoders write
deterministic CBOR only.

| RFC 8949 rule | EverCBOR | ocaml-cbor `Deterministic` |
|---|---|---|
| shortest head argument (4.2.1, 4.1) | [`CBOR.Spec.Raw.Optimal.fst:10-16`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/CBOR.Spec.Raw.Optimal.fst#L10-L16) | `ocaml-cbor/lib/binary.ml:825-827,853-858,876` |
| definite lengths only (4.2.1) | [`CBOR.Spec.Raw.EverParse.fst:80-81`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/everparse/CBOR.Spec.Raw.EverParse.fst#L80-L81) | `ocaml-cbor/lib/binary.ml:986-988` |
| keys sorted bytewise by encoding (4.2.1) | [`CBOR.Spec.Raw.Format.fsti:87-89`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/CBOR.Spec.Raw.Format.fsti#L87-L89) | `ocaml-cbor/lib/binary.ml:1221-1234` |
| no duplicate key (5.6) | strict order, [`CBOR.Spec.Raw.Format.fsti:116-120`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/CBOR.Spec.Raw.Format.fsti#L116-L120) | `ocaml-cbor/lib/binary.ml:1233` |
| text is UTF-8 (5.3.1) | [`CBOR.Spec.Raw.Base.fsti:30`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/CBOR.Spec.Raw.Base.fsti#L30) | `ocaml-cbor/lib/binary.ml:1006` |
| two-byte simple value at least 32 (3.3) | [`CBOR.Spec.Constants.fst:67-70`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/CBOR.Spec.Constants.fst#L67-L70) | `ocaml-cbor/lib/binary.ml:1124` |
| floats (4.2.1 shortest form) | refused outright, [`CBOR.Spec.Raw.EverParse.fst:79`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/raw/everparse/CBOR.Spec.Raw.EverParse.fst#L79) | shortest, `ocaml-cbor/lib/binary.ml:1074-1080` |
| bignum without leading zero (3.4.3) | not checked: tags are opaque ([`postlude.cddl:4-9`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/postlude.cddl#L4-L9) comments bignums out) | `ocaml-cbor/lib/binary.ml:1310-1314` |

Wire refuses a float anywhere, in `any` too, and does not check bignums, so it
agrees with the C; both differences from ocaml-cbor are classes the oracle
allows. Text literals in a description are ASCII and shorter than 2^16 bytes
([`CDDL.Spec.AST.Base.fst:156`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Base.fst#L156), "FIXME: support utf8").

EverCBOR states its UTF-8 check in [`CBOR.Spec.API.UTF8.fsti`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cbor/spec/CBOR.Spec.API.UTF8.fsti), and
the prefix ships only that interface, so wire checks plain RFC 3629: no
overlong form, no surrogate, nothing above U+10FFFF. The 206 UTF-8 rows of
EverCBOR's vectors agree with it.

Nesting has no bound. EverCBOR's deterministic validator has none and
accepts its vector of 2200 nested arrays, so wire reads, writes and prints
any depth in loops, with memory linear in the input.

`cbor_det_validate` answers the length of the one data item at the start of
its input and looks no further, and `M_validate_and_parse_T` hands back the
rest. Full consumption is checked above them, in two places. The codec
refuses bytes after the item in its region, as a C caller requires an empty
remainder. `encoded` refuses a byte string whose content is not exactly one
item, as `.everparse-det-cbor` requires an empty remainder
([`CDDL.Pulse.Misc.fst:508`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/pulse/CDDL.Pulse.Misc.fst#L508)). Wire's deterministic
core reads one item and answers where it ends, as `cbor_det_validate` does.

## The C API evercddl writes

For a rule `T` in a module `M` (`--mname M`), evercddl emits, as
[`src/cose/c/COSE_Format.h:1363-1430`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/c/COSE_Format.h#L1363-L1430) shows for `cose_sign1`:

- `bool M_validate_T(cbor_det_t c)`: whether a parsed CBOR item matches `T`;
- `M_T M_parse_T(cbor_det_t c)`: a C struct of slices and tagged unions into the input, copying nothing;
- `size_t M_serialize_T(M_T c, Pulse_Lib_Slice_slice__uint8_t out)`: the bytes written to `out`, `0` when it fails (the generated `COSE_Format_serialize_cose_sign1` ends on `return (size_t)0U`);
- `M_validate_and_parse_T(Pulse_Lib_Slice_slice__uint8_t s)`: an option of the struct and the remaining slice, from bytes.

Under them, EverCBOR's `cbor_det_validate`, `cbor_det_parse`,
`cbor_det_serialize` and the array and map iterators
(`include/everparse/CBORDet.h:104-202` in the prefix); [`src/cose/interop/common.c:4-19`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/interop/common.c#L4-L19)
uses `validate_and_parse` on a COSE_Key. `View.check` and `Codec.decode`
correspond to `M_validate_and_parse_T` with an empty remainder, `View.get`
to the members of `M_T`, and `Codec.encode` to `M_serialize_T`. A
`* k => v` member is an iterator type in `M_T`
([`src/cose/c/COSE_Format.h:1199`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/c/COSE_Format.h#L1199)). The C type names are krml's
monomorphisations and change with the grammar, so a binding takes them from
the generated header.

## The differential oracle

The oracle gives one input to wire's interpreted codec, the evercddl C and
ocaml-cbor's codec under `Encoding.Deterministic`
(`ocaml-cbor/lib/encoding.mli`) over the same grammar written in
ocaml-cbor's combinators. Wire and the C must agree exactly on the verdict,
the consumed length, the value, and the bytes of re-encoding. Wire and
ocaml-cbor must agree on every input both accept. A reject only one side
makes is allowed in the two classes the table marks (floats, bignums), each
with a vector proving it. The tests run wire's codec and compare its answers with
the C's verdicts, recorded on the COSE probes and on EverCBOR's vectors.

Inputs:

- the COSE_Sign1 messages of ocaml-cose's tests: its cose-wg examples and
  its pycose traces; `test/test_cbor.ml:cose_traces` carries the cose-wg
  example ECDSA-01 and the 14 pycose messages;
- EverParse's COSE interop ([`src/cose/interop/test.py`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/interop/test.py)) generates its
  messages with pycose at test time and commits none, so it contributes the
  recipe, not vectors;
- EverCBOR's own vectors, which `test/cbor_vectors` carries. They are the
  363 inputs [`share/everparse/tests/cbor/cbor_tests.c`](https://github.com/project-everest/everparse/blob/v2026.11.13/share/everparse/tests/cbor/cbor_tests.c) writes when
  built with `-DEVERCBOR_DET` against the prefix's `CBORDet.o`, where all
  363 pass. 35 of them are `invalid` and 24 `_nondet`, which the
  deterministic API refuses. The 206 UTF-8 rows carry verdicts from the C
  and from Python cbor2
  ([`share/everparse/tests/cbor/cbor_tests.py:1-20`](https://github.com/project-everest/everparse/blob/v2026.11.13/share/everparse/tests/cbor/cbor_tests.py#L1-L20));
- RFC 8949 Appendix A, as ocaml-cbor's test vectors carry it, copied in
  `test/cbor_vectors/cbor_vectors.ml:appendix_a`. Every item is valid
  CBOR. The deterministic readers must refuse exactly the floats and the
  indefinite lengths among them, 34 of the 81 items. No item of Appendix A
  has a head in a non-preferred form.

## Refused when built

The combinators raise `Invalid_argument`, each refusal unit-tested, on:

- recursion: no `fix`. A rule that names itself never becomes bounded, so
  the topological sort ends on "contains an undefined name"
  ([`CDDL.Spec.AST.Driver.fst:48-82`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Driver.fst#L48-L82)), and a recursive group is refused
  by name ([`src/cddl/tool/CDDL.Tool.Gen.fst:760`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/CDDL.Tool.Gen.fst#L760));
- a `choice` of two cases whose types meet: every type choice is elaborated
  with `guard_choices` true ([`CDDL.Spec.AST.Elab.fst:1683`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1683)), which
  requires disjoint alternatives ([`:1232-1233`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1232-L1233),
  [`CDDL.Spec.AST.Elab.Disjoint.Type.fst`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Disjoint.Type.fst)), and two maps are never proved
  disjoint ([`CDDL.Spec.AST.Elab.Disjoint.Type.fst:205`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Disjoint.Type.fst#L205), "map: not supported");
- `nullable t` where `t` matches `nil`, for the same reason;
- a `record` whose members' keys meet, or with two `keep_unknown`
  ([`CDDL.Spec.AST.Elab.fst:1480-1485`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1480-L1485) requires disjoint footprints);
- a `tuple` whose entries evercddl cannot prove to split one way: the array
  elaborator requires a unique concatenation
  ([`CDDL.Spec.AST.Elab.fst:1372,1413`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1372)). [`src/cose/cose-sign.cddl:54-80`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl#L54-L80) shows the
  greedy `?` that makes an `optional_elem` followed by an entry of the same type
  wrong, and its rewrite. Wire refuses an `optional_elem` that can also start the
  entries after it, by evercddl's own test (Q9); and a `tuple` with no entry,
  an empty group evercddl does not elaborate ([`:1402`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl#L1402));
- `range` with `min > max` ([`CDDL.Spec.AST.Elab.fst:1257-1264`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1257-L1264)); a range
  that crosses zero and leaves `int64` cannot be built, since the bounds are
  `int64` ([`:1265-1266`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1265-L1266));
- `size` on anything but `bytes` or `text`, or with `min > max`
  ([`CDDL.Spec.AST.Elab.fst:1300-1334`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.fst#L1300-L1334));
- a text `literal` or key that is not ASCII or reaches 2^16 bytes
  ([`CDDL.Spec.AST.Base.fst:156`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Base.fst#L156));
- a negative `tag`;
- an `exclusive` with fewer than two members, or with a repeated key;
- a `choice` with no case or a repeated case name, a `tuple` or `record` with
  a repeated member name or a field another combinator made;
- a member of a `tuple` or `record` in a binary record (`Codec.make`), or given a
  constraint or an action (`Field.make`), as for an ASN.1 component;
- a CBOR codec in a binary record outside `nested ~size` (with
  `Cbor.codec`);
- a DER or a CBOR codec under `containing`, through `map` too (Backend
  selection).

Wire decides "two types meet" and "an array splits one way" with a port of
evercddl's own checks to the shapes the combinators build: `typ_disjoint`
([`CDDL.Spec.AST.Elab.Disjoint.Type.fst`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Disjoint.Type.fst)) and `array_group_disjoint`
([`CDDL.Spec.AST.Elab.Disjoint.Array.fst`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Disjoint.Array.fst)), in `lib/cbor.ml`. evercddl
reruns them with more fuel until they answer
([`src/cddl/tool/CDDL.Tool.Gen.fst:134-149`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/CDDL.Tool.Gen.fst#L134-L149)); wire doubles the fuel up to a
bound and refuses past it.

Floats, bounded occurrences (`n*m`), generics, sockets and plugs, `~`, `&`,
and every control other than `.size` and `.everparse-det-cbor` have no
combinator. evercddl's parser has no float literal ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:236-238`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L236-L238)), no
generic parameter ([`:223-228`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L223-L228)), no `n*m` ([`:269-270`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L269-L270)), no `~` or `&` group
choice ([`:342-345`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L342-L345), only `&(name: type)` parses) and two controls
([`:289-296`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L289-L296)). It does parse sockets (`$`, `$$`, `/=`, `//=`, [`:130-131`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L130-L131),
[`:175-220`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L175-L220)); wire has no use for them, since a description is closed.

## Running everparse-cddl from the prefix

The prefix built from `v2026.11.13`, `$EVERPARSE_HOME` below, holds
`$EVERPARSE_HOME/bin/everparse-cddl.exe` with `fstar.exe` and `krml` beside
it. Z3 5.3.0 is under `$EVERPARSE_HOME/lib/fstar/z3-5.3.0`, the checked CBOR
and CDDL libraries and `CBORDet.o` under `$EVERPARSE_HOME/lib/everparse`, and
the headers under `$EVERPARSE_HOME/include/everparse`. The tool parses the
`.cddl` files given and writes an F* module, which F* verifies. It then
extracts the module through KaRaMeL to C and compiles `M.c` ([`src/cddl/tool/ocaml/evercddl-gen/Main.ml:283-425`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-gen/Main.ml#L283-L425)). The postlude
defines `int`, `tstr`, `any` and the other prelude names, and is passed as
an input ([`src/cose/Makefile:13-16`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/Makefile#L13-L16)):

```
everparse-cddl.exe --mname M --odir OUT --tmpdir TMP \
  grammar.cddl $EVERPARSE_HOME/lib/everparse/cddl/spec/postlude.cddl
```

`--fstar_only` stops after writing the F* ([`src/cddl/tool/ocaml/evercddl-gen/Main.ml:286`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-gen/Main.ml#L286)), `--skip_compilation`
before `cc`, `--rust` emits Rust instead ([`src/cddl/tool/ocaml/evercddl-gen/Main.ml:261`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-gen/Main.ml#L261)), `--admit` admits the
SMT queries of the generated module ([`src/cddl/tool/ocaml/evercddl-gen/Main.ml:298`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-gen/Main.ml#L298)).

A prefix built from source with `make ADMIT=1 package-subset` passes
`--admit_smt_queries true` to the 583 library modules,
`CDDL.Spec.AST.Elab.fst` among them. Its library proofs are taken on trust
from upstream, and the generated module's proofs are checked in full when
the run passes no `--admit`. A prefix built without `ADMIT` rechecks the
libraries too.

### COSE_Sign1 through evercddl

The grammar EverParse ships,
[`src/cose/cose-sign.cddl`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/cose-sign.cddl), runs
unchanged through such a prefix `P` on macOS arm64:

```
$P/bin/everparse-cddl.exe --mname COSE_Format --odir out --tmpdir tmp \
  cose-sign.cddl $P/lib/everparse/cddl/spec/postlude.cddl
```

The tool answers 0 and "EverCDDL succeeded!" after 2148 s of wall time,
with a `dune build` and `dune test` of this repository beside it at `-j 8`,
so the times are upper bounds. The files' timestamps split it:

| Step | Wall |
|---|---|
| parse the CDDL, write `COSE_Format.fst` (554 KB) | 13 s |
| F* verifies the module (`COSE_Format.fst.checked`, 34 MB) | 2037 s |
| F* extracts to `Custard.json` | 87 s |
| KaRaMeL writes `COSE_Format.c` (640 KB) and `.h` (57 KB) | 20 s |
| `cc -Wall -Werror -std=c11` compiles `COSE_Format.o` | 4 s |

The generated `COSE_Format.h` differs from the one EverParse commits
([`src/cose/c/COSE_Format.h`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cose/c/COSE_Format.h)) only by two typedefs that the committed one has
and this one lacks (`COSE_Format_spect_evercddl_uint`,
`COSE_Format_spect_nint`).

A 50-line harness reads hex messages and calls
`COSE_Format_validate_and_parse_cose_sign1_tagged`. It accepts a message
when the call answers `Some` with an empty remainder, and links
`COSE_Format.o` with the prefix's `lib/everparse/CBORDet.o`. Its verdicts on
20 inputs, all read in under 1 s, are:

- the cose-wg example ECDSA-01 from ocaml-cose's `test/fixtures/ecdsa-sig-01.json`: accepted, 64-byte signature;
- 11 of the 14 pycose messages of ocaml-cose's `test/interop/pycose/traces/sign1.csv` (ES256, ES384, ES512, EdDSA, empty to 1 KB payloads): accepted;
- the other 3, `es256_full`, `eddsa_full` and `es256_sigstore`: **refused**. Their protected header is `a3 01 .. 04 .. 03 ..`, keys 1, 4, 3. pycose writes the map in insertion order, which is valid CBOR but not deterministic (keys sort 1, 3, 4). evercddl's parser is deterministic only, so it refuses them, and so does wire (Q10);
- 5 variants of ECDSA-01, each well-formed CBOR, all refused. They put the signature's length in a two-byte head (`59 0040`), tag 18 in a one-byte head (`d8 12`), the array as indefinite length (`9f .. ff`), the protected map with keys 3 then 1, and one trailing byte.

### The verified test

`make cbor` (`BUILD_EVERPARSE=1 dune build @test/cbor/runtest`) writes the
module of every codec of `test/cbor/cbor_modules.ml` with `print.exe` and
runs `Wire_cbor.run` on them. `Wire_cbor.run` runs evercddl in full on each,
with no `--admit` and the postlude of its prefix as one more input, in the
parallel jobs `Wire_3d.run` runs EverParse in. A module passes when the tool
answers 0, F* prints "All verification conditions discharged" and evercddl
"EverCDDL succeeded!", so its C compiled with `-Wall -Werror`. The rule
fails on any other answer.

On macOS arm64, with the `v2026.11.13` prefix first in `PATH`, four jobs at
once and a full `dune test` of this repository beside it, the rule passes in
27 minutes with all 26 modules verified. The times are each job's wall time,
upper bounds under that load.

| Module | Wall | Module | Wall |
|---|---|---|---|
| `COSE_Sign1_Tagged` | 354 s | `Cbor_keep_unknown` | 180 s |
| `COSE_Key` | 251 s | `Cbor_literal` | 160 s |
| `Cbor_any` | 162 s | `Cbor_map` | 252 s |
| `Cbor_array` | 219 s | `Cbor_nullable` | 179 s |
| `Cbor_assoc` | 207 s | `Cbor_range` | 146 s |
| `Cbor_choice` | 181 s | `Cbor_record` | 191 s |
| `Cbor_containing` | 223 s | `Cbor_simple` | 145 s |
| `Cbor_encoded` | 223 s | `Cbor_size` | 167 s |
| `Cbor_exclusive` | 222 s | `Cbor_strings` | 144 s |
| `Cbor_int` | 221 s | `Cbor_tag` | 178 s |
| `Cbor_keep_bytes` | 253 s | `Cbor_tuple` | 209 s |
| `Cbor_uint` | 221 s | `Clash` | 247 s |
| `Framed` | 461 s | `Enveloped` | 176 s |

CI's EverParse release, `v2026.10.27` (`.github/ci-dependencies.env`), ships
`bin/everparse-cddl.exe` and `lib/everparse/cddl/spec/postlude.cddl` in its
Linux archive. No CI job sets `BUILD_EVERPARSE` for `test/cbor`, so `make
cbor` runs against the `v2026.11.13` prefix only.

## Scope

`wire.cbor` holds the deterministic core (`lib/cbor_det.ml`, tested on
Appendix A and the 363 EverCBOR rows), the combinators and their refusals,
the interpreted codec with its views and `containing` handover, the CDDL
printer behind `Cbor.project`, and the evercddl pipeline of `make cbor`.
`examples/cose/` holds the running example and COSE_Key.

`View.check` and `Codec.decode` run the interpreted codec, since no stubs
bind the C. `View.get` walks the record to find the member at each read.
`Wire_ocaml` and `Wire_rust` generate no CBOR module, and no fold reads the
arrays of a view.

Every `BUILD_EVERPARSE` run pays F*'s verification of each module. The rule
therefore checks one small module per construct plus the COSE ones, in the
parallel jobs `Wire_3d.run` runs EverParse in (`WIRE_3D_JOBS`), and dune
caches the result by content.

## Open questions

- **Q1** Whether `View.check` binds `M_validate_and_parse_T`, which
  builds the C struct, or `cbor_det_validate` plus `M_validate_T`, which do
  not. Settled by the instructions per COSE_Sign1 of each through the stubs.
- **Q2** How evercddl names the C types of anonymous wire types and of
  `exclusive`, which stubs need. Settled by reading the header `make cbor`
  writes for the running example (`test/cbor/out/COSE_Sign1_Tagged.h`
  under `_build`).
- **Q3** SUIT: `SUIT_Command_Sequence` recurses through `try-each` and
  `run-sequence` (`ocaml-suit/lib/command.mli:26-53`), which evercddl refuses. Settled
  by either a depth-unrolled grammar evercddl accepts, or treating a nested
  sequence as `bstr` checked by a second pass; decided on the SUIT Appendix B
  vectors.
- **Q4** x5chain accepts a one-certificate array that RFC 9360 says is a bare
  `bstr`. Settled when evercddl takes bounded occurrences ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:269`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L269),
  "TODO: bounds"), or by a check outside the grammar that the oracle covers.
- **Q5** The name `exclusive`: no OCaml CBOR library has the group, and RFC
  8610 has no name for "at most one of these members". Settled at interface
  review.
- **Q6** Literals and keys are `int`, narrower than CBOR's 65-bit integers and
  32-bit on js_of_ocaml. Settled by `make test-wasm` with a key above 2^31,
  as Q5 of docs/asn1.md settles OID arcs.
- **Q7** `.cbor` without determinism: evercddl only checks
  `.everparse-det-cbor` ([`src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml:294`](https://github.com/project-everest/everparse/blob/v2026.11.13/src/cddl/tool/ocaml/evercddl-lib/CDDLParser.ml#L294)), so a byte string holding
  non-deterministic CBOR has no projection. Settled when evercddl adds
  `.cbor` over EverCBOR's nondet API.
- **Q8** Whether ocaml-cbor can be a test dependency of wire, released or
  vendored, for the third reader. Settled by its opam status.
- **Q9** The predicate `tuple` uses to refuse an ambiguous array: evercddl's
  `array_group_concat_unique_weak` and `_strong`
  ([`CDDL.Spec.AST.Elab.Base.fst`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Base.fst)) over `array_group_disjoint`. `lib/cbor.ml` ports
  them to the groups `tuple` and `array` build: an `optional_elem` must be
  disjoint from the closed rest of its tuple
  ([`CDDL.Spec.AST.Elab.Base.fst:1153-1155`](https://github.com/project-everest/everparse/blob/v2026.11.13/lib/everparse/cddl/spec/CDDL.Spec.AST.Elab.Base.fst#L1153-L1155)). Half settled: evercddl
  verifies every module `make cbor` runs, so it accepts what `tuple`
  accepts there. The other half, the grammars `tuple` refuses written by
  hand and given to evercddl, is not run.
- **Q10** Deterministic only refuses COSE that other implementations write.
  3 of ocaml-cose's 14 pycose messages put protected keys in insertion order
  ([COSE_Sign1 through evercddl](#cose_sign1-through-evercddl)). evercddl,
  and so wire, refuses them, where ocaml-cose's interop test decodes and
  verifies every row (`ocaml-cose/test/interop/pycose/test.ml:197`). A
  verifier checks the protected bytes as sent, so it cannot re-encode them
  first. Settled by whether wire's COSE reads only profiles that mandate
  deterministic encoding, leaving interop reading to ocaml-cose, or waits
  for evercddl on the nondet API (Q7).
- **Q11** DER in CBOR: `Cbor.containing` refuses a DER codec, so x5chain
  cannot be written, because `Asn1.project` cannot read a CBOR codec while
  `Cbor` reads DER codecs through `Asn1`. `lib/containing.ml` holds the
  handover both `containing` combinators read and write through, and the
  traversal both projections find their types with, each backend giving its
  root detector and its names. Settled by calling that traversal from each
  projection for DER inside CBOR.
