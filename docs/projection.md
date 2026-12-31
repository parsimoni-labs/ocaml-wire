# Projection to EverParse 3D

A binary codec projects to a schema in EverParse's 3D language. The first
section lists the constructs that project, and the second the limits that
decide what a combinator must reject when it is built.

## What 3D can express

A binary codec is built from the constructs in the table below, and 3D can
express each of them.

| Construct | Combinators |
|---|---|
| Integers of 1 to 8 bytes in either byte order, signed integers, floats | `uint8`, `uint16be`, `uint`, `int32`, `float64be` |
| Bitfields of a base word, in either bit order | `bits`, `bit` |
| Enumerations and mapped values | `enum`, `variants`, `lookup`, `map` |
| Bytes of a constant size, of a size an earlier field gives, or up to a zero byte, copied or as a slice of the buffer | `byte_array`, `byte_slice`, `zeroterm` |
| Arrays, byte-budgeted lists and nested codecs | `array`, `Field.repeat`, `nested`, `codec` |
| Optional fields and tagged unions | `Field.optional`, `casetype`, `Field.union` |
| Constraints on a field, and actions | `Field.make ~where`, `Action` |
| Parameters a caller passes to the codec | `Param` |

Building a codec with a shape outside this table raises `Invalid_argument`,
with a message that names the field and the reason.

## What 3D cannot express

- A 3D list is a byte budget (`[:byte-size E]`). Variable-size elements
  under a byte budget project; a count followed by that many
  variable-size elements does not, and needs a caller-side cursor.
- No recursion, direct or mutual.
- 3D reads an unsigned integer and a 64-bit one as unsigned, as `wire`
  does, so an `enum` over one that names a negative value is refused when
  it is built: no value read from that base is ever the one it names.
- 3D's `switch` dispatches on an integer, so a `casetype` whose tag has
  no integer view, bytes or a string, is refused: no 3D validator checks
  the body such a tag selects.
- `casetype` reads its tag inline, immediately before the body, or from
  a caller-passed parameter. Its case bodies see nothing else. A body can
  be sized by a field before the casetype or by a parameter of the codec
  (an ITCH message's bytes, from its length). Such a body takes each value
  it reads as a parameter after the tag, and the field that applies the
  casetype passes them on. A casetype has no `where`, so a body whose size subtracts
  (`length - 1`) is declared as a struct of its own under
  `where (length >= 1)`. A value below the guard is rejected there, as
  `Codec.decode` rejects a body sized below zero. Such a casetype or union
  is a field of the record. Under an optional, in an array or a repeat, or
  inside another case body, a body is read with no record around it, and
  the codec refuses it when it is built.
- A list ends at a terminator only when its element is a byte: `zeroterm`
  stops at the first zero byte. A consumer that stops a TLV list at a
  sentinel trims the slice first.
- A byte-budget array needs a strong-kind element (fixed scalar, fixed
  byte span, fixed-scalar record). `array`/`repeat` over `nested`,
  `byte_array_where` or a nested `array` is rejected.
- KaRaMeL cannot extract a single-element-array (`nested ~size`) case
  body inside a casetype used as a repeat element; a bitfield case body
  works.
- A variable-size `optional` projects as a parameter-dispatched casetype
  whose absent case is a zero-byte field.
- 3D's pointers, probes and specialisation describe data outside the
  buffer the validator reads, and no codec projects to them.
- A struct with one field (after bitfield packing) is read as that field.
  A field of its type cannot carry an action when the struct's own field
  carries one ("this field cannot be read because it has multiple
  actions"). The FFI visitor therefore does not flatten such a sub-codec
  where the field holding it has a setter, as a field of the entrypoint or
  under a user action.
- A literal has no big-endian type (`(UINT16BE) 0` is a `UINT16`), so an
  action cannot pass a constant to a big-endian setter: the validator
  cannot clear the visitor members of an absent optional.

## Wire's names in EverParse

`wire` names its concepts after OCaml libraries. The table gives the
EverParse 3D construct or C function, and the LowParse combinator under it,
that each one corresponds to.

| `wire` | EverParse 3D and its C | LowParse |
|---|---|---|
| `View.check`, the generated `check` | the validator `<Name>Validate<T>`, called by Wire's check function `<Base>Check<T>` | `validator` |
| `View.get`, the generated accessor `M.apid` | the visitor setter the validator calls with the field (`SpacePacketSetU16BE`) | `accessor`, then `leaf_reader` |
| `Codec.size_at` | the position the validator answers past the record | `jumper`, which assumes bytes already validated |
| `Codec.fixed_size`, `Codec.min_size` | the size of a type of constant size | the bounds `parser_kind_low` and `parser_kind_high` of a parser kind; a fixed size where they are equal |
| `Field.make ~where`, a field refinement | the refinement `T name { e }` of a field, checked as the field is read | `parse_filter` |
| none: a guard on a type's parameters | the `where (e)` clause of a parameterised type, checked before its first field | `parse_filter` on the parameters |

`wire` writes a 3D `where` clause only for a declaration it adds itself,
such as the struct of a case body that guards its size (above).

## Arithmetic

3D computes every integer expression in a fixed-width unsigned type and F*
must prove each operation stays inside it, where the OCaml decoder computes
with exact integers. 3d.exe (EverParse v2026.10.27 and v2026.11.13) types an
expression as follows:

- A literal has the smallest of `UINT8`, `UINT16`, `UINT32` and `UINT64`
  that holds it (`300` is a `UINT16`, `4294967296` a `UINT64`). There are no
  negative literals.
- A field has its declared type, read as an unsigned bit pattern: a signed
  field reads as its two's complement, a float as its IEEE 754 bits. F*
  knows a bitfield's bit width (`UINT8 a:4` holds `0..15`).
- `+`, `-`, `*`, `/`, `%`, `&`, `|`, `^` and `?:` have the wider type of
  their operands. `<<`, `>>` and `~` have the type of their left operand. A
  cast `(UINTn) e` has type `UINTn`. A comparison accepts operands of any
  two types.
- F* must prove that `+`, `-` and `*` stay inside the type ("Cannot verify
  u8 addition") and that a divisor is not zero. It must also prove that a
  shift amount is less than the width of the type and that a narrowing cast
  loses no bits. `<<` and
  `~` are not checked: the C masks the result to the type, so `a << 2` over a
  `UINT8` wraps at 256.
- The proof knows each field's type and bounds a shift or a division by a
  constant, `?:`, `+`, `-` and `*`, but nothing of `&`, `|` or `^` beyond
  their type: `(v & 255) + 1` over a `UINT64` does not verify.
- It also knows the refinements of the fields before an expression, the
  `where` clause, and the conditions that guard the expression. Those are
  the left side of `&&`, the negated left side of `||` and the condition of
  `?:` in each branch (`a >= 1 && l >= a - 1` verifies; `l >= a - 1` alone
  does not).
  A strict comparison gives one more (`l > a && l - a - 1 <= 5` and
  `l > a && l - (a + 1) <= 5` verify), as do an equality (`l == a && l - a
  == 0`) and `a - a`.
- A byte size or an array length must have a type of at most 32 bits, a
  constant one too (`[:byte-size 4294967296]` is an error: "has type UINT64
  instead of UInt32").

`Wire.Codec.make` computes the type and the range of every subexpression by
these rules, in a constraint, a `where` clause, a size, a presence
condition, a `byte_array_where` per-byte condition and an action. The
projection emits what it computed, so the two cannot differ. An addition,
multiplication or left shift whose range does not fit the type 3D would give
it has its operands cast to the narrowest type that holds it. `IHL * 4` over
a 4-bit field stays as written, and `a << 2` over a `UINT8` becomes
`((UINT16) a) << 2`. The C then computes the value OCaml does.

The codec is refused when 3d.exe would reject it. A range past 64 bits and
a subtraction that can go below zero are refused, as is a divisor that can
be zero. So are a shift amount that can reach the width of its type, a
narrowing cast that can lose bits and a negative literal. The codec is refused too
where the C and OCaml would disagree:

- `lnot`, which 3D complements within its type and OCaml over a native int,
  except in `x land lnot m` with `x` inside the type of `m`;
- any use of a signed field but a comparison with a literal, which projects
  in two's-complement form (`a < 5` over an `int8` is `(a ^ 128) < 133`),
  or the tag of a `casetype`, whose case labels are the bit patterns of
  their indices (`-1` over an `int8` is `case 255`), as are the constants
  of an `enum` over a signed base (`A = 255`);
- an ordering of a float field or of a 64-bit signed one.

The C computes an expression at the `UINT64` it has when its range passes
OCaml's native `int`, or when it shifts by `Sys.int_size` or more
(`a + 4611686018427387898` over a `UINT32BE`, `((UINT64) a) * a`).
`Wire.Codec`, the OCaml `Wire_ocaml` generates and the Rust `Wire_rust`
generates compute and compare such an expression on 64 bits as unsigned
integers. They keep every other expression in the native int, so a narrow
expression pays nothing for the wide case. A `byte_array_where` per-byte
condition is computed the same way, over its byte. It projects to a
one-byte element struct of its own, so it reads no parameter and no other
field (`byte_array_where` refuses one that does), and its `sizeof (this)` is
1.

The projection synthesises some declarations (an optional region, a sized
wrapper). Their expressions read the enclosing struct's fields through
`UINT32` parameters, and project as written. The body of an optional region
or casetype is checked there too, at the type of its operands, as 3D
computes it. Each field there is a `UINT32`, and the only bounds known of it
are those of the `where` its declaration states. That `where` holds
`a >= b` for a size `a - b`. It also holds the bounds the record proves of
the fields the body reads, when the body verifies only under them. `nested ~size:(a * 4)` over a `uint8` projects as `((UINT16) a) * 4` in
the record. Under an `optional`, `a * 4` over a `UINT32` verifies only with
the `where (a <= 255)` its declaration then states. The declaration is named
by that bound as well as its shape, so each use site applies the one it
proves. A region under a `map` takes the bound the same way.

An action assigns its value as 3D computes it, widened like a constraint's
(`*out = (((UINT16) a) * 4)`). 3D stores only a value whose type is at most
its output's ("Expected type UINT8"). An action knows the refinements of the
fields before its own and the condition of each `if` it sits under, but not
its own field's refinement. A wider value that those bound within the output
is narrowed (`*out = ((UINT8) x)` after `x <= 200`), and any other, such as
`x + 1` over a `UINT8` into a `UINT8`, is refused. `sizeof (this)` is a
`UINT32` whose constant F* knows. It is narrowed the same way when the bytes
of the fields before the first of variable size fit the output, and refused
past them. A bitfield counts its whole word there, which bounds the size
from above.

No expression reads an output, which 3D holds as a pointer. 3D declares the
bitfields of a word from its least significant bit. Where the codec's bit
order is the reverse, an action reads only the bitfields the codec declares
after its own, and one that reads an earlier one is refused. A 3D `if` ends
its action, so the statements after it are written into both of its
branches. An output whose type a native int cannot hold (a `uint64`, or a
`uint32` on a 32-bit target) receives the 64 bits the C stores.

## The FFI visitor

`Everparse.project ~mode:`Ffi` gives the entrypoint a `ctx` parameter and
each named field a setter call. `Wire_3d` writes the default `<Name>_Fields`
visitor, with one member per setter index. A codec that embeds another codec
(as a field, under an `optional`, or in a `nested` region) also flattens it.
The sub-codec's struct, and the optional casetype or region wrapper around
it, take `ctx`, and each of its scalar fields calls the entrypoint's setter
with its own index.

Members are named by path: the field names from the entrypoint down, joined
with underscores (`ipv4_src`, `ipv4_tcp_src_port`). Each optional has a
`<path>_present` flag. These are the labels the fold of a `Wire_ocaml`
module gives the same paths. A path that spells the name of a member before
it is named apart, as below. A sub-codec reached at two paths is declared
once per path (`Leaf_a`, `Leaf_b`), since each copy calls the setters with
its own indices. An optional integer or float of an embedded codec has a
member after its flag, also under `map` or `enum`.

A sub-codec the visitor flattens has no member of its own. Every other field
of an embedded codec has one, as a field of the entrypoint does. A byte span,
a DER or CBOR region, an array, a repeat or a casetype holds its position
(`inner_key`). A position is 3D's `field_pos_32`, where the field starts in
the buffer the validator is given, so a caller reads the field at
`buf + pos` whatever position it starts the validator at. A sub-codec inside
an array, a repeat or a casetype body is validated but not flattened.

A member is the field's name, or its path. It takes a trailing underscore
where it is a keyword of C or a macro of the headers the visitor includes
(`int_`, `NULL_`, and `int__` for `int_`). The index of a member is the
macro `<NAME>_IDX_<FIELD>` of `<Name>_Fields.h`, the name or path
upper-cased. C tells `X` from `x`, so those fields are two members, `X` and
`x`, but they upper-case alike. The later field's macro takes the first of
`<FIELD>_2`, `<FIELD>_3`, ... that is no other field's macro. `X` and `x`
therefore give `<NAME>_IDX_X` and `<NAME>_IDX_X_2`, and the generated modules
and the stubs' record name them `x` and `x_2`.

A path can spell a member's name exactly: the path `ip.src` and the field
`ip_src` are both `ip_src`. The later of the two, in index order, takes the
first of `ip_src_2`, `ip_src_3`, ... that is no other member's. The field
`ip_src` declared after the codec `ip` is then the member `ip_src_2`, with
the macro `<NAME>_IDX_IP_SRC_2`, and the stubs read it for their label
`ip_src`.

The validator writes a member only for what it parses. A presence flag is
written on every successful validation, 1 or 0. The fields under an absent
optional are not written and keep the visitor's initial value. The
generated stubs, the differential oracle and the benchmark loops zero the
visitor before each validation, so those fields read 0, where the fold of a
`Wire_ocaml` module hands them as `None`. A caller that reuses a visitor
without zeroing it reads them only when their flag is 1.

For the space packet header of the README, ``Wire_3d.main ~mode:`Ffi` ``
writes two C files. `SpacePacket.c` is the validator that EverParse writes,
and `SpacePacket_Fields.c` is the default visitor. Both compile with the
headers next to them and link no library:

```c
#include "SpacePacket.h"
#include "SpacePacket_Fields.h"

static void err(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
                uint64_t c, uint8_t *ctx, uint8_t *i, uint64_t p) {}

int apid(uint8_t *buf, uint64_t len) {
  SpacePacketFields p = {0};
  uint64_t r =
      SpacePacketValidateWireSpacePacket((WIRECTX *)&p, NULL, err, buf, len, 0);
  return EverParseIsSuccess(r) ? p.APID : -1;
}
```

The validator returns the position after the header, here 6, or an error
code. Like `Codec.decode` by default, it accepts a header followed by more
bytes. `Wire_stubs.generate` binds the validator to OCaml: the stubs it
writes have a `decode` that returns the record, or the `Error.t` that
`View.check` returns for the same bytes.

## Scope of the proof

The F\* proof covers `SpacePacket.c` against the schema `SpacePacket.3d`,
with the guarantees that the
[EverParse documentation](https://project-everest.github.io/everparse/)
states. It does not cover the schema, the visitor or the OCaml stubs, which
`wire` writes. Differential tests and fuzzers check that code instead. They
give the same bytes to the OCaml codec and to the C validator, and compare
which inputs each accepts and which fields each reads.
`SpacePacket.provenance` records a hash of the schema and the version of
EverParse that wrote the C.

`Wire_fstar.files` writes, and `make prove` checks, an F\* proof that the
OCaml and OxCaml modules `Wire_ocaml` generates accept what EverParse's
parser for the schema accepts and read the same values.
[proofs/fstar-gen/README.md](../proofs/fstar-gen/README.md) gives the
theorem and [what it trusts](../proofs/fstar-gen/README.md#what-is-trusted).

## Custom visitors

The default visitor stores every field. When profiling shows those stores, a
visitor of your own keeps only the fields the application reads. The
validator calls one setter per type family its fields use, with the index of
the field, one of the `SPACEPACKET_IDX_<FIELD>` macros of
`SpacePacket_Fields.h`. The space packet header of the README has its fields
in big-endian 16-bit words, so it calls `SpacePacketSetU16BE`; a byte field
would add `SpacePacketSetU8`. A custom visitor defines every setter the
validator calls, so trimming one deletes `case`s and keeps every function.

Name each setter by its 3D name. EverParse releases spell some setters
differently in C: v2026.10.27 writes `SpacePacketSetU16be`, v2026.11.13
`SpacePacketSetU16BE`. `<Name>_Fields.h` `#define`s each 3D name the C
spells otherwise to the C name, so a visitor written with the 3D names builds
against the C of either release.

The plain custom visitor is a trimmed copy of `SpacePacket_Fields.c`,
compiled and linked in its place:

```c
/* my_visitor.c: SpacePacket_Fields.c trimmed to the APID */
#include <stdint.h>
#include "SpacePacket_Fields.h"
#include "SpacePacket_ExternalTypedefs.h"
#include "SpacePacket_ExternalAPI.h"

void SpacePacketSetU16BE(WIRECTX *ctx, uint32_t idx, uint16_t v) {
  SpacePacketFields *f = (SpacePacketFields *)ctx;
  switch (idx) {
  case SPACEPACKET_IDX_APID: f->APID = v; break;
  default: break;
  }
}
```

The caller is unchanged: it passes a `SpacePacketFields`, whose other members
keep their initial value. A setter missing from the copy leaves the
validator's call to it undefined, and the link fails.

Compiled in the validator's own translation unit, the setters are inlined
into the validator, and the visitor can bring a `WIRECTX` of its own:
`SpacePacket_ExternalTypedefs.h` defines `WIRECTX` as `SpacePacketFields`
only when `WIRECTX_DEFINED` is not set.

```c
/* apid.c: the validator, with a visitor that keeps the APID */
#include <stdint.h>
#include "SpacePacket_Fields.h"

#define WIRECTX_DEFINED
typedef struct { uint16_t apid; } WIRECTX;

static void SpacePacketSetU16BE(WIRECTX *ctx, uint32_t idx, uint16_t v) {
  if (idx == SPACEPACKET_IDX_APID) ctx->apid = v;
}

#include "SpacePacket.c"
```

`apid.c` takes the place of both `SpacePacket.c` and `SpacePacket_Fields.c`,
and a caller declares the same `WIRECTX` before it includes `SpacePacket.h`.
A setter that the validator does not call, misnamed or of the wrong family,
is then an unused `static` function, and the validator calls an external
setter instead. The link then fails. Where the default visitor is linked as
well, that visitor writes a whole `SpacePacketFields` into the smaller
`WIRECTX`. Compile such a file with `-Werror=unused-function`, as
`bench/rust/everparse/dune` does for `stack_inline.c`. Declare the setters
`static` and not `static inline`, since GCC does not report an unused inline
function.

## Generated C

The C EverParse writes for a module is left as `everparse-3d.exe` wrote
it. Its wrapper, `<Name>Wrapper.c`, accepts a valid record followed by more
bytes, so `wire.3d` writes its own check functions beside it, in
`<Name>_Check.c` and `<Name>_Check.h`. Each takes the name and the
arguments of EverParse's wrapper, `<Name>CheckWire<Codec>`, calls the
validator with EverParse's error frame, and is `TRUE` only when the position
the validator answers is the length of the buffer. A refused record is
reported to the `<Name>EverParseError` the program defines, as EverParse's
wrapper reports it. The archive and the installed headers carry the check
functions and leave `<Name>Wrapper.c` out.

The standalone archive (`lib<name>.a`, from the `dune.inc` of
``Wire_3d.main ~mode:`Standalone``) is linked into the target program, such
as a Solo5 unikernel or bare-metal code. It therefore builds in every dune
context with that context's toolchain. The C compiler is
`%{ocaml-config:c_compiler}`, the pack linker comes from `ocaml-config`, and
`objcopy` and `ar` are resolved with `cc -print-prog-name`. Only the steps
that run on the host (regenerating C with `everparse-3d.exe`, the `agree`
differential) are gated on `(= %{context_name} default)`.

The headers ship as `everparse-3d.exe` wrote them. `EverParseEndianness.h`
knows the byte order of the OSes it names and stops at `#error` on any
other, so in a context with no OS (`%{ocaml-config:system}` is `none`, as
for ocaml-solo5) the C is compiled with EverParse's
`-D__USE_SYSTEM_ENDIAN_H__`, which takes the byte order from the libc's
`<endian.h>`. A program that includes the installed headers on such a
target passes the same define.

EverParse emits embedded sub-validators `static inline` and the
entrypoint validator external, named after the codec. Many codecs link
into one library as one translation unit each. Two codecs projecting to
the same entrypoint name collide, and `Codec.rename` separates them. When
several headers share a translation unit, `WIRECTX` is the first codec's
`<Name>Fields`. This does no harm, since `WIRECTX` is an opaque pointer that
each validator casts back in its own translation unit.

Every EverParse run goes through one pool of jobs, with one `.3d` module per
job. Each job runs in a directory of its own, since concurrent runs race on
the intermediate files EverParse writes beside its output. Its output is
captured in a log of its own, which a failure reports under the module's
name. The job then copies the module's files into the output directory.
`WIRE_3D_JOBS` sets how many jobs run at once, by default the smaller of 4
and the number of cores, since F* can approach 1 GB per process.

## Narrow-int targets

js_of_ocaml (32-bit ints) and wasm_of_ocaml (31-bit) are supported
targets. `test/wasm` runs the unit suite (`test/*.ml`) under both, and the
other test directories (`3d`, `stubs`, `diff`, `cram`) run natively only.
The unit tests stay portable with these rules:

- no integer literal above 2^30;
- `u32` through `Int32` literals, and `u63` and `uint` through `Int64` and
  `Optint.Int63.of_int64`;
- no `Optint.to_int` on values with bit 31 set;
- `Gc.minor_words` checks skipped on `Sys.Other` backends.

`make test-wasm` fails on integer-overflow warnings except optint's
`0x7fffffff` and `0x40000000`.

On js_of_ocaml a decoded `float64` or `float32` NaN may lose its payload.
The float is a JS number, and V8 resets a NaN it stores in an array of
numbers to the default NaN, which it then encodes. Read a field as `uint64`
or `uint32` to keep a NaN payload bit-exact. wasm_of_ocaml keeps the
payload. The fuzz suite compares NaNs by NaN-ness on js_of_ocaml and by bit
pattern elsewhere.
