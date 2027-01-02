# The API in four steps

`wire` works in four steps, and its API has one entry point per step.

1. **Describe.** A codec is the layout of one record, bound to an OCaml
   record type. It names each field, with its width on the wire and the
   constraints it satisfies.
2. **Check.** The codec checks the bytes of a record once. The answer is an
   error or a view.
3. **Use.** A view reads and writes single fields in place, with no check of
   its own. A decode or an encode copies a whole record instead, and a fold
   or a reduction checks many records one after the other.
4. **Generate.** The same codec gives a module in OCaml, OxCaml or Rust for
   hot loops, and a verified C validator through EverParse.

Steps 2 and 3 exist in two forms. The interpreted form is `wire` alone. Its
check allocates a view, a value that holds the buffer, the codec, the offset
and the parameters. The generated form is the module that
`Wire_ocaml` or `Wire_rust` writes. Its check also answers a view of the
record or the codec's error, and its view holds its buffer and its offset (a
Rust view borrows the buffer). Each field is a function named after it that
reads at a constant offset, and that shape is what makes the module fast
([execution.md](execution.md#generated-code)).

## Each value and its step

| Step | Values |
|---|---|
| Describe: types | `uint8` ... `uint64be`, `int8` ... `int64be`, `float32` ... `float64be`, `uint`, `uint_var`, `bits`, `bit`, `map`, `lookup`, `enum`, `enum_open`, `variants`, `casetype`, `case`, `default`, `array`, `array_seq`, `byte_array`, `byte_array_where`, `byte_slice`, `rest_bytes`, `zeroterm`, `zeroterm_at_most`, `all_bytes`, `all_zeros`, `empty`, `nested`, `nested_at_most`, `codec`, `fixed_size` |
| Describe: fields | `Field.make`, `Field.optional`, `Field.optional_or`, `Field.repeat`, `Field.repeat_seq`, `Field.union`, `Field.anon`, `Field.ref`, `Field.int64`, `Field.name`, `Field.typ`, `Field.where`, `Field.action`, `Field.doc` |
| Describe: constraints and sizes | `Field.make ~where`, `Expr.*`, `int`, `sizeof`, `sizeof_this`, `is_finite`, `is_nan`, `Param.input`, `Param.output`, `Param.expr`, `Action.*` |
| Describe: the record | `Codec.( $ )`, `Codec.make`, `Codec.layer`, `Codec.opt_layer`, `Codec.( / )`, `Codec.( // )`, `Codec.name`, `Codec.rename`, `Codec.doc`, `Codec.min_size`, `Codec.fixed_size`, `Ascii.of_codec` |
| Check | `View.check`, `Codec.env`, `Param.bind`, `Error.t` |
| Use: in place | `View.get`, `View.set`, `View.sub` |
| Use: copies | `Codec.decode`, `Codec.encode`, `Codec.to_bytes`, `Codec.to_string`, `Codec.size`, `Codec.size_at`, `Codec.pp`, `Param.get` |
| Use: many records | `View.fold`, `View.iter`, `View.reduce`, `Reduce.sum`, `Reduce.min`, `Reduce.max`, `Reduce.count`, `Reduce.any`, `Reduce.all`, `Reduce.fold`, `Reduce.pair`, `Expr.previous`, `Asn1.fold` |
| Generate | `Wire_gen.fold`, `Wire_gen.reduce`, `Wire_gen.map`, `Wire_ocaml.make`, `Wire_ocaml.main`, `Wire_rust.make`, `Wire_rust.main`, `Everparse.project`, `Everparse.write`, `Wire_3d`, `Wire_stubs`, `Wire_runtime.Buf` |

```ocaml
let apid = Codec.(Field.make "APID" (bits ~width:11 U16be) $ fun p -> p.apid)
let packet = Codec.make "SpacePacket" make Codec.[ ...; apid; ... ]

let reroute buf ~off ~from ~to_ =
  match View.check packet buf ~off with
  | Error e -> Error e
  | Ok v -> if View.get v apid = from then View.set v apid to_ else Ok ()
```

## Constraints

A constraint is the `~where` of the field it constrains, a function of the
field itself:

```ocaml
let ihl =
  Field.make "ihl" (bits ~width:4 U8) ~where:(fun ihl -> Expr.(Field.ref ihl >= int 5))

let total_length =
  Field.make "total_length" uint16be ~where:(fun len ->
      Expr.(Field.ref len >= (Field.ref ihl lsl int 2)))
```

The argument is the field being defined, so the predicate reads its value as
any field is read (`Field.ref`, `Field.int64`, `is_finite`). It may also read
earlier fields and the codec's parameters. 3D places a constraint over
several fields on the last of them, and so does `wire`. A predicate
over parameters alone goes on the first field. The constraint travels with
the field: `ihl` and `total_length` are bound into two codecs of
`examples/net/packet_stack.ml` and carry their constraints into both.

The constraint projects to the 3D refinement of the field, `T name { e }`.
EverParse evaluates it as soon as the field is read, and the OCaml check
evaluates it at the same point, so both refuse the same bytes with the same
first error. `byte_array_where ~per_byte` is a type, the refinement of each
byte of a span, which a field's `~where` cannot state since EverParse
refines no array. `enum` membership is a property of the type too.

`Field.optional`, `Field.repeat` and `Field.repeat_seq` take no `~where`,
since EverParse refines no list and no field whose presence the bytes decide.
A constraint on an optional value goes on a field of the sub-codec it holds.
`Codec.make` raises `Invalid_argument` on a `~where` on a byte span, an array, a
sub-codec or a casetype, and on one that reads a field after its own.

## Views and writes

`View.check` answers `('r View.t, Error.t) result`. The error is the one
`Codec.decode` answers for the same bytes. The check never raises on the
buffer, the offset or the window.

`View.get v f` and `View.set v f x` take the field `f` bound with `$`, the
same value `Codec.make` and `View.fold` take. The view finds `f` in its own
codec by the `Field.t` it binds, so a field bound in another codec of the
same record type reads its place in this one. A field the codec does not
hold is a misuse and raises. The view holds its parameters, so a field that
a parameter places is read like any other.

`View.set` keeps the view a record that passes its check. A field that no
constraint, enum, size, presence or action reads is written as one store. Any
other is written, then the record is checked again, and on a failure the old
bytes are put back and the check's error is answered. A value that does not
fit the bytes the field takes in this record (`Some` for an absent optional
field, a slice of another size) is an `Unexpected_eof` at the field. A value
the field's type cannot hold whatever the bytes, such as a bitfield value
wider than its field, raises `Invalid_argument`, as `Codec.encode` does.

`Codec.decode` and `Codec.encode` are the copy path, with the record as an
OCaml value. `decode` is a check followed by a copy of every field. Both
`View.check ~len` and `Codec.decode ~len` read the record in the `len` bytes
at `~off` and none after them, so a record in a region of a larger buffer
needs no copy of the region. The stubs `Wire_stubs` generates take the same
`~len`.

## Many records

A fold, an iteration and a reduction all check the records of a buffer as
`View.check` does. The records lie back to back from offset 0, in slots of
`~stride` bytes, or in the frames of `~offs` and `~lens`. Each stops at the
first refused record, with its error and what it computed before it, unless
a fold in slots or frames goes on through `~invalid`. They differ in who
writes the work done on each record.

A fold hands each record's fields to an OCaml closure, `f acc x1 ... xn`,
and `View.iter` to one that keeps its state in the caller's references,
`f x1 ... xn`. They take any logic, and the generated `fold` and `iter`
call it once per record, since no generator can see into it. The
interpreted form hands a casetype or a union as its value. The generated
form hands it as its accessor answers it: the case its tag selects, a
constructor of its variant carrying the view or the bytes of its body. A
stream of messages of several types, framed back to back, is then one `iter`
whose `f` matches on the case.

A reduction is data. `Reduce.count e` counts the records for which the
condition `e` holds. `Reduce.sum e`, `min e` and `max e` combine the integer
`e`, `any` and `all` combine the condition, and `pair a b` runs two in one
pass. Each of these combiners is associative with an identity (`0`,
`max_int`, `min_int`, `false`, `true`), so a reduction made of them may take
the records in any grouping, and on OxCaml in SIMD lanes. `fold ~init f`
takes them in order, for a value that depends on it, such as a hash. Its
expressions are those of a field's `~where`, over the integer fields of
at most 32 bits at the top of the codec. They may also use
`Expr.previous ~first e`, the expression `e` over the record before, which is
`first` for the first record:

```ocaml
let frame_loss =
  let mc = Field.ref f_tf_mc_count in
  Reduce.count Expr.(mc <> (previous ~first:(int 255) mc + int 1) land int 0xFF)

let lost buf = View.reduce ~stride:1115 Space.tm_frame_codec frame_loss buf
```

The step of a fold is the expression `f acc` of the running value `acc`,
the value of the records before this one. Here is the 64-bit FNV-1a hash of
two fields of each packet, modulo 2^63:

```ocaml
let hash =
  Reduce.fold ~init:0x4bf29ce484222325 (fun acc ->
      Expr.(
        (((acc lxor Field.ref apid) * int 0x100000001b3)
         lxor Field.ref seq_count)
        * int 0x100000001b3))
```

The running value wraps modulo 2^63, as OCaml's `int` does, and Rust gives
the same answer from a wrapping `i64`. The step may therefore use it only
where its low 63 bits fix the result's: under `+`, `-`, `*`, `land`, `lor`,
`lxor` and a `lsl` by a constant, and in the branches of an `if_then_else`.
`Reduce.fold` raises `Invalid_argument` where the step uses it in anything
else: a comparison, a division, a right shift, a cast, an `Expr.previous`.
An `int` narrower than 63 bits would wrap elsewhere, so js_of_ocaml and
wasm_of_ocaml refuse a fold, in `View.reduce` and when a generated module
that declares one is loaded.

`View.reduce ~off ~len` reduces the records in the `len` bytes at `off`, and
`~init` starts from a value other than that of no record. A fold over the
packets of many frames is one call per frame, each given the value the call
before it answered. `Expr.previous` starts again at each call.

The expressions are checked when the reduction is applied to a codec. Every
value computed from the fields stays inside (-2^61, 2^61), so OCaml's `int`
and Rust's `i64` compute the same, and a division or a remainder by zero is
0. `Expr.previous` reads
a record the check has passed. It has no 3D form, so `Codec.make`,
`Field.make ~where` and the actions refuse it, and the codec's projection does
not change when a reduction is declared over it. An action cannot hold the
previous value either, since an action's expression never reads an output,
which 3D holds as a pointer ([projection.md](projection.md#arithmetic)).

Because a reduction is data, the generator compiles it. `Wire_ocaml.make
~reduces:[ Wire_gen.reduce ~name:"frame_loss" frame_loss ]` gives the
module `frame_loss : ?stride:int -> ?offs:int array -> ?lens:int array ->
?off:int -> ?len:int -> ?init:int -> bytes -> (int, Error.t * int) result`. It runs on the walks of a fold of the
fields the expressions read, and evaluates them as straight-line code with
no closure of the caller's. `Wire_rust.make ~reduces` gives
`frame_loss(buf, Records::Slots(1115), None)`, a plain loop over
`chunks_exact`. Its last argument is the starting value, and it takes no
region: a Rust caller passes the slice of the region as `buf`.

On OxCaml, `Wire_ocaml.make ~simd:true` reads `frame_loss`'s records sixteen at
a time, the master channel frame count of each in an 8-bit lane of one SIMD
register. Its fields share a byte and its values lie in a byte, so the lanes
compute modulo 256 and compare exactly. A reduction whose fields span the
first four bytes reads four records at a time in 32-bit lanes. A reduction
that holds a `fold` takes its records one at a time, its running value an
untagged `int64_u` for the whole loop.

## The generated module

The generated module has the same concepts under the same names, each field
a function of the view named after it. The table gives each interpreted
name, its generated OCaml and Rust forms, and the reason where they differ:

| Interpreted (`wire`) | Generated OCaml | Generated Rust | Why they differ |
|---|---|---|---|
| `View.check c buf ~off : ('r View.t, Error.t) result` | `M.check buf ~off : (M.t, Error.t) result` | `check(buf, off) -> Check`, then `is_ok()` and `get()` | the Rust `Check` holds no error, which `validate` answers |
| the `Error` of `View.check` | the `Error` of `M.check` | `validate(buf, off)`, with the arguments `check` takes: `validate(buf, off, len)` for a codec of variable size | the Rust `Check` holds no error, so `validate` answers the one `check` refused the same bytes with; in OCaml `M.check` answers it, and a second function would be a second way to check |
| `View.get v apid` | `M.apid v` | `v.apid()` | a field is a function named after it, one load at a constant offset |
| `View.get v f`, `f` an optional field: `Some x`, or `None` where it is absent | `M.f v : 'a option`, `None` where it is absent | `v.f() -> Option<T>`, `None` where it is absent | the same. The accessor is inlined, so on OxCaml a caller that matches the option at once allocates no `Some`, where stock OCaml allocates one per read ([execution.md](execution.md#generated-code)). The generated `fold` hands the field as an option too, as `View.fold` does ([execution.md](execution.md#the-three-phases)) |
| `View.set v apid x : (unit, Error.t) result` | `M.set_apid v x : unit` | `set_apid(buf, at, x) -> Result<(), Error>` | see below; a Rust view borrows its buffer, so a write takes the buffer and the view's offset; a value the field cannot hold is an `Err` in Rust, where OCaml raises `Invalid_argument`, as for `encode` |
| `View.get v ipv4`, `ipv4` a field that holds a record: the record, copied | `M.ipv4 v : M.Ipv4.record option` | `v.ipv4() -> Option<ipv4::Record>` | an option, as the accessor places the record again. The record a field holds has a module of its own, named after its codec (`M.Ipv4`, `ipv4`), with its view, its accessors and its `record`. The accessor answers `None` where the record is absent, or where bytes written since the check move a part of it out of the buffer. A Rust `Record` borrows the buffer for its fields of bytes |
| `View.sub v l : 's View.t option` | `M.sub_ipv4 v : M.Ipv4.t option` | `v.sub_ipv4() -> ipv4::Check` | as `check`; named after the field, as `set_<field>` is, since the layer `l` is a value and a generated module has a function per field |
| `View.get v body`, `body` a `casetype` or a `Field.union` | `M.body v : M.Body.t option` | `v.body() -> Option<body::View>` | the case its tag selects, a constructor per case carrying its body's view (`Default` its tag too); `None` where bytes written since the check select none |
| `View.fold c Codec.[ apid ] buf ~init ~f`, `f acc apid` | `M.fold buf ~init ~f`, `f acc ~apid` | `fold(buf, records, init, invalid, f)`, positional | the list is a value and cannot carry labels; the generated fold labels them at no cost |
| `View.iter c Codec.[ apid ] buf ~f`, `f apid` | `M.iter buf ~f`, `f ~apid` | `for_each(buf, records, invalid, f)`, positional | as `fold`; a Rust `iter` answers an iterator, and `Iterator::for_each` is the name of a closure called on each item |
| `View.reduce c r buf` | `M.frame_loss buf`, declared by `Wire_gen.reduce ~name:"frame_loss" r` | `frame_loss(buf, records, init)`, declared by `Wire_rust.make ~reduces` | a generated module has no reduction value to take: it is compiled in, under its name; Rust's `int` is `i64`, and a slice of `buf` is the region `~off ~len` |
| `Codec.decode ~len c buf ~off` | `M.decode ~len buf ~off` for a codec of variable size, `M.decode buf ~off` otherwise | `decode(buf, off, len)` for a codec of variable size, `decode(buf, off)` otherwise | `decode` takes the window `check` takes |
| `Codec.encode c r buf ~off : unit` | `M.encode r buf ~off : unit` | `encode(&r, buf, off) -> Result<(), Error>` | OCaml raises `Invalid_argument` on a record the decoder would refuse, as `Codec.encode` does. Rust answers that error as an `Err`: no input makes the Rust module panic, and a record the caller builds is input |
| `Codec.size c r : int` | `M.size r : int` | `size(&r) -> Result<usize, Error>` | as `encode`: OCaml raises `Invalid_argument` where `encode` does, Rust answers the `Err` |
| `Codec.fixed_size c`, `Some n` | `M.fixed_size`, in a module of constant size | `FIXED_SIZE` | a module has one size constant, the one its codec has: the constant size where it has one, which is also its fewest bytes |
| `Codec.min_size c`, `fixed_size c` being `None` | `M.min_size`, in a module of variable size | `MIN_SIZE` | as `fixed_size` |
| `'r`, the record type the codec is bound to | `M.record`, each field in its carrier (`M.Body.record` for a casetype, a constructor per case with its value) | `Record` (`body::Record`) | the module never refers to the codec, so it declares the record its `decode` answers and its `encode` takes |
| `'r View.t` | `M.t` | `View<'a>`, borrowing the buffer, and `Check<'a>`, the answer of `check` | a generated view holds its buffer and its offset, and no codec or environment |
| `Codec.pp c` | `M.pp` | none: `Record` derives `Debug` | Rust formats a value through the `Debug` trait |
| `Error.t`, its `kind` and its path | `Wire_runtime.Error.t` | `Error`, `Kind`, `Path`, `Predicate` | the Rust module needs nothing but `core`, so it declares the codec's error, with the same fields and a variant per kind |
| none: a view holds its offset | none | `offset(&v)` | a Rust setter takes the buffer and the view's offset, since the view borrows the buffer it reads |
| `View.fold c fs ?stride ?offs ?lens buf` | `M.fold ?stride ?offs ?lens buf` | `Records::BackToBack`, `Records::Slots(stride)`, `Records::Frames(offs, lens)` | Rust has no optional arguments, so the placement of the records is a value |
| `View.check ~env c buf ~off`, `env` from `Param.bind limit x` | `M.check buf ~off ~limit:x` | `check(buf, off, limit)` | an input is an argument of each function that checks, decodes or encodes, so no environment is allocated |
| `Param.get env out` once `Codec.decode ~env` set it | `M.out v` | `v.out()` | the view holds its inputs and runs the actions again: it holds no output |

A field's name in the generated module is its name lower-cased, made an
identifier and escaped where it is a keyword (`Wire_ocaml.outputs` and
`Wire_rust` state the rule). Two fields of one record whose names
lower-case alike, `X` and `x`, are two fields to the codec and to 3D, so the
generated module keeps them apart too. The first keeps the name, and each
later one takes the first of `<name>_2`, `<name>_3`, ... that no field of the
record has. `x` and `x_2` are then the names of the record field, the
accessor, the setter and the fold label, in OCaml and in Rust.

A codec of variable size checks and decodes a record in a window in both
forms, with `View.check ~len`, `M.check ~len buf ~off` and
`check(buf, off, len)`, and `Codec.decode ~len`, `M.decode ~len buf ~off` and
`decode(buf, off, len)`. Rust's `validate(buf, off, len)` answers the error of
the Rust `check`. None of them reads a byte after the window.

A codec's input parameters are labelled arguments of the generated
`check`, `decode`, `encode` and `size` (and Rust's `validate`), after `~off`,
each in the carrier of its type. In Rust they follow `off` (and `len`), in
the order the codec declares them. The view holds them, as the interpreted
view holds its environment, so a field that a parameter places is read like
any other. An output parameter is an accessor of the view, which runs the
record's actions again from the fields they read and the inputs the view
holds. No field an action reads has a setter. `encode` runs no action, as
`Codec.encode` does not. A record held by another has no parameters, and a
codec with input parameters has no fold.

The generator writes `set_<field>` only for a field at a constant place that
no constraint, enum, size, presence or where clause reads, which a store
cannot make invalid. That is the one-store case of `View.set`, so both forms
keep the record one that passes its check, and the generated setter answers
`unit` and costs one store. A field that a check reads is written through
`encode`.

The interpreted and the generated forms take `bytes`. The branded buffer
`Wire_runtime.Buf` serves only the `X4` lanes of a module generated with
`~simd:true`.
