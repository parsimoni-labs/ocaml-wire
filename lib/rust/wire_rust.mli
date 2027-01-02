(** Rust code generated from a codec.

    [Wire_rust] writes the module {!Wire_ocaml} writes for a codec as one Rust
    module, with the same concepts under the same names;
    {{!modules}the generated module} lists its members. Every offset is a
    constant, over [&[u8]] and [&mut [u8]], with nothing but [core] and no
    unsafe code, so the module builds under [#![no_std]]. No input makes the
    module panic: a decoder answers the codec's error as a value. [Check::get]
    on a refused check is a mistake in the calling code, and panics as
    [Option::unwrap] does on [None]. The checks, their order and their
    arithmetic are those of the plan the OCaml module is written from: an
    arithmetic that can leave the 63-bit [int] of the generator's host is
    computed on [u64], as the codec computes it on 64 bits, so the module
    computes it alike on every target.

    A generator executable declares the modules of its codecs with {!make} and
    hands them to {!main}, as with {!Wire_ocaml.make} and {!Wire_ocaml.main}:
    {v
    let () =
      Wire_rust.(
        main
          [
            make ~folds:[ Wire_gen.fold Wire.Codec.[ Space.bf_sp_apid ] ]
              Space.packet_codec;
            make Space.clcw_codec;
          ])
    v}
    {v
    (rule
     (targets space_packet.rs)
     (action (run ./gen.exe %{targets})))
    v} *)

(** {1:generating Generating} *)

type t
(** The type for the module generated from a codec. *)

val make :
  ?name:string ->
  ?folds:'r Wire_gen.fold list ->
  ?reduces:Wire_gen.reduce list ->
  ?maps:Wire_gen.map list ->
  'r Wire.Codec.t ->
  t
(** [make ~name ~folds ~reduces ~maps c] is the module of [c], named [name]
    (defaults to the name {!Wire_ocaml.make} gives it), with a function for each
    of [folds] and of [reduces] (both default to none), declared as for
    {!Wire_ocaml.make}. Each of [reduces] is a function of its name,
    [name(buf: &[u8], records: Records, init: Option<T>) -> Result<T, (Error,
     T)>], with [T] the reduction's type, [i64] for an [int], [bool] and tuples,
    which answers what {!Wire.View.reduce} answers on [buf] from [init]. The
    module never refers to [c].

    Raises [Invalid_argument] where {!Wire_ocaml.make} does, with ["Wire_rust"]
    in place of ["Wire_ocaml"] in its message, and, naming the reason:
    - for a codec the walk of {!Wire_ocaml.make} does not cover;
    - for an expression Rust cannot spell;
    - for a name that is not UTF-8, and two names that would be one Rust name;
    - for any of [maps] (defaults to none): a map's functions are OCaml code,
      which a Rust module cannot call, and a field under a map holds its value
      on the wire, as in {!Wire_ocaml.make}. *)

val name : t -> string
(** [name t] is the name of [t]'s module: its file is [name t ^ ".rs"]. *)

val to_rs : t -> string
(** [to_rs t] is the source of [t]'s module. *)

val main : t list -> unit
(** [main ts] is a generator's command line, [gen.exe FILE...]. It writes each
    [FILE], [<name>.rs], the module of [ts] named [<name>]. It exits with status
    2 and a message on a file that names no module of [ts]. *)

(** {1:modules The generated module}

    The names of the OCaml module, spelled in Rust:
    {v
    let c = space_packet::check(buf, off);
    if c.is_ok() { let v = c.get(); route(v.apid()); }
    let r = space_packet::fold(buf, space_packet::Records::BackToBack,
                               [0u64; 4], None,
                               |mut n, apid| { n[route(apid)] += 1; n });
    v}

    {2:checks Checks}

    [check(buf, off) -> Check] checks the record at [off] in [buf], for a codec
    of constant size, and [check(buf, off, len)] the record at [off] in the
    [len] bytes there, for any other: the checks the codec makes, in its order.
    [Check::is_ok] tests it and [Check::get] answers its [View], and panics
    where the check failed: a refused record is input, so a caller tests [is_ok]
    first. A view borrows the buffer, so its bytes cannot change while it lives.

    [validate] takes the arguments [check] takes and answers the codec's error
    where [check] refuses the record, the error a [Check] does not hold:
    [validate(buf, off, len)] is that of the [len] bytes at [off], the end of
    input where [buf] does not hold them.

    {2:fields Fields}

    Each named field of the record is a method of [View], its accessor, named as
    the record's field. A field's Rust name is its name lower-cased, any
    character outside a Rust identifier made [_], prefixed with [f_] where it
    would start with a digit or be the lone [_], and suffixed with [_] where it
    is a Rust keyword of any edition or one followed by underscores ([type] is
    [type_], [type_] is [type__]). Where two fields of one record lower-case
    alike, the later one takes the first of [_2], [_3], ... free in the record:
    [X] and [x] are [x] and [x_2]. An accessor answers:

    {table
      {tr {th Field } {th Accessor } }
      {tr
        {td An integer }
        {td
          Its value in the codec's own type: [u16] for a 16-bit integer, [u64]
          or [i64] for one of 64 bits.
        }
      }
      {tr {td A {!Wire.uint} or a {!Wire.uint_var} } {td A [u64]. } }
      {tr {td A bitfield } {td The narrowest unsigned type that holds it. } }
      {tr {td A float } {td An [f32] or an [f64]. } }
      {tr
        {td Under a {!Wire.map}, a {!Wire.lookup} or {!Wire.variants} }
        {td Its value on the wire, whose index bound or cases the check tests. }
      }
      {tr
        {td Under a {!Wire.bit} }
        {td The [bool] it decodes to, written as 1 or 0. }
      }
      {tr {td Bytes } {td A [&[u8]] or a [&[u8; N]] of the buffer. } }
      {tr
        {td A record }
        {td
          An [Option] of that record's module's [Record], decoded from its view,
          [None] where the record is absent.
        }
      }
      {tr
        {td An array or a repeat }
        {td
          A [Vec] of its elements, an element that is a record the [View] of
          that record's module.
        }
      }
    }

    An optional field answers an [Option] of its value, [None] where it is
    absent, as {!Wire.View.get} does. A field that takes the rest of its bytes
    answers those to the end of the view's window, or of the region of its
    record that holds it, and one that ends at a zero byte those before that
    byte: a view of a record with such a field borrows the bytes of its window,
    the [len] bytes [check] was given, and the view of a record it holds those
    of the region around that record.

    Beside a field that holds a record, [sub_<field>] is a [Check] of that
    record's module, which passes iff the record is present and its fixed bytes
    lie in the buffer, and answers its [View]. Each codec a field holds has one
    module, [captured_ipv4] for the OCaml [Captured_ipv4], with the same
    members. A field at a constant offset inside the bytes a view holds is one
    load of an array; any other is placed again from the bytes that place it.

    [set_<field>(buf, at, x)] writes in place an integer or a bitfield at a
    constant offset inside the bytes a view holds, which no constraint, enum,
    size, presence or where clause reads, in the record at [at], the
    [offset(&v)] of a view: a view borrows its buffer, so a write takes the
    buffer and the view's offset. The record still passes its check; a value its
    field cannot hold and a record past the end of [buf] are refused. [encode]
    writes any other field.

    {2:values Values}

    - [FIXED_SIZE] is the bytes every record takes, for a codec of constant
      size, and [MIN_SIZE] the fewest bytes a record takes, for any other.
    - [decode(buf, off)] is the record as the module's [Record], a field of
      bytes borrowing [buf].
    - [encode(r, buf, off)] writes [r], and [size(r)] is the bytes it writes.
      Each record a field holds has its [Record] and [size], and a [Record]
      literal names each field.

    {2:folds Folds}

    For each of [~folds], [fold(buf, records, init, invalid, f)], under the
    fold's name, is the OCaml [fold]:
    - [records] places the records, [Records::BackToBack],
      [Records::Slots(stride)] or [Records::Frames(offs, lens)], where the OCaml
      fold takes [?stride] or [?offs ~lens];
    - [invalid], an [Option<&mut dyn FnMut(A) -> A>], is its [?invalid];
    - [f(acc, x1, ..., xn)] gets the fields of the fold positionally, in the
      order of that list, each in its Rust type, an [Option] as in the OCaml
      fold. A casetype or a union is the case of the [View] enum of its module
      its tag selects, the view or the bytes of its body borrowing the record's
      window.

    It answers [Ok(acc)], or [Err((e, acc))] at the first record refused with no
    [invalid]. Rust has no labelled arguments: where the OCaml [f] takes
    [~ipv4_protocol], the Rust closure takes the field at its position, so a
    closure over two fields of one type can swap them. [f] is a type parameter,
    so the compiler calls it directly and inlines it. A fold panics on the
    misuses the OCaml fold raises [Invalid_argument] on: a stride of 0, offsets
    and lengths of two lengths, and [invalid] with records back to back.

    Beside each fold, [for_each(buf, records, invalid, f)] (named
    [<name>_for_each] beside a fold named [<name>]) is the OCaml [iter], the
    fold with no accumulator through the same loops, named after
    [Iterator::for_each]. [invalid] is an [Option<&mut dyn FnMut()>] and
    [f(x1, ..., xn)] gets the fields of the fold; it answers [Ok(())], or
    [Err(e)] at the first record refused with no [invalid].

    {2:errors Errors}

    [Error] is the codec's error ({!Wire.Error.t}): [at], the absolute offset of
    the failing field; [field], the [Path] of field names to it; and [kind], a
    [Kind] with a variant per {!Wire.Error.type-kind} but [Encoding_rule], which
    only a DER or CBOR codec answers and {!make} refuses. A decoder answers the
    error the codec answers on the same bytes. An encoder refuses what the
    codec's encoder refuses: a value its field cannot hold is
    [Kind::ValueOutOfRange], a size, a presence or a where clause the values
    break is a failed constraint at the field, a buffer too short is
    [Kind::UnexpectedEof], and bytes that fail their own checks once written are
    the error of those checks. [Error] implements [Display] and
    [core::error::Error]. *)

(**/**)

val print : Wire_gen.Ir.modl -> string
(** [print m] is the source of the code tree [m], as {!to_rs} prints the tree
    {!Wire_gen.ir} lowers, for the tests that print trees built by hand. Raises
    [Invalid_argument] naming a node Rust cannot spell. *)
