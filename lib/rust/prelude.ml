(* The Rust text every module of a codec holds, whatever the codec. *)

(* The error of the module and the helpers its code calls. [DEPTH], the
   most names a path holds, is the module's own. *)
let error =
  {|/// The predicate a failed constraint comes from: a `where` clause, a
/// field's constraint, an action, or a per-byte refinement.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Predicate {
    Where,
    Field,
    Action,
    PerByte,
}

/// Why the input is refused, as the codec's `Wire.Error.kind` says it.
/// `UnexpectedEof` counts bytes: `expected` the value needed, `got` were
/// left where it starts.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Kind {
    UnexpectedEof { expected: usize, got: usize },
    TrailingBytes(usize),
    InvalidEnum { value: i64, valid: &'static [i64] },
    InvalidTag(i64),
    MissingTerminator,
    NonZeroPadding,
    ValueOutOfRange { value: i64 },
    ZeroDivisor,
    ConstraintFailed { which: Predicate, value: Option<i64> },
}

/// The path of field names to a field, root to leaf.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Path {
    names: [&'static str; DEPTH],
    len: usize,
}

impl Path {
    /// The empty path: the record itself.
    pub const ROOT: Path = Path { names: [""; DEPTH], len: 0 };

    #[inline(always)]
    fn push(self, name: &'static str) -> Path {
        let mut p = self;
        if !name.is_empty() && p.len < p.names.len() {
            p.names[p.len] = name;
            p.len += 1;
        }
        p
    }

    /// The names of the path, root to leaf.
    pub fn names(&self) -> &[&'static str] {
        &self.names[..self.len]
    }
}

/// An error of the codec, as `Wire.Error.t`: the absolute offset of the
/// failing field, the path of field names to it, and why.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Error {
    pub at: usize,
    pub field: Path,
    pub kind: Kind,
}

impl core::fmt::Display for Error {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        for (i, n) in self.field.names().iter().enumerate() {
            if i > 0 {
                f.write_str(".")?;
            }
            f.write_str(n)?;
        }
        write!(f, "@{} {:?}", self.at, self.kind)
    }
}

impl core::error::Error for Error {}

// A position or a count as a `usize`: 0 below 0, and the largest `usize`,
// past the end of any buffer, above it.
#[inline(always)]
fn pos(x: i64) -> usize {
    if x <= 0 { 0 } else { usize::try_from(x).unwrap_or(usize::MAX) }
}

// The offset of an error: a negative one, the end of input, as its
// `usize`, past the end of any buffer, as a caller's `off as usize` gives it.
#[inline(always)]
fn fail(at: i64, field: Path, kind: Kind) -> Error {
    Error { at: if at < 0 { at as usize } else { pos(at) }, field, kind }
}

#[inline(always)]
fn eof_if(c: bool, at: i64, expected: i64, got: i64, field: Path) -> Result<(), Error> {
    if c {
        Err(fail(at, field, Kind::UnexpectedEof { expected: pos(expected), got: pos(got) }))
    } else {
        Ok(())
    }
}

// A size computed on 64 bits, saturated at the largest [i64].
#[inline(always)]
fn sat(x: u64) -> i64 {
    if x > i64::MAX as u64 { i64::MAX } else { x as i64 }
}

#[inline(always)]
fn refused(at: i64, field: Path, which: Predicate) -> Error {
    fail(at, field, Kind::ConstraintFailed { which, value: None })
}

// The `N` bytes at `at` of `b`, or `None` past its end.
#[inline(always)]
fn get<const N: usize>(b: &[u8], at: i64) -> Option<&[u8; N]> {
    b.get(usize::try_from(at).ok()?..)?.first_chunk::<N>()
}

// The `N` bytes at `at` of `b`, zeros past its end: for a read the bounds
// checked before it keep inside.
#[inline(always)]
fn rd<const N: usize>(b: &[u8], at: i64) -> [u8; N] {
    match get::<N>(b, at) {
        Some(a) => *a,
        None => [0; N],
    }
}

// The `n` bytes at `at` of `b`, or `None` past its end.
#[inline(always)]
fn span(b: &[u8], at: i64, n: i64) -> Option<&[u8]> {
    b.get(usize::try_from(at).ok()?..)?.get(..usize::try_from(n).ok()?)
}

// Writes `v` at `at` of `b`, nothing past its end.
#[inline(always)]
fn put(b: &mut [u8], at: i64, v: &[u8]) {
    if let Ok(at) = usize::try_from(at) {
        if let Some(d) = b.get_mut(at..).and_then(|d| d.get_mut(..v.len())) {
            d.copy_from_slice(v);
        }
    }
}

// Writes `n` zeros at `at` of `b`, nothing past its end.
#[inline(always)]
fn zeros(b: &mut [u8], at: i64, n: i64) {
    if let (Ok(at), Ok(n)) = (usize::try_from(at), usize::try_from(n)) {
        if let Some(d) = b.get_mut(at..).and_then(|d| d.get_mut(..n)) {
            d.fill(0);
        }
    }
}
|}

(* The lines a module starts with: where it comes from, the lints it allows
   and the fewest bytes a record takes. *)
let header ~codec ~vec ~slots ~words =
  let needs =
    if vec then
      "//! it does, with its errors. It needs `core`, and `alloc` for the \
       lists of\n\
       //! its arrays and repeats, no unsafe code, and no input makes it panic."
    else
      "//! it does, with its errors. It needs nothing but `core`, no unsafe \
       code,\n\
       //! and no input makes it panic."
  in
  [
    Fmt.str
      "//! Generated by Wire_rust from the codec %s. Do not edit: generate it \
       again"
      (String.escaped codec);
    "//! when the codec changes.";
    "//!";
    "//! The module checks, reads, decodes and encodes the records of the \
     codec as";
    needs;
    "";
    "#![forbid(unsafe_code)]";
    "#![allow(dead_code, non_snake_case, non_camel_case_types, unused_parens, \
     unused_variables, unused_imports, unused_braces, unreachable_code, \
     clippy::all)]";
  ]
  @ (if slots then
       [
         "// An optional field that is always present overwrites its outputs' \
          absent";
         "// values, and one that never is leaves them.";
         "#![allow(unused_assignments, unused_mut)]";
       ]
     else [])
  @ (if words then
       [
         "// A field of 64 bits is compared as a [u64], with 0 too.";
         "#![allow(unused_comparisons)]";
       ]
     else [])
  @ if vec then [ ""; "extern crate alloc;"; "use alloc::vec::Vec;" ] else []

let size_const name n =
  let doc =
    if name = "fixed_size" then "The bytes every record takes."
    else "The fewest bytes a record takes."
  in
  [
    "";
    "/// " ^ doc;
    Fmt.str "pub const %s: usize = %d;" (String.uppercase_ascii name) n;
    "";
  ]

(* OCaml's shifts, which a walk calls where Rust's do not agree with them. *)
let shifts =
  {|// OCaml's [lsl] and [lsr] on the tagged integer [2a + 1], with the count
// taken modulo 64 as the machine does.
#[inline(always)]
fn lsl(a: i64, b: i64) -> i64 { (a << 1).wrapping_shl(b as u32) >> 1 }

#[inline(always)]
fn lsr(a: i64, b: i64) -> i64 {
    ((((a << 1) | 1) as u64).wrapping_shr(b as u32) as i64) >> 1
}
|}

(* The helpers of the walk that finds the error of a record a field holds. *)
let held =
  {|// Whether `e` is an end of input.
#[inline(always)]
fn is_eof(e: Error) -> bool {
    matches!(e.kind, Kind::UnexpectedEof { .. })
}

// `e`, found in the record the field `name` holds: its path starts there.
#[inline(always)]
fn within(name: &'static str, e: Error) -> Error {
    let mut p = Path::ROOT.push(name);
    for n in e.field.names() {
        p = p.push(n);
    }
    Error { field: p, ..e }
}

// `r`, but where a record of at least `expected` bytes at `at` has `got`
// bytes, fewer, an end of input in it is the record's.
#[inline(always)]
fn framed(at: i64, expected: i64, got: i64, r: Result<i64, Error>) -> Result<i64, Error> {
    match r {
        Err(e) if got < expected && is_eof(e) => Err(fail(
            at,
            Path::ROOT,
            Kind::UnexpectedEof { expected: pos(expected), got: pos(got) },
        )),
        r => r,
    }
}

|}

(* Where the records of a fold or a reduction lie in its buffer. *)
let records =
  "/// Where the records of a [`fold`] or a reduction lie in its buffer.\n\
   #[derive(Clone, Copy, Debug)]\n\
   pub enum Records<'r> {\n\
  \    /// Back to back from offset 0, each where the one before ends, up to\n\
  \    /// the end of the buffer.\n\
  \    BackToBack,\n\
  \    /// In slots of this many bytes, the `i`-th at `i * stride`, over the\n\
  \    /// whole slots of the buffer.\n\
  \    Slots(usize),\n\
  \    /// In frames, the `i`-th the `lens[i]` bytes at `offs[i]`.\n\
  \    Frames(&'r [usize], &'r [usize]),\n\
   }\n\n"

(* The answer of a check, [Check], and its [is_ok] and [get]. *)
let check =
  "/// The answer of a check: a view of the record, or none.\n\
   #[derive(Clone, Copy, Debug)]\n\
   pub struct Check<'a>(pub(crate) Option<View<'a>>);\n\n\
   impl<'a> Check<'a> {\n\
  \    /// Whether the check passed.\n\
  \    #[inline(always)]\n\
  \    pub fn is_ok(&self) -> bool {\n\
  \        self.0.is_some()\n\
  \    }\n\n\
  \    /// The view of the record the check passed.\n\
  \    ///\n\
  \    /// # Panics\n\
  \    ///\n\
  \    /// If the check failed: a refused record is input, test\n\
  \    /// [`Check::is_ok`] first.\n\
  \    #[inline(always)]\n\
  \    pub fn get(self) -> View<'a> {\n\
  \        match self.0 {\n\
  \            Some(v) => v,\n\
  \            None => failed(),\n\
  \        }\n\
  \    }\n\
   }\n\n\
   #[cold]\n\
   #[inline(never)]\n\
   fn failed() -> ! {\n\
  \    panic!(\"Check::get: the check failed\")\n\
   }\n\n"

(* The bytes of a field of constant size as the arrays a module answers,
   from the slices it reads: zeros where a slice is shorter, so no path
   panics. *)
let arrays =
  {|// The `N` bytes `s` starts with, copied, zeros where it is shorter.
#[inline(always)]
fn arr<const N: usize>(s: &[u8]) -> [u8; N] {
    match s.first_chunk::<N>() {
        Some(a) => *a,
        None => [0; N],
    }
}

// The `N` bytes `s` starts with, zeros where it is shorter.
#[inline(always)]
fn fix<const N: usize>(s: &[u8]) -> &[u8; N] {
    match s.first_chunk::<N>() {
        Some(a) => a,
        None => Zeros::<N>::BYTES,
    }
}

// The `N` bytes at `at` of `b` a view holds, zeros past its end: the check
// that made the view proved them.
#[inline(always)]
fn head<const N: usize>(b: &[u8], at: i64) -> &[u8; N] {
    match usize::try_from(at) {
        Ok(k) => fix::<N>(b.get(k..).unwrap_or(&[])),
        Err(_) => Zeros::<N>::BYTES,
    }
}

struct Zeros<const N: usize>;

impl<const N: usize> Zeros<N> {
    const BYTES: &'static [u8; N] = &[0; N];
}

|}
