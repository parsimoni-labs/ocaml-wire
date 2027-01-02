(* The members of the module Wire_rust writes for a codec: its check, views,
   values and errors, as the OCaml module has them. *)

open Wire
open Rust_src

(* The module of a plain header has the members of the OCaml module: its
   size, its check and view, an accessor per field and a setter per field no
   check reads, its record, its values and the error of the codec, with a
   field's original name in its path. *)
let test_shape () =
  let src = folded Schemas.checked in
  let has = has "checked" src in
  has "pub const FIXED_SIZE: usize = 5;";
  has "pub fn check(buf: &[u8], off: usize) -> Check<'_> {";
  has "pub fn is_ok(&self) -> bool {";
  has "pub fn get(self) -> View<'a> {";
  has "pub fn ttl(&self) -> u8 {";
  (* A field a check reads has no setter: [encode] writes it. *)
  Alcotest.(check bool)
    "no setter of a checked field" false
    (contains src "pub fn set_ttl");
  Alcotest.(check bool)
    "a setter of a field no check reads" true
    (contains (rs Schemas.ipv4)
       "pub fn set_ttl(buf: &mut [u8], at: usize, x: u8) -> Result<(), Error>");
  has "pub struct Record {";
  has "    pub version: u8,";
  has "pub fn validate(buf: &[u8], off: usize) -> Result<(), Error>";
  has "pub fn decode(buf: &[u8], off: usize) -> Result<Record, Error>";
  has "pub fn encode(r: &Record, buf: &mut [u8], off: usize)";
  has "pub fn size(r: &Record) -> Result<usize, Error>";
  has "impl core::error::Error for Error {}";
  has ".push(\"TTL\")";
  has "Kind::InvalidEnum { value: f5_proto, valid: &[";
  has "Kind::TrailingBytes(pos(((buf.len() as i64) - off)))";
  has "pub enum Records<'r> {";
  has "pub fn fold<A, F>(";
  has "F: FnMut(A, u8, u8, u16, u8, u8) -> A,";
  Alcotest.(check bool) "no visitor" false (contains src "trait Visitor");
  Alcotest.(check bool)
    "no fold without ~folds" false
    (contains (rs Schemas.checked) "pub fn fold");
  has "#![forbid(unsafe_code)]";
  Alcotest.(check bool) "no std" false (contains src "std::");
  Alcotest.(check bool) "no digest" false (contains src "DIGEST");
  Alcotest.(check bool)
    "no unsafe code" false
    (contains src "unsafe {" || contains src "unsafe fn");
  (* A [Record] literal names its fields, so [encode] writes what the
     labelled [write] of the OCaml module writes. *)
  Alcotest.(check bool) "no write" false (contains src "pub fn write(")

(* A codec of variable size checks a window, and has a module per record a
   field holds, whose view [sub_<field>] answers as a check and whose record
   the accessor of the field answers. *)
let test_variable () =
  let src = rs Packet_stack.capture in
  let has = has "capture" src in
  has "pub fn check(buf: &[u8], off: usize, len: usize) -> Check<'_> {";
  has "pub fn sub_ipv4(&self) -> captured_ipv4::Check<'a> {";
  has "pub fn ipv4(&self) -> Option<captured_ipv4::Record<'a>> {";
  has "match (*self).sub_ipv4().0 {";
  has "pub mod captured_ipv4 {";
  has
    "pub fn decode(buf: &[u8], off: usize, len: usize) -> Result<Record<'_>, \
     Error>";
  has "    pub ipv4: Option<captured_ipv4::Record<'a>>,"

(* A field that takes the rest of its bytes is what the walk's slice has
   left, checked for what the field holds, and one that ends at a zero byte
   ends at the first the slice has. Its accessor borrows the buffer, to its
   end or to that of the region around the field; a record that ends where
   its region does is decoded in that region. *)
let test_tails () =
  let src = rs Schemas.tails in
  let has = has "tails" src in
  has "pub fn name(&self) -> &'a [u8] {";
  has "pub fn pad(&self) -> &'a [u8] {";
  has "    pub name: &'a [u8],";
  has "    pub rest: &'a [u8],";
  let check = Rust_src.has "check_" (section src "fn check_(") in
  check ".iter().position(|&b| b == 0)";
  check ".iter().all(|&b| b == 0)";
  (* A view stops at the end of its window, and the view of a record it
     holds at the end of the region around that record. A view holds the
     bytes at constant offsets its check proved, its head. *)
  has "Some(View { buf: buf, off: c, head: head(buf, c), stop: (off + len) })";
  has
    "Some(tails_body::View { buf: buf, off: ((*self).off + e), head: head(buf, \
     ((*self).off + e)), stop: (((*self).off + e) + (e_1 - e)) })";
  has "let body = match v.sub_body().0 {";
  has "match tails_body::of_view(s) {";
  has "Kind::MissingTerminator";
  has "Kind::NonZeroPadding"

(* A map is read as its value on the wire, but a [bit], which is the [bool]
   it decodes to and is written as 1 or 0; the bound of a lookup and the
   cases of variants are checks of the wire value. *)
let test_unnamed_maps () =
  let src = folded Schemas.flags in
  let has = has "flags" src in
  has "pub fn ack(&self) -> bool {";
  has "pub fn kind(&self) -> u8 {";
  has "pub fn code(&self) -> u8 {";
  has "    pub wide: bool,";
  has "    pub code: u8,";
  has "pub fn set_on(buf: &mut [u8], at: usize, x: bool) -> Result<(), Error>";
  has "(if x { 1i64 } else { 0i64 }) as u8;";
  has "Kind::InvalidTag(";
  has "F: FnMut(A, bool, bool, u8, bool, bool, u8) -> A,";
  Rust_src.has "unmapped" (rs Schemas.mapped) "pub fn len(&self) -> u16 {"

(* An optional field with a default answers its value or its default, in the
   accessor, the record and the fold, and has no presence of its own. *)
let test_defaults () =
  let src = folded Schemas.defaults in
  let has = has "defaults" src in
  has "pub fn small(&self) -> u8 {";
  has "(51966i64 as u16)";
  has "pub fn on(&self) -> bool {";
  has "    pub wide: u16,";
  has "F: FnMut(A, u8, u8, u16, bool) -> A,";
  Alcotest.(check bool)
    "no presence" false
    (Rust_src.contains src "fn small_present")

(* An array and a repeat answer the [Vec] of their elements, [alloc]'s, a
   record's each its [View]; the check tests that a repeat of elements of
   two bytes or more is a whole number of them, and runs each element's
   checks over the chunks of exactly its bytes, those of the arrays it holds
   among them. A record that holds a list is no [Copy]. *)
let test_elems () =
  let src = rs Schemas.elems in
  let has = has "elems" src in
  has "extern crate alloc;\nuse alloc::vec::Vec;";
  has "pub fn words(&self) -> Vec<u16> {";
  has "pub fn colours(&self) -> Vec<u8> {";
  has "pub fn points(&self) -> Vec<elems_point::View<'a>> {";
  has "    pub points: Vec<elems_point::Record>,";
  has "elems_point::of_view(e)";
  has "#[derive(Clone, Debug, PartialEq, Eq, Hash)]\npub struct Record {";
  has "    use super::*;";
  let check = Rust_src.has "check_" (section src "fn check_(") in
  check " % 3i64) != 0i64) { (-1i64) }";
  check " = rd::<1>(r, ";
  check " = rd::<3>(r, ";
  (* An element that holds arrays answers each as the [Vec] of its elements,
     and the check of each element checks the elements of its arrays. *)
  let src = rs Schemas.elems_nested in
  let has = Rust_src.has "elements that hold arrays" src in
  has "pub fn rows(&self) -> Vec<elems_row::View<'a>> {";
  has "pub fn levels(&self) -> Vec<super::elems_level::View<'a>> {";
  has "pub fn hues(&self) -> Vec<u8> {";
  has "Path::ROOT.push(\"extra\").push(\"hues\"), Kind::InvalidEnum { value: "

(* A byte array whose bytes have a condition is checked byte by byte, in the
   walk, the accessor and the encoder, and its first byte that breaks it is
   the codec's error; in an element, by the check of each element. *)
let test_bytes_where () =
  let c =
    Codec.make "Printable" Fun.id
      Codec.
        [
          Field.make "w"
            (byte_array_where ~size:(int 3) ~per_byte:(fun b ->
                 Expr.(b >= int 32)))
          $ Fun.id;
        ]
  in
  let src = rs c in
  let has = has "printable" src in
  has "pub fn w(&self) -> &'a [u8] {";
  has "if (b1_w >= 32i64) { i = (i + 1i64) } else { ok = false };";
  has "Predicate::PerByte";
  let src = rs Schemas.elems_where in
  let has = Rust_src.has "elements" src in
  has "pub fn names(&self) -> Vec<elems_name::View<'a>> {";
  has
    "Path::ROOT.push(\"names\").push(\"name\"), Kind::ConstraintFailed { \
     which: Predicate::PerByte"

(* A casetype or a union answers an enum of the views of its cases, in a
   module of its own with the enum of their values, and its tag no case has
   is the codec's error. The enum's case names name the cases of a tag that is
   an enum, CamelCase, [Default] the default, which carries the tag. *)
let test_cases () =
  let src = rs ~fold:[ "kind"; "body.case_1"; "last" ] Schemas.cases in
  let has = has "cases" src in
  has "pub mod body {";
  has "pub enum View<'a> {";
  has "Case1(u16),";
  has "Case2(super::elems_point::View<'a>),";
  has "Case3,";
  has "Default(u8, u8),";
  has "pub enum Record {";
  has "Case2(super::elems_point::Record),";
  has "pub fn body(&self) -> Option<body::View<'a>> {";
  has "pub fn mode(&self) -> Option<mode::View> {";
  has "Off(u8),";
  has "On(u16),";
  has "pub fn extra(&self) -> Option<extra::View> {";
  has "Default(u8, u32),";
  has "    pub body: body::Record,";
  has "Kind::InvalidTag(";
  has "F: FnMut(A, u8, Option<u16>, u8) -> A,"

(* A case of bytes is typed as a field of bytes is: borrowed, as an array
   where its size is a literal, and the array itself in the value of a
   [byte_array] of a literal size. *)
let test_case_bytes () =
  let literals = has "literals" (rs Schemas.literals) in
  literals "pub enum View<'a> {\n        Case1(&'a [u8; 3]),";
  literals "Case2(&'a [u8; 2]),";
  literals "Default(u8, &'a [u8; 1]),";
  literals "pub enum Record<'a> {\n        Case1([u8; 3]),";
  literals "Default(u8, [u8; 1]),";
  literals "    pub body: body::Record<'a>,";
  (* A [sizeof] is no literal: borrowed in the value too. *)
  literals "Case1(&'a [u8; 4]),\n        Default(u8, &'a [u8]),";
  literals "    pub pad: pad::Record<'a>,";
  let texts = has "texts" (rs Schemas.texts) in
  texts "pub enum View<'a> {\n        Case1(&'a [u8]),";
  texts "pub enum Record<'a> {\n        Case1(&'a [u8]),";
  let sized_by = has "sized_by" (rs Schemas.sized_by) in
  sized_by "Default(u8, &'a [u8]),";
  sized_by "(*self).i1_n"

(* A codec's inputs follow [off] and [len] in each function that checks,
   decodes or encodes, in the carriers of their types, and the view holds
   them; an output is an accessor of the view, and the check fails where the
   action does, with the codec's error. No setter writes the field the action
   reads. *)
let test_params () =
  let src = rs Schemas.params in
  let has = has "params" src in
  has
    "pub fn check(buf: &[u8], off: usize, len: usize, n: u8, total: u16) -> \
     Check<'_> {";
  has "pub fn validate(buf: &[u8], off: usize, len: usize, n: u8, total: u16)";
  has "pub fn decode(buf: &[u8], off: usize, len: usize, n: u8, total: u16)";
  has "buf: &mut [u8], off: usize, n: u8, total: u16) -> Result<(), Error> {";
  has ", n: u8, total: u16) -> Result<usize, Error> {";
  has "    pub(crate) i2_n: i64,\n    pub(crate) i3_total: i64,\n}";
  has "pub fn score(&self) -> u16 {";
  has "Predicate::Action";
  Alcotest.(check bool)
    "no setter of a field an action reads" false
    (contains src "pub fn set_kind")

(* A field name reaches the generated code as a Rust string literal, which
   OCaml's escapes are not. *)
let test_literals () =
  let c =
    Codec.make "C" Fun.id
      Codec.
        [
          Field.make "a\"b\\c\nd" uint8 ~where:(fun self ->
              Expr.(Field.ref self > int 0))
          $ Fun.id;
        ]
  in
  has "escaped" (rs c) ".push(\"a\\\"b\\\\c\\x0ad\")"

let suite =
  ( "rust_module",
    [
      Alcotest.test_case "module shape" `Quick test_shape;
      Alcotest.test_case "variable size" `Quick test_variable;
      Alcotest.test_case "fields to the end and to a zero byte" `Quick
        test_tails;
      Alcotest.test_case "maps ~maps does not name" `Quick test_unnamed_maps;
      Alcotest.test_case "optional fields with a default" `Quick test_defaults;
      Alcotest.test_case "arrays and repeats" `Quick test_elems;
      Alcotest.test_case "bytes that each pass a condition" `Quick
        test_bytes_where;
      Alcotest.test_case "casetypes and unions" `Quick test_cases;
      Alcotest.test_case "cases of bytes" `Quick test_case_bytes;
      Alcotest.test_case "parameters and an action" `Quick test_params;
      Alcotest.test_case "string literals" `Quick test_literals;
    ] )
