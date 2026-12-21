(** Codecs the generator tests run against, each with its constructor. *)

open Wire

type ipv4 =
  UInt8.t
  * UInt8.t
  * UInt16.t
  * UInt16.t
  * UInt16.t
  * UInt8.t
  * UInt8.t
  * UInt16.t
  * SInt32.t
  * UInt32.t

val ipv4_make :
  UInt8.t ->
  UInt8.t ->
  UInt16.t ->
  UInt16.t ->
  UInt16.t ->
  UInt8.t ->
  UInt8.t ->
  UInt16.t ->
  SInt32.t ->
  UInt32.t ->
  ipv4
(** [ipv4_make] builds an IPv4 header from its ten fields. *)

val ipv4 : ipv4 Codec.t
(** [ipv4] is a plain IPv4 header. *)

type checked = int * int * UInt16.t * UInt8.t * UInt8.t

val checked_make : int -> int -> UInt16.t -> UInt8.t -> UInt8.t -> checked
(** [checked_make] builds a {!checked} record. *)

val checked_ihl : int Field.t
(** [checked_ihl] is the IHL of {!val-checked}. *)

val checked_len : UInt16.t Field.t
(** [checked_len] is the length of {!val-checked}, at least four times its IHL.
*)

val checked_ttl : UInt8.t Field.t
(** [checked_ttl] is the TTL of {!val-checked}, positive. *)

val lanes_stats : (int * ((int * int) * (int * (bool * bool)))) Reduce.t
(** [lanes_stats] reduces {!val-lanes} with every combiner and a [previous] of
    two fields, each an expression the SIMD lanes take. *)

val lanes_byte : (int * ((int * int) * (bool * bool))) Reduce.t
(** [lanes_byte] reduces the byte [C] of {!val-lanes} with every combiner but
    the sum, each an expression 8-bit SIMD lanes take, a [previous] among them.
*)

val lanes_nibbles : (int * (int * (int * bool))) Reduce.t
(** [lanes_nibbles] reduces the two 4-bit fields of the first byte of
    {!val-lanes}, through a sum past a byte and a [previous] of their sum, in
    8-bit SIMD lanes. *)

val lanes_wraps : int Reduce.t
(** [lanes_wraps] is a sum over the byte [C] of {!val-lanes} that passes the
    63-bit [int] after four records. *)

val lanes_hash : int Reduce.t
(** [lanes_hash] is the FNV-1a hash of the byte [C] of {!val-lanes}, a fold,
    which no SIMD lanes take. *)

val checked_hash : (int * (int * int)) Reduce.t
(** [checked_hash] reduces {!val-checked} with two folds, the FNV-1a hash of its
    length and TTL and one over every other operation a step takes, around a
    count. *)

val checked_stats : (int * ((int * int) * (int * (bool * bool)))) Reduce.t
(** [checked_stats] reduces {!val-checked}: the records whose TTL is not one
    past the record's before, the sum of the lengths past the header, the least
    TTL, the greatest length of the record before, whether a TTL is 64, whether
    every IHL is at least 5. *)

val checked : checked Codec.t
(** [checked] has bitfields, field constraints, a closed enum and a [where]
    clause. *)

type where_bits = int * int * UInt16.t

val where_bits : where_bits Codec.t
(** [where_bits] has a [where] clause over its first bitfield and a constraint
    on the second bitfield of the same word. *)

type cut_sub = UInt16.t * UInt16.t * UInt16.t
type 'a cut = UInt8.t * string * 'a

val cut_plain : cut_sub cut Codec.t
(** [cut_plain] is a length [N], [N] bytes, then a record of three [uint16be]
    whose second is at least 8. *)

val cut_gated : cut_sub option cut Codec.t
(** [cut_gated] is {!cut_plain} with the record present when [N] is 0. *)

val cut_region : cut_sub cut Codec.t
(** [cut_region] is {!cut_plain} with the record in a region of at most [N + 4]
    bytes. *)

type mixed =
  UInt16.t * SInt16.t * SInt8.t * SInt16.t * UInt32.t * SInt32.t * int * int

val mixed_make :
  UInt16.t ->
  SInt16.t ->
  SInt8.t ->
  SInt16.t ->
  UInt32.t ->
  SInt32.t ->
  int ->
  int ->
  mixed
(** [mixed_make] builds a {!mixed} record. *)

val mixed : mixed Codec.t
(** [mixed] has little-endian and signed integers and 16-bit bitfields. *)

type small = UInt8.t * UInt16.t
(** A {!small} record. *)

val small_make : UInt8.t -> UInt16.t -> small
(** [small_make] builds a {!small} record. *)

val small : small Codec.t
(** [small] is narrower than one 64-bit word. Its fields are named [Type] and
    [local_], a keyword of OCaml and one of OxCaml, so the code written for the
    default target escapes both and compiles on either compiler. *)

type tail = UInt8.t * UInt8.t * UInt8.t * UInt8.t * UInt32.t * UInt8.t * UInt8.t
(** A {!tail} record. *)

val tail_make :
  UInt8.t ->
  UInt8.t ->
  UInt8.t ->
  UInt8.t ->
  UInt32.t ->
  UInt8.t ->
  UInt8.t ->
  tail
(** [tail_make] builds a {!tail} record. *)

val tail : tail Codec.t
(** [tail] is ten bytes with two enums at bytes 2 and 3. Both the 64-bit word at
    byte 0 and the last one, at byte 2, hold them, so their check reads the
    first word only, as at the end of an OUCH Enter Order. *)

type lanes = int * int * UInt8.t * int * int * int * int
(** A {!lanes} record. *)

val lanes_make : int -> int -> UInt8.t -> int -> int -> int -> int -> lanes
(** [lanes_make] builds a {!lanes} record. *)

val lanes : lanes Codec.t
(** [lanes] is 4 bytes whose fields each sit in one byte: two 4-bit fields of a
    byte, a byte, and four bitfields of a big-endian 16-bit word. The OxCaml
    target with [~simd:true] reads and writes four of them in one NEON register.
*)

type eth = string * string * UInt16.t
(** An Ethernet header: destination, source and EtherType. *)

val eth_make : string -> string -> UInt16.t -> eth
(** [eth_make] builds an Ethernet header. *)

val eth : eth Codec.t
(** [eth] has fixed byte arrays. *)

val variable_make : UInt8.t -> string -> UInt8.t * string
(** [variable_make] builds a {!variable} record. *)

val variable : (UInt8.t * string) Codec.t
(** [variable] has a byte array sized by a field, which the generator does not
    specialise. *)

val ipv4_frag : (UInt16.t, ipv4) Codec.field
(** [ipv4_frag] is a field of {!val-ipv4}. *)

val ipv4_proto : (UInt8.t, ipv4) Codec.field
(** [ipv4_proto] is a field of {!val-ipv4}. *)

val ipv4_src : (SInt32.t, ipv4) Codec.field
(** [ipv4_src] is a field of {!val-ipv4}. *)

val ipv4_dst : (UInt32.t, ipv4) Codec.field
(** [ipv4_dst] is a field of {!val-ipv4}. *)

val mixed_b : (SInt16.t, mixed) Codec.field
(** [mixed_b] is a field of {!val-mixed}. *)

val mixed_e : (UInt32.t, mixed) Codec.field
(** [mixed_e] is a field of {!val-mixed}. *)

val mixed_f : (SInt32.t, mixed) Codec.field
(** [mixed_f] is a field of {!val-mixed}. *)

val mixed_h : (int, mixed) Codec.field
(** [mixed_h] is a field of {!val-mixed}. *)

val eth_src : (string, string * string * UInt16.t) Codec.field
(** [eth_src] is a field of {!val-eth}. *)

val checked_proto : (UInt8.t, checked) Codec.field
(** [checked_proto] is the closed enum of {!val-checked}. *)

type wide = int * int * int * int * int * int

val wide_make : int -> int -> int -> int -> int -> int -> wide
(** [wide_make] builds a {!wide} record. *)

val wide : wide Codec.t
(** [wide] has 32-bit bitfield words in both byte orders. *)

val u16be_int : int typ
(** [u16be_int] is a big-endian 16-bit integer viewed as an [int]. *)

val i32be_int : int32 typ
(** [i32be_int] is a big-endian 32-bit integer viewed as an [int32]. *)

val proto_lookup : [ `Icmp | `Tcp | `Udp ] typ
(** [proto_lookup] is a byte read as an index into three cases. *)

val flag_bit : bool typ
(** [flag_bit] is a one-bit field viewed as a [bool]. *)

type mapped = int * int32 * [ `Icmp | `Tcp | `Udp ] * bool * int

val mapped_make :
  int -> int32 -> [ `Icmp | `Tcp | `Udp ] -> bool -> int -> mapped
(** [mapped_make] builds a {!mapped} record. *)

val mapped_len : (int, mapped) Codec.field
(** [mapped_len] is the mapped 16-bit field of {!val-mapped}. *)

val mapped_proto : ([ `Icmp | `Tcp | `Udp ], mapped) Codec.field
(** [mapped_proto] is the lookup of {!val-mapped}, a byte indexing three
    protocols. *)

val mapped_rest : (int, mapped) Codec.field
(** [mapped_rest] is the 7-bit field of {!val-mapped}, in the byte it shares
    with the flag. *)

val mapped : mapped Codec.t
(** [mapped] has every field under a map: over 16- and 32-bit integers, a lookup
    with an index bound, and a bitfield. *)

val raising_kind : int typ
(** [raising_kind] is a byte viewed as an [int], whose decoder raises [Failure]
    on [0xff], a value the codec's check accepts. *)

type kind_sized = {
  kind : int;
  body : string;
  proto : [ `Icmp | `Tcp | `Udp ];
  addr : int32;
  port : int;
}

val kind_sized : kind_sized Codec.t
(** [kind_sized] is a byte under {!raising_kind}, a length and the bytes it
    counts, then a lookup, a 32-bit and a 16-bit integer under maps, at places
    the length moves. *)

type mapped_inner = { code : [ `Icmp | `Tcp | `Udp ]; port : int }

val mapped_inner : mapped_inner Codec.t
(** [mapped_inner] is a lookup and a 16-bit integer under a map. *)

type mapped_held = { on : UInt8.t; opt : int option; inner : mapped_inner }

val mapped_held : mapped_held Codec.t
(** [mapped_held] is a byte, an optional byte under {!raising_kind} present
    where the first is [1], then a {!mapped_inner}. *)

type msg =
  [ `Port of int
  | `Addr of int32
  | `Proto of [ `Icmp | `Tcp | `Udp ]
  | `Other of UInt8.t * int ]

type mapped_cases = { tag : UInt8.t; msg : msg; rest : string }

val mapped_cases : mapped_cases Codec.t
(** [mapped_cases] is a byte, a union on it whose bodies are under maps: a
    16-bit and a 32-bit integer for 1 and 2, a lookup for 3, and a byte under
    {!raising_kind} for any other tag; then a length and the bytes it counts. *)

val shifted : int typ
(** [shifted] is a byte viewed as an [int] 100 above it. *)

type tagged = [ `A of UInt8.t | `D of int * int ]
type mapped_tags = { kind : int; alt : tagged; own : tagged }

val mapped_tags : mapped_tags Codec.t
(** [mapped_tags] is a byte under {!shifted}, a union on it, a byte for 101 and
    a byte under {!raising_kind} for any other, then a casetype of a tag under
    {!shifted}, a byte for 101 and a 16-bit integer under a map for any other
    tag. *)

val folded : int typ
(** [folded] is a byte viewed as an [int] that reads both [1] and [2] as [1],
    and whose decoder raises [Failure] on [0xff]. *)

type by_length = [ `S of string | `T of int * string ]
type folded_tags = { opened : tagged; closed : tagged; sized : by_length }

val folded_tags : folded_tags Codec.t
(** [folded_tags] is three casetypes of a tag under {!folded}: a byte for [1]
    and a 16-bit integer under a map for any other tag; a byte for [1] and a
    16-bit integer under a map for [3], and no default; then a length and, after
    the third's tag, as many bytes for [1] and for any other tag. *)

type wide_tag =
  | Hi of UInt8.t
  | Lo of UInt16.t
  | Unclaimed of UInt64.t * UInt8.t

type signed_tag = Least of UInt8.t | Minus_one of UInt16.t | Seven
type wide_tags = { wide : wide_tag; signed : signed_tag; last : UInt8.t }

val wide_tags : wide_tags Codec.t
(** [wide_tags] is two casetypes whose case tags the native int does not hold:
    on a little-endian [int64] tag, a byte for its least value, a 16-bit integer
    for [-1], nothing for [7], and no default; on a big-endian [uint64] tag, a
    byte for [2^63 + 1], a 16-bit integer for [1], whose low 63 bits [2^63 + 1]
    shares, and a byte for any other tag; then a byte. *)

type mapped_elems_inner = { ports : int list }

val mapped_elems_inner : mapped_elems_inner Codec.t
(** [mapped_elems_inner] is a count and as many 16-bit integers under a map. *)

type mapped_elems = {
  addrs : int32 list;
  protos : [ `Icmp | `Tcp | `Udp ] list;
  kinds : int list;
  inner : mapped_elems_inner;
}

val mapped_elems : mapped_elems Codec.t
(** [mapped_elems] is a count, as many 32-bit integers under a map and lookups,
    as many bytes under {!raising_kind} in a repeat, then a
    {!mapped_elems_inner}. *)

type flags = {
  ack : bool;
  syn : bool;
  kind : [ `A | `B | `C ];
  on : bool;
  wide : bool;
  code : char;
}
(** A {!val-flags} record. *)

val flags_ack : (bool, flags) Codec.field
(** [flags_ack] is the field {!field-ack} of {!val-flags}. *)

val flags_kind : ([ `A | `B | `C ], flags) Codec.field
(** [flags_kind] is the field {!field-kind} of {!val-flags}. *)

val flags_code : (char, flags) Codec.field
(** [flags_code] is the field {!field-code} of {!val-flags}. *)

val flags : flags Codec.t
(** [flags] has a field under each map a generator writes out with no [~maps]: a
    [bit] over a bit, over seven bits, over a byte and over a signed big-endian
    16-bit integer, [variants] of three cases and a [lookup] of three
    characters. *)

type defaults = { kind : UInt8.t; small : UInt8.t; wide : UInt16.t; on : bool }
(** A {!val-defaults} record. *)

val defaults : defaults Codec.t
(** [defaults] is a kind, then three optional fields with a default: a byte that
    defaults to [42] and is present, a big-endian 16-bit integer that defaults
    to [0xCAFE], whose bytes are on the wire either way and whose value is
    theirs where bit 1 of the kind is set, and a [bit] that defaults to [false]
    and is present. *)

type signed = SInt8.t * SInt16.t

val signed_make : SInt8.t -> SInt16.t -> signed
(** [signed_make] builds a {!signed} record. *)

val signed : signed Codec.t
(** [signed] refines signed fields against negative literals. *)

type packed = {
  a : SInt8.t;
  b : UInt8.t;
  c : SInt16.t;
  d : UInt16.t;
  e : int;
  f : SInt32.t;
  g : SInt8.t;
  h : UInt8.t;
  i : SInt16.t;
  j : UInt16.t;
  k : SInt8.t;
  l : UInt8.t;
}

val packed_make :
  SInt8.t ->
  UInt8.t ->
  SInt16.t ->
  UInt16.t ->
  int ->
  SInt32.t ->
  SInt8.t ->
  UInt8.t ->
  SInt16.t ->
  UInt16.t ->
  SInt8.t ->
  UInt8.t ->
  packed
(** [packed_make] builds a {!packed} record. *)

val packed : packed Codec.t
(** [packed] has runs of adjacent fields that fill 8 bytes in little-endian
    order, then 8 in big-endian order, then 4, with signed fields inside each
    run, and a field after them. *)

type refined = int * int * UInt8.t * UInt8.t

val refined_make : int -> int -> UInt8.t -> UInt8.t -> refined
(** [refined_make] builds a {!refined} record. *)

val refined : refined Codec.t
(** [refined] has checks that fail together: a refinement over an enum, an enum
    over a refinement, and a constrained bitfield after the first of its word,
    so its errors say in which order the codec runs them. *)

type overflow = UInt32.t * int * int * UInt32.t * UInt32.t

val overflow_make : UInt32.t -> int -> int -> UInt32.t -> UInt32.t -> overflow
(** [overflow_make] builds an {!overflow} record. *)

val overflow : overflow Codec.t
(** [overflow] has field constraints and a [where] clause whose arithmetic
    overflows the native int on some inputs. *)

type remainder = UInt16.t * UInt32.t * int * int

val remainder_make : UInt16.t -> UInt32.t -> int -> int -> remainder
(** [remainder_make] builds a {!remainder} record. *)

val remainder : remainder Codec.t
(** [remainder] has constraints on remainders by constants: of a field, of a sum
    past the native int, and of a sum of two bitfields of one word. *)

type sized = UInt32.t * Bytesrw.Bytes.Slice.t option * UInt8.t

val sized : sized Codec.t
(** [sized] has an optional slice whose condition and size overflow the native
    int for a large [n]. *)

val sized_body : (Bytesrw.Bytes.Slice.t option, sized) Codec.field
(** [sized_body] is the optional slice of {!sized}. *)

type skipped = UInt32.t * UInt8.t * UInt8.t option * UInt8.t option

val skipped : skipped Codec.t
(** [skipped] has two optional fields whose conditions exclude each other,
    [x = 4] and [n * n > 0 && x = 3]: when the first holds, the second is false,
    but the codec still evaluates [n * n], which overflows the native int for a
    large [n]. *)

val skipped_a : (UInt8.t option, skipped) Codec.field
(** [skipped_a] is the optional field [a] of {!skipped}. *)

val skipped_b : (UInt8.t option, skipped) Codec.field
(** [skipped_b] is the optional field [b] of {!skipped}. *)

type huge = UInt8.t * Bytesrw.Bytes.Slice.t * UInt8.t

val huge : huge Codec.t
(** [huge] is a byte [Flag], a byte slice of [0xFFFF_FFFF - 8] bytes, then a
    byte [Tail], three fields of constant size. *)

type deep = { inner : deep option; big : Bytesrw.Bytes.Slice.t }
type deep_top = { body : deep; tail : UInt8.t }

val deep : int -> int -> deep_top Codec.t
(** [deep depth big] is [depth + 1] variable-size codecs nested in each other,
    each ending with a slice of [big] bytes, then a byte {!field-tail}. The
    innermost starts with a byte [len] and a slice of [len] bytes, so the
    constant offset of {!field-tail} after it is about [depth * big]. *)

val gated : int -> unit Codec.t
(** [gated n] has [n] optional fields, each present when the tag before it is 1.
*)

val nested : int -> unit Codec.t
(** [nested n] nests [n] records, each optional in the one around it and
    followed by a field. *)

type shared = {
  a : UInt8.t;
  b : UInt8.t;
  c : UInt8.t;
  x : UInt8.t option;
  y : UInt8.t option;
  z : UInt8.t option;
}
(** A {!val-shared} record. *)

val shared : shared Codec.t
(** [shared] has three optional fields whose conditions exclude each other,
    [a = 1 && b = 1], [a = 2 && b = 1] and [c = 1 && b = 2], so the decision
    tree reaches the test of the third from two paths. *)

type stacked = UInt16.t * UInt16.t * checked option
(** A {!val-stacked} record. *)

val stacked : stacked Codec.t
(** [stacked] is a kind and flags, then a {!val-checked} record when the kind is
    [0x0800], as Ethernet carries IPv4. One 64-bit word holds the kind and the
    fields of the record after it. *)

type tails_body = UInt8.t * string
(** A {!val-tails_body} record: its kind and the rest of its bytes. *)

type tails = {
  tag : UInt8.t;
  size : UInt8.t;
  name : string;
  body : tails_body;
  note : string option;
  pad : string;
}
(** A {!val-tails} record. *)

val tails_body : tails_body Codec.t
(** [tails_body] is a byte, then every byte its window has left. *)

val tails_name : (string, tails) Codec.field
(** [tails_name] is the field {!field-name} of {!val-tails}. *)

val tails_pad : (string, tails) Codec.field
(** [tails_pad] is the field {!field-pad} of {!val-tails}. *)

val tails_rest : (string, tails_body) Codec.field
(** [tails_rest] is the last field of {!val-tails_body}. *)

val tails_text : (string, string) Codec.field
(** [tails_text] is the field of the record {!field-note} holds. *)

val tails_body_field : (tails_body, tails) Codec.field
(** [tails_body_field] is the field {!field-body} of {!val-tails}. *)

val tails_note_field : (string option, tails) Codec.field
(** [tails_note_field] is the field {!field-note} of {!val-tails}. *)

val tails : tails Codec.t
(** [tails] has the fields that take the rest of their bytes or end at a zero
    byte: a name of at most 4 bytes that a zero byte ends, a region of [len]
    bytes holding a {!val-tails_body}, whose last field takes what the region
    has left, a string a zero byte ends when the low bit of {!field-tag} is set,
    and zeros to the end. *)

type elems_point = UInt8.t * UInt16.t
(** A {!val-elems_point} record. *)

type elems = {
  count : UInt8.t;
  pairs : UInt8.t;
  words : UInt16.t list;
  colours : UInt8.t list;
  points : elems_point list;
  levels : UInt8.t list;
  last : UInt8.t;
}
(** An {!val-elems} record. *)

val elems_point : elems_point Codec.t
(** [elems_point] is a byte, then a big-endian 16-bit integer below 1000. *)

val elems_words : (UInt16.t list, elems) Codec.field
(** [elems_words] is the field {!field-words} of {!val-elems}. *)

val elems_colours : (UInt8.t list, elems) Codec.field
(** [elems_colours] is the field {!field-colours} of {!val-elems}. *)

val elems_points : (elems_point list, elems) Codec.field
(** [elems_points] is the field {!field-points} of {!val-elems}. *)

val elems_levels : (UInt8.t list, elems) Codec.field
(** [elems_levels] is the field {!field-levels} of {!val-elems}. *)

val elems : elems Codec.t
(** [elems] has arrays and repeats: three big-endian 16-bit integers, colours of
    a closed enum of a byte over the bytes {!field-count} gives,
    {!val-elems_point} records over the bytes {!field-pairs} gives, which need
    not be a whole number of them, and two records of a byte between 10 and 100.
*)

type elems_name = UInt8.t * string
(** A {!val-elems_name} record. *)

type elems_where = {
  named : UInt8.t;
  names : elems_name list;
  more : elems_name list;
  closing : UInt8.t;
}
(** An {!val-elems_where} record. *)

val elems_name : elems_name Codec.t
(** [elems_name] is three bytes each printable ASCII, then a byte. *)

val elems_where_names : (elems_name list, elems_where) Codec.field
(** [elems_where_names] is the field {!field-names} of {!val-elems_where}. *)

val elems_where_more : (elems_name list, elems_where) Codec.field
(** [elems_where_more] is the field {!field-more} of {!val-elems_where}. *)

val elems_where : elems_where Codec.t
(** [elems_where] has elements that hold a [byte_array_where]: two
    {!val-elems_name} records, then {!val-elems_name} records over the bytes
    {!field-named} gives, which need not be a whole number of them. *)

type elems_row = {
  tag : UInt8.t;
  levels : UInt8.t list;
  hues : UInt8.t list;
  spots : elems_point list;
}
(** An {!val-elems_row} record. *)

type elems_nested = {
  rowed : UInt8.t;
  rows : elems_row list;
  extra : elems_row list;
  final : UInt8.t;
}
(** An {!val-elems_nested} record. *)

val elems_row_levels : (UInt8.t list, elems_row) Codec.field
(** [elems_row_levels] is the field {!field-levels} of {!val-elems_row}. *)

val elems_row : elems_row Codec.t
(** [elems_row] is a byte, then arrays: two records of a byte between 10 and
    100, two colours of a closed enum of a byte, and one {!val-elems_point}. *)

val elems_nested_rows : (elems_row list, elems_nested) Codec.field
(** [elems_nested_rows] is the field {!field-rows} of {!val-elems_nested}. *)

val elems_nested_extra : (elems_row list, elems_nested) Codec.field
(** [elems_nested_extra] is the field {!field-extra} of {!val-elems_nested}. *)

val elems_nested : elems_nested Codec.t
(** [elems_nested] has elements that hold arrays: two {!val-elems_row} records,
    then {!val-elems_row} records over the bytes {!field-rowed} gives, which
    need not be a whole number of them. *)

(** A {!val-cases_body} value. *)
type cases_body =
  | Short of UInt16.t
  | Point of elems_point
  | Stop
  | Other of UInt8.t * UInt8.t

(** A {!val-cases_mode} value. *)
type cases_mode = Off of UInt8.t | On of UInt16.t

(** A {!val-cases_extra} value. *)
type cases_extra =
  | Small of UInt8.t
  | Wide of UInt16.t
  | Unknown of UInt8.t * UInt32.t

type cases = {
  kind : UInt8.t;
  body : cases_body;
  mode : cases_mode;
  extra : cases_extra;
  last : UInt8.t;
}
(** A {!val-cases} record. *)

val cases_body : (cases_body, cases) Codec.field
(** [cases_body] is a casetype of a byte tag: a big-endian 16-bit integer for 1,
    an {!val-elems_point} for 2, nothing for 3, and a byte for any other tag. *)

val cases_mode : (cases_mode, cases) Codec.field
(** [cases_mode] is a casetype of a closed enum of a byte, {!constructor-Off}
    (0), {!constructor-On} (1) and [Auto] (2), with no default: a byte for
    {!constructor-Off}, a big-endian 16-bit integer for {!constructor-On}, and
    none for [Auto], which the check refuses. *)

val cases_extra : (cases_extra, cases) Codec.field
(** [cases_extra] is a union on {!field-kind}: a byte for 1, a big-endian 16-bit
    integer for 2, and a big-endian 32-bit integer for any other. *)

val cases : cases Codec.t
(** [cases] is a byte {!field-kind}, {!val-cases_body}, {!val-cases_mode},
    {!val-cases_extra} and a byte. *)

(** A {!val-late_body} value. *)
type late_body =
  | Word of UInt16.t
  | Spot of elems_point
  | Duo of string
  | Spare of UInt8.t * UInt8.t

(** A {!val-late_extra} value. *)
type late_extra = Byte of UInt8.t | Remains of UInt8.t * UInt16.t

type late = {
  length : UInt8.t;
  data : string;
  body : late_body;
  extra : late_extra;
  last : UInt8.t;
}
(** A {!val-late} record. *)

val late_body : (late_body, late) Codec.field
(** [late_body] is a casetype of a byte tag: a big-endian 16-bit integer for 1,
    an {!val-elems_point} for 2, two bytes for 3, and a byte for any other tag.
*)

val late_extra : (late_extra, late) Codec.field
(** [late_extra] is a union on {!field-length}: a byte for 1, and a big-endian
    16-bit integer for any other. *)

val late_last : (UInt8.t, late) Codec.field
(** [late_last] is the byte that ends a {!val-late} record. *)

val late : late Codec.t
(** [late] is a byte {!field-length}, as many bytes, {!val-late_body},
    {!val-late_extra} and {!val-late_last}: the cases sit after a field of
    variable size, each of them with a default case. *)

type params = { kind : UInt8.t; data : string; tail : string }
(** A {!val-params} record. *)

val params_n : (UInt8.t, Param.input) Param.t
(** [params_n] is the size of {!field-data}. *)

val params_total : (UInt16.t, Param.input) Param.t
(** [params_total] is the bytes of {!field-kind} and {!field-tail}, as
    {!Wire.rest_bytes} counts them. *)

val params_score : (UInt16.t, Param.output) Param.t
(** [params_score] is the output the action of {!field-kind} sets. *)

val params : params Codec.t
(** [params] has parameters and an action: a byte {!field-kind} whose action
    binds a local to twice its value, aborts on 0, sets {!val-params_score} to
    that local plus {!val-params_n}, fails above 200 and otherwise sets the
    score to the local plus one, then fails on 7; then {!val-params_n} bytes,
    and the rest of the bytes {!val-params_total} counts. *)

(** The body of a {!val-slices} record. *)
type slice = Raw of Bytesrw.Bytes.Slice.t | Pair of UInt16.t

type slices = { slice_len : UInt8.t; slice : slice; stop : UInt8.t }
(** A {!val-slices} record. *)

val slices : slices Codec.t
(** [slices] is a length, a casetype with its own tag, for tag 1 a slice of two
    bytes fewer than the length and for tag 2 a 16-bit integer, then a byte. *)

val slice_body : (slice, slices) Codec.field
(** [slice_body] is the field {!field-slice} of {!val-slices}. *)

val slice_stop : (UInt8.t, slices) Codec.field
(** [slice_stop] is the field {!field-stop} of {!val-slices}. *)

type framed_short = { x : UInt16.t }
(** A {!val-framed_short} record. *)

type framed_long = { y : UInt32.t; z : UInt8.t }
(** A {!val-framed_long} record. *)

(** The body of a {!val-framed} record, by its kind. *)
type framed_body =
  | Tiny of framed_short
  | Big of framed_long
  | Unclaimed of UInt8.t

type framed = { size : UInt8.t; kind : UInt8.t; body : framed_body }
(** A {!val-framed} record. *)

val framed_short : framed_short Codec.t
(** [framed_short] is a big-endian 16-bit integer. *)

val framed_long : framed_long Codec.t
(** [framed_long] is a big-endian 32-bit integer, then a byte. *)

val framed : framed Codec.t
(** [framed] is a message framed as ITCH frames them: its size, its kind, which
    the size must match, then a union on the kind, a {!val-framed_short} for
    kind 1, a {!val-framed_long} for kind 2 and nothing for any other, records
    back to back in a stream. *)

val framed_body : (framed_body, framed) Codec.field
(** [framed_body] is the field {!field-body} of {!val-framed}. *)

(** The body of a {!val-texts} record, by its kind. *)
type text = Known of string | Other of UInt8.t * string

type texts = {
  text_len : UInt8.t;
  text_kind : UInt8.t;
  text : text;
  end_ : UInt8.t;
}
(** A {!val-texts} record. *)

val texts : texts Codec.t
(** [texts] is a length, a kind, a union of bytes on the kind, as many as the
    length for kind 1 and one fewer than the length for any other, then a byte.
*)

val text_body : (text, texts) Codec.field
(** [text_body] is the field {!field-text} of {!val-texts}. *)

val text_end : (UInt8.t, texts) Codec.field
(** [text_end] is the field {!field-end_} of {!val-texts}. *)

(** The body of a {!val-literals} record, by its kind. *)
type literal =
  | Code of string
  | Ref of Bytesrw.Bytes.Slice.t
  | Fill of UInt8.t * string

(** The padding of a {!val-literals} record, by its own tag. *)
type pad = Mark of Bytesrw.Bytes.Slice.t | Gap of UInt8.t * string

type literals = {
  literal_kind : UInt8.t;
  literal : literal;
  pad : pad;
  literal_end : UInt8.t;
}
(** A {!val-literals} record. *)

val literals : literals Codec.t
(** [literals] has case bodies of literal sizes: a kind, a union on the kind, a
    copy of 3 bytes for kind 1, a slice of 2 for kind 2 and a copy of 1 for any
    other, then a casetype with its own tag, a slice of 4 bytes for tag 1 and a
    copy of the [sizeof] of a 16-bit integer for any other, then a byte. *)

val literal_body : (literal, literals) Codec.field
(** [literal_body] is the field {!field-literal} of {!val-literals}. *)

val literal_pad : (pad, literals) Codec.field
(** [literal_pad] is the field {!field-pad} of {!val-literals}. *)

(** The body of a {!val-sized_by} record, by its own tag. *)
type sized_by = Exact of string | Rest of UInt8.t * Bytesrw.Bytes.Slice.t

val sized_by_n : (UInt8.t, Param.input) Param.t
(** [sized_by_n] is the input that sizes the bodies of {!val-sized_by}. *)

val sized_by : (sized_by * UInt8.t) Codec.t
(** [sized_by] is a casetype with its own tag, a copy of {!sized_by_n} bytes for
    tag 1 and a slice of one fewer for any other, then a byte. *)
