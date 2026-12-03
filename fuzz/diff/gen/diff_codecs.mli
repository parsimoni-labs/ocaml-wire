(** The codecs the differential fuzzer compares against the EverParse-generated
    C validator: the in-scope part of the Boltzmann {!Fuzz_gen.sample}, not of
    {!Fuzz_gen.registry}. See {!included}. *)

(** Why a candidate is out of the differential's scope. *)
type exclusion =
  | Name_clash
      (** two field names spell one identifier the FFI pipeline generates (a 3D
          name, a visitor macro or member, a stub label), so it refuses them *)
  | Variable_size  (** no fixed wire size, so no standalone validator *)
  | Zero_size  (** unit codec, hits a setter arity mismatch *)
  | Parameterised  (** binds [Param.env], so has no standalone entrypoint *)
  | Casetype  (** projects an embedded sub-validator, not a standalone one *)

val string_of_exclusion : exclusion -> string
(** A short human-readable reason, for logs. *)

val sample_seed : int
(** [sample_seed] is the seed of the sample the codecs come from. *)

val sample_count : int
(** [sample_count] is the size of that sample. *)

val candidates : (string * Fuzz_gen.packed) list
(** [candidates] is the sample {!included} and {!excluded} partition, in sample
    order. *)

val scope_exclusion : Fuzz_gen.packed -> exclusion option
(** [scope_exclusion p] is [None] when {!included} takes [p], and the reason it
    does not otherwise. *)

val in_scope : Fuzz_gen.packed -> bool
(** [in_scope p] is [true] when [p] passes the filter {!included} applies. *)

val included : (string * Fuzz_gen.packed) list
(** Sampled codecs the differential fuzzer covers: fixed-size, parameter-free
    projections of a single uniquely-named validator, in sample order. *)

val excluded : (string * Fuzz_gen.packed * exclusion) list
(** Sampled codecs skipped, each with the reason it is out of scope, so coverage
    stays explicit. *)

type compared_field = { name : string; width : int }
(** A named field the differential compares by value, with its byte width on the
    wire. *)

val compared_fields : Fuzz_gen.packed -> compared_field list
(** [compared_fields p] is the fields of [p] whose decoded value both sides can
    hand back, in declaration order: the named whole-byte integer fields, minus
    the ones the default visitor reports as a byte offset rather than a value. A
    bitfield, a float and a byte span are all left out; see the implementation
    for why each is. *)

val summary : string
(** One-line tally: total candidates, included count, and excluded count broken
    down by reason. *)

(** A structured codec the scanners are compared on: its label, the codec,
    [project], the scanner outputs a decoded value gives (an absent optional
    field's are left out, and read as 0), [inputs], the buffers a fuzzed input
    is tried as, and [corpus], its boundary cases. *)
type scan_case =
  | Scan : {
      label : string;
      codec : 'a Wire.Codec.t;
      project : 'a -> (string * int) list;
      inputs : bytes -> bytes list;
      corpus : unit -> bytes list;
    }
      -> scan_case

val tail_outputs : string -> string -> (string * int) list
(** [tail_outputs name s] is what the views of a field [name] that takes the
    rest of its bytes, or ends at a zero byte, hand out for the bytes [s]: their
    length as [name_len] and a sum of them as [name_sum], which the
    {!scan_cases} state for such a field. Nothing for an absent one. *)

val param_output : string -> string
(** [param_output name] is what the references, the oracles and the views call
    the output parameter [name], which no field's output is called. *)

val mix : int list -> int
(** [mix ints] is a sum of [ints], each weighed by its place. *)

val elements_outputs : string -> int list -> (string * int) list
(** [elements_outputs name ints] is what the views of an array or a repeat
    [name] hand out for elements whose [int]s are [ints]: their number as
    [name_len] and {!mix} of them as [name_sum], which the {!scan_cases} state
    for such a field. An element that is a record is the {!mix} of its integer
    fields. *)

val scan_cases : scan_case list
(** The structured cases: regions, of a size a field gives or of a constant size
    holding a record, optional fields, tags, bitfield tests, the {!Packet_stack}
    codecs of a whole packet and of a capture, the arithmetic of constraints and
    sizes, fields that take the rest of their bytes or end at a zero byte, and
    arrays and repeats. *)

val hardware_cases : scan_case list
(** [hardware_cases] is the {!scan_cases} the Hardcaml decoder is compared on:
    all but those whose expressions it does not write, a division, a remainder
    by a field, a cast to 32 or 64 bits and [sizeof], and those of fields it
    does not read, one that takes the rest of its bytes or ends at a zero byte,
    an array and a repeat. *)

val packet_bounds : (string * bytes * bool) list
(** [packet_bounds] is frames of {!Packet_stack.codec} at the edge of each bound
    its scanners check. Each bound has a frame that fits exactly and one that is
    a byte over, with whether the codec accepts it. *)

val packet_versions : (string * bytes * bool) list
(** [packet_versions] is IPv4 fragments of {!Packet_stack.codec} that differ
    only in their version and header length byte, around the accepted range
    [0x45] to [0x4f], with whether the codec accepts them. *)

val packet_payload_corpus : unit -> bytes list
(** [packet_payload_corpus ()] is long TCP and UDP packets, with options and
    fragments, of Ethernet frame lengths 1500, 9000, 65535 and 65549 bytes, each
    with its truncation by one byte. *)

type c_oracle = {
  fields : (string * int) list;
      (** The scalar members of the case's default visitor, named by path as
          [project] names them, and its output parameters, named by
          {!param_output}, each with the width of its C type in bits. *)
  scan : bytes -> int -> int -> int * (string * int) list;
      (** [scan buf off len] runs the EverParse validator of the case's FFI
          projection on a zeroed visitor and zeroed output parameters, and
          returns the consumed prefix, or [-1] for a rejected frame, with the
          value of each of {!field-fields}. *)
  standalone : bytes -> int -> int -> int * (string * int) list;
      (** [standalone buf off len] runs the EverParse validator of the case's
          standalone projection, the default [.3d] output, and returns the
          consumed prefix, or [-1] for a rejected frame, with the value of each
          output parameter. *)
}
(** A structured case's or a sampled shape's verified C validators. *)

val c_oracle :
  (string * int) list ->
  (string * int) list ->
  (bytes -> int -> int -> int array -> int) ->
  (bytes -> int -> int -> int array -> int) ->
  c_oracle
(** [c_oracle members params scan standalone] is the oracle of the C stubs
    [scan] and [standalone] that gen_diff writes: [scan buf off len out] stores
    the value of each of [members] then of [params], in order, into [out], and
    [standalone] of each of [params]. *)
