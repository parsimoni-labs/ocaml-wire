(** Seed values: the wire values a field's own declaration singles out.

    Bytes drawn at random rarely hold a value a refinement accepts. These
    values, read from the description, let a corpus generator reach the
    accepting side of each refinement. {!Types} re-exports this module. *)

open Dsl

type int_slot = { width : int; endian : endian }
(** Byte width and order of a whole-byte integer field on the wire. *)

type field_seed = { field : string; slot : int_slot; values : int64 list }
(** A field whose own declaration singles out particular wire values. *)

val int_slots : struct_ -> (string * int_slot) list
(** [int_slots s] is the byte slot of every named whole-byte integer field of
    [s], in declaration order. Bitfields (their base word is shared), floats,
    byte spans and composites have no slot of their own and are left out. *)

val field_seeds : struct_ -> field_seed list
(** [field_seeds s] is, for each named whole-byte integer field of [s] that a
    refinement of the record compares against a value, its byte slot and those
    values: the constant of an equality or inequality, the values either side of
    an ordering boundary, and the members of a closed enumeration. A refinement
    counts for the field it compares, and a struct-level [where] is read where
    the projection puts it. The tag of a casetype field seeds with the case
    indices, and a [byte_array_where] seeds a one-byte slot with the values its
    per-byte condition compares the byte with.

    The values are candidates: a consumer runs each through the codec to learn
    whether it is accepted. *)
