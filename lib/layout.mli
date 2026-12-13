(** Wire sizes and C-level type names of the Wire DSL.

    The fixed size of a field type, the encoded size of a value, and the C and
    OCaml type names a field projects to in generated stubs. {!Types} re-exports
    this module. *)

open Dsl

val array : len:int expr -> 'a typ -> 'a list typ
(** Fixed-count array of elements. *)

val array_seq : ('a, 'seq) seq_map -> len:int expr -> 'a typ -> 'seq typ
(** Fixed-count array with custom builder. *)

val size_of_typ_value :
  ?field:(string -> int option) -> eval_ctx -> 'a typ -> 'a -> int
(** [size_of_typ_value ?field ctx typ v] is the encoded size of [v] under [typ].
    A size naming an input parameter resolves through [ctx], and one naming a
    sibling field through [field] (defaults to resolving none). It raises
    [Invalid_argument] if a size of [typ] does not resolve, or if [v] is a
    casetype value no case projects. *)

val sized_by_field : 'a typ -> bool
(** [sized_by_field typ] is [true] when {!size_of_typ_value} may read a size of
    [typ] that is not a literal, and so may need [?field]. *)

val c_type_of : 'a typ -> string
(** [c_type_of typ] is the C type of a field of [typ], such as ["uint8_t"]. *)

val ml_type_of : 'a typ -> string
(** [ml_type_of typ] is the OCaml type of a field of [typ] in FFI stubs:
    ["int64"] for a 64-bit integer, ["float"] for a float and ["int"] otherwise.
*)
