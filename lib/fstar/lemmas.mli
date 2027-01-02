(** The F* text of the lemmas a [<M>.Flat] reading states of the 3D combinators
    it meets: each names a 3D parser at its own kind, which only a friend of
    [EverParse3d.Prelude] may. Internal to {!Wire_fstar}. *)

val combinators : string
(** [combinators] states a byte array, a region of at most [n] bytes and a
    struct's precondition, which every reading meets. *)

val all_bytes : string
(** [all_bytes] states 3D's [all_bytes]. *)

val all_zeros : string
(** [all_zeros] states 3D's [all_zeros]. *)

val nul_terminated : string
(** [nul_terminated] states 3D's [zeroterm] and [zeroterm-byte-size-at-most]. *)

val byte_values : string
(** [byte_values] states the value of a byte array. *)

val nlist_total : int -> string
(** [nlist_total w] states a list of elements of [w] bytes any bytes fill. *)

val nlist_all : int -> string
(** [nlist_all w] states a list of elements of [w] bytes, each with checks. *)

val value_nf : string
(** [value_nf] is the value 3d.exe's parser builds, normalised once. *)
