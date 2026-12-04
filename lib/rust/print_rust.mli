(** A module's code tree printed as Rust: windows as slices, a guard as
    [split_first_chunk], a failed check as [return None], a join as one [let] of
    what the cases leave, and the prelude ([Error], [Path], [Kind], [Records]).
    Internal to {!Wire_rust_next}. *)

val rs : Wire_gen.Ir.modl -> string
(** [rs m] is the source of [m]. Raises [Invalid_argument] naming a node Rust
    cannot spell: a lane, an extern map. *)
