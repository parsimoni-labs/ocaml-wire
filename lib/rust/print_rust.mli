(** A module's code tree printed as Rust: windows as slices, a guard as
    [split_first_chunk], a failed check as [return None], a join as a closure
    its cases call, a method in an [impl] of its receiver's type, and the
    prelude ([Error], [Path], [Kind], [Records]). Internal to {!Wire_rust_next}.
*)

val rs : Wire_gen.Ir.modl -> string
(** [rs m] is the source of [m]. Raises [Invalid_argument] naming a node Rust
    cannot spell: a lane, an extern map, a join that jumps to itself, which a
    closure cannot, a failure inside a closure or in a function that answers
    neither an option nor a result, and a checked shift. *)
