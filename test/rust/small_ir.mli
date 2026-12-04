(** Modules built by hand as code trees, which test/rust prints and compiles
    with rustc. *)

val small : Wire_gen.Ir.modl
(** [small] is a record of two 16-bit fields in 4 bytes, its check, an accessor
    per field on its view, decode, and a fold over records back to back, in
    slots and in frames. *)

val nodes : Wire_gen.Ir.modl
(** [nodes] has a function for each node {!small} has not: arithmetic, checked
    operations, carriers, stores, sizes, loops, joins, closures, calls, errors
    and a catch. *)
