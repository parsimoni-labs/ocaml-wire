(** Rust code generated from a codec: the module {!Wire_gen.v} declares, printed
    as one [#![no_std]] Rust module with the names of the OCaml one. A fold
    declared with {!Wire_gen.fold} is the Rust [fold] and [for_each], whose
    closure takes the fields positionally, in the order of the fold.

    {v let () = Wire_rust.main [ Wire_gen.v Space.clcw_codec ] v} *)

val to_rs : Wire_gen.t -> string
(** [to_rs m] is the source of [m]'s module, {!Wire_gen.closed}. A codec under a
    map has no record members, which would call OCaml. Raises [Invalid_argument]
    naming what Rust does not cover: [~simd:true]. *)

val print : Wire_gen.Ir.modl -> string
(** [print m] is the source of the code tree [m], which {!to_rs} prints of the
    tree {!Wire_gen.ir} lowers. Raises [Invalid_argument] naming a node Rust
    cannot spell: a lane, an extern map. *)

val main : Wire_gen.t list -> unit
(** [main ms] is a generator's command line, [gen.exe FILE...]: it writes each
    [<name>.rs] of [ms], and exits with status 2 on a file that names no module
    of [ms]. *)
