(** Code trees built by hand in the shapes of the walks [proofs/fstar-gen]
    proves. *)

val tiny : ox:bool -> Wire_gen.Ir.modl
(** [tiny ~ox] is Tiny's module for OxCaml with [ox], for OCaml otherwise: the
    fold [fold_step], its [fold_step_within], the walks of a frame, an accessor,
    the setters [set_a] and [set_b], the writer [write], a size and a record. *)

val tiny_check_len : Wire_gen.Ir.item
(** [tiny_check_len] is Tiny's [check_len ?len buf ~off], the check of the [len]
    bytes at [off], the rest of [buf] by default. *)

val ethernet : Wire_gen.Ir.modl
(** [ethernet] is the fold of the Ethernet header's [ether_type]. *)

val gate : Wire_gen.Ir.modl
(** [gate] is the fold of Gate, an optional codec of a variable size. *)

val region : Wire_gen.Ir.modl
(** [region] is the fold of Region, an optional codec in a region. *)

val arith : ox:bool -> Wire_gen.Ir.item
(** [arith ~ox] is a function of the operations, comparisons, conversions and
    loads the scanner does not use, for OxCaml with [ox]. *)

val loops : Wire_gen.Ir.modl
(** [loops] holds a [While] over mutable locals and a [Join] that jumps to
    itself. *)
