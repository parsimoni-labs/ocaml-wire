(** A module's code tree printed as OCaml or OxCaml: the spelling of each node
    is this module's alone, every decision is the tree's. Internal to
    {!Wire_ocaml_next}. *)

val ml : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
(** [ml target m] is the implementation of [m] for [target]: [U.add] and [#4L]
    for [int64_u], [let mutable] or a [Target.cell] where a local function reads
    the local, a [ref] on OCaml. *)

val mli : Wire_gen.Target.t -> Wire_gen.Ir.modl -> string
(** [mli target m] is the interface of [m]: the items with a [doc], with the
    modes and [[@zero_alloc]] of the implementation on OxCaml. *)
