(** The records of a module as code: the record a codec of constant size decodes
    to and its printer, the views with their accessors and setters, a submodule
    per record a field holds, and [write], [encode], [size] and [min_size].
    Internal to {!Wire_gen}. *)

val carrier : Target.t -> Plan.field -> Ir.ty
(** [carrier t f] is the type of [f]'s value as the codec decodes it: its
    carrier, [bool] for a bit, and for a bitfield an [int] in OCaml, the
    unsigned integer of its word in Rust. *)

val map_dec : target:Target.t -> Plan.field -> at:Ir.t -> Ir.t -> Ir.t
(** [map_dec ~target f ~at x] is the value the map of [f] decodes from [x], the
    plain value of the field at [at] held as an [int]. *)

val types : Target.t -> Decl.t -> Ir.item list
(** [types target d] is [min_size], the maps [d] calls by path, the record a
    codec of constant size decodes to and its printer, the submodule of each
    record a field holds, and the type of the views. The members after them read
    them. Raises {!Plan.Unsupported} for a member it does not write. *)

val members : Target.t -> Decl.t -> Ir.item list
(** [members target d] is the accessors and setters of the views of [d]'s record
    and, for a record of constant size, [write], [encode] and [size]. Raises
    {!Plan.Unsupported} for a member it does not write: an accessor of a record,
    bytes, elements, a case or an output parameter, of a field placed again
    under a map, of a field placed again or a presence in Rust, and a [write] of
    a field of bytes or of an enum. *)
