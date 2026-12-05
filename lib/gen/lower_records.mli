(** The records of a module as code: the record a codec decodes to and its
    printer, the views with their accessors and setters, a submodule per record
    a field holds, and [write], [encode], [decode], [size] and [min_size].
    Internal to {!Wire_gen}. *)

val types :
  ?left:(string -> string -> unit) -> Target.t -> Decl.t -> Ir.item list
(** [types ~left target d] is {!val-min_size} as a member, the maps [d] calls by
    path, the record [d] decodes to and its printer, the submodule of each
    record a field holds, with the values of a record of variable size, and the
    type of the views. The members after them read them. Where the values of a
    record of variable size are not written, [left "decode" why] says why.
    Raises {!Plan.Unsupported} for a member it does not write. *)

val members : Target.t -> Decl.t -> Ir.item list
(** [members target d] is the accessors and setters of the views of [d]'s record
    and, for a record of constant size, [write], [encode] and [size]; for one of
    variable size, the members of its values, [decode] and [encode]. Raises
    {!Plan.Unsupported} for a member it does not write: an accessor of a record,
    bytes, elements, a case or an output parameter, of a field placed again
    under a map, of a field placed again or a presence in Rust, and a [write] of
    a field of bytes or of an enum. *)

val min_size : Decl.t -> int
(** [min_size d] is the fewest bytes a record of [d] takes. *)
