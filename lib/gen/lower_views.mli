(** The accessors of a view that are not one load from it, each placed again by
    the placing walk of its record's plan, and the members they read: the types
    of the cases of a casetype or a union, and where a record of variable size
    ends. Internal to {!Wire_gen}. *)

val accessor :
  target:Target.t -> Records.t -> Records.record -> Records.member -> Ir.item
(** [accessor ~target all r m] is the accessor of the member [m] of [r]'s views:
    a field placed again, a presence, the view of a record a field holds, bytes,
    elements, a case or an output parameter. Absent where bytes written since
    the check move it or turn it off. Raises {!Plan.Unsupported} for one it does
    not write. *)

val choice_types :
  target:Target.t -> values:bool -> Records.t -> Records.member -> Ir.item list
(** [choice_types ~target ~values all m] is, for a casetype or a union, its
    module: the variant of the views of its cases, [t], and with [values] that
    of their values, [record]; [[]] for any other member. *)

val end_at : target:Target.t -> Records.t -> Records.record -> Ir.item
(** [end_at ~target all r] is [end_at buf at limit], where the record [r] at
    [at] in [buf] ends, reading no byte at [limit] or past it, or a negative
    position. Raises {!Plan.Unsupported} where the walk does not place it. *)

val case_types :
  target:Target.t ->
  Records.t ->
  Plan.switch ->
  [ `View | `Value ] ->
  Plan.arm * Records.body ->
  string * Ir.ty list
(** [case_types ~target all sw which (a, body)] is the constructor of the case
    [a] of [sw] and the types it holds, the default's tag first: of the view of
    its body with [`View], of its value with [`Value]. *)
