(** The accessors of a view that are not one load from it, each placed again by
    the placing walk of its record's plan, and the members they read: the types
    of the cases of a casetype or a union, and where a record of variable size
    ends. Internal to {!Wire_gen}. *)

val accessors :
  target:Target.t ->
  maps:(string * string) list ->
  Records.t ->
  Records.record ->
  Records.member ->
  Ir.item list
(** [accessors ~target ~maps all r m] is the accessors of the member [m] of
    [r]'s views: a field placed again, bytes, elements, a case or an output
    parameter, an option for an optional field, a field, an element or a case
    under a map [maps] names read through it; for a field that holds a record,
    the view of that record, [sub_<field>], then the record copied, [<field>].
    Absent where bytes written since the check move it or turn it off. Raises
    {!Plan.Unsupported} for one it does not write. *)

val choice_types :
  target:Target.t ->
  maps:(string * string) list ->
  values:bool ->
  Records.t ->
  Records.member ->
  Ir.item list
(** [choice_types ~target ~maps ~values all m] is, for a casetype or a union,
    its module: the variant of the views of its cases, [t], and with [values]
    that of their values, [record]; [[]] for any other member. A body or a tag
    under a map [maps] names holds the map's type. *)

val end_at : target:Target.t -> Records.t -> Records.record -> Ir.item
(** [end_at ~target all r] is [end_at buf at limit], where the record [r] at
    [at] in [buf] ends, reading no byte at [limit] or past it, or a negative
    position. Raises {!Plan.Unsupported} where the walk does not place it. *)

val case_types :
  target:Target.t ->
  maps:(string * string) list ->
  Records.t ->
  Plan.switch ->
  [ `View | `Value ] ->
  Plan.arm * Records.body ->
  string * Ir.ty list
(** [case_types ~target ~maps all sw which (a, body)] is the constructor of the
    case [a] of [sw] and the types it holds, the default's tag first: of the
    view of its body with [`View], of its value with [`Value], that of its map
    where [maps] names it. *)
