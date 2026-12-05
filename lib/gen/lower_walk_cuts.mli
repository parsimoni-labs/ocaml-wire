(** The cuts of a walk: the points where the code from there on may become a
    function of its own, and the pass that cuts there where the function written
    so far is long enough. Internal to {!Wire_gen}. *)

val mark : ?record:bool -> string -> Ir.t -> Ir.t
(** [mark ~record label e] is [e], marked as a point the walk may be cut at, the
    function cut there named after [label]; the walk's own start has the label
    [""]. Where [record] holds (default [false]), a record starts there and the
    walk is cut there whatever the size of the function before it. *)

val strip : Ir.t -> Ir.t
(** [strip e] is [e] without its marks. *)

val items : Target.t -> cut:(string -> bool) -> Ir.item list -> Ir.item list
(** [items t ~cut l] is [l] with the marks of each function resolved: where
    [t.cuts] and [cut] holds of its name (a submodule's by its path), a mark
    where the function holds {!Lower.size} enough, or where a record starts, is
    a call of a function cut out of it, defined just before it,
    [[@inline always]] until the cuts of its walk hold enough and
    [[@inline never]] past it, and called again where a later cut has its code;
    elsewhere a mark is its code. *)
