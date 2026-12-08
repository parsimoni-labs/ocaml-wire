(** The submodules of a generated module, flattened: an F* module holds no
    submodule, so a function of the submodule of a record a field holds is
    printed in the module, as [inner__refused] for [Inner.refused], where none
    of its types is one the submodule defines (which the module would read as
    its own). Its calls into the submodule, and the module's, call it by that
    name. Internal to {!Wire_fstar}. *)

val sub_fn : string -> string -> string
(** [sub_fn sub f] is the name in the module of [f], a function of the submodule
    [sub]. *)

val flatten : Wire_gen.Ir.modl -> Wire_gen.Ir.modl
(** [flatten m] is [m] with the functions of its submodules F* can print among
    its own. *)
