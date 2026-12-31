(** Where the body of a function opens windows of its buffer, from which its F*
    binders state facts of its parameters. Internal to {!Wire_fstar}. *)

val index : Wire_gen.Ir.fn -> Wire_gen.Ir.var -> int
(** [index f u] is the index of [u] among the parameters of [f], or [-1]. *)

val holds : Wire_gen.Ir.req list -> Wire_gen.Ir.var -> int option
(** [holds reqs w] is the bytes a {!Wire_gen.Ir.Holds} of [reqs] states the
    window [w] holds. *)

val opened : Wire_gen.Ir.fn -> (int * Wire_gen.Ir.var) list
(** [opened f] is each window the body of [f] opens, past the bindings before
    it, at a parameter of [f] or at the start of one opened there, with that
    parameter. *)

val opens_at_param : Wire_gen.Ir.fn -> Wire_gen.Ir.var -> bool
(** [opens_at_param f w] is [true] iff [w] is among {!opened}[ f]. *)

val opened_under :
  Wire_gen.Ir.fn -> (int * (Wire_gen.Ir.var * Wire_gen.Ir.var)) list
(** [opened_under f] is {!opened}[ f] where the body opens the windows only
    under its first test of a [bool] parameter: each with its parameter and that
    test. *)

val guarded :
  Wire_gen.Ir.fn -> (Wire_gen.Ir.var * int * Wire_gen.Ir.var option) option
(** [guarded f] is the parameter at which the body of [f] opens a window of its
    buffer that holds bytes, those bytes, and the [bool] parameter the body
    tests first where it opens it only under that test. *)

val read : Wire_gen.Ir.t -> Wire_gen.Ir.var list
(** [read e] is the variables [e] reads, a window through its length. *)

val over_params : Wire_gen.Ir.fn -> Wire_gen.Ir.t -> bool
(** [over_params f e] is whether [e] reads parameters of [f] alone. *)

val kept : Wire_gen.Ir.fn -> (Wire_gen.Ir.req * Wire_gen.Ir.var list) list
(** [kept f] is what a loop of [f] keeps: each {!Wire_gen.Ir.Nat} it requires
    that reads a variable it binds, each {!Wire_gen.Ir.Bounded} of one and each
    {!Wire_gen.Ir.Under}, with the variables it reads that [f] assigns. *)

val kept_on :
  (Wire_gen.Ir.req * Wire_gen.Ir.var list) list ->
  Wire_gen.Ir.var list ->
  (Wire_gen.Ir.var * Wire_gen.Ir.req list) list
(** [kept_on rs ls] is each variable of [ls] with the requirements of [rs] whose
    last assigned variable, in the order of [ls], it is. *)

val kept_by :
  (Wire_gen.Ir.req * Wire_gen.Ir.var list) list ->
  Wire_gen.Ir.var list ->
  Wire_gen.Ir.req list
(** [kept_by rs vs] is the requirements of [rs] each assigned variable of which
    is among [vs]: those a binding of [vs] alone can state. *)

val strict : Wire_gen.Ir.t option list -> Wire_gen.Ir.t option
(** [strict conds] is the condition under which terms all evaluated raise
    nothing, each of them raising nothing under its own in [conds]; [None] where
    none has one. *)

val window : string -> string -> safe:bool -> string list -> string
(** [window rt validate ~safe args] is the call of the runtime's [window], named
    [rt], on [validate] and [args]: [validate] at offset 0 of any bytes, after
    its theorem [<validate>_safe] where [safe], that it raises nothing there. *)
