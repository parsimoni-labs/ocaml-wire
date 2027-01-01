(** The code tree as F*: each function of a module printed over the primitives
    of [WireGen.OCaml] and [WireGen.Runtime] ([proofs/fstar-gen/lib]), an
    operation, a comparison, a conversion, a load and a store as the primitive
    that means what the OCaml or OxCaml one means. Internal to {!Wire_fstar}. *)

module Ir = Wire_gen.Ir

exception Refused of string
(** {!Flat.Refused}. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Refused} with the message. *)

val ident : string -> string
(** [ident s] is [s], [_] after it where it spells a keyword of F*. *)

(** {1 Scope} *)

type win = { pos : string; extent : string option; rep : Ir.rep }
(** A window: its position in the buffer, the bytes it lies in where known, and
    the rep the code holds its position in. *)

(** A parameter of a walk: the visitor's [f], of the outputs it takes, or its
    [invalid]. *)
type visitor = Valid of (Ir.label * Ir.ty) list | Invalid

type env = {
  ox : bool;
  mutable buf : string;
  names : (int, string) Hashtbl.t;
  used : (string, unit) Hashtbl.t;
  mutable wins : (int * win) list;
  mutable visitors : (int * visitor) list;
  mutable joins : string list;
  fns : (string, Ir.fn) Hashtbl.t;
  types : (string, (string * Ir.ty) list) Hashtbl.t;
  runtime : bool ref;
  mutable rooted : bool;
  mutable view_src : string option;
  mutable buf0 : string;
  mutable ret : string;
  mutable measures : (Ir.var * Ir.t) list;
  mutable kept : (Ir.req * Ir.var list) list;
      (** What each iteration of a loop of the function keeps. *)
  mutable spec : Slots.spec option;  (** What the function's loops answer. *)
  mutable fresh : int;
  subst : (int, Ir.t) Hashtbl.t;
  mutable sub : string option;
  mutable stops : bool;
  exits : (string, unit) Hashtbl.t;
}
(** What printing a function knows: its names, windows, visitors and joins, and
    the functions and types printed before it. *)

type scope = {
  sfns : (string, Ir.fn) Hashtbl.t;
  stypes : (string, (string * Ir.ty) list) Hashtbl.t;
      (** Each record by its path: [Inner.record] for one of the submodule
          [Inner]. *)
  sowners : (string, string) Hashtbl.t;
      (** The submodule of each function printed from one, by its name. *)
  sruntime : bool ref;  (** Whether a function used [WireGen.Runtime]. *)
  sexits : (string, unit) Hashtbl.t;
      (** The functions that call a loop with a visitor that stops: each takes
          the predicate [stopped] first and is checked after the theorems of the
          loops. *)
}
(** The functions and types of a module printed so far. *)

val scope : unit -> scope
(** [scope ()] is an empty scope. *)

val env : ox:bool -> scope -> env
(** [env ~ox sc] is the printing of a function in [sc], for OxCaml with [ox]. *)

val name : env -> Ir.var -> string
(** [name env v] is the F* name of [v]. *)

val window : env -> Ir.var -> win
(** [window env w] is the window [w] is bound to. *)

val pos_of : win -> Ir.t -> string -> string * Ir.rep
(** [pos_of w at a] is the position [at], printed [a], inside the window [w],
    and the rep the code holds it in. *)

val pos_ty : env -> string
(** [pos_ty env] is the F* type of a position the tree does not type: an [int64]
    on OxCaml. *)

val type_name : string -> string
(** [type_name path] is the F* name of the type at [path]: [inner__record] for
    [Inner.record]. *)

val ty : env -> Ir.ty -> string
(** [ty env t] is [t] as an F* type. *)

val bytes_of : Ir.width -> int
(** [bytes_of w] is the bytes a load of width [w] reads. *)

(** {1 Terms} *)

val children : Ir.t -> Ir.t list
(** [children e] is the subterms of [e]. *)

val term : env -> tail:bool -> Ir.t -> string
(** [term env ~tail e] is [e] as an F* term, in tail position with [tail]. *)

val math : env -> Ir.t -> string
(** [math env e] is the integer term [e] as F* arithmetic on [Prims.int], for a
    refinement and a measure. *)

val writes : env -> Ir.fn -> bool
(** [writes env f] is whether [f] writes its buffer, itself or through a
    function printed before it. *)

val set_be_value : env -> width:Ir.width -> Ir.t -> string
(** [set_be_value env ~width v] is the value [R.set_be] or [R.set_le] writes for
    the store of [v] of [width], its primitive taking it as {!store_into} prints
    it. *)

val store_into :
  env ->
  buf:string ->
  pos:string ->
  at:int ->
  width:Ir.width ->
  endian:Ir.endian ->
  Ir.t ->
  string
(** [store_into env ~buf ~pos ~at ~width ~endian v] is the store of [v] in
    [endian] order at [at] into the window at [pos], an [int], of the bytes
    [buf]. *)

val state : env -> Ir.var list -> Ir.t -> string
(** [state env vs s] is [s] as the values of [vs] after it. *)

val is_fun : Ir.var -> bool
(** [is_fun v] is whether [v] is a function. *)

val visitor_of : Ir.label * Ir.var -> visitor
(** [visitor_of p] is the visitor's parameter [p] is. *)

(** {1 Functions} *)

val binders : env -> Ir.fn -> string list
(** [binders env f] is each parameter of [f], typed and refined by what [f]
    requires. *)

val safe : env -> Ir.t -> Ir.t option
(** [safe env e] is the condition under which [e] raises no Invalid_argument,
    [None] where it never does. Raises {!Refused} where it cannot be read off
    the tree. *)

(** {1 What printing a function reads} *)

val records : env -> string -> (string * Ir.ty) list option
(** [records env n] is the fields of the record [n] names. *)

val bind : env -> Ir.var -> string
(** [bind env v] is a name for [v] no other variable of [env] has, which {!name}
    then answers. *)

val fresh : env -> string -> string
(** [fresh env prefix] is a name from [prefix] no variable of [env] has. *)

val rt : env -> string -> string
(** [rt env n] is the runtime's [n], which [env] records as used. *)

val buffer_var : Ir.var
(** The buffer a function that writes assigns. *)

val measures : Ir.fn -> (Ir.var * Ir.t) list
(** [measures f] is the measure of each loop of [f], by a variable it steps. *)

val state_name : string
(** The parameter a function with no accumulator takes for the state the effects
    of its function act on. *)
