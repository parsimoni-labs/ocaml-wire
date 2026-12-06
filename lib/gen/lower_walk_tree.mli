(** What a code tree holds: its size, its loads and its calls. Internal to
    {!Lower_walk}. *)

val size : Ir.t -> int
(** [size e] is the number of nodes of [e]. *)

val loads : Ir.t -> bool
(** [loads e] is [true] iff [e] loads from a window. *)

val calls : string -> Ir.t -> bool
(** [calls name e] is [true] iff [e] calls the function [name] of the module. *)

val callees : Ir.t -> string list
(** [callees e] is the functions of the module [e] calls. *)

val map : (Ir.t -> Ir.t) -> Ir.t -> Ir.t
(** [map f e] is [e] with each of its children through [f]. *)

val children : Ir.t -> Ir.t list
(** [children e] is the terms [e] holds. *)

val exists : (Ir.t -> bool) -> Ir.t -> bool
(** [exists p e] is [true] iff [p] holds of [e] or of a term it holds. *)

val binds : Ir.t -> Ir.var list
(** [binds e] is the variables [e] binds for its children. *)

val free : Ir.t -> Ir.var list
(** [free e] is the variables [e] reads or assigns but does not bind, in the
    order they first appear. *)

val rename : (Ir.var -> Ir.var) -> Ir.t -> Ir.t
(** [rename s e] is [e] with each variable it reads, assigns or iterates over
    replaced by its image by [s]. *)

val answer : Ir.t -> Ir.t option
(** [answer e] is the term every exit of [e] answers, where [e] only tests and
    reads to choose among them and that term reads no variable [e] binds. *)

val sink : Target.sink -> Ir.t -> Ir.t
(** [sink s e] is [e] with each [let] of a value that only loads and computes,
    and loads where [s] is {!Target.Loads}, moved down into the one branch,
    window, join or later statement that reads it, never past a call, a store or
    an assignment of what it reads, nor into a loop, a closure or a join that
    jumps to itself, and dropped where nothing reads it. *)
