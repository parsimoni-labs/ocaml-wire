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
