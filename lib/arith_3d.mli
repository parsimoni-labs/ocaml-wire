(** The 3D types of a struct's integer expressions.

    Each integer subexpression of a constraint, size or presence condition has a
    3D type and a range. These functions refuse with [Invalid_argument] what
    3d.exe cannot verify or the C would compute differently from OCaml, and
    return the expression to print, cast where its range needs a wider type. *)

open Dsl

type env
(** The fields a struct's expressions read, and what the refinements and
    conditions before an expression prove of them. *)

val empty : env
(** [empty] is the environment of a body that names no field. *)

val envs :
  ?formals:string list -> ?where:bool expr -> field list -> env * env list
(** [envs ~formals ~where fields] is the environment of the struct's [where]
    and, for each of [fields], the environment its expressions are checked in:
    every field's type, [where], and the refinements of the fields before it.
    [formals] are the parameters of a synthesised declaration, through which the
    struct that applies it passes values it has checked; an expression over one
    projects as written. *)

val bounded : env -> field -> field
(** [bounded env f] is [f], or, when [f] is an optional region whose size
    verifies only under the bounds [env] proves of the fields it reads, [f] with
    its region under a [Where] stating them: the region's declaration states it
    as its [where], and its name records it. *)

val refinement : env -> name:string -> 'a typ -> bool expr -> bool expr
(** [refinement env ~name t cond] is the refinement 3D checks for [cond] on the
    field [name] of type [t]. *)

val condition : env -> bool expr -> bool expr
(** [condition env cond] is [cond] as 3D checks it. *)

val field : env -> field -> field
(** [field env f] is [f] with its sizes and presence conditions as 3D checks
    them. Its refinement is left to {!refinement}. *)

val per_byte : string -> bool expr -> unit
(** [per_byte elt_var cond] raises [Invalid_argument] unless 3d.exe verifies
    [cond] in the element struct a [byte_array_where] declares: [cond] reads the
    byte [elt_var] alone, as a [UINT8], and no parameter, and its
    [sizeof (this)] is that struct's single byte. *)

val wide : (string -> packed_typ option) -> int expr -> bool
(** [wide typ_of e] is [true] when OCaml computes [e] on 64 bits, as unsigned
    integers, as 3D does: [e] reads a field the native int cannot hold, or a
    subexpression can exceed [max_int] or shifts by [Sys.int_size] or more.
    [typ_of n] is the type of the field [n], which bounds its value. [false]
    when [e] reads a name [typ_of] does not know. *)

val pp : 'a expr Fmt.t
(** [pp ppf e] prints [e] as OCaml writes it, {!Expr.previous} too, which
    {!Pp_3d.pp_expr} refuses. *)
