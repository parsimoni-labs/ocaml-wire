(** Actions: statements run when a field validates.

    An action assigns output parameters, binds local variables, returns a
    boolean or aborts. {!Wire.Everparse} renders it as an EverParse 3D action.
*)

type t = Types.action
(** An action block. *)

type stmt = Types.action_stmt
(** A statement inside an action block. *)

val on_success : stmt list -> t
(** [on_success stmts] is the action block run when the annotated field
    validates. *)

val on_act : stmt list -> t
(** [on_act stmts] builds an action block for the 3D [:act] form. *)

val assign : ('a, Param.output) Param.t -> int Types.expr -> stmt
(** [assign out e] assigns the value of [e] to the output parameter [out]. *)

val return_bool : bool Types.expr -> stmt
(** Boolean return statement. *)

val abort : stmt
(** Abort statement. *)

val if_ : ?else_:stmt list -> bool Types.expr -> stmt list -> stmt
(** [if_ c t ~else_] runs [t] when [c] holds, else [else_] (default: nothing).
*)

val var : string -> int Types.expr -> stmt
(** Local variable binding. *)

val pp : Format.formatter -> t -> unit
(** Pretty-print an action block. *)
