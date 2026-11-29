(** Running Z3 on SMT-LIB scripts and reading its answers. *)

(** {1 S-expressions} *)

(** An S-expression of SMT-LIB. *)
type sexp = Atom of string | List of sexp list

val parse_sexps : string -> sexp list
(** [parse_sexps s] is the S-expressions of [s], in order. *)

val bits : sexp -> int64 option
(** [bits e] is the value of the bit-vector literal [e], as its unsigned bit
    pattern, or [None] if [e] is not one. *)

val width : sexp -> int option
(** [width e] is the width of the bit-vector literal [e], or [None] if [e] is
    not one. *)

val pp_sexp : sexp Fmt.t
(** [pp_sexp] prints an S-expression as SMT-LIB. *)

(** {1 Answers} *)

(** Z3's answer to a script: [sat] with the values it asked for, [unsat], or
    anything else. *)
type answer = Sat of (string * sexp) list | Unsat | Unknown of string

val decisive : answer -> bool
(** [decisive a] is [true] if [a] is {!constructor-Sat} or {!constructor-Unsat}.
*)

(** {1 A pool of Z3 processes} *)

(** One way to answer a group's query: a script that answers it, or scripts that
    prove it when each is unsat and say nothing otherwise. *)
type alternative = Query of string | Proof of string list

val check_all :
  ?stop:(int -> answer -> bool) ->
  z3:string ->
  timeout:int ->
  jobs:int ->
  keep:bool ->
  alternative list list ->
  (answer * string * float * int) list
(** [check_all ~z3 ~timeout ~jobs ~keep groups] runs Z3 on the alternatives of
    each group, [jobs] processes at a time. Each script ends with one
    [(check-sat)] and one [(get-value ...)]; the alternatives of a group answer
    one query, so the first query to answer sat or unsat, or the first proof
    whose every part answers unsat, answers for the group, and its other scripts
    are stopped. Each group gets that answer, or the last unknown one, with its
    script's file (none for a proof), the seconds Z3 took (over all the parts of
    a proof) and the index of the alternative in its group. When [stop g answer]
    holds of a decisive answer, the run ends there and the groups left are not
    run. A script that answers unknown is kept for a look at it, and with [keep]
    every script is. [timeout] is Z3's, in seconds. *)
