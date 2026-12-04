(** How the OCaml walks write the dispatch over a run of optional fields.

    The run and its decision tree are {!Wire_gen.Plan.gates} and
    {!Wire_gen.Plan.decide}. A subtree reached twice is written once, in a local
    function, as is a case reached twice; the code after the run is written once
    too. Internal to {!Wire_ocaml}. *)

open Wire_gen.Plan

val reach : tree -> (tree -> bool) * (int -> bool) * int
(** [reach tree] tells which subtrees of [tree] are reached more than once,
    which cases are, and how many leaves are written, a shared case once. *)

val tree_depth : (tree -> bool) -> tree -> int
(** [tree_depth shared tree] is the conditions a path through [tree] opens, a
    subtree [shared] holds as one call. *)

val runs_none : tree -> bool
(** [runs_none tree] is [true] when some path through [tree] runs no case. *)

val hoisted :
  (bool T.expr * output * output list * node list) list ->
  tree ->
  int T.expr option
(** [hoisted gates tree] is the size of the span every case of [gates] starts
    with, when a case always runs: its bound is then checked once before the
    dispatch. *)

val choice : tree -> Decision.choice
(** [choice tree] is [tree] as a decision. *)
