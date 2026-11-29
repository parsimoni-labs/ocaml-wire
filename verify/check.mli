(** The properties of one entry of a generated module, as Z3 queries. *)

type entry = {
  name : string;
  inputs : Symex.input list;
  pre : string;  (** The precondition, an OCaml boolean expression. *)
  expr : string;  (** The call, an OCaml expression over {!field-inputs}. *)
  window : string * string;
      (** The start and size of the window its reads must stay in. *)
  spec : string option;
      (** The parser of the specification it must answer as. *)
  bound : int;
      (** The window bytes linked to the specification's input, and the largest
          window checked against it unless [any_size]. *)
  misuse : bool;
      (** The entry takes any arguments: [Invalid_argument] for a misuse of the
          API is an answer, not a failure. *)
  contracts : (string * string) list;
      (** Functions proved as entries of their own, with their precondition: a
          call checks the precondition instead of walking the body. *)
}
(** An entry of a generated module and what to check of it. *)

(** What Z3 answered of a property. *)
type verdict = Proved | Refuted of string | Unknown of string

type result = { property : string; verdict : verdict; seconds : float }
(** A property, its verdict and the seconds Z3 took. *)

type query
(** The walk of an entry, with the assumptions its queries start from. *)

val walk :
  Symex.ctx ->
  entry ->
  query * Symex.obligation list * (Smt.t * Symex.outcome) list
(** [walk ctx entry] is the query of [entry]: its window and precondition,
    evaluated in [ctx], and its obligations and outcomes. *)

val run :
  ?stop:(string -> bool -> bool) ->
  ?spec_only:bool ->
  z3:string ->
  timeout:int ->
  jobs:int ->
  keep:bool ->
  bounds_only:bool ->
  any_size:bool ->
  encodings:Spec.encoding list ->
  Symex.ctx ->
  entry ->
  result list * int
(** [run ~z3 ~timeout ~jobs ~keep ~bounds_only ~any_size ~encodings ctx entry]
    is the result of each property of [entry], and the number of paths it takes:
    its reads in bounds and no input raising, unless [spec_only], and its
    answers those of the {!type-entry.field-spec} of [entry] in each of
    [encodings], unless [bounds_only], on windows of up to its
    {!type-entry.field-bound} bytes or, with [any_size], of any size. The run
    ends at the first refuted property [p] for which [stop p true] holds. *)

(** {1 Checks} *)

(** Why a check of the generated code is there: a refuted safety or semantics
    property without it, with its counterexample, or none. *)
type class_ =
  | Safety of string * string
  | Semantics of string * string
  | Redundant
  | Redundant_for_safety  (** No specification to compare the answers with. *)
  | Undecided of string

val classify :
  z3:string ->
  timeout:int ->
  jobs:int ->
  walk:(unit -> Symex.ctx) ->
  entry ->
  Symex.check ->
  class_
(** [classify ~z3 ~timeout ~jobs ~walk entry check] disables [check] and asks
    whether every read stays in the buffer and in the window and no input
    raises, then whether every answer stays the answer of the code with the
    check. The first refutation decides. *)

val same_as :
  z3:string ->
  timeout:int ->
  jobs:int ->
  Symex.ctx ->
  entry ->
  string ->
  result list
(** [same_as ~z3 ~timeout ~jobs ctx entry reference] is whether [entry] answers
    as [reference], an expression over the same inputs, on every input: one
    query per path of [entry], against the whole answer of [reference]. *)
