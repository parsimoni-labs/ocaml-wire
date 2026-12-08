(** What F* has no model for: each node, type or shape of a code tree the
    printer refuses, with the reason, in one list. Internal to {!Wire_fstar}. *)

type t =
  | Float  (** [Carrier F32], [Carrier F64]. *)
  | String
  | Slice
  | Array
  | Ref
  | List
  | Closure  (** A [Fun] but the fold's visitor. *)
  | Lanes  (** The type [Lanes] and the node [Lane]. *)
  | Checked_op
      (** [Checked] of an operation but addition, subtraction and multiplication
          at [int] and [int64], division and remainder. *)
  | Length_array
  | Index
  | Store_answers  (** A function that writes its buffer and answers a value. *)
  | Guard_rest
  | Each
  | Lambda
  | Rt
  | Extern
  | Apply_computed
  | Make  (** But [Some], [None], [Ok], [Error] and a record of the module. *)
  | Match  (** But on [Some], [None], [Ok] and [Error]. *)
  | Fail
  | Catch
  | Return_early  (** A [Return] that is not its function's answer. *)
  | Invalid_arg
  | Join_assigns  (** A [Join] or [Jump] that assigns a mutable local. *)
  | Window_computed  (** A window of a term that is no window variable. *)
  | Rec
  | Named  (** A type of the module it does not print. *)
  | Variant
  | Sub
  | Rust

val all : t list
(** [all] is every refusal, in order. *)

val name : t -> string
(** [name r] names the node, type or shape [r] refuses. *)

val why : t -> string
(** [why r] is why F* has no model of it. *)

val message : ?detail:string -> t -> string
(** [message ?detail r] is [name r], [detail] after it, then [why r]. *)

val pp : t Fmt.t
(** [pp] prints {!message} of a refusal. *)

val refuse : ?detail:string -> t -> 'a
(** [refuse ?detail r] raises {!Flat.Refused} with [message ?detail r]. *)
