(** The one walk over a plan that writes every function that checks a record, as
    a code tree. Internal to {!Wire_gen}. *)

(** What a walk writes: [check'], the error finder, the decoder, or the step of
    a fold handing the outputs given. *)
type mode = Check | Refused | Decode | Fold of Plan.output list

(** Where a walk fails. *)
type failure =
  | Bounds  (** The window ends before the bytes read. *)
  | Check of Plan.field * Plan.check  (** A check of a field. *)
  | Where  (** A where clause. *)

type w
(** The state of a walk where it fails or accepts. *)

type pos
(** A position in the window of a walk. *)

val here : w -> int
(** [here w] is the offset, in the record, of the prefix [w] reads. *)

val value : w -> string -> Ir.t
(** [value w id] is the term of the variable [id] of the plan in [w]. *)

val values_rep : w -> Ir.rep
(** [values_rep w] is how [w] holds values. *)

val output_value : w -> Plan.output -> Ir.t
(** [output_value w o] is the term of the output [o] in [w]. *)

val unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [unsupported fmt] raises {!Plan.Unsupported}. *)

val int : Ir.rep -> int -> Ir.t
(** [int rep n] is the constant [n] held as [rep]. *)

val conv : from:Ir.rep -> into:Ir.rep -> Ir.t -> Ir.t
(** [conv ~from ~into e] is [e] held as [into]. *)

val run :
  ?short:bool ->
  Target.t ->
  Plan.t ->
  mode ->
  win:Ir.var ->
  limit:Ir.t ->
  known:int ->
  fail:(w -> failure -> Ir.t) ->
  accept:(w -> pos -> Ir.t) ->
  Ir.t
(** [run t plan mode ~win ~limit ~known ~fail ~accept] is the walk of [plan]
    over the window [win] of [limit] bytes, of which [known] are known to be in
    the buffer. It answers [fail] where a check fails and [accept] where all
    pass. With [~short:true], each field is read in a guard of its own, so that
    [fail w Bounds] answers where the window ends inside it.

    Raises {!Plan.Unsupported} for a plan the walk does not cover. *)

val size : Ir.t -> int
(** [size e] is the number of nodes of [e]. *)

val loads : Ir.t -> bool
(** [loads e] is [true] iff [e] loads from a window. *)

val calls : string -> Ir.t -> bool
(** [calls name e] is [true] iff [e] calls the function [name]. *)

val callees : Ir.t -> string list
(** [callees e] is the functions of the module [e] calls. *)
