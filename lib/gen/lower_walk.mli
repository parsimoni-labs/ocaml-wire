(** The one walk over a plan that writes every function that checks a record, as
    a code tree. Internal to {!Wire_gen}. *)

(** What a placing walk finds, from the start of its record. *)
type target =
  | Field of string
      (** The field of that id: its position, where the condition that chooses
          its value between its bytes and its default holds. *)
  | Case of string
      (** The run of cases that holds the gate of that presence, where it
          starts: the caller tests the tag. *)
  | Sub of string
      (** The record kept apart whose size that variable stands for, where it
          starts. *)
  | Node of Plan.node
      (** That span, tail or array, where it starts: of a span or an array, once
          its size is tested ({!placed}). *)
  | Assigned of string  (** The output parameter of that id, once set. *)
  | End  (** Where the record ends. *)

(** What a walk writes: [check'], the error finder, the decoder, the step of a
    fold handing the outputs given, or the placing of a target in a view: an
    unchecked walk, which tests each read against its window and the conditions
    of the optional fields around the target, but none of the record's checks,
    which the check that gave the view made. *)
type mode =
  | Check
  | Refused
  | Decode
  | Fold of Plan.output list
  | Place of target

(** Where a walk fails. *)
type failure =
  | Bounds  (** The window ends before the bytes read. *)
  | Error of { at : Ir.t; field : string list; error : Ir.error }
      (** In a walk that finds the error, the codec's [error] at [at], from the
          start of the walk's window, naming [field]: an end of input in a walk
          that names it, or a byte of a field that takes the rest of its window,
          or an action. *)
  | Check of Plan.field * Plan.check  (** A check of a field. *)
  | Where  (** A where clause. *)
  | Action of Plan.field  (** The action of a field. *)
  | Found of Ir.t
      (** In a walk that finds the error, the error, an [Ir.Err] term, that the
          walk of a record kept apart found in it. *)

type refuse =
  Plan.sub ->
  at:Ir.t ->
  room:Ir.t ->
  ok:(Ir.t -> Ir.t) ->
  error:(Ir.t -> Ir.t) ->
  Ir.t
(** The call of the walk that finds the error of a record kept apart:
    [call s ~at ~room ~ok ~error] walks the record [s] at [at], an [int] from
    the start of the window the walk started in, in the [room] bytes after it,
    an [int], then answers [ok e] with [e] where it ends, from that start, or
    [error x] with the error [x] found in it, its field path through [s]. *)

type w
(** The state of a walk where it fails or accepts. *)

type pos
(** A position in the window of a walk. *)

val field_at : w -> int -> Ir.t
(** [field_at w k] is the offset [k] of the prefix [w] reads, from the start of
    the walk's window, as an [int]. *)

val value : w -> string -> Ir.t
(** [value w id] is the term of the variable [id] of the plan in [w]. *)

val values_rep : w -> Ir.rep
(** [values_rep w] is how [w] holds values. *)

val pos_term : w -> pos -> Ir.t
(** [pos_term w p] is the offset of [p] in the window of the walk [w]: where a
    record the walk accepts ends. *)

val offset : w -> pos -> (Ir.t * int) option
(** [offset w p] is [Some (e, n)] where {!pos_term} [w p] is one term [e] plus a
    constant [n > 0]. *)

val output_value : w -> Plan.output -> Ir.t
(** [output_value w o] is the term of the output [o] in [w]. *)

val position : w -> pos -> Ir.t
(** [position w p] is the term of [p], from the start of the window the walk
    started in: a placing walk's answer. *)

val case_start : w -> Plan.output -> Ir.t option
(** [case_start w p] is where the body of the case of presence [p] starts, from
    the start of the window its dispatch reads, as an [int]: the position of
    that dispatch, where the walk reached one. *)

val room : w -> pos -> Ir.t
(** [room w p] is the bytes of [w]'s window after [p]: those of the region
    around [p], in a placing walk. *)

val guard : w -> pos -> int -> (w -> Ir.var -> int -> Ir.t) -> Ir.t
(** [guard w p n k] is [k w g d] where the [n] bytes at [p] lie in the window,
    [g] a window that holds them from [d], and [w]'s failure otherwise: no test
    where a test before covers them. *)

val in_buffer : w -> off:Ir.t -> Ir.t -> Ir.t
(** [in_buffer w ~off at] is where [at], a position of [w] as {!field_at} or a
    failure gives it, lies in the buffer of a record at [off]. *)

val origin : w -> (Ir.var * Ir.t) option
(** [origin w] is the buffer the window [w] started in lies in, and where that
    window starts in it, as {!run}'s [origin] gives them. *)

val placed : w -> Ir.t option
(** [placed w] is the size of the span or array a placing walk found, tested not
    negative and inside the window, held as {!values_rep}. *)

val term : w -> int Wire.Private.Types.expr -> Ir.t
(** [term w e] is [e] over the variables [w] binds, held as {!values_rep}. *)

val test : w -> bool Wire.Private.Types.expr -> Ir.t
(** [test w c] is the condition [c] over the variables [w] binds. *)

val word : w -> int Wire.Private.Types.expr -> Ir.t
(** [word w e] is [e] over the variables [w] binds, on the 64 bits of a word,
    held as {!word_rep}: where [e] reads a field of 8 bytes, every bit of its
    value. *)

val word_rep : w -> Ir.rep
(** [word_rep w] is the rep {!word} holds its words as. *)

val each_byte :
  w ->
  Ir.var ->
  string ->
  bool Wire.Private.Types.expr ->
  n:Ir.t ->
  ok:Ir.t ->
  bad:Ir.t ->
  Ir.t
(** [each_byte w win byte cond ~n ~ok ~bad] is [ok] where [cond] holds of each
    of the [n] bytes of [win], the byte bound to [byte], and [bad] at the first
    where it does not. [n] is held as positions are. *)

val unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [unsupported fmt] raises {!Plan.Unsupported}. *)

val int : Ir.rep -> int -> Ir.t
(** [int rep n] is the constant [n] held as [rep]. *)

val conv : from:Ir.rep -> into:Ir.rep -> Ir.t -> Ir.t
(** [conv ~from ~into e] is [e] held as [into]. *)

val as_rep : Ir.rep -> Ir.t -> Ir.t
(** [as_rep rep e] is [e] held as [rep], where the term says how it is held. *)

val run :
  ?short:bool ->
  ?eofs:bool ->
  ?subs:Plan.sub list ->
  ?ends:(Plan.sub -> at:Ir.t -> limit:Ir.t -> Ir.t) ->
  ?refuse:refuse ->
  ?inputs:Ir.t Plan.Smap.t ->
  ?origin:Ir.var * Ir.t ->
  ?below:int ->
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
    [fail w Bounds] answers where the window ends inside it. With [~eofs:true],
    a walk read so answers {!Eof} in place of {!constructor-Bounds}, as the
    codec names that end of input, and raises {!Plan.Unsupported} for a plan
    whose ends of input it does not name. [below] bounds [limit], the walk
    failing where it needs bytes past it.

    A placing walk ([Place t]) answers [accept] at [t] and [fail] where [t] is
    absent. It reads the records [subs] holds apart over their spans: one of
    constant size by its size, any other by [ends s ~at ~limit], where it ends
    or a negative position, from [at] in a window that ends at [limit], all held
    as positions are. The walk that finds the error walks them by [refuse]
    instead, and measures one of constant size that an optional field holds
    before it calls that walk, as the codec does.

    [inputs] is the term of each input parameter of [plan], an [int], by its id;
    each output parameter starts at 0. [origin] is the buffer [win] lies in and
    where [win] starts in it, an [int]: a fold that hands a case whose body is a
    record or bytes builds its view from them.

    Raises {!Plan.Unsupported} for a plan the walk does not cover, and
    [Invalid_argument] for a target [plan] does not hold or an input [inputs]
    lacks. *)

val answer : Ir.t -> Ir.t option
(** [answer e] is the term every exit of [e] answers, where [e] only tests and
    reads to choose among them and that term reads no variable [e] binds. *)

val size : Ir.t -> int
(** [size e] is the number of nodes of [e]. *)

val loads : Ir.t -> bool
(** [loads e] is [true] iff [e] loads from a window. *)

val calls : string -> Ir.t -> bool
(** [calls name e] is [true] iff [e] calls the function [name]. *)

val callees : Ir.t -> string list
(** [callees e] is the functions of the module [e] calls. *)
