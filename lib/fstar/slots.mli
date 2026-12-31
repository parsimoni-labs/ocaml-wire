(** What the loops over slots answer.

    [<step>_frames] and [<step>_frames_short] fold the walk of a frame over the
    slots of a buffer. Each is printed after a function that folds that walk
    over the slots in order, which its loops keep as the answer of the slots
    left and which it answers. *)

open Wire_gen

type spec = {
  before : string;  (** The fold of the walk over the slots. *)
  inv : string;  (** What a loop keeps of [acc] and [cursor]. *)
  post : string;  (** What the function answers, [r]. *)
  hidden : string option;
      (** The function whose body the queries of the loops leave out: they need
          what it answers, not how. *)
}

val short_name : string -> string
(** [short_name step] is the fold of [step] over the slots too short for the
    frame loops. *)

val long_name : string -> string
(** [long_name step] is the fold of [<step>_index_frame] over the slots. *)

val need : Ir.fn -> int option
(** [need f] is the stride below which the [<step>_frames] function [f] leaves
    its slots to [<step>_frames_short], [0] where it has no such loop. *)

val of_fn :
  ox:bool ->
  binders:(Ir.fn -> string list) ->
  (string, Ir.fn) Hashtbl.t ->
  Ir.fn ->
  spec option
(** [of_fn ~ox ~binders fns f] is what [f] answers where it is a loop over slots
    of the OCaml target whose walks [fns] holds, [binders g] the parameters of
    the function [g] as F* binds them. *)

val proved : (string, Ir.fn) Hashtbl.t -> Ir.fn -> bool
(** [proved fns f] is whether {!theorem} is of [f]. *)

val kept :
  string option ->
  names:string list ->
  after:(string * string) option * string option ->
  string list ->
  (r:string -> ty:string -> names:string -> string) option
(** [kept inv ~names ~after kept] is the type of the states of [names] that keep
    [kept], and [inv] where they hold [acc] and [cursor], as a function of its
    bound name, its type and its pattern; [None] where it keeps nothing. [after]
    is what holds once the statement that leaves the state has run: the test of
    a branch with no loop and the state that branch leaves, and the test of the
    loop that ended last. *)

val loop :
  string option ->
  names:string ->
  test:string ->
  params:string ->
  rty:string ->
  string * string * string
(** [loop inv ~names ~test ~params ~rty] is the parameters of a loop's function,
    the argument each call adds and the type it answers: [params], nothing and
    [rty] without [inv]; with it a proof of [inv], [()], and the states of [rty]
    that keep [inv] and fail [test]. *)

val answer : spec option -> pre:string option -> string -> string
(** [answer spec ~pre ret] is the type a function of type [ret] answers: what
    [spec] states of it, under the precondition [pre]. *)

val text : spec option -> pre:string -> string -> string
(** [text spec ~pre body] is the function [body] after its precondition [pre],
    and after the fold [spec] states it against. *)

val at : m:string -> string -> string
(** [at ~m text] is [text], the functions of the module [m], with [m] where a
    function's options name its module. *)

val theorem : codec:string -> (string, Ir.fn) Hashtbl.t -> string option
(** [theorem ~codec fns] is the proof that the loop over slots of [fns], where
    {!of_fn} states one, answers what the parser of [codec] answers on each slot
    in order, folded: [<step>_frames_is_3d]. *)

val ahead_premise : string list -> string -> string
(** [ahead_premise xs load] states that the fields [xs] read ahead are what
    [load] answers, each field a component of it. *)
