(** What the loops over slots and over an index answer.

    [<step>_frames] and [<step>_frames_short] fold the walk of a frame over the
    slots of a buffer, and [<step>_index] over the frames of an index. Each is
    printed after a function that folds that walk over the slots, or the frames,
    in order, which its loops keep as the answer of those left and which it
    answers. *)

open Wire_gen

type spec = {
  before : string;  (** The fold of the walk over the slots or frames. *)
  state : string list;  (** The variables {!field-inv} is of. *)
  inv : string;  (** What a loop keeps of {!field-state}. *)
  final : string option;
      (** What holds of [acc] alone once the statement that holds the loops has
          run. *)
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

val index_name : string -> string
(** [index_name step] is the fold of the walk over the frames of an index. *)

val need : Ir.fn -> int option
(** [need f] is the stride below which the [<step>_frames] function [f] leaves
    its slots to [<step>_frames_short], [0] where it has no such loop. *)

val back_shape : (string, Ir.fn) Hashtbl.t -> Ir.fn -> (string * int) option
(** [back_shape fns f] is, where [f] is a fold over records of a constant size
    back to back, the walk of a record its iterations call, a function of [fns],
    and the bytes of a record. *)

val of_fn :
  ox:bool ->
  binders:(Ir.fn -> string list) ->
  (string, Ir.fn) Hashtbl.t ->
  Ir.fn ->
  spec option
(** [of_fn ~ox ~binders fns f] is what [f] answers where it is a loop over an
    index, a loop over slots of the OCaml target, whose walks [fns] holds, or
    the search of the first slot or frame [window_ok] refuses; [binders g] is
    the parameters of the function [g] as F* binds them. [ox] is whether [fns]
    is of the OxCaml target, whose walk of a frame takes its positions as
    [int64_u]. *)

val proved : ox:bool -> (string, Ir.fn) Hashtbl.t -> Ir.fn -> bool
(** [proved ~ox fns f] is whether {!theorem} is of [f]. *)

val kept :
  spec option ->
  names:string list ->
  after:(string * string) option * string option ->
  loops:bool ->
  string list ->
  (r:string -> ty:string -> names:string -> string) option
(** [kept spec ~names ~after ~loops kept] is the type of the states of [names]
    that keep [kept], and what [spec] keeps where they hold its {!field-state},
    or its {!field-final} where they are [acc] alone and [loops], the statement
    that leaves the state holding a loop; a function of its bound name, its type
    and its pattern, [None] where it keeps nothing. [after] is what holds once
    that statement has run: the test of a branch with no loop and the state that
    branch leaves, and the test of the loop that ended last. *)

val loop :
  spec option ->
  names:string ->
  test:string ->
  params:string ->
  rty:string ->
  string * string * string
(** [loop spec ~names ~test ~params ~rty] is the parameters of a loop's
    function, the argument each call adds and the type it answers: [params],
    nothing and [rty] without [spec]; with it a proof of what it keeps, [()],
    and the states of [rty] that keep it and fail [test]. *)

val answer : spec option -> pre:string option -> string -> string
(** [answer spec ~pre ret] is the type a function of type [ret] answers: what
    [spec] states of it, under the precondition [pre]. *)

val text : spec option -> pre:string -> string -> string
(** [text spec ~pre body] is the function [body] after its precondition [pre],
    and after the fold [spec] states it against. *)

val at : m:string -> string -> string
(** [at ~m text] is [text], the functions of the module [m], with [m] where a
    function's options name its module. *)

val theorem :
  ox:bool -> codec:string -> (string, Ir.fn) Hashtbl.t -> string option
(** [theorem ~ox ~codec fns] is the proof that the loops of [fns] over slots and
    over an index, where {!of_fn} states one, answer what the parser of [codec]
    answers on each slot, or frame, in order, folded: [<step>_frames_is_3d] and
    [<step>_index_is_3d]. *)

type loops = {
  stride : string option;
      (** The walk whose loop over slots has a theorem, [<step>_frames_is_3d].
      *)
  index : string option;
      (** The walk whose loop over an index has one, [<step>_index_is_3d]. *)
  back : (string * int) option;
      (** The loop over records back to back that has one, [<loop>_is_3d], and
          the bytes of a record. *)
  slot_search : bool;
      (** [refused_slot] answers [first_refused_slot] of its arguments. *)
  frame_search : bool;
      (** [refused_frame] answers [first_refused_frame] of its arguments. *)
}
(** The loops {!theorem} is of, and the searches of a refused window a function
    of their answer is stated beside. *)

val loops : ox:bool -> (string, Ir.fn) Hashtbl.t -> loops
(** [loops ~ox fns] is the loops and the searches of [fns]. *)

val ahead_premise : string list -> string -> string
(** [ahead_premise xs load] states that the fields [xs] read ahead are what
    [load] answers, each field a component of it. *)
