(** The scanner generated for a structured codec.

    A function that checks a record in place and hands its named scalars to a
    consumer, without building a value. Internal to {!Wire_ocaml}. *)

open Legacy_planner

val codec_plan : 'a Wire.Codec.t -> plan
(** [codec_plan c] is the plan of [c], with no check of the OCaml names its
    outputs take. Raises {!Legacy_planner.Unsupported} on a shape the generator
    does not handle. *)

val scan_plan : 'a Wire.Codec.t -> plan
(** [scan_plan c] is the plan a scanner of [c] follows. Raises
    {!Legacy_planner.Unsupported} on a shape the generator does not handle. *)

val scanner_fields : 'a Wire.Codec.t -> (string * bool) list
(** [scanner_fields c] is the scalars a scanner of [c] hands out; see
    {!Wire_ocaml.outputs}. *)

type scan = {
  plan : plan;
  fold : string;  (** The fold being written. *)
  selected : output list;
  m : Emitter.mode;
  ppf : Format.formatter;
  taken : (string, unit) Hashtbl.t;
  args : arg list option;
      (** The arguments the fold hands [f], which it takes with [invalid] as
          arguments; [None] for a fold that calls a visitor by name. *)
}
(** What a scanner is written from: the plan, the outputs it hands out, the mode
    of its walks, where it writes, the names of the functions it has written and
    how its fold is given its consumer. *)

and arg = {
  label : string;  (** The label [f] takes it with: its path joined by ['_']. *)
  value : output;  (** Its output. *)
  typed : string -> string;
      (** The text of its value in its carrier, from that of an [int], or of the
          [int64] of its word when it is a field of 64 bits. *)
  word : bool;  (** It is a field of 64 bits. *)
  bit : bool;  (** It is a {!Wire.bit}: [f] takes its value tested against 0. *)
  own : output option;  (** Its presence, when the field is optional. *)
  default : string option;
      (** The text of its default, which it takes where {!field-own} is absent,
          when the field is optional with a default. *)
  layered : bool;  (** It is reached through a layer: one option more. *)
  layer : output option;
      (** The presence of the innermost optional layer of its path. *)
  cases : cases option;
      (** For a casetype or a union, the case [f] takes in place of
          {!field-value}. *)
}
(** A field a fold hands its [f]. *)

and cases = {
  variant : string;  (** The module of the variant of its cases' views. *)
  tag : scalar option;  (** The tag the default case carries. *)
  arms : case list;  (** Its cases, in the order of their gates. *)
}
(** A casetype or a union a fold hands as the case its tag selects. *)

and case = {
  ctor : string;  (** Its constructor in {!field-variant}. *)
  default_case : bool;  (** It is the default, which carries the tag. *)
  present : output;  (** Its presence. *)
  body : case_body;  (** What it carries. *)
}
(** A case of a casetype or a union. *)

(** The body of a case. *)
and case_body =
  | No_body  (** Nothing. *)
  | Scalar of scalar  (** A scalar. *)
  | View of { view : string; at : int }
      (** The view [{ buf; off }] of the record of the module [view], at [at]
          bytes from the start of the record that holds the case. *)
  | Bytes_at of { slice : bool; at : int; size : int Wire.Private.Types.expr }
      (** The [size] bytes at [at] bytes from the start of that record: a slice
          of the buffer when [slice], a copy otherwise. *)

and scalar = {
  out : output;  (** Its output. *)
  carry : string -> string;
      (** The text of its value in its carrier, from that of an [int], or of the
          [int64] of its word when {!field-wide}. *)
  wide : bool;  (** It is a field of 64 bits. *)
}
(** A scalar a fold hands out. *)

val slots : plan -> output list -> output list
(** [slots plan outputs] is the outputs among [outputs] that are slots; see
    {!Wire_ocaml.Plan.slots}. *)

val step : string
(** [step] is the name of the walks of the fold of a module, as the F* rendering
    names them: [fold_step], [fold_step_frames] and [fold_step_index]. *)

type fold = {
  name : string;  (** Its name. *)
  selected : output list;  (** The outputs its walk binds and hands out. *)
  args : arg list;  (** What it hands [f], in order. *)
}
(** A fold a module declares. *)

val iter_of : string -> string
(** [iter_of name] is the name of the iter beside the fold [name]: [iter] beside
    [fold], [<name>_iter] beside any other. *)

val step_names : string -> string list
(** [step_names name] is the names of the walks of the fold [name]: those of
    [fold] are {!step} and its suffixes. *)

val walks :
  ?decide:(Decision.t -> unit) ->
  ?modules:bool ->
  target:[ `OCaml | `OxCaml ] ->
  ?folds:fold list ->
  ?check:bool ->
  ?size:int ->
  taken:(string, unit) Hashtbl.t ->
  plan ->
  string
(** [walks ?decide ~target ?folds ?check ?size ~taken plan] is the walks of a
    module over [plan]: for each of [folds], its walk, its [_frames] and
    [_index], which take [~f] and [~invalid] after [~init] and call [f] with the
    [args] of the fold in order where a record passes and [invalid] where it
    does not; with no constant [size], its [_seq] too, the fold of records of
    variable size back to back, [_seq buf ~refused ~init ~f], which sets the
    [int ref] [refused] to the offset of the record it refuses. Then [check']:
    [check' b length ~off ~len], or [check' b length ~off] for a codec of
    constant [size], which answers [off] for a record it accepts and a negative
    [int] otherwise, unless [check] is [false] (defaults to [true]). Each
    function it writes is named apart from [taken], which it adds to. [decide]
    is given each decision the walks take, in the order it writes them. On
    OxCaml the walks open with the modules of the runtime they read, unless
    [modules] is [false] (defaults to [true]), for walks written after others.
*)

val pp_fold :
  Format.formatter -> name:string -> size:int option -> fold list -> unit
(** [pp_fold ppf ~name ~size folds] writes each of [folds] of the module [name],
    whose records take [size] bytes when constant, over the walks of {!walks},
    and the functions that find the error of the first record one refuses. It
    calls [validate], [check'] and [no_error]. *)

val pp_fold_errors : Format.formatter -> size:int option -> unit
(** [pp_fold_errors ppf ~size] writes [window_error], [window_ok], [slot_error]
    and [frame_error], which find the error of the first record a fold or a
    reduction refuses; {!pp_fold} writes them where it writes a fold. *)

val fold_back : fold:string -> step:string -> size:int option -> string
(** [fold_back ~fold ~step ~size] is the text of the fold [fold] over records
    back to back with the walks [step], of [buf] from [init] with [f] and
    [stop]: [Ok acc], or [Error (e, acc)] at the first record [stop] refuses by
    raising [Refused acc]. *)

val without_dead_bindings : string -> string
(** [without_dead_bindings text] is [text] without the bindings it never reads.
*)

val mentions : string -> string -> bool
(** [mentions x text] is [true] when the identifier [x] occurs in [text]. *)

val formal_inputs : field list -> string -> string
(** [formal_inputs inputs body] is the labelled arguments of [inputs], by their
    variables, that a function whose body is [body] takes: [" ~v"] for one the
    body reads, [" ~v:_"] for any other. *)

val selected : plan -> string list option -> output list
(** [selected plan names] is the outputs of [plan] named in [names], all of them
    when [names] is [None]. Raises {!Legacy_planner.Unsupported} on a name
    [plan] does not hand out. *)

type frame = { name : string; params : (string * string) list; need : int }
(** The walk of a frame of a frame loop rendered as an F* function: its name,
    its parameters each with its F* type, which states what the loop ensures of
    it, and the bytes the loop knows a frame holds. *)

type fstar = {
  body : string;
  notes : Emitter.note list;
  handed_out : output list;
  frame : frame option;
}
(** The F* rendering of a fold: its text, what its walk states of each binding,
    the outputs it hands out and, for the walk of a frame, the function it is.
*)

val fstar_step : ?fields:string list -> step:string -> 'a Wire.Codec.t -> fstar
(** [fstar_step ?fields ~step c] is the F* rendering of [fold_step] and
    [fold_step_within], the fold of [c] named [fold_step] whose visitor is the
    module [step], with values in [int64]: they call [step]'s [invalid] and
    [valid] by name. It is the walk of the OCaml one, with in place each
    function the OCaml one cuts out. Raises {!Legacy_planner.Unsupported} on a
    codec whose walk needs a slot. *)

val fstar_ox_step :
  ?fields:string list -> step:string -> 'a Wire.Codec.t -> fstar
(** [fstar_ox_step ?fields ~step c] is {!fstar_step} for the OxCaml scanner of
    [c], whose values and positions are [int64_u], written as their 64-bit
    patterns. *)

val fstar_frame :
  ?fields:string list ->
  ox:bool ->
  index:bool ->
  step:string ->
  'a Wire.Codec.t ->
  fstar
(** [fstar_frame ?fields ~ox ~index ~step c] is the F* rendering of the walk of
    a frame of the loop of [fold_step_frames], or with [index] of
    [fold_step_index], of the fold {!fstar_step} renders, of OxCaml with [ox]:
    the walk of a frame the loop knows to hold the bytes it tests, with the
    fields it loads ahead as parameters. *)
