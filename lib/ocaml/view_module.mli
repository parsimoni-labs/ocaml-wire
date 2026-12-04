(** The views generated beside a scanner: a check that answers a view, an
    accessor per named field, and a module per record a field holds. Internal to
    {!Wire_ocaml}. *)

open Wire_gen.Plan
open Wire_gen.Records
open Legacy_planner

val pp : Wire_gen.Records.t Fmt.t
(** [pp] prints the plan of the views: each record, the records it holds first,
    with the accessor of each of its members. *)

val carrier : field -> (string * string) option
(** [carrier f] is the module of the type of [f]'s value and the proof that its
    values are [int]s, or [None] when that type is [int]. *)

val ml :
  ?values:(record -> string) ->
  target:target ->
  Wire_gen.Records.t ->
  string * bool
(** [ml ?values ~target t] is the views of [t] but the root's [check]
    ({!View_check.pp_check}), and whether they read [mask32]. They read
    [Int32_u] and [Int64_u] unbound. [values r] is written after the members of
    [r], in its module. *)

val typed : field -> string -> string
(** [typed f x] is the text of the [int] [x] in the carrier of [f]'s value. *)

val typed_zero : field -> string
(** [typed_zero f] is the text of the value of [f] where it is absent: its
    default, or 0 in its carrier. *)

val carrier_type : field -> string
(** [carrier_type f] is the type of [f]'s value: its carrier's type, such as
    [Wire_runtime.UInt16.t], or [int]. *)

(** {1 Inputs}

    A record's input parameters are labelled arguments: of its module's own
    functions by their variables, as [int]s, and of its public ones by their
    labels, in their carriers. Its view holds them. *)

val inputs_args : record -> string
(** [inputs_args r] is [" ~v"] for the variable [v] of each input of [r]. *)

val inputs_public : record -> string
(** [inputs_public r] is [" ~l:v"] for the label [l] and the variable [v] of
    each input of [r]. *)

val inputs_convert : record -> string
(** [inputs_convert r] binds the variable of each input of [r] to the [int] its
    carrier holds, each binding a line. *)

val inputs_fields : record -> string
(** [inputs_fields r] is ["; v"] for the variable [v] of each input of [r], the
    fields of a view. *)

val validate_fn : record -> string
(** [validate_fn r] is the name of the function that validates a record of [r]
    with its inputs as [int]s, [validate] when it has none. *)

val gated : record -> field -> bool
(** [gated r f] is [true] when an optional field of [r] holds [f]. *)

val element :
  target:target ->
  t:Wire_gen.Records.t ->
  slice:bool ->
  elems ->
  string ->
  string * string
(** [element ~target ~t ~slice e at] is the value of an element of [e] at [at],
    and its type. *)

val boxed : field -> bool
(** [boxed f] is [true] when the accessor of [f] returns a boxed value: a float
    or an integer of 64 bits. *)

val view_param : target -> string
(** [view_param target] is the type of a view as an accessor takes it: [local]
    on OxCaml. *)

val setter_name : string -> string
(** [setter_name name] is the setter of the accessor [name]. *)

val module_name : Wire_gen.Records.t -> sub -> string
(** [module_name t sub] is the module of the record [sub] holds. *)

val pp_choice_types :
  Format.formatter -> t:Wire_gen.Records.t -> sig_:bool -> member -> unit
(** [pp_choice_types ppf ~t ~sig_ m] prints the module of the variants of the
    casetype or union [m], its signature with [sig_]; nothing for any other
    member. *)
