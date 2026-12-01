(** The views generated beside a scanner: a check that answers a view, an
    accessor per named field, and a module per record a field holds. Internal to
    {!Wire_ocaml}. *)

open Planner

(** A named member of a record's view. *)
type member =
  | Scalar of { name : string; field : field }  (** An integer field. *)
  | Present of { name : string; presence : output }
      (** The presence of an optional field that holds no record. *)
  | Sub of { name : string; sub : sub; presence : output option }
      (** A record a field holds, with its presence when optional. *)
  | Bytes of {
      name : string;
      label : string;
      at : bytes_at;
      slice : bool;
      uint : T.endian option;
    }
      (** A named field of bytes, its label, where its bytes are, whether it is
          a slice rather than a string and, for a [uint_var] whose size the
          record gives, the byte order of the unsigned integer its bytes hold.
      *)
  | Elements of { name : string; label : string; node : node; slice : bool }
      (** A named array or repeat, its label, its {!Planner.Elems} node and
          whether its elements are slices rather than strings. *)
  | Choice of {
      name : string;
      module_name : string;
      switch : switch;
      arms : (arm * body) list;
    }
      (** A named casetype or union, the module of the variants of its cases,
          its {!Planner.switch}, and each case with its body. *)
  | Result of { name : string; field : field }
      (** An output parameter of the root, as {!Planner.plan.results} holds it.
      *)

(** Where the bytes of a field are: at a constant offset in a prefix, or in a
    {!Planner.Span} or a {!Planner.Tail} of the plan. *)
and bytes_at = Fixed of field | Sized of node

(** The body of a case: a scalar, a record, or nothing. *)
and body = Value of field | Held of sub | Nothing

type record = {
  id : int;  (** The id of its codec; [-1] for the root. *)
  codec_name : string;
  module_name : string option;  (** [None] for the root. *)
  struct_ : Wire.Private.Types.struct_;  (** Its codec's struct. *)
  plan : plan;  (** Its plan, with the records it holds kept apart. *)
  subs : sub list;
  fixed : int;
      (** The bytes at constant offsets a view of it is known to hold. *)
  fixed_size : int option;
  members : member list;
}
(** A record a scan reaches. *)

type t = { root : record; records : record list; size : int option }
(** The views of a codec: its root, and every record it holds, each once, those
    a record holds before it, and the codec's size when it is constant, which
    takes [check]'s window away. *)

val pp : t Fmt.t
(** [pp] prints the plan of the views: each record, the records it holds first,
    with the accessor of each of its members. *)

val module_of_codec : string -> string
(** [module_of_codec name] is the module of the records of the codec [name]:
    [CapturedIPv4] is [Captured_ipv4]. *)

val carrier : Planner.field -> (string * string) option
(** [carrier f] is the module of the type of [f]'s value and the proof that its
    values are [int]s, or [None] when that type is [int]. *)

val root_names : string list
(** [root_names] is the values the module of every codec defines at its top
    level. *)

val of_codec : ?reserved:string list -> 'r Wire.Codec.t -> t
(** [of_codec ?reserved c] is the views of [c]. An accessor takes its field's
    name, suffixed with ['_'] where that is a value of the module, one of
    {!root_names} or of [reserved], as a keyword is. Raises
    {!Planner.Unsupported} on a shape the scanner does not handle. *)

val ml :
  ?values:(record -> string) ->
  ?ends:bool ->
  target:target ->
  t ->
  string * bool
(** [ml ?values ~ends ~target t] is the views of [t] but the root's [check]
    ({!pp_check}), and whether they read [mask32]. They read [Int32_u] and
    [Int64_u] unbound. [values r] is written after the members of [r], in its
    module. With [ends] (defaults to [false]), the root has
    [end_at buf len off], where the record at [off] ends, which a fold of
    records back to back reads. *)

val frame_only : t -> bool
(** [frame_only t] is [true] when only the frame refuses a record of [t]: its
    size is constant and no field has a check, an enum or a map. *)

val pp_check : Format.formatter -> t -> unit
(** [pp_check ppf t] prints the root's [check], which makes the answer of the
    walk's [check'] a view, or calls the out-of-line [refused] for the codec's
    error, through the module's [validate], [min_size] and [no_error]. Where
    {!frame_only} holds, [check] tests the frame and builds the end of input
    itself, and reads neither [check'] nor [validate]. *)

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

val record_of_sub : t -> sub -> record
(** [record_of_sub t sub] is the record of [t] the field [sub] holds. *)

val slice_of : Wire.Private.Types.struct_ -> string -> bool option
(** [slice_of s label] is whether the named field of bytes [label] of [s] is a
    slice rather than a string, [None] when it is no such field. *)

val gated : record -> field -> bool
(** [gated r f] is [true] when an optional field of [r] holds [f]. *)

val direct : record -> field -> bool
(** [direct r f] is [true] when [f] is read with one load and no check: at a
    constant offset inside the bytes a view of [r] holds. *)

val element :
  target:target -> t:t -> slice:bool -> elems -> string -> string * string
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

val module_name : t -> sub -> string
(** [module_name t sub] is the module of the record [sub] holds. *)

val pp_choice_types : Format.formatter -> t:t -> sig_:bool -> member -> unit
(** [pp_choice_types ppf ~t ~sig_ m] prints the module of the variants of the
    casetype or union [m], its signature with [sig_]; nothing for any other
    member. *)

val member_name : member -> string
(** [member_name m] is the name of the accessor of [m]. *)

val settable : record -> (string * field) list
(** [settable r] is the fields of [r] a setter [set_<name>] writes, each with
    its accessor's name: an integer or a bitfield at a constant offset inside
    the bytes a view of [r] holds, which no constraint, enum, size, presence or
    where clause reads. *)

(** {1 Windows}

    A field that takes the rest of its window reads up to the end of its buffer,
    or of the region of its record around it. A record that ends where its
    window does has a value only in a window, which a view does not hold: the
    decoder of the values hands it the window's end. *)

val carries_stop : t -> record -> bool
(** [carries_stop t r] is [true] when a view of [r] holds the end of its window:
    [r] has a field that takes the rest of its window or ends at a zero byte, or
    holds a record whose views do. Its accessors read no byte past that end, and
    the view of a record it holds ends where the region around that record does,
    or else where its own does. *)
