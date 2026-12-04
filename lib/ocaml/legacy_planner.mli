(** What the OCaml generator took from its planner beside {!Wire_gen.Plan}: the
    text of literals, masks and actions, and the refusal the generator raises
    inside. {!Wire_gen.Ir} replaces them; this module goes with the old
    generator. Internal to {!Wire_ocaml}. *)

module T = Wire.Private.Types

type plan = Wire_gen.Plan.t
(** The plan of a codec. *)

(** {!Wire_gen.Plan}'s types again, so that a label read with this module open
    is the one the generator reads, not that of {!Wire_gen.Records.record}. *)

type output = Wire_gen.Plan.output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : Wire.Private.Layout.num option;
}

type field = Wire_gen.Plan.field = {
  id : string;
  name : string;
  label : string;
  path : string list;
  offset : int;
  store : Wire.Private.Layout.store;
  checks : Wire_gen.Plan.check list;
  enum : (string * int list) option;
  map : string option;
  bit : bool;
  default : int64 option;
  chosen : (bool T.expr * output) option;
  output : output option;
}

type sub = Wire_gen.Plan.sub = {
  var : string;
  path : string list option;
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}

exception Unsupported of string
(** {!Wire_gen.Plan.Unsupported}: raised with the reason when a codec has a
    shape the generator does not handle. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Unsupported} with the formatted reason. *)

val planned : (unit -> 'a) -> 'a
(** [planned f] is [f ()], whose [Invalid_argument], a shape {!Wire_gen.Plan}
    refuses, is raised as {!Unsupported}. *)

type target = [ `OCaml | `OxCaml ]
(** The compiler the generated code is for. *)

val pp_list : string list Fmt.t
(** [pp_list] prints strings separated by spaces. *)

val int_lit : int -> string
(** [int_lit n] is [n] as a literal the generated code can hold on a target
    whose ints have 31 bits: a wider one goes through [int64]. *)

val mask : int -> string
(** [mask width] is the text of the mask of the [width] low bits, [width] at
    most 32. *)

(** {1 Actions}

    An action is written as expressions, which need no local function and bind
    no variable: one that holds where it succeeds, and one for the value each
    output it sets has where it ends. *)

type syntax = {
  test : bool T.expr -> string;
  value : int T.expr -> string;
  ite : string -> string -> string -> string;
}
(** How a target writes a condition, a value and [ite c a b], [a] where [c]
    holds and [b] otherwise. *)

val act_ok : syntax -> Wire_gen.Plan.stmt list -> string
(** [act_ok sx stmts] is the condition that holds where [stmts] succeed:
    ["true"] or ["false"] when the statements decide it alone. The statements
    after a [Cond] are copied into both branches, and a variable they bind is
    read as the expression it was last bound to on the path. *)

val act_value :
  syntax -> string -> Wire_gen.Plan.stmt list -> string * Wire_gen.Plan.Sset.t
(** [act_value sx v stmts] is the value of [v] where [stmts] end, from the value
    it has where they start, and the variables it reads, [v] included when that
    value can be the one it started with. *)
