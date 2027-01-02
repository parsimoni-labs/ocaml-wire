(** The records the views of a module reach, each planned on its own: each
    record a field holds is a span of the variable that stands for its size in
    the plan of the record around it ({!Plan.apart}). *)

open Plan

(** A member's [presence] is that of the optional field it is, whose accessor
    answers an option. *)
type member =
  | Scalar of { name : string; field : field; presence : output option }
  | Sub of { name : string; sub : sub; presence : output option }
  | Bytes of {
      name : string;
      label : string;
      at : bytes_at;
      slice : bool;
      uint : T.endian option;
      presence : output option;
    }
  | Elements of {
      name : string;
      label : string;
      node : node;
      slice : bool;
      presence : output option;
    }
  | Choice of {
      name : string;
      module_name : string;
      switch : switch;
      arms : (arm * body) list;
    }
  | Result of { name : string; field : field }

and bytes_at = Fixed of field | Sized of node

and body =
  | Value of field
  | Held of sub
  | Span_bytes of { at : bytes_at; slice : bool }
  | Nothing

type record = {
  id : int;
  codec_name : string;
  module_name : string option;
  struct_ : T.struct_;
  plan : Plan.t;
  subs : sub list;
  fixed : int;
  fixed_size : int option;
  members : member list;
}

type t = { root : record; records : record list; size : int option }

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the codec of each record of [t], and the module it has,
    one a line. *)

val make : ?maps:maps -> ?reserved:string list -> 'r Wire.Codec.t -> t
(** [make ~maps c] is every record the views of [c]'s module reach, once, their
    fields under [maps] read through them. An accessor takes its field's name,
    suffixed with ['_'] where that is one of {!root_names}, of [reserved] or a
    name the module binds, as a keyword is. *)

val root_names : string list
(** [root_names] is the values the module of every codec defines at its top
    level. *)

val sub_names : string list
(** [sub_names] is the values the module of a record a field holds defines. *)

val helper_names : string list
(** [helper_names] is the helpers the module binds at its top level, which an
    accessor of that name would shadow. *)

val module_of_codec : string -> string
(** [module_of_codec name] is the module of the records of the codec [name]:
    [CapturedIPv4] is [Captured_ipv4]. *)

val member_name : member -> string
(** [member_name m] is the name of the accessor of [m]. *)

val sub_name : string -> string
(** [sub_name n] is the accessor of the view of the record the field whose
    accessor is [n] holds: [sub_ipv4] for [ipv4], whose accessor copies the
    record. *)

val rust_name : string -> string
(** [rust_name n] is the Rust spelling of the name [n] lowering gives a field,
    the field's own name escaped for Rust: the OCaml [method_], the field
    [method], is [method]. *)

val rust_member : string -> string
(** [rust_member n] is the Rust method of the accessor named [n]: as
    {!rust_name}, with the escape for a value of the OCaml module undone, as no
    value shadows a method. *)

val record_of_sub : t -> sub -> record
(** [record_of_sub t sub] is the record of [t] the field [sub] holds. *)

val direct : record -> field -> bool
(** [direct r f] is [true] when [f] is read with one load and no check: at a
    constant offset inside the bytes a view of [r] holds, and not chosen against
    its default by a condition. *)

val settable : record -> (string * field) list
(** [settable r] is the fields of [r] a setter writes in place. *)

val carries_stop : t -> record -> bool
(** [carries_stop t r] is [true] when a view of [r] holds its window's end. *)

val case_span : node list -> arm -> int T.expr option
(** [case_span nodes a] is the size of the case [a] when its body is a span. *)
