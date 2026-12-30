(** The items of a record as 3D lays it out, which [Flat] reads field by field,
    each with the 3D type it is a value of where it is one of its own. *)

module T = Wire.Private.Types

exception Refused of string
(** A shape the F* reading does not read, with the reason. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Refused} with the message [fmt] formats. *)

(** {1 Outputs} *)

type kind = Int | Int64 | Bool | Option | Float32 | Float64

type output = { name : string; kind : kind }
(** An output of a fold, which [valid] takes. *)

val type_of : output -> string
(** [type_of o] is the F* type of [o]. *)

(** {1 Items} *)

type elem = {
  var : string option;
  size : int T.expr;
  conds : bool T.expr list;
  typed : bool;
  scalars : (string * string * (string -> string)) list;
  carrier : string;
  load : string;
  sign : int option;
  bools : string list;
  float : string option;
  chosen : (bool T.expr * string) option;
  elems : (int * string option) option;
  opt : (bool T.expr * int * string) option;
  widths : (string * int) list;
}
(** A field of the 3D struct, or a word of bitfields 3D packs into one: its
    variable in the reading, its size in bytes, its refinements, the scalars it
    holds (each a name, the label the module gives it and the F* text of its
    value from the variable) and the width in bits of each. *)

(** An item of a 3D struct. A 3D type is named as 3d.exe's F* names it: a nested
    codec is the struct [node]; an optional one the casetype [node] on its
    presence and [formals], whose case applies the type [child] to
    [child_formals]. *)
type item =
  | Word of elem
  | Scan of scan
  | Sub of { label : string; fields : T.field list; node : string }
  | Opt of {
      label : string;
      present : bool T.expr;
      body : body;
      node : string;
      formals : T.param list;
      child : string;
      child_formals : T.param list;
    }
  | Region of region
  | Flag of { label : string; cond : bool T.expr }
  | Const of { label : string; value : string }
  | Cases of { label : string; tag : elem; arms : arm list }
  | Elems of {
      name : string;
      size : int T.expr;
      stride : int;
      fields : T.field list;
    }

and body = Codec_body of T.field list | Region_body of region
and scan = All | Zeros | Nul of int option

and region = {
  size : int T.expr;
  at_most : bool;
  fields : T.field list;
  where : bool T.expr option;
  codec : string;  (** The 3D struct of its codec. *)
}

and arm = {
  label : string;
  k : int option;
  fields : T.field list;
  guard : bool T.expr option;
}

val fstar_name : string -> string
(** [fstar_name n] is the name 3d.exe's F* gives the 3D type [n]. *)

val layout :
  (T.bitfield_base
  * T.bit_order
  * int
  * ((string * string) option * int * int * bool) list
  * bool T.expr list)
  option ->
  T.field list ->
  item list
(** [layout None fields] is the items of a struct of [fields]. *)

val body_fields : body -> T.field list
(** [body_fields b] is the fields of the codec an optional field holds. *)

(** {1 Expressions} *)

type leaf = Name of string | Mask64 of int64

val leaves : 'a T.expr -> leaf list
(** [leaves e] is the names and the 64-bit masks [e] applies. *)

val refs : 'a T.expr -> string list
(** [refs e] is the names [e] reads. *)

val mask64 : Int64.t -> string option
(** [mask64 m] is the F* text of [m + 1] where [m] masks the low bits of a
    64-bit word. *)

val fexpr : (string -> string) -> 'a T.expr -> string
(** [fexpr lookup e] is the F* text of [e], [lookup] giving each name. *)

val choose : (string -> string) -> elem -> string -> string
(** [choose lookup e y] is the output of [e] whose value read is [y]. *)

(** {1 Names} *)

val output_name : string list -> string -> string
(** [output_name path l] is the name of the output of [l] under [path], as the
    module names its accessor. *)

val raw_name : string list -> string -> string
(** [raw_name path l] is the name of the output of [l] under [path] relative to
    a 3D type a record holds a value of. *)

val absent :
  ?name:(string list -> string -> string) ->
  string list ->
  item list ->
  (string * string) list
(** [absent path items] is the outputs of [items] under [path], each with its
    value where the optional field they lie under is absent. *)

val absent_arm :
  ?name:(string list -> string -> string) ->
  string list ->
  arm ->
  (string * string) list
(** [absent_arm path a] is the outputs of the case [a] where the tag selects
    another. *)
