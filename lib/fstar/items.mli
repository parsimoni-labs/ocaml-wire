(** The items of a record as 3D lays it out, which [Flat] reads field by field.
*)

module T := Wire.Private.Types

exception Refused of string
(** A record the F* reading does not cover, with what it holds. *)

val fail_unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail_unsupported fmt] raises {!Refused} with the text [fmt] formats. *)

val label : string -> string
(** [label name] is [name] as the generated module names its outputs. *)

(** The kind of an output of a reading. *)
type kind = Int | Int64 | Bool | Option | Float32 | Float64

type output = { name : string; kind : kind }
(** An output of a reading: an argument of its [valid]. *)

val type_of : output -> string
(** [type_of o] is the F* type of [o]. *)

type elem = {
  var : string option;
  size : int T.expr;
  conds : bool T.expr list;
  typed : bool;
  scalars : (string * (string -> string)) list;
  carrier : string;
  load : string;
  sign : int option;
  bools : string list;
  float : string option;
  chosen : (bool T.expr * string) option;
  elems : (int * string option) option;
}
(** A word of [size] bytes: the variable that holds it, the checks it must pass,
    and the outputs read from it. *)

(** An item of a record, in the order 3D reads them. *)
type item =
  | Word of elem
  | Scan of scan
  | Sub of { name : string; tag : string; fields : T.field list }
  | Opt of { name : string; present : bool T.expr; body : body; node : node }
  | Region of region
  | Flag of { name : string; cond : bool T.expr }
  | Const of { name : string; value : string }
  | Cases of { name : string; tag : elem; arms : arm list }
  | Elems of {
      name : string;
      size : int T.expr;
      stride : int;
      fields : T.field list;
    }

(** What an optional field holds where it is present: a codec, or a region of
    one. *)
and body = Codec_body of T.field list | Region_body of region

(** The bytes to the end of the window: any, zeros, or a NUL-terminated string,
    in a region of [n] bytes where [Nul (Some n)]. *)
and scan = All | Zeros | Nul of int option

and region = {
  size : int T.expr;
  at_most : bool;
  tag : string;  (** The 3D struct of its codec. *)
  fields : T.field list;
  where : bool T.expr option;
}
(** A window of [size] bytes read as a codec. *)

and node = { struct_ : string; formals : T.param list }
(** The 3D struct an optional field's casetype applies where the field is
    present, and the values of the enclosing struct it takes. *)

and arm = {
  label : string;
  k : int option;
  fields : T.field list;
  guard : bool T.expr option;
}
(** A case of a casetype: its label, its tag ([None] for the default) and its
    body. *)

val layout :
  (T.bitfield_base
  * T.bit_order
  * int
  * (string option * int * int * bool) list
  * bool T.expr list)
  option ->
  T.field list ->
  item list
(** [layout group fields] is the items of [fields], [group] the bitfield word
    being filled, if any.

    @raise Refused on a field the reading does not cover. *)

val refs : 'a T.expr -> string list
(** [refs e] is the fields [e] reads. *)

val fexpr : (string -> string) -> 'a T.expr -> string
(** [fexpr lookup e] is the F* text of [e], [lookup] the text of a field. *)

val choose : (string -> string) -> elem -> string -> string
(** [choose lookup e y] is the F* text of the value [y] of [e], or of the
    default [e] takes where its condition fails. *)

val output_name : string list -> string -> string
(** [output_name path name] is the output [name] under [path]. *)

val body_fields : body -> T.field list
(** [body_fields b] is the fields of the codec of [b]. *)

val absent : string list -> item list -> (string * string) list
(** [absent path items] is each output of [items] under [path] with its value
    where an optional field holding them is absent. *)

val absent_arm : string list -> arm -> (string * string) list
(** [absent_arm path a] is {!absent} of the case [a]. *)
