(** The records of a codec as the module {!Wire_rust} writes names them: the
    module of each, the Rust types of their values, and their members by label.
    Internal to {!Wire_rust}. *)

module T = Wire.Private.Types
module P = Wire_ocaml.Plan

val pr : Buffer.t -> ('a, Format.formatter, unit, unit) format4 -> 'a
(** [pr b fmt] adds the formatted line to [b]. *)

val counter : unit -> string -> string
(** [counter () prefix] is [prefix] numbered apart from the names the same
    [counter ()] answered before: a source of fresh names. *)

type ctx = {
  all : P.records;
  r : P.record;
  scope : P.Scope.t;
  up : string;  (** The path to the module that holds every record's. *)
}
(** A record being written: every record, this one, the scope of its plan's
    variables, and the path to the module that holds the records' modules. *)

val module_of : P.record -> string
(** [module_of r] is the Rust module of the record [r]. Raises
    [Invalid_argument] for the root. *)

val sub_ref : ctx -> int -> string
(** [sub_ref ctx id] is the path of the module of the codec [id] from the module
    of [ctx]. *)

val sub_of : ctx -> string -> P.sub option
(** [sub_of ctx v] is the record whose size the variable [v] stands for. *)

val field_of : T.struct_ -> string -> (string * T.field) option
(** [field_of s label] is the field of [s] whose OCaml label is [label], with
    its codec name. *)

val named : T.struct_ -> (string * string * T.field) list
(** [named s] is the named fields of [s], by OCaml label, with their codec name.
*)

val min_size : P.record -> int
(** [min_size r] is the fewest bytes a record of [r] takes. *)

val typ_borrows : P.records -> 'a T.typ -> bool
(** [typ_borrows all typ] is [true] when a value of [typ] borrows the buffer it
    was read from. *)

val borrows : P.records -> P.record -> bool
(** [borrows all r] is [true] when a value of [r] borrows its buffer. *)

val record_type : P.records -> P.record -> string
(** [record_type all r] is the Rust type of the values of [r]. *)

val floats : P.records -> P.record -> bool
(** [floats all r] is [true] when a value of [r] holds a float, which is neither
    [Eq] nor [Hash]. *)

val lists : P.records -> P.record -> bool
(** [lists all r] is [true] when a value of [r] holds a [Vec], which is not
    [Copy]. *)

val typ_text : ctx -> 'a T.typ -> string
(** [typ_text ctx typ] is the Rust type of a value of [typ], as the record holds
    it. *)

val name_in : P.record -> string -> string
(** [name_in r label] is the codec name of the field of [r] whose OCaml label is
    [label], [""] where none is. *)

val label_of_presence : P.output -> string option
(** [label_of_presence o] is the label of the optional field whose presence is
    [o]. *)

val acc : P.record -> P.member -> string
(** [acc r m] is the Rust accessor of the member [m] of [r], named after its
    field. *)

val member : P.record -> (P.member -> bool) -> P.member option
(** [member r p] is the first member of [r] that satisfies [p]. *)

val scalar : P.record -> string -> P.member option
(** [scalar r l] is the scalar member of label [l]. *)

val bytes : P.record -> string -> P.member option
(** [bytes r l] is the field of bytes of label [l]. *)

val elements : P.record -> string -> P.member option
(** [elements r l] is the array or the repeat of label [l]. *)

val sub : P.record -> string -> P.member option
(** [sub r l] is the record the field of label [l] holds. *)

val present : P.record -> string -> P.member option
(** [present r l] is the presence of the optional field of label [l]. *)

val choice : P.record -> string -> P.member option
(** [choice r l] is the casetype or the union of label [l]. *)

val choice_module : string -> string
(** [choice_module md] is the Rust module of the casetype or union whose OCaml
    module is [md]. *)

val variant : (P.arm * P.body) list -> P.arm -> string
(** [variant arms a] is the Rust variant of the case [a] of [arms]: its OCaml
    constructor in CamelCase, made distinct from those before it. *)

val holds : (P.arm * P.body) list -> bool
(** [holds arms] is [true] when the views of the cases [arms] borrow the buffer:
    a case holds a record or bytes. *)

val direct : P.record -> P.field -> bool
(** [direct r f] is [true] when [f] is read with one load from the view's array:
    at a constant offset inside the bytes a view of [r] holds. *)

(** {1 Shared by the walks} *)

val value_of : string -> P.field -> string
(** [value_of a f] is the value of [f] as an [i64], from the array [a] that
    holds its bytes. *)

val bind_rd : Buffer.t -> P.field -> at:string -> unit
(** [bind_rd b f ~at] binds the value of [f] at [at] of [buf], zeros past its
    end, which the bounds tested before keep out. *)

val act_values : Buffer.t -> P.Scope.t -> P.act -> unit
(** [act_values b scope a] binds each output the action [a] sets to its value
    where it ends. *)

val path_push : string -> string -> string
(** [path_push path name] is the path [path] to the field [name], [path] for an
    anonymous one. *)

val fail_check :
  ctx ->
  at:string ->
  field:string ->
  record:string * string ->
  P.field ->
  P.check ->
  string
(** [fail_check c ~at ~field ~record f k] is the failure of the check [k] of [f]
    at [at], as the codec answers it; the record's where clause names the
    record, [record] its start and path. *)
