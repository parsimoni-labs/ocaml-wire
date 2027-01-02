(** Wire fields.

    Named fields ({!t}) carry a name, type, constraint, and action. They can be
    referenced in expressions ({!ref}) and bound into codecs with {!Codec.($)}.

    Anonymous fields ({!anon}) are padding: they have a type but no name, so no
    expression can reference them. *)

type 'a t
(** A named field carrying values of type ['a]. *)

val pp : Format.formatter -> 'a t -> unit
(** Pretty-print the field name. *)

type 'a anon
(** An anonymous (padding) field. Cannot be referenced. *)

val make :
  string ->
  ?where:('a t -> bool Types.expr) ->
  ?action:Types.action ->
  ?doc:string ->
  'a Types.typ ->
  'a t
(** [make name typ] is the field [name] of type [typ]. [doc] is a free-text note
    (e.g. an RFC section) that the documentation projection renders as a
    [/* ... */] comment on the field in the generated 3D.

    [where self] is the constraint the field satisfies. [self] is the field
    being defined, so the predicate reads its value as {!ref} or {!int64} read
    any field:

    {[
    open Wire

    let f_len =
      Field.make "Length" uint16be ~where:(fun len ->
          Expr.(Field.ref len <= int 1500))
    ]}

    projects to [UINT16BE Length {{ Length <= 1500 }}].

    Optional and repeated payloads are the fields {!optional}, {!optional_or}
    and {!repeat}. *)

val optional :
  string ->
  ?action:Types.action ->
  present:bool Types.expr ->
  'a Types.typ ->
  'a option t
(** [optional name ~present t] is a field present iff [present] evaluates to
    [true]. Absent fields decode as [None] and consume zero bytes. It takes no
    constraint: EverParse refines no field whose presence the bytes decide. *)

val optional_or :
  string ->
  ?where:('a t -> bool Types.expr) ->
  ?action:Types.action ->
  present:bool Types.expr ->
  default:'a ->
  'a Types.typ ->
  'a t
(** [optional_or name ~present ~default t] is a field that decodes to the inner
    value when [present], or [default] when absent. *)

val repeat :
  string ->
  ?action:Types.action ->
  size:int Types.expr ->
  'a Types.typ ->
  'a list t
(** [repeat name ~size t] parses elements of type [t] until exactly [size] bytes
    have been consumed. Encoding rejects values whose encoded size differs from
    the budget. It takes no constraint: EverParse refines no list. *)

val repeat_seq :
  string ->
  ?action:Types.action ->
  seq:('a, 'seq) Types.seq_map ->
  size:int Types.expr ->
  'a Types.typ ->
  'seq t
(** Repeat with a custom sequence builder and the same exact byte budget. *)

val union :
  string ->
  ?action:Types.action ->
  ?doc:string ->
  on:'k t ->
  casetype:string ->
  ('a, 'k) Types.case_def list ->
  'a t
(** [union name ~on ~casetype cases] is a field holding one of [cases], selected
    by the value of the earlier field [on]. The tag of a {!Types.casetype} is
    the first bytes of its value; the tag of a union is a field of its own, so
    other fields may sit between the two and several unions may switch on the
    same tag. The union occupies the bytes of the selected case only.

    [on] is an integer, a bitfield, an enum or a [variants] declared before the
    union, and every {!Types.case} gives its [~index] in the type of [on].
    Decoding a tag no case claims fails with [Invalid_tag] unless a
    {!Types.default} branch catches it. Encoding raises [Invalid_argument] if
    the case of the value is not the one the tag field holds. Raises
    [Invalid_argument] when an [~index] does not fit the native int [on] is read
    as.

    A case body may be sized by the fields before the union and by the codec's
    parameters, as in [byte_array ~size:Expr.(Field.ref length - int 1)]. A body
    sized below zero fails to decode.

    The union projects to a 3D [casetype] named [casetype], taking the tag and
    the values its case bodies read as parameters, and to a field
    [casetype(on, ...) name]. *)

val anon : 'a Types.typ -> 'a anon
(** [anon typ] creates an anonymous (padding) field. *)

val ref : 'a t -> int Types.expr
(** [ref f] is the expression that reads the integer value of [f], a [bool]
    field made with {!Wire.bit} included. *)

val int64 : 'a t -> int64 Types.expr
(** [int64 f] is the expression that reads the full 64-bit value of [f]. It
    raises [Invalid_argument] on a field with no 64-bit slot
    ({!Types.has_int64_slot}). *)

val name : 'a t -> string
(** Field name. *)

val id : 'a t -> int
(** Internal identity shared by bindings made from this field. *)

val typ : 'a t -> 'a Types.typ
(** Wire type. *)

val where : 'a t -> bool Types.expr option
(** [where f] is the constraint {!make}'s [where] gives [f], if any. *)

val action : 'a t -> Types.action option
(** Field action, if any. *)

val doc : 'a t -> string option
(** Field note attached via {!make}'s [?doc], if any. *)

(** Existentially packed field for heterogeneous lists. *)
type any = Named : 'a t -> any | Anon : 'a anon -> any

val decl_of_any : any -> Types.field
(** [decl_of_any p] is the {!Types.field} declaration of [p]. *)
