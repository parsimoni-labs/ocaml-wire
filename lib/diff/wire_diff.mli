(** Differential testing: one {!Wire.Codec.t} against external C behaviour.

    A diff test keeps the codec as the single OCaml authority and compares it
    against C read/write functions, typically backed by EverParse-generated
    code. *)

(** The outcome of one comparison. *)
type outcome =
  | Match  (** Both sides answer equal values. *)
  | Both_failed  (** Both sides refuse the bytes. *)
  | Value_mismatch of string  (** Both sides answer, with different values. *)
  | Only_c_ok of string
      (** The external side answers, the OCaml one refuses. *)
  | Only_ocaml_ok of string
      (** The OCaml side answers, the external one refuses. *)

type t
(** The type for diff tests, the type of their codec erased. *)

val name : t -> string
(** [name t] is the name [t] was made with. *)

val min_size : t -> int
(** [min_size t] is the minimum encoded size of [t]'s codec. *)

val read : t -> string -> outcome
(** [read t buf] decodes [buf] with the external reader and with OCaml, and
    compares the two values. *)

val write : t -> string -> outcome
(** [write t buf] decodes [buf] with OCaml, writes the value with the external
    writer and reads those bytes back with OCaml. *)

val roundtrip : t -> string -> outcome
(** [roundtrip t buf] decodes [buf] with OCaml, encodes it with OCaml, reads it
    on both sides, writes it externally and reads it back with OCaml. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints a summary of [t] on [ppf]. *)

val harness :
  name:string ->
  codec:'r Wire.Codec.t ->
  read:(string -> 'a option) ->
  write:('a -> string option) ->
  project:('r -> 'a) ->
  equal:('a -> 'a -> bool) ->
  ?ocaml_read:(string -> 'a option) ->
  unit ->
  t
(** [harness ~name ~codec ~read ~write ~project ~equal ~ocaml_read ()] is the
    diff test [name] of [codec] against the external functions [read] and
    [write].

    The test compares both implementations in a single semantic domain ['a]:
    [project] maps OCaml-decoded values into that domain, [read] extracts an
    external value from wire bytes, and [write] serializes a value in that same
    domain back to wire bytes. [ocaml_read], when provided, overrides the
    default OCaml byte-reading path derived from [codec] and [project]. *)
