(** Wire's check functions, [<Base>_Check.h] and [<Base>_Check.c]: each calls an
    EverParse validator and accepts only when the record spans the whole buffer.
    {!Wire_3d} writes them beside the C EverParse writes for the module, which
    it leaves as EverParse wrote it. *)

(** The type for a parameter of a check function, as its validator takes it. *)
type param =
  | Input of string  (** An input of the given C type, passed by value. *)
  | Output of string  (** A pointer to an output cell of the given C type. *)
  | Ctx  (** The [WIRECTX] visitor, through a pointer. *)

type entry = { check : string; validator : string; params : param list }
(** The type for a check function: its C name, the validator it calls and the
    parameters that come before the buffer, in the validator's order. *)

val header_file : string -> string
(** [header_file base] is [<base>_Check.h]. *)

val source_file : string -> string
(** [source_file base] is [<base>_Check.c]. *)

val write : outdir:string -> base:string -> entry list -> unit
(** [write ~outdir ~base entries] writes [header_file base] and
    [source_file base] into [outdir], with the check function of each of
    [entries]. [<base>] names the 3D module whose header [<base>.h] declares the
    validators. The function {!field-check} takes the parameters of the entry,
    then [base] and [len], and is [TRUE] iff the validator accepts the [len]
    bytes at [base] and its position after the record is [len]. A refused record
    is reported to [<base>EverParseError], which the program defines, as
    EverParse's own wrapper reports it; a record followed by more bytes is
    refused without a report. *)
