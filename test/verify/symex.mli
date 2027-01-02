(** Symbolic execution of the first-order OCaml that Wire_ocaml writes, to
    SMT-LIB bit-vectors.

    An OCaml [int] is a 63-bit vector, so its overflow is the native one;
    [int64], OxCaml's [int64_u] and [int32] are 64- and 32-bit vectors. The
    input buffer is one array of bytes, of length {!buflen}.

    Every construct the walk meets is in the subset or raises {!Unsupported},
    naming it: nothing is skipped. Paths fork at every [if], [match], [&&] and
    [||]; functions are inlined where they are applied. *)

module SMap : Map.S with type key = string
(** Maps over names. *)

exception Unsupported of Location.t * string
(** Raised on a construct outside the subset, with what it is. *)

(** {1 Values} *)

(** A value of the walk. *)
type value =
  | Int of Smt.t
  | I64 of Smt.t
  | I32 of Smt.t
  | Bool of Smt.t
  | Unit
  | Str of string
  | Buffer
  | Equal  (** [Type.Equal], the witness the generated casts take. *)
  | Answer of bool
      (** What a continuation returns; applying it to more arguments keeps it.
      *)
  | Ref of int
  | Mutable of int  (** An OxCaml [let mutable], whose value is in the store. *)
  | Opaque  (** A value the walk does not track: it may only be passed on. *)
  | Exn of string
  | Closure of closure
  | Prim of prim * (Asttypes.arg_label * value) list
  | Record of (string * value) list  (** A view: its buffer and offset. *)
  | Option of value option  (** The view of a record a field holds. *)
  | Result of (value, value) result
      (** What a generated record check answers: [Ok] of the view, or [Error] of
          a report the walk does not track. *)

and closure
(** A function and the environment it closes over. *)

and prim
(** A primitive the walk models. *)

and path
(** A path: its condition and its store. *)

(** A definition of the module, as the walk reaches it. *)
and global =
  | Unevaluated of Parsetree.expression * string list
  | Evaluating
  | Evaluated of value
  | Unparsed of int  (** A definition at this line OCaml cannot parse. *)

and ctx = {
  file : string;
  globals : (string, global) Hashtbl.t;
  aliases : (string, string list) Hashtbl.t;
  mutable defs : (string * Smt.t) list;
  mutable fresh : int;
  mutable obligations : obligation list;
  mutable outcomes : (Smt.t * outcome) list;
  mutable window : (Smt.t * Smt.t) option;
  mutable declared : (string * Smt.sort) list;
  mutable loads : string list;
  loaded : (Smt.t * int * bool, Smt.t) Hashtbl.t;
      (** Each load by its offset, width and byte order: the buffer does not
          change, so two loads of the same bytes are one value. *)
  mutable checks : check list;  (** The checks the walk met, latest first. *)
  mutable disabled : string option;
      (** The check the walk takes as never failing. *)
  mutable contracts : (string * Parsetree.expression) list;
      (** Functions proved on their own under a precondition: a call checks the
          precondition instead of walking the body. *)
}
(** The state of a walk of one module. *)

and check = { id : string; text : string; check_kind : check_kind }
(** A check of the generated code: a condition that sends it to a rejection, or
    a load that checks its own bounds. *)

(** What a check is: a branch, a check of an argument, or a checked load. *)
and check_kind = Branch | Argument | Checked_load

and obligation = {
  kind : kind;
  loc : Location.t;
  pc : Smt.t;
  cond : Smt.t;
  offset : Smt.t option;
}
(** A condition that must hold where the walk met it: [cond] under the path
    condition [pc]. *)

(** What an obligation states. *)
and kind =
  | Read of string * int
  | Window of string * int
  | Shift of string
  | Invariant of string
  | Contract of string

(** How a path ends: with a value, or raising an exception. *)
and outcome = Returned of value | Raised of string

type env = { locals : value SMap.t; scope : string list }
(** The environment of an expression: its local values and the module path its
    names resolve in. *)

val buflen : Smt.t
(** [buflen] is the length of the input buffer, a 63-bit name. *)

val max_string_length : Smt.t
(** [max_string_length] is [Sys.max_string_length] on 64-bit targets. *)

val describe_kind : kind -> string
(** [describe_kind k] is what an obligation of kind [k] states, in words. *)

val pp_loc : Format.formatter -> Location.t -> unit
(** [pp_loc] prints the line of a location. *)

val type_name : value -> string
(** [type_name v] is the name of the type of [v]. *)

(** {1 Modules} *)

val make : ?disabled:string -> file:string -> string -> ctx
(** [make ?disabled ~file src] is a walk of the module [src], read from [file],
    taking the check [disabled] as never failing. *)

val load_reference : ctx -> file:string -> string -> unit
(** [load_reference ctx ~file src] adds the module [src] under the prefix
    [Ref.], to compare an entry with the same entry of another module. *)

(** {1 Entries} *)

(** An argument of an entry: an [int], an [int64] or the buffer, by name. *)
type input =
  | Int_input of string
  | I64_input of string
  | Buffer_input of string

val entry_env : input list -> env
(** [entry_env inputs] is the environment binding each of [inputs] to a value of
    its type, unconstrained. *)

val formula : ctx -> env -> string -> Smt.t
(** [formula ctx env src] is the boolean expression [src] as one term: the
    disjunction, over its paths, of the path condition and the answer. *)

val term : ctx -> env -> string -> Smt.t
(** [term ctx env src] is the [int] expression [src] as one term.

    @raise Unsupported if [src] takes more than one path. *)

val run : ctx -> env -> string -> obligation list * (Smt.t * outcome) list
(** [run ctx env src] walks the expression [src]: the obligations its paths
    meet, and the outcome of each path with its condition. *)

val defs : ctx -> (string * Smt.t) list
(** [defs ctx] is the names the walk defined, with their terms, in order. *)

val declared : ctx -> (string * Smt.sort) list
(** [declared ctx] is the names the walk declared, with their sorts, in order.
*)

val checks : ctx -> check list
(** [checks ctx] is the checks the walk met, in order. *)

val set_disabled : ctx -> string option -> unit
(** [set_disabled ctx d] has the walk take the check [d] as never failing. *)

val add_contract : ctx -> string -> string -> unit
(** [add_contract ctx f pre] has a call to [f] check the precondition [pre]
    instead of walking its body.

    @raise Invalid_argument if [f] is not a top-level function of the module. *)

val loads : ctx -> string list
(** [loads ctx] is the names of the loads the walk made, latest first. *)

val set_window : ctx -> (Smt.t * Smt.t) option -> unit
(** [set_window ctx w] sets the window, as its start and size, that reads must
    stay in. *)
