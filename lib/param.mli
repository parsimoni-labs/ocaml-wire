(** Formal parameters for codecs.

    Input parameters are bound before decoding with {!bind}. Output parameters
    are written by actions during decoding, read back with {!get}. *)

type input = Types.param_input
type output = Types.param_output
type ('a, 'k) t = ('a, 'k) Types.param_handle

val pp : Format.formatter -> ('a, 'k) t -> unit
(** Pretty-print a parameter by name. *)

val input : string -> 'a Types.typ -> ('a, input) t
(** [input name typ] declares an input parameter. *)

val output : string -> 'a Types.typ -> ('a, output) t
(** [output name typ] declares an output parameter (initially 0). *)

val decl : ('a, 'k) t -> Types.param
(** [decl p] is the untyped declaration of [p], for 3D rendering. *)

val name : ('a, 'k) t -> string
(** [name p] is the formal parameter name. *)

val expr : ('a, 'k) t -> int Types.expr
(** [expr p] is the expression that reads [p]. *)

(** {1 Parameter environment} *)

type env = Types.param_env
(** The type for immutable parameter environments. {!Codec.env} creates one for
    a codec, {!bind} binds its inputs and {!get} reads its outputs. *)

val bind : ('a, input) t -> 'a -> env -> env
(** [bind p v env] is [env] with the input [p] set to [v]. It raises
    [Invalid_argument] if the codec of [env] does not reference [p], or if [v]
    does not fit an [int]. *)

val bind_by_name : string -> int -> env -> env
(** [bind_by_name name v env] is like {!bind} for the input parameter called
    [name], and is [env] if the codec does not reference [name]. *)

val get : env -> ('a, 'k) t -> 'a
(** [get env p] is the value of [p] in [env]; an output parameter has its value
    after {!Codec.decode}. *)

type packed = Pack : ('a, 'k) t -> packed
