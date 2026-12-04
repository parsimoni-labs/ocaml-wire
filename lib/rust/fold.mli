(** The fold of the module {!Wire_rust} writes: the field each path names, the
    walk of one record that answers them, and the loops over records. Internal
    to {!Wire_rust}. *)

module P = Wire_ocaml.Plan
module V = Wire_gen.Records

type arg
(** A field of the fold, as a path names it, and how the fold hands it out. *)

val arg : codec:string -> P.t -> V.t -> string -> arg
(** [arg ~codec plan all path] is the field the accessor path [path] names in
    the records [all] of [plan]. Raises [Invalid_argument] for a path that names
    no field, or a field no fold reads. *)

val outputs : P.t -> arg list -> P.output list
(** [outputs plan args] is the outputs the walk of a fold of [args] binds: each
    field's and the presences that make it an option, in [plan]'s order. *)

val pp_fold :
  Format.formatter ->
  codec:string ->
  size:int option ->
  P.t ->
  V.t ->
  string list ->
  unit
(** [pp_fold ppf ~codec ~size plan all paths] writes [fold], over the fields
    [paths] name, of records of constant [size] or of any size, and [for_each],
    the same fold with no accumulator. *)

val pp_window_error : Format.formatter -> unit
(** [pp_window_error ppf] writes [window_error], the error [validate] answers on
    a refused record's window, which a fold and a reduction answer. *)
