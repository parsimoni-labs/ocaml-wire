(** The reductions of a module ({!Wire.Reduce}), written over the walks of a
    fold of their own. Internal to {!Wire_ocaml}. *)

open Legacy_planner

type packed = R : 'a Wire.Private.Reduce.t -> packed
type t = { name : string; reduction : packed }

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints [t]: its name and its reduction. *)

val v : name:string -> 'a Wire.Private.Reduce.t -> t
(** [v ~name r] is the reduction [r] of the module, named [name]. *)

val check :
  codec:string ->
  Wire.Private.Types.struct_ ->
  plan ->
  t ->
  (string * (field * output)) list
(** [check ~codec s plan t] is each field [t] reads, by codec name, with its
    field and output in [plan]. Raises [Invalid_argument] for an expression
    {!Wire.Reduce} does not take, and a field no walk hands out. *)

val fold : t -> (string * (field * output)) list -> Scan_module.fold
(** [fold t fields] is the fold whose walks [t] runs on: it hands [f] each of
    [fields] as an [int]. *)

val pp_ml :
  ?lanes:
    (field -> (int * int) option) * (int Wire.Private.Types.expr -> int * int) ->
  Format.formatter ->
  module_name:string ->
  size:int option ->
  t ->
  (string * (field * output)) list ->
  unit
(** [pp_ml ~lanes ppf ~module_name ~size t fields] writes the function named
    {!type-t.field-name} of the module [module_name], whose records take [size]
    bytes when constant. With [lanes], every record of [size] bytes passes its
    check, [fst lanes] places a field in a SIMD lane ({!Record_module.lane}) and
    [snd lanes] is the range of an expression: the records go four at a time
    through the runtime's [Vec] where the reduction's expressions allow. *)

val pp_mli : Format.formatter -> t -> unit
(** [pp_mli ppf t] writes the declaration of the function named
    {!type-t.field-name}. *)
