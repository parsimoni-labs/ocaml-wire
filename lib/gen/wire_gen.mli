(** The generated form of a codec, declared once for every language.

    A generator declares its modules with {!v} and prints each with
    [Wire_ocaml], [Wire_rust] or [Wire_fstar]:
    {v
    let packet = Wire_gen.(v ~folds:[ fold Codec.[ Space.apid ] ] Space.packet_codec)
    let () = Wire_ocaml.main [ packet ]
    v} *)

type 'r fold = 'r Parts.fold
(** The fields one fold hands its [f]. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of [fields],
    each labelled by its path. *)

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is {!fold} of the fields [paths] name by their
    accessors joined with ['.'], for fuzzers that build codecs at run time. *)

type reduce = Parts.reduce

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the function [name] (defaults to ["reduce"]), the
    {!Wire.View.reduce} of the codec and [r]. *)

type map
(** A {!Wire.map} the OCaml module calls by its path. *)

val map : string -> typ:string -> 'a Wire.typ -> map
(** [map path ~typ m] is [m] at the OCaml path [path], of OCaml type [typ]. *)

val map_path : map -> string
(** [map_path m] is the OCaml path of [m]. *)

type t
(** A module: a codec and the folds, reductions and maps it is declared with. *)

val v :
  ?name:string ->
  ?simd:bool ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?maps:map list ->
  'r Wire.Codec.t ->
  t
(** Raises [Invalid_argument], naming the field and the reason, for a codec no
    backend covers. A backend that covers less refuses when it prints. *)

val name : t -> string
(** [name t] is the name of [t]'s module. *)

(** {1 For backends} *)

module Plan = Plan
module Doc = Doc
module Records = Records
module Parts = Parts
module Target = Target
module Ir = Ir
module Sections = Sections
module Dispatch_tree = Dispatch_tree
module Wide_loads = Wide_loads
module Bit_tests = Bit_tests

val plan : t -> Plan.t
(** [plan t] is the plan of [t]'s codec, which the Hardcaml backend reads. *)

val struct_ : t -> Wire.Private.Types.struct_
(** [struct_ t] is [t]'s codec as a struct, whose 3D layout the F* proof reads.
*)

val ir : Target.t -> t -> Ir.modl
(** [ir target m] is every member of [m] for [target]: check, refused, validate,
    decode, encode, write, size, accessors, setters, folds with their iters,
    reductions, submodules. {!Ir.wf} holds of it. Raises [Invalid_argument],
    naming the member and the reason, for a module [target] cannot write in
    full. *)
