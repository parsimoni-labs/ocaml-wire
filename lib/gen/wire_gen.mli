(** The generated form of a codec, declared once for every language.

    A generator declares the folds, reductions and maps of a module with
    {!val-fold}, {!val-reduce} and {!val-map}, which [Wire_ocaml.v] and
    [Wire_rust.v] both take:
    {v
    let folds = [ Wire_gen.fold Codec.[ Space.apid ] ]
    let () = Wire_ocaml.(main [ v ~folds Space.packet_codec ])
    v}
    {!v} declares the module once for every language, as [Wire_ocaml.gen]
    answers it, for the backends that print it. *)

(** {1:declaring Declaring} *)

type 'r fold = 'r Parts.fold
(** The type for the folds of the module of a codec of records ['r]. *)

val fold : ?name:string -> ('f, 'k, 'r) Wire.Codec.fields -> 'r fold
(** [fold ~name fields] is the fold [name] (defaults to ["fold"]) of the module,
    and its iter, named [iter] beside [fold] and [<name>_iter] beside any other,
    which hand their [f] [fields], as {!Wire.View.fold} and {!Wire.View.iter}
    do: the same list, a path ({!Wire.Codec.( / )}) naming a field under a
    layer. [f] takes each field labelled by its path, the accessor names of its
    fields from the codec down joined with ['_'] ([ipv4 // tcp / dst_port] is
    [~ipv4_tcp_dst_port]), so two fields of one type cannot be swapped. Each is
    an integer or a float field, of the type its accessor answers, an option
    where the field is optional; a field under a layer is one option more, as
    {!Wire.Codec.( / )} types it, [None] where an optional layer of its path is
    absent. A casetype or a union of the record itself is the case its tag
    selects, as its accessor answers it but with no option, the check having
    selected one: a constructor of its variant carrying the view of its body,
    which holds the buffer, or its bytes, a copy or a slice of the buffer. *)

val fold_paths : ?name:string -> string list -> 'r fold
(** [fold_paths ~name paths] is {!val-fold} of the fields [paths] name by their
    accessors joined with ['.'], for fuzzers that build codecs at run time. *)

type reduce = Parts.reduce
(** The type for the reductions of a module. *)

val reduce : ?name:string -> 'a Wire.Reduce.t -> reduce
(** [reduce ~name r] is the function [name] (defaults to ["reduce"]) of the
    module, {!Wire.View.reduce} of its codec and [r]. In OCaml it is
    [name : ?stride:int -> ?offs:int array -> ?lens:int array -> bytes -> ('a,
     Error.t * 'a) result], the records back to back, in slots of [stride] bytes
    or in the frames of [lens.(i)] bytes at [offs.(i)], as {!Wire.View.reduce}
    places them. Its expressions are compiled into the module: the walk of each
    record hands the fields they read to straight-line code, with no closure of
    the caller's. *)

type map
(** The type for a {!Wire.map} the generated code calls by its OCaml path. *)

val map : string -> typ:string -> 'a Wire.typ -> map
(** [map path ~typ m] is the map [m], at the OCaml path [path], whose values
    have the OCaml type [typ], as in
    [map "Page.u16be_int" ~typ:"int" Page.u16be_int]. *)

val map_path : map -> string
(** [map_path m] is the OCaml path of [m]. *)

(** {1:modules Modules} *)

type t
(** The type for modules: a codec and the folds, reductions and maps it is
    declared with. *)

val v :
  ?name:string ->
  ?simd:bool ->
  ?folds:'r fold list ->
  ?reduces:reduce list ->
  ?maps:map list ->
  'r Wire.Codec.t ->
  t
(** [v ~name ~simd ~folds ~reduces ~maps c] is the module of [c] for every
    language, declared as for [Wire_ocaml.v]. Raises [Invalid_argument], naming
    the field and the reason, for a codec no backend covers; a backend that
    covers less refuses when it prints. *)

val name : t -> string
(** [name t] is the name of [t]'s module. *)

(**/**)

(** {1:backends For backends} *)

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

val struct_ : t -> Wire.Private.Types.struct_
(** [struct_ t] is [t]'s codec as a struct, whose 3D layout the F* proof reads.
*)

val ir : Target.t -> t -> Ir.modl
(** [ir target m] is every member of [m] for [target]: check, refused, validate,
    decode, encode, write, size, accessors, setters, folds with their iters,
    reductions, submodules. {!Ir.wf} holds of it. Raises [Invalid_argument],
    naming the member and the reason, for a module [target] cannot write in
    full. *)
