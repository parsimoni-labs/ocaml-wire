(** OCaml code generated from a codec: the module {!Wire_gen.v} declares,
    printed for OCaml or OxCaml. Its concepts and names are those of the
    interpreted form, {!Wire.View}: [check], the accessors, [set_<field>], the
    folds and their iters, [decode], [validate] and [encode].

    {v let () = Wire_ocaml.main [ Wire_gen.v Space.clcw_codec ] v} *)

type target = [ `OCaml | `OxCaml ]
(** The compiler the generated code is for. *)

val to_ml : ?target:target -> Wire_gen.t -> string
(** [to_ml ~target m] is the source of [m]'s module for [target] (defaults to
    the compiler the generator runs on), {!Wire_gen.closed}. Raises
    [Invalid_argument] for [~simd:true] on [`OCaml]. *)

val to_mli : ?target:target -> Wire_gen.t -> string
(** [to_mli ~target m] is the interface of [to_ml ~target m]. *)

val main : ?target:target -> Wire_gen.t list -> unit
(** [main ms] is a generator's command line, [gen.exe FILE...]: it writes each
    [<name>.ml] or [<name>.mli] of [ms], and exits with status 2 on a file that
    names no module of [ms]. *)

(** {1:modules The generated module} *)

(** The records of a codec and their views. *)
module type RECORD = sig
  type t
  (** The views of the records that passed their check. *)

  type record
  (** The records, decoded. *)

  val size : record -> int
  (** [size r] is the number of bytes [r] takes encoded. *)

  val pp : Format.formatter -> record -> unit
  (** [pp ppf r] prints an unspecified representation of [r]. *)
end

(** A module, whatever the size of its codec. *)
module type S = sig
  include RECORD

  val min_size : int
  (** [min_size] is the fewest bytes a record takes. *)

  val validate : bytes -> off:int -> (unit, Wire.Error.t) result
  (** [validate buf ~off] is the codec's error on the record at [off]. *)

  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  (** [decode buf ~off] is the record at [off] in [buf], or the codec's error.
  *)

  val encode : record -> bytes -> off:int -> unit
  (** [encode r buf ~off] writes [r] at [off] in [buf]. *)
end

(** A module of a codec of constant size. *)
module type FIXED = sig
  include S

  val check : bytes -> off:int -> (t, Wire.Error.t) result
  (** [check buf ~off] is the view of the record at [off], or the codec's error.
  *)
end

(** A module of a codec of variable size. *)
module type VARIABLE = sig
  include S

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
  (** [check ~len buf ~off] is the view of the record in the [len] bytes at
      [off], or the codec's error. *)
end

(** The fold [fold] and the iter [iter] of a module. *)
module type FOLD = sig
  type 'r visitor
  (** The function of the fields of the fold, each labelled by its path. *)

  val fold :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    bytes ->
    init:'acc ->
    f:('acc -> 'acc visitor) ->
    ('acc, Wire.Error.t * 'acc) result
  (** [fold buf ~init ~f] is {!Wire.View.fold} of the module's codec and fields.
  *)

  val iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    f:unit visitor ->
    (unit, Wire.Error.t) result
  (** [iter buf ~f] is {!Wire.View.iter} of the module's codec and fields. *)
end
