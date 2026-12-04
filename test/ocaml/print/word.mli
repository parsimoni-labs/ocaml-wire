(** A record of 4 bytes, a 16-bit tag and a 16-bit length, as the code tree of
    its module: a check, two accessors, a setter, a decoder and a fold. *)

val view : Wire_gen.Ir.item
(** [view] is the type of the views, a buffer and an offset. *)

val refused : Wire_gen.Ir.item
(** [refused] is the error of a refused record, out of line. *)

val check : Wire_gen.Ir.item
(** [check] is the view of a record, its frame one [lor] test. *)

val tag : Wire_gen.Ir.item
(** [tag] is the accessor of the tag. *)

val set_len : Wire_gen.Ir.item
(** [set_len] is the setter of the length. *)

val modl : Wire_gen.Ir.modl
(** [modl] is the module [Word]. *)
