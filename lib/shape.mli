(** Checks on the shape of a codec's field list, run when the codec is built.

    Each check refuses a layout that has no verified EverParse 3D validator: a
    greedy field that is not last, a [where] inside a container element,
    arithmetic 3d.exe cannot verify or that C computes differently from OCaml,
    and a repeated field name. A check raises [Invalid_argument] naming the
    codec and the field. *)

val reject_invalid_codec_shape :
  ?where:bool Types.expr -> string -> Types.field list -> unit
(** [reject_invalid_codec_shape ?where name fields] runs every check against the
    fields of the codec called [name] and its [where] clause, among them the
    constraints 3D refuses ({!Types.check_fields}). Raises [Invalid_argument] on
    the first one that fails. *)

val reject_unread_sizes : string -> Types.field list -> unit
(** [reject_unread_sizes name fields] raises [Invalid_argument] on a field of
    the codec called [name] whose [array] length or [nested] element size is an
    expression rather than a literal. *)
