(** Construction-time gate on the shape of a codec's field list.

    Wire only ships what projects to EverParse 3D, so a field layout that cannot
    be given a verified validator is refused when the codec is built, not
    silently accepted and then quietly weakened at decode. Each check here
    covers one such layout: a greedy field that is not last, a [where] buried
    inside a container element, arithmetic 3d.exe cannot verify or that the C
    computes differently from OCaml, and a repeated field name.

    A check reports by raising [Invalid_argument] with a message naming the
    codec and the offending field, so the failure lands on the line that wrote
    the schema. The checks read the field list and nothing else: no buffer, no
    slots, no sealed codec, which is why they can run before any of that exists.
*)

val reject_invalid_codec_shape :
  ?where:bool Types.expr -> string -> Types.field list -> unit
(** [reject_invalid_codec_shape ?where name fields] runs every check against the
    fields of the codec called [name] and its [where] clause, among them the
    constraints 3D refuses ({!Types.check_fields}). Raises [Invalid_argument] on
    the first one that fails. *)

val reject_unread_sizes : string -> Types.field list -> unit
(** [reject_unread_sizes name fields] refuses a field of the codec called [name]
    holding a size the OCaml codec reads only as a literal, given as an
    expression: the length of an [array], or the size of a [nested] element. 3D
    projects both; OCaml has no reader or writer for them. Raises
    [Invalid_argument] naming the field and the remedy. *)
