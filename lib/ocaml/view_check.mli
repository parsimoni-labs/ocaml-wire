(** The root's [check] of the module {!Wire_ocaml} writes, which makes the
    answer of the walk's [check'] a view. Internal to {!Wire_ocaml}. *)

val frame_only : Wire_gen.Records.t -> bool
(** [frame_only t] is [true] when only the frame refuses a record of [t]: its
    size is constant and no field has a check, an enum or a map. *)

val pp_check : Format.formatter -> Wire_gen.Records.t -> unit
(** [pp_check ppf t] prints the root's [check], which makes the answer of the
    walk's [check'] a view, or calls the out-of-line [refused] for the codec's
    error, through the module's [validate], [min_size] and [no_error]. Where
    {!frame_only} holds, [check] tests the frame and builds the end of input
    itself, and reads neither [check'] nor [validate]. *)
