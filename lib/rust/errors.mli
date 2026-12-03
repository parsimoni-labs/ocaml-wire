(** The codec's error of a record, as the module {!Wire_rust} writes finds it.
    Internal to {!Wire_rust}. *)

val pp_error_at : Format.formatter -> Records.ctx -> unit
(** [pp_error_at ppf c] prints [error_walk] and [error_at] of the record [c]:
    the walk that answers the first error the codec finds in the record at [p],
    as the codec names it, or where the record ends when it finds none. *)
