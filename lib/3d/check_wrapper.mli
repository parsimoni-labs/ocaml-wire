(** Whole-buffer hardening of EverParse's [<Base>CheckWire<Codec>] wrapper,
    which returns [TRUE] on any successful validator result, trailing bytes
    included. {!Wire_3d} re-exports this module. *)

val harden_wrapper_source : string -> string
(** [harden_wrapper_source src] is the EverParse wrapper [src] with its success
    tail rewritten to also require that the validator consumed the whole buffer.

    @raise Failure
      if [src] is neither a wrapper shape this recognizes nor one already
      carrying its own consumption check, rather than returning a prefix
      recognizer. *)

val harden_wrapper : outdir:string -> string -> unit
(** [harden_wrapper ~outdir base] applies {!harden_wrapper_source} in place to
    [outdir]'s [<base>Wrapper.c], if that file exists.

    @raise Failure naming the file if its wrapper shape is not recognized. *)
