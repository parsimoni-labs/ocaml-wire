(** The handover between backends under a [containing] (docs/asn1.md, Binary in
    DER; docs/cbor.md, Backend selection).

    [Asn1.containing] and [Cbor.containing] hold the value of another codec in a
    byte string. Both read and write that value through {!contents}, and both
    projections find the types of their own backend a codec holds through
    {!held}. *)

(** {1 Contents} *)

type 'a contents
(** The type for the check, read and write of a codec's value on exactly the
    contents of a byte string. *)

val contents : 'a Types.typ -> 'a contents
(** [contents t] is those of the codec [t], or of a codec of one field of type
    [t] if [t] is not a codec. *)

val check : 'a contents -> bytes -> int -> int -> unit
(** [check c buf cs ce] checks that [cs] to [ce] is exactly one value of [c].
    Raises the parse error of the first fault. *)

val read : 'a contents -> bytes -> int -> int -> 'a
(** [read c buf cs ce] reads the value [check c buf cs ce] accepted. *)

val write : 'a contents -> 'a -> (string, Error.t) result
(** [write c v] is the encoding of [v], or [Error e] if {!val-check} refuses it
    with [e]. *)

(** {1 Held types} *)

type 'r whole = string -> Types.struct_ -> 'r list option
(** The type for root detectors: [whole path s] is [Some rs] if a codec of
    struct [s] at [path] is of the backend's own, [rs] the types it holds, and
    [None] if it is binary. *)

val held :
  whole:'r whole ->
  field:(string -> string -> string) ->
  string ->
  'a Types.typ ->
  'r list
(** [held ~whole ~field path t] is the types the binary type [t] holds: those
    [whole] finds in a codec under [t], and those the fields of a binary codec
    or struct under [t] hold, the type of field [f] of struct [s] at path
    [field s f]. *)

val codec_held :
  whole:'r whole ->
  field:(string -> string -> string) ->
  string ->
  'a Codec.t ->
  'r list
(** [codec_held ~whole ~field path c] is [held ~whole ~field path] of the codec
    [c]. *)
