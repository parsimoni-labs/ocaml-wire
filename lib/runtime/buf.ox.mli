(** Buffers named by a type.

    [match Buf.of_bytes bytes with Buf.Any b -> ...] gives [bytes] a type ['b Buf.t]
    that no other buffer has. A check that a record fits in [b] then returns a
    proof of type ['b ...], which reads accept only together with [b], so a
    proof made on one buffer does not type with another. Naming costs nothing at
    run time: [b] is [bytes] and a proof is an [int]. *)

type 'b t = private bytes
(** The type of a buffer named ['b]. *)

type 'b length = private int
(** The length of the buffer named ['b], read once. *)

type any = Any : 'b t -> any [@@unboxed]  (** A buffer under a fresh name. *)

val of_bytes : bytes -> any @@ portable
(** [of_bytes buf] is the global buffer [buf] under a name of its own. A [local]
    buffer has no name: the {!any} that holds it is global. *)

val[@zero_alloc] length : 'b t @ local -> 'b length @@ portable
(** [length b] is the length of [b]. *)

val pp : Format.formatter -> 'b t -> unit
(** [pp] prints a buffer's length, not its bytes. *)
