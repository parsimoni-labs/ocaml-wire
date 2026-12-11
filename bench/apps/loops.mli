(** The application workloads over the modules [Wire_ocaml] generates, as a user
    of those modules writes them. *)

val routing : int array -> bytes -> int * int * int * int
(** [routing table buf] routes the whole space packets of the stream [buf] by
    [table], stopping at the one its end cuts, and counts them per route. *)

val gateway : bytes -> int
(** [gateway buf] hashes the header of each TM frame of [buf] and of each packet
    it carries. *)

val restamp : bytes -> int -> bytes -> bytes
(** [restamp buf n out] writes the header of each of the [n] packets of [buf] at
    the same offset of [out], with the next sequence count of its route. *)

val frame : int -> bytes -> bytes
(** [frame n out] writes [n] TM frames of a packet stream into [out]. *)

val frame_loss : bytes -> int
(** [frame_loss buf] counts the TM frames of [buf] whose master channel frame
    count is not one past the frame's before, through the reduction of the
    generated TM frame module. *)

val itch : Itch_workload.t -> bytes -> unit
(** [itch t buf] is {!Itch_workload.drain} through the [iter] and the accessors
    of the generated ITCH module, and [encode] of the generated OUCH module for
    an order. *)

val itch_stamped : Itch_workload.t -> bytes -> int array -> int
(** [itch_stamped t buf samples] is {!Itch_workload.stamped} as {!itch} handles
    each message. *)
