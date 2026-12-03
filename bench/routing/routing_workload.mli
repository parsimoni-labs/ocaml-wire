(** APID demux: a SpaceWire CCSDS Packet Transfer Protocol router counting the
    packets of each route. [bench/apps] runs {!route}, which iterates over the
    whole packets of a stream; [bench/routing] runs {!step}, one header checked
    by Wire's {!Wire.View.check} and its fields read with {!Wire.View.get}. *)

val generate_stream : int -> bytes * int * int
(** [generate_stream n] is [(buf, total, payload)]: space packets of variable
    size back to back in [buf], [total] bytes in all, [payload] of them in
    packet data fields: [n] whole packets, then one whose data field runs past
    the end of [buf], as a capture that ends inside a packet. *)

val route_of_apid : int -> int
(** [route_of_apid apid] is the route of [apid], 0 to 3: housekeeping, science,
    diagnostics or idle.

    @raise Invalid_argument if [apid] is not an 11-bit APID. *)

val hdr : int
(** [hdr] is the size of a space packet primary header. *)

type state
(** The read offset and the count of each route. *)

val state : unit -> state
(** [state ()] is a router at offset 0 with every count 0. *)

val reset : state -> unit
(** [reset s] sets the offset and every count of [s] back to 0. *)

val step : buf:bytes -> total_bytes:int -> state -> unit -> unit
(** [step ~buf ~total_bytes s ()] routes the packet at the offset of [s] in the
    first [total_bytes] bytes of [buf], wrapping to 0 when its header does not
    fit or [buf] cuts it, and moves to the next packet. *)

val table : unit -> int array
(** [table ()] is a route table: the route of each 11-bit APID, as
    {!route_of_apid} answers it. *)

val route : int array -> bytes -> int * int * int * int
(** [route table buf] counts the whole packets of the stream [buf] on their
    routes in [table], by {!Wire.View.iter} of {!Space.whole_packet_codec}, and
    returns the counts of the four routes: housekeeping, science, diagnostics,
    idle. It stops at the first packet [buf] cuts or that fails its check. *)

val run_packets :
  buf:bytes -> total_bytes:int -> state -> int -> int * int * int * int
(** [run_packets ~buf ~total_bytes s n] runs {!step} [n] times and returns the
    counts of the four routes: housekeeping, science, diagnostics, idle. *)

val stamp : bytes -> int -> apid:int -> seq:int -> dlen:Wire.UInt16.t -> unit
(** [stamp out o ~apid ~seq ~dlen] writes at [o] in [out] the header of a
    telemetry packet with a secondary header, unsegmented, with APID [apid],
    sequence count [seq] and data length [dlen], by Wire's {!Wire.Codec.encode}
    of {!Space.packet_default} with those three fields. *)

val restamp : buf:bytes -> total_bytes:int -> out:bytes -> int -> unit
(** [restamp ~buf ~total_bytes ~out n] reads the headers of [n] packets as
    {!run_packets} does and {!stamp}s each at the same offset in [out], with its
    APID and data length and the next sequence count of its route, counting from
    0 modulo 2{^ 14}: the forwarding rewrite of a router that re-numbers the
    packets of each route. *)

val pp_counts : (int * int * int * int) Fmt.t
(** [pp_counts] prints the counts {!run_packets} returns. *)
