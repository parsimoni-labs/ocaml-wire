(** A market-data handler on a Nasdaq TotalView-ITCH 5.0 feed: each message
    read, the order book it updates, and an OUCH 4.2 Enter Order sent on each
    execution of a watched stock. {!step} is the handler over Wire's
    {!Wire.View.check} and {!Wire.View.get}; the rows of [bench/apps] over the
    generated modules share everything else here. *)

(** {1 The stream} *)

val symbols : int
(** [symbols] is the number of stocks of the stream, 3000. *)

val generate : int -> bytes
(** [generate n] is [n] framed messages, as {!Itch.codec} reads them, of one
    trading day: a System Event starting the messages, a Stock Directory per
    stock, System Events starting the system and the market hours, then adds,
    deletes, replaces, executions, cancels and trades, adds and deletes
    dominating as in a day of TotalView-ITCH (adds 42%, deletes 32%, replaces
    8%, executions 13%, cancels 3%, trades 2%: executions above a day's 2 to 3%,
    so that the handler sends orders often), at most 30,000 orders resting, and
    the System Events ending the market hours, the system hours and the
    messages. A few stocks take most messages; prices sit within 50 cents of
    each stock's, in cents, and sizes are round lots of 100 but for an odd lot
    in ten. The stream depends on [n] alone.

    Raises [Invalid_argument] if [n] is smaller than the {!symbols} + 6 messages
    around the trading. *)

(** {1 The order book}

    The resting orders by order reference: an open-addressing table, linear
    probing from a multiplicative hash, with the side, price, shares and stock
    locate of each order in a slot. *)

type book

val slot : book -> int64 -> int
(** [slot b k] is the slot of the order [k], or [-1]. *)

val add :
  book -> int64 -> side:int -> price:int -> shares:int -> locate:int -> bool
(** [add b k ~side ~price ~shares ~locate] rests the order [k], or is [false]
    when [b] is three quarters full. *)

val delete : book -> int -> unit
(** [delete b s] removes the order in slot [s]. *)

val reduce : book -> int -> int -> unit
(** [reduce b s n] takes [n] shares off the order in slot [s], removing it when
    none is left. *)

val side : book -> int -> int
(** [side b s] is the side byte of the order in slot [s], ['B'] or ['S']. *)

val price : book -> int -> int
(** [price b s] is the price of the order in slot [s]. *)

val locate : book -> int -> int
(** [locate b s] is the stock locate of the order in slot [s]. *)

(** {1 The handler} *)

type t
(** The order book, the stock of each locate and whether it is watched, the ring
    the orders are written to and the counts of the day. *)

val v : unit -> t
(** [v ()] is a handler with an empty book. *)

val book : t -> book
(** [book t] is the order book of [t]. *)

val system_event : t -> unit
(** [system_event t] counts a System Event. *)

val stock_directory : t -> locate:int -> stock:string -> unit
(** [stock_directory t ~locate ~stock] names the stock of [locate], watched when
    [locate] is a multiple of 8. *)

val trade : t -> shares:int -> unit
(** [trade t ~shares] counts a trade of a non-displayed order. *)

val watched : t -> int -> bool
(** [watched t s] is [true] if the stock of the order in slot [s] is watched. *)

val stock : t -> int -> string
(** [stock t s] is the stock of the order in slot [s]. *)

val opposite : int -> int
(** [opposite side] is the other side: ['S'] for ['B'], ['B'] otherwise. *)

val token : t -> string
(** [token t] is the order token of the next order: its number in the day, in 14
    decimal digits. *)

val order : t -> int
(** [order t] is the offset in {!out} of the next order, the orders written in a
    ring of 4096, and counts it. *)

val out : t -> bytes
(** [out t] is the ring the orders are written to. *)

val drain : (t -> bytes -> int -> int) -> t -> bytes -> unit
(** [drain step t buf] empties [t], then handles each message of [buf] from
    offset 0 with [step t buf off], which answers the offset of the next message
    or [-1] where it refuses the one at [off], which ends the drain. *)

val stamped : (t -> bytes -> int -> int) -> t -> bytes -> int array -> int
(** [stamped step t buf samples] is {!drain}, with the nanoseconds each [step]
    takes, on {!Bench_lib.clock_ns}, in [samples], one per message, up to the
    length of [samples]; it answers the number of messages stamped. *)

val pp : t Fmt.t
(** [pp] prints the counts of a {!type-t} and the FNV-1a hashes of its book,
    slot by slot, and of its ring of orders. *)

(** {1 Over Wire.Codec} *)

val step : t -> bytes -> int -> int
(** [step t buf off] handles the message at [off] in [buf]: {!Wire.View.check}
    of {!Itch.codec}, then {!Wire.View.get} of {!Itch.f_message}, whose case it
    dispatches on, and {!Wire.Codec.encode} of {!Ouch.enter_order} for an order.
    It answers [off] past the message, or [-1] where the check refuses it or the
    book is full. *)
