(** A market-data handler on a Nasdaq TotalView-ITCH 5.0 feed: the feed of one
    trading day. *)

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
