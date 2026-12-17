(** Nasdaq TotalView-ITCH 5.0.

    The messages an order-book handler reads, from the public specification
    (Nasdaq TotalView-ITCH 5.0, 2020): every integer big-endian, a price with
    four implied decimals, a timestamp of the nanoseconds since midnight in 6
    bytes, an alpha field ASCII and padded with spaces. Each message is framed
    as in Nasdaq's binary files: a 2-byte length, then the message, its type
    byte first. *)

open Wire

(** {1 Messages}

    Each message after its type byte. *)

type system_event = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  event_code : UInt8.t;
}

val system_event : system_event Codec.t
(** System Event (S), 11 bytes: the start and end of the messages, of the system
    hours and of the market hours. *)

type stock_directory = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  stock : string;
  market_category : UInt8.t;
  financial_status : UInt8.t;
  round_lot_size : UInt32.t;
  round_lots_only : UInt8.t;
  issue_classification : UInt8.t;
  issue_subtype : string;
  authenticity : UInt8.t;
  short_sale_threshold : UInt8.t;
  ipo_flag : UInt8.t;
  luld_reference_price_tier : UInt8.t;
  etp_flag : UInt8.t;
  etp_leverage_factor : UInt32.t;
  inverse_indicator : UInt8.t;
}

val stock_directory : stock_directory Codec.t
(** Stock Directory (R), 38 bytes: the symbol a stock locate stands for that
    day, and its listing attributes, each alpha code taken as its byte. *)

type add_order = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  side : UInt8.t;
  shares : UInt32.t;
  stock : string;
  price : UInt32.t;
}

val add_order : add_order Codec.t
(** Add Order, no MPID attribution (A), 35 bytes. [side] is ['B'] or ['S']. *)

type add_order_mpid = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  side : UInt8.t;
  shares : UInt32.t;
  stock : string;
  price : UInt32.t;
  attribution : string;
}

val add_order_mpid : add_order_mpid Codec.t
(** Add Order with MPID Attribution (F), 39 bytes. *)

type order_executed = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  executed_shares : UInt32.t;
  match_number : UInt64.t;
}

val order_executed : order_executed Codec.t
(** Order Executed (E), 30 bytes: shares of a resting order executed at its
    price. *)

type order_executed_price = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  executed_shares : UInt32.t;
  match_number : UInt64.t;
  printable : UInt8.t;
  execution_price : UInt32.t;
}

val order_executed_price : order_executed_price Codec.t
(** Order Executed with Price (C), 35 bytes: shares of a resting order executed
    at another price. {!type-order_executed_price.field-printable} is ['Y'] or
    ['N']. *)

type order_cancel = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  cancelled_shares : UInt32.t;
}

val order_cancel : order_cancel Codec.t
(** Order Cancel (X), 22 bytes: part of a resting order cancelled. *)

type order_delete = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
}

val order_delete : order_delete Codec.t
(** Order Delete (D), 18 bytes: what remains of a resting order cancelled. *)

type order_replace = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  original_order_ref : UInt64.t;
  new_order_ref : UInt64.t;
  shares : UInt32.t;
  price : UInt32.t;
}

val order_replace : order_replace Codec.t
(** Order Replace (U), 34 bytes: a resting order cancelled and replaced by a new
    one on the same side and stock. *)

type trade = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  side : UInt8.t;
  shares : UInt32.t;
  stock : string;
  price : UInt32.t;
  match_number : UInt64.t;
}

val trade : trade Codec.t
(** Trade, non-cross (P), 43 bytes: an execution of a non-displayed order. *)

(** {1 The message stream} *)

(** A message, by its type. [Unclaimed] is the default case of the union, which
    the closed enum of message types of {!codec} never selects: the generated
    modules need a union to have one. *)
type message =
  | System_event of system_event
  | Stock_directory of stock_directory
  | Add_order of add_order
  | Add_order_mpid of add_order_mpid
  | Order_executed of order_executed
  | Order_executed_price of order_executed_price
  | Order_cancel of order_cancel
  | Order_delete of order_delete
  | Order_replace of order_replace
  | Trade of trade
  | Unclaimed of UInt8.t

type t = { length : UInt16.t; message_type : UInt8.t; message : message }

val codec : t Codec.t
(** [codec] is one framed message: its length, which must be the size its
    message type has, type byte included, then the message, a union on its type
    byte that projects to a 3D [casetype]. A type byte this module has no
    message for is refused. *)

val pp : t Fmt.t
(** [pp] prints a framed message. *)

val f_length : (UInt16.t, t) Codec.field
(** The length of the message after the length field, type byte included. *)

val f_message : (message, t) Codec.field
(** The message. *)

val types : (string * char * int) list
(** [types] is each message type of {!codec}: its name, its type byte and its
    size, type byte included. *)

val size_of_type : char -> int
(** [size_of_type c] is the size of the message of type byte [c], type byte
    included. Raises [Invalid_argument] if {!codec} has no message of that type.
*)
