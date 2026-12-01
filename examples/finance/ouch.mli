(** Nasdaq OUCH 4.2.

    The Enter Order message, from the public specification (Nasdaq OUCH 4.2,
    2013): every integer big-endian, a price with four implied decimals, an
    alpha field ASCII and padded with spaces. *)

open Wire

type enter_order = {
  message_type : UInt8.t;
  order_token : string;
  side : UInt8.t;
  shares : UInt32.t;
  stock : string;
  price : UInt32.t;
  time_in_force : UInt32.t;
  firm : string;
  display : UInt8.t;
  capacity : UInt8.t;
  intermarket_sweep : UInt8.t;
  minimum_quantity : UInt32.t;
  cross_type : UInt8.t;
  customer_type : UInt8.t;
}

val enter_order : enter_order Codec.t
(** Enter Order (O), 49 bytes, type byte included. {!field-order_token} is 14
    bytes, {!field-stock} 8 and {!field-firm} 4. {!field-side} is ['B'], ['S'],
    ['T'] (sell short) or ['E'] (sell short exempt); {!field-display},
    {!field-capacity} and {!field-intermarket_sweep} are checked against the
    codes of the specification, {!field-cross_type} and {!field-customer_type}
    taken as their byte. {!field-time_in_force} is 0 for an immediate or cancel
    order, 99998 or 99999 for one that lasts to the end of the market or system
    hours, or a number of seconds. *)

val size : int
(** [size] is the size of an Enter Order, 49 bytes. *)
