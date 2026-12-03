(* Nasdaq TotalView-ITCH 5.0: the messages an order-book handler reads, in the
   length-prefixed framing of Nasdaq's binary files.

   Every integer is big-endian; a price has four implied decimals; a timestamp
   counts the nanoseconds since midnight in 6 bytes; an alpha field is ASCII,
   left-justified and padded with spaces. *)

open Wire

let ascii = Char.code

(* {1 Fields} *)

let locate = Field.v "stock_locate" uint16be
let tracking = Field.v "tracking_number" uint16be
let timestamp = Field.v "timestamp" (uint 6)
let stock = Field.v "stock" (byte_array ~size:(int 8))
let order_ref = Field.v "order_ref" uint64be

let side =
  Field.v "side" (enum "Side" [ ("Buy", ascii 'B'); ("Sell", ascii 'S') ] uint8)

let shares = Field.v "shares" uint32be
let price = Field.v "price" uint32be
let match_number = Field.v "match_number" uint64be
let executed_shares = Field.v "executed_shares" uint32be

(* {1 System Event (S)} *)

type system_event = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  event_code : UInt8.t;
}

let event_code =
  Field.v "event_code"
    (enum "EventCode"
       [
         ("Start_of_messages", ascii 'O');
         ("Start_of_system_hours", ascii 'S');
         ("Start_of_market_hours", ascii 'Q');
         ("End_of_market_hours", ascii 'M');
         ("End_of_system_hours", ascii 'E');
         ("End_of_messages", ascii 'C');
       ]
       uint8)

let system_event =
  Codec.v "SystemEvent"
    (fun stock_locate tracking_number timestamp event_code ->
      { stock_locate; tracking_number; timestamp; event_code })
    Codec.
      [
        (locate $ fun (r : system_event) -> r.stock_locate);
        (tracking $ fun (r : system_event) -> r.tracking_number);
        (timestamp $ fun (r : system_event) -> r.timestamp);
        (event_code $ fun r -> r.event_code);
      ]

(* {1 Stock Directory (R)} *)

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

let stock_directory =
  Codec.v "StockDirectory"
    (fun stock_locate tracking_number timestamp stock market_category
         financial_status round_lot_size round_lots_only issue_classification
         issue_subtype authenticity short_sale_threshold ipo_flag
         luld_reference_price_tier etp_flag etp_leverage_factor
         inverse_indicator ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        stock;
        market_category;
        financial_status;
        round_lot_size;
        round_lots_only;
        issue_classification;
        issue_subtype;
        authenticity;
        short_sale_threshold;
        ipo_flag;
        luld_reference_price_tier;
        etp_flag;
        etp_leverage_factor;
        inverse_indicator;
      })
    Codec.
      [
        (locate $ fun (r : stock_directory) -> r.stock_locate);
        (tracking $ fun (r : stock_directory) -> r.tracking_number);
        (timestamp $ fun (r : stock_directory) -> r.timestamp);
        (stock $ fun (r : stock_directory) -> r.stock);
        (Field.v "market_category" uint8 $ fun r -> r.market_category);
        (Field.v "financial_status" uint8 $ fun r -> r.financial_status);
        (Field.v "round_lot_size" uint32be $ fun r -> r.round_lot_size);
        (Field.v "round_lots_only" uint8 $ fun r -> r.round_lots_only);
        (Field.v "issue_classification" uint8 $ fun r -> r.issue_classification);
        ( Field.v "issue_subtype" (byte_array ~size:(int 2)) $ fun r ->
          r.issue_subtype );
        (Field.v "authenticity" uint8 $ fun r -> r.authenticity);
        (Field.v "short_sale_threshold" uint8 $ fun r -> r.short_sale_threshold);
        (Field.v "ipo_flag" uint8 $ fun r -> r.ipo_flag);
        ( Field.v "luld_reference_price_tier" uint8 $ fun r ->
          r.luld_reference_price_tier );
        (Field.v "etp_flag" uint8 $ fun r -> r.etp_flag);
        (Field.v "etp_leverage_factor" uint32be $ fun r -> r.etp_leverage_factor);
        (Field.v "inverse_indicator" uint8 $ fun r -> r.inverse_indicator);
      ]

(* {1 Add Order (A)} *)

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

let add_order =
  Codec.v "AddOrder"
    (fun stock_locate tracking_number timestamp order_ref side shares stock
         price ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        order_ref;
        side;
        shares;
        stock;
        price;
      })
    Codec.
      [
        (locate $ fun (r : add_order) -> r.stock_locate);
        (tracking $ fun (r : add_order) -> r.tracking_number);
        (timestamp $ fun (r : add_order) -> r.timestamp);
        (order_ref $ fun (r : add_order) -> r.order_ref);
        (side $ fun (r : add_order) -> r.side);
        (shares $ fun (r : add_order) -> r.shares);
        (stock $ fun (r : add_order) -> r.stock);
        (price $ fun (r : add_order) -> r.price);
      ]

(* {1 Add Order with MPID Attribution (F)} *)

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

let add_order_mpid =
  Codec.v "AddOrderMpid"
    (fun stock_locate tracking_number timestamp order_ref side shares stock
         price attribution ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        order_ref;
        side;
        shares;
        stock;
        price;
        attribution;
      })
    Codec.
      [
        (locate $ fun (r : add_order_mpid) -> r.stock_locate);
        (tracking $ fun (r : add_order_mpid) -> r.tracking_number);
        (timestamp $ fun (r : add_order_mpid) -> r.timestamp);
        (order_ref $ fun (r : add_order_mpid) -> r.order_ref);
        (side $ fun (r : add_order_mpid) -> r.side);
        (shares $ fun (r : add_order_mpid) -> r.shares);
        (stock $ fun (r : add_order_mpid) -> r.stock);
        (price $ fun (r : add_order_mpid) -> r.price);
        ( Field.v "attribution" (byte_array ~size:(int 4)) $ fun r ->
          r.attribution );
      ]

(* {1 Order Executed (E)} *)

type order_executed = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  executed_shares : UInt32.t;
  match_number : UInt64.t;
}

let order_executed =
  Codec.v "OrderExecuted"
    (fun stock_locate tracking_number timestamp order_ref executed_shares
         match_number ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        order_ref;
        executed_shares;
        match_number;
      })
    Codec.
      [
        (locate $ fun (r : order_executed) -> r.stock_locate);
        (tracking $ fun (r : order_executed) -> r.tracking_number);
        (timestamp $ fun (r : order_executed) -> r.timestamp);
        (order_ref $ fun (r : order_executed) -> r.order_ref);
        (executed_shares $ fun (r : order_executed) -> r.executed_shares);
        (match_number $ fun (r : order_executed) -> r.match_number);
      ]

(* {1 Order Executed with Price (C)} *)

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

let order_executed_price =
  Codec.v "OrderExecutedPrice"
    (fun stock_locate tracking_number timestamp order_ref executed_shares
         match_number printable execution_price ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        order_ref;
        executed_shares;
        match_number;
        printable;
        execution_price;
      })
    Codec.
      [
        (locate $ fun (r : order_executed_price) -> r.stock_locate);
        (tracking $ fun (r : order_executed_price) -> r.tracking_number);
        (timestamp $ fun (r : order_executed_price) -> r.timestamp);
        (order_ref $ fun (r : order_executed_price) -> r.order_ref);
        (executed_shares $ fun (r : order_executed_price) -> r.executed_shares);
        (match_number $ fun (r : order_executed_price) -> r.match_number);
        ( Field.v "printable"
            (enum "Printable" [ ("Yes", ascii 'Y'); ("No", ascii 'N') ] uint8)
        $ fun r -> r.printable );
        (Field.v "execution_price" uint32be $ fun r -> r.execution_price);
      ]

(* {1 Order Cancel (X)} *)

type order_cancel = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
  cancelled_shares : UInt32.t;
}

let order_cancel =
  Codec.v "OrderCancel"
    (fun stock_locate tracking_number timestamp order_ref cancelled_shares ->
      { stock_locate; tracking_number; timestamp; order_ref; cancelled_shares })
    Codec.
      [
        (locate $ fun (r : order_cancel) -> r.stock_locate);
        (tracking $ fun (r : order_cancel) -> r.tracking_number);
        (timestamp $ fun (r : order_cancel) -> r.timestamp);
        (order_ref $ fun (r : order_cancel) -> r.order_ref);
        (Field.v "cancelled_shares" uint32be $ fun r -> r.cancelled_shares);
      ]

(* {1 Order Delete (D)} *)

type order_delete = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  order_ref : UInt64.t;
}

let order_delete =
  Codec.v "OrderDelete"
    (fun stock_locate tracking_number timestamp order_ref ->
      { stock_locate; tracking_number; timestamp; order_ref })
    Codec.
      [
        (locate $ fun (r : order_delete) -> r.stock_locate);
        (tracking $ fun (r : order_delete) -> r.tracking_number);
        (timestamp $ fun (r : order_delete) -> r.timestamp);
        (order_ref $ fun (r : order_delete) -> r.order_ref);
      ]

(* {1 Order Replace (U)} *)

type order_replace = {
  stock_locate : UInt16.t;
  tracking_number : UInt16.t;
  timestamp : Optint.Int63.t;
  original_order_ref : UInt64.t;
  new_order_ref : UInt64.t;
  shares : UInt32.t;
  price : UInt32.t;
}

let order_replace =
  Codec.v "OrderReplace"
    (fun stock_locate tracking_number timestamp original_order_ref new_order_ref
         shares price ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        original_order_ref;
        new_order_ref;
        shares;
        price;
      })
    Codec.
      [
        (locate $ fun (r : order_replace) -> r.stock_locate);
        (tracking $ fun (r : order_replace) -> r.tracking_number);
        (timestamp $ fun (r : order_replace) -> r.timestamp);
        (Field.v "original_order_ref" uint64be $ fun r -> r.original_order_ref);
        (Field.v "new_order_ref" uint64be $ fun r -> r.new_order_ref);
        (shares $ fun (r : order_replace) -> r.shares);
        (price $ fun (r : order_replace) -> r.price);
      ]

(* {1 Trade, non-cross (P)} *)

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

let trade =
  Codec.v "Trade"
    (fun stock_locate tracking_number timestamp order_ref side shares stock
         price match_number ->
      {
        stock_locate;
        tracking_number;
        timestamp;
        order_ref;
        side;
        shares;
        stock;
        price;
        match_number;
      })
    Codec.
      [
        (locate $ fun (r : trade) -> r.stock_locate);
        (tracking $ fun (r : trade) -> r.tracking_number);
        (timestamp $ fun (r : trade) -> r.timestamp);
        (order_ref $ fun (r : trade) -> r.order_ref);
        (side $ fun (r : trade) -> r.side);
        (shares $ fun (r : trade) -> r.shares);
        (stock $ fun (r : trade) -> r.stock);
        (price $ fun (r : trade) -> r.price);
        (match_number $ fun (r : trade) -> r.match_number);
      ]

(* {1 The framed message} *)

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

(* Each message type, its code and its size, type byte included; the most
   frequent first, as the length check tests them in this order. *)
let types =
  [
    ("Add_order", 'A', 36);
    ("Order_delete", 'D', 19);
    ("Order_replace", 'U', 35);
    ("Order_executed", 'E', 31);
    ("Order_cancel", 'X', 23);
    ("Add_order_mpid", 'F', 40);
    ("Trade", 'P', 44);
    ("Order_executed_price", 'C', 36);
    ("Stock_directory", 'R', 39);
    ("System_event", 'S', 12);
  ]

let length = Field.v "length" uint16be

let message_type =
  Field.v "message_type"
    ~where:(fun t ->
      let size =
        List.fold_right
          (fun (_, c, n) e ->
            Expr.(if_then_else (Field.ref t = int (ascii c)) (int n) e))
          types (int 0)
      in
      Expr.(Field.ref length = size))
    (enum "MessageType" (List.map (fun (n, c, _) -> (n, ascii c)) types) uint8)

let case' c body ~inject ~project =
  case ~index:(UInt8.v (ascii c)) (codec body) ~inject ~project

let body =
  Field.union "body" ~on:message_type ~casetype:"ItchBody"
    [
      case' 'A' add_order
        ~inject:(fun v -> Add_order v)
        ~project:(function Add_order v -> Some v | _ -> None);
      case' 'D' order_delete
        ~inject:(fun v -> Order_delete v)
        ~project:(function Order_delete v -> Some v | _ -> None);
      case' 'U' order_replace
        ~inject:(fun v -> Order_replace v)
        ~project:(function Order_replace v -> Some v | _ -> None);
      case' 'E' order_executed
        ~inject:(fun v -> Order_executed v)
        ~project:(function Order_executed v -> Some v | _ -> None);
      case' 'X' order_cancel
        ~inject:(fun v -> Order_cancel v)
        ~project:(function Order_cancel v -> Some v | _ -> None);
      case' 'F' add_order_mpid
        ~inject:(fun v -> Add_order_mpid v)
        ~project:(function Add_order_mpid v -> Some v | _ -> None);
      case' 'P' trade
        ~inject:(fun v -> Trade v)
        ~project:(function Trade v -> Some v | _ -> None);
      case' 'C' order_executed_price
        ~inject:(fun v -> Order_executed_price v)
        ~project:(function Order_executed_price v -> Some v | _ -> None);
      case' 'R' stock_directory
        ~inject:(fun v -> Stock_directory v)
        ~project:(function Stock_directory v -> Some v | _ -> None);
      case' 'S' system_event
        ~inject:(fun v -> System_event v)
        ~project:(function System_event v -> Some v | _ -> None);
      default empty
        ~inject:(fun t () -> Unclaimed t)
        ~project:(function Unclaimed t -> Some (t, ()) | _ -> None);
    ]

type t = { length : UInt16.t; message_type : UInt8.t; message : message }

let f_length = Codec.(length $ fun r -> r.length)
let f_message = Codec.(body $ fun r -> r.message)

let codec =
  Codec.v "ItchMessage"
    (fun length message_type message -> { length; message_type; message })
    Codec.[ f_length; (message_type $ fun r -> r.message_type); f_message ]

let pp = Codec.pp_value codec

let size_of_type c =
  match List.find_opt (fun (_, c', _) -> Char.equal c c') types with
  | Some (_, _, n) -> n
  | None -> Fmt.invalid_arg "Itch.size_of_type: no message type %C" c
