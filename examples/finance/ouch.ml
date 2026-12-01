(* Nasdaq OUCH 4.2: the Enter Order message a client sends to place an order.

   Every integer is big-endian; a price has four implied decimals; an alpha
   field is ASCII, left-justified and padded with spaces. *)

open Wire

let ascii = Char.code
let cases l = List.map (fun (n, c) -> (n, ascii c)) l

let side =
  enum "BuySell"
    (cases
       [
         ("Buy", 'B');
         ("Sell", 'S');
         ("Sell_short", 'T');
         ("Sell_short_exempt", 'E');
       ])
    uint8

let display =
  enum "Display"
    (cases
       [
         ("Attributable", 'A');
         ("Anonymous", 'Y');
         ("Non_display", 'N');
         ("Post_only", 'P');
         ("Imbalance_only", 'I');
         ("Mid_point_peg", 'M');
         ("Mid_point_peg_post_only", 'W');
         ("Post_only_attributable", 'L');
         ("Retail_type_1", 'O');
         ("Retail_type_2", 'T');
         ("Retail_price_improvement", 'Q');
       ])
    uint8

let capacity =
  enum "Capacity"
    (cases
       [
         ("Agency", 'A'); ("Principal", 'P'); ("Riskless", 'R'); ("Other", 'O');
       ])
    uint8

let yes_no = enum "IntermarketSweep" (cases [ ("Yes", 'Y'); ("No", 'N') ]) uint8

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

let enter_order =
  Codec.v "EnterOrder"
    (fun message_type order_token side shares stock price time_in_force firm
         display capacity intermarket_sweep minimum_quantity cross_type
         customer_type ->
      {
        message_type;
        order_token;
        side;
        shares;
        stock;
        price;
        time_in_force;
        firm;
        display;
        capacity;
        intermarket_sweep;
        minimum_quantity;
        cross_type;
        customer_type;
      })
    Codec.
      [
        ( Field.v "message_type"
            (enum "OuchMessageType" (cases [ ("Enter_order", 'O') ]) uint8)
        $ fun r -> r.message_type );
        ( Field.v "order_token" (byte_array ~size:(int 14)) $ fun r ->
          r.order_token );
        (Field.v "side" side $ fun r -> r.side);
        (Field.v "shares" uint32be $ fun r -> r.shares);
        (Field.v "stock" (byte_array ~size:(int 8)) $ fun r -> r.stock);
        (Field.v "price" uint32be $ fun r -> r.price);
        (Field.v "time_in_force" uint32be $ fun r -> r.time_in_force);
        (Field.v "firm" (byte_array ~size:(int 4)) $ fun r -> r.firm);
        (Field.v "display" display $ fun r -> r.display);
        (Field.v "capacity" capacity $ fun r -> r.capacity);
        (Field.v "intermarket_sweep" yes_no $ fun r -> r.intermarket_sweep);
        (Field.v "minimum_quantity" uint32be $ fun r -> r.minimum_quantity);
        (Field.v "cross_type" uint8 $ fun r -> r.cross_type);
        (Field.v "customer_type" uint8 $ fun r -> r.customer_type);
      ]

let size = Codec.min_size enter_order
