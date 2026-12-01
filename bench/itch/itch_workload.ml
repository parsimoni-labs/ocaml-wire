(* A market-data handler on a TotalView-ITCH 5.0 feed: the message stream. *)

module C = Wire.Codec
module U8 = Wire.UInt8
module U16 = Wire.UInt16
module U32 = Wire.UInt32
module U64 = Wire.UInt64

(* {1 The stream} *)

let symbols = 3000

(* A 63-bit linear congruential generator, its high bits taken: the stream
   depends on nothing but its size. *)
let next r =
  r := (!r * 3935559000370003845) + 2691343689449507681;
  (!r lsr 20) land 0x3FFFFFFFFFF

let below r n = next r mod n

(* The ticker of locate [l]: one to four letters, padded with spaces to 8. *)
let ticker l =
  let b = Bytes.make 8 ' ' in
  let rec go i n =
    if i < 4 then begin
      Bytes.set b i (Char.chr (Char.code 'A' + (n mod 26)));
      if n >= 26 then go (i + 1) ((n / 26) - 1)
    end
  in
  go 0 (l - 1);
  Bytes.to_string b

let ts0 = Optint.Int63.of_int

let frame buf off c message =
  let length = Itch.size_of_type c in
  C.encode Itch.codec
    { length = U16.v length; message_type = U8.v (Char.code c); message }
    buf ~off;
  off + 2 + length

let system_event ~ts code : Itch.message =
  System_event
    {
      stock_locate = U16.zero;
      tracking_number = U16.zero;
      timestamp = ts0 ts;
      event_code = U8.v (Char.code code);
    }

let stock_directory ~ts locate : Itch.message =
  Stock_directory
    {
      stock_locate = U16.v locate;
      tracking_number = U16.zero;
      timestamp = ts0 ts;
      stock = ticker locate;
      market_category = U8.v (Char.code 'Q');
      financial_status = U8.v (Char.code 'N');
      round_lot_size = U32.of_int 100;
      round_lots_only = U8.v (Char.code 'N');
      issue_classification = U8.v (Char.code 'C');
      issue_subtype = "Z ";
      authenticity = U8.v (Char.code 'P');
      short_sale_threshold = U8.v (Char.code 'N');
      ipo_flag = U8.v (Char.code ' ');
      luld_reference_price_tier = U8.v (Char.code '1');
      etp_flag = U8.v (Char.code 'N');
      etp_leverage_factor = U32.zero;
      inverse_indicator = U8.v (Char.code 'N');
    }

(* The generator: its random state, the stream so far and the orders resting,
   swapped out of the arrays as they go. *)
type gen = {
  r : int ref;
  buf : bytes;
  mutable off : int;
  mutable ts : int;
  mutable next_ref : int;
  mutable next_match : int;
  refs : int array;
  sides : char array;
  prices : int array;
  shares : int array;
  locates : int array;
  mutable live : int;
}

let target_live = 30_000

(* A symbol, most activity on the first ones, as in a real feed. *)
let pick_locate r =
  let u = below r 1_000_000 in
  1 + (symbols * (u / 1000) * (u / 1000) / 1_000_000)

let base_price l = 10_000 * (2 + (l * 7919 mod 300))

(* A price near the symbol's, in cents, bids below and asks above. *)
let pick_price r l side =
  let d = 100 * (1 + below r 50) in
  if side = 'B' then base_price l - d else base_price l + d

(* Round lots of 100 mostly, an odd lot now and then. *)
let pick_shares r =
  if below r 10 = 0 then 1 + below r 99 else 100 * (1 + (below r 4 * below r 5))

let pick_side r = if below r 2 = 0 then 'B' else 'S'

(* Adds, deletes and executions first, as in a day of TotalView-ITCH, with more
   executions than its 2 to 3% so that the handler sends orders often. An add
   with [target_live] orders resting deletes one instead, and an empty book
   takes an add. *)
let pick_type g =
  let x = below g.r 100 in
  let c =
    if x < 40 then 'A'
    else if x < 42 then 'F'
    else if x < 74 then 'D'
    else if x < 82 then 'U'
    else if x < 94 then 'E'
    else if x < 97 then 'X'
    else if x < 98 then 'C'
    else 'P'
  in
  if g.live = 0 then 'A'
  else if (c = 'A' || c = 'F') && g.live >= target_live then 'D'
  else c

let emit g c message = g.off <- frame g.buf g.off c message

let fresh_ref g =
  let x = g.next_ref in
  g.next_ref <- x + 1 + below g.r 3;
  x

let fresh_match g =
  let x = g.next_match in
  g.next_match <- x + 1;
  U64.of_int x

let rest g ref side price shares locate =
  let i = g.live in
  g.refs.(i) <- ref;
  g.sides.(i) <- side;
  g.prices.(i) <- price;
  g.shares.(i) <- shares;
  g.locates.(i) <- locate;
  g.live <- i + 1

let remove g i =
  let j = g.live - 1 in
  g.refs.(i) <- g.refs.(j);
  g.sides.(i) <- g.sides.(j);
  g.prices.(i) <- g.prices.(j);
  g.shares.(i) <- g.shares.(j);
  g.locates.(i) <- g.locates.(j);
  g.live <- j

let add g c =
  let l = pick_locate g.r and side = pick_side g.r in
  let price = pick_price g.r l side and n = pick_shares g.r in
  let ref = fresh_ref g in
  rest g ref side price n l;
  let stock_locate = U16.v l and timestamp = ts0 g.ts in
  let order_ref = U64.of_int ref and side = U8.v (Char.code side) in
  let shares = U32.of_int n and price = U32.of_int price in
  let tracking_number = U16.zero and stock = ticker l in
  if c = 'A' then
    emit g 'A'
      (Add_order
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
  else
    emit g 'F'
      (Add_order_mpid
         {
           stock_locate;
           tracking_number;
           timestamp;
           order_ref;
           side;
           shares;
           stock;
           price;
           attribution = "WIRE";
         })

let delete g =
  let i = below g.r g.live in
  let stock_locate = U16.v g.locates.(i)
  and order_ref = U64.of_int g.refs.(i) in
  remove g i;
  emit g 'D'
    (Order_delete
       {
         stock_locate;
         tracking_number = U16.zero;
         timestamp = ts0 g.ts;
         order_ref;
       })

let replace g =
  let i = below g.r g.live in
  let original_order_ref = U64.of_int g.refs.(i) in
  let side = g.sides.(i) and l = g.locates.(i) in
  remove g i;
  let price = pick_price g.r l side and n = pick_shares g.r in
  let ref = fresh_ref g in
  rest g ref side price n l;
  emit g 'U'
    (Order_replace
       {
         stock_locate = U16.v l;
         tracking_number = U16.zero;
         timestamp = ts0 g.ts;
         original_order_ref;
         new_order_ref = U64.of_int ref;
         shares = U32.of_int n;
         price = U32.of_int price;
       })

(* An execution ('E', 'C') or a cancel ('X') of part of a resting order: the
   whole of it half the time for an execution, only when one share is left
   for a cancel. *)
let take g c =
  let i = below g.r g.live in
  let stock_locate = U16.v g.locates.(i)
  and order_ref = U64.of_int g.refs.(i) in
  let tracking_number = U16.zero and timestamp = ts0 g.ts in
  let left = g.shares.(i) and price = g.prices.(i) in
  let n =
    if left <= 1 || (c <> 'X' && below g.r 2 = 0) then left
    else max 1 (min (left - 1) (100 * (1 + below g.r 3)))
  in
  if n >= left then remove g i else g.shares.(i) <- left - n;
  let n = U32.of_int n in
  match c with
  | 'E' ->
      emit g 'E'
        (Order_executed
           {
             stock_locate;
             tracking_number;
             timestamp;
             order_ref;
             executed_shares = n;
             match_number = fresh_match g;
           })
  | 'C' ->
      emit g 'C'
        (Order_executed_price
           {
             stock_locate;
             tracking_number;
             timestamp;
             order_ref;
             executed_shares = n;
             match_number = fresh_match g;
             printable = U8.v (Char.code 'Y');
             execution_price = U32.of_int (price + 100);
           })
  | _ ->
      emit g 'X'
        (Order_cancel
           {
             stock_locate;
             tracking_number;
             timestamp;
             order_ref;
             cancelled_shares = n;
           })

(* An execution of a non-displayed order, which the book does not hold. *)
let trade g =
  let l = pick_locate g.r and side = pick_side g.r in
  let match_number = fresh_match g in
  emit g 'P'
    (Trade
       {
         stock_locate = U16.v l;
         tracking_number = U16.zero;
         timestamp = ts0 g.ts;
         order_ref = U64.of_int (fresh_ref g);
         side = U8.v (Char.code side);
         shares = U32.of_int (pick_shares g.r);
         stock = ticker l;
         price = U32.of_int (pick_price g.r l side);
         match_number;
       })

let tick g = g.ts <- g.ts + 1 + below g.r 2000
let event g code = emit g 'S' (system_event ~ts:g.ts code)

let generate messages =
  let preamble = 1 + symbols + 2 and trailer = 3 in
  if messages < preamble + trailer then
    Fmt.invalid_arg "Itch_workload.generate: fewer than %d messages"
      (preamble + trailer);
  let g =
    {
      r = ref 42;
      buf = Bytes.create (messages * 46);
      off = 0;
      ts = 3 * 3600 * 1_000_000_000;
      next_ref = 1;
      next_match = 1;
      refs = Array.make target_live 0;
      sides = Array.make target_live 'B';
      prices = Array.make target_live 0;
      shares = Array.make target_live 0;
      locates = Array.make target_live 0;
      live = 0;
    }
  in
  event g 'O';
  for l = 1 to symbols do
    tick g;
    emit g 'R' (stock_directory ~ts:g.ts l)
  done;
  g.ts <- 4 * 3600 * 1_000_000_000;
  event g 'S';
  g.ts <- 34_200 * 1_000_000_000;
  event g 'Q';
  for _ = 1 to messages - preamble - trailer do
    tick g;
    match pick_type g with
    | ('A' | 'F') as c -> add g c
    | 'D' -> delete g
    | 'U' -> replace g
    | ('E' | 'C' | 'X') as c -> take g c
    | _ -> trade g
  done;
  List.iter
    (fun code ->
      tick g;
      event g code)
    [ 'M'; 'E'; 'C' ];
  Bytes.sub g.buf 0 g.off
