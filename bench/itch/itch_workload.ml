(* A market-data handler on a TotalView-ITCH 5.0 feed: the message stream, the
   order book and the OUCH 4.2 orders it sends, and the handler over Wire's
   [View.check] and [View.get]. *)

module C = Wire.Codec
module V = Wire.View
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

(* {1 The order book}

   An open-addressing table of the live orders, linear probing from the hash
   of the order reference, a deletion shifting back the orders of its probe
   run. Each column holds the bytes the Rust rows' columns hold. *)

let bits = 17
let capacity = 1 lsl bits
let mask = capacity - 1

type book = {
  keys : bytes;
  used : bytes;
  side : bytes;
  price : bytes;
  shares : bytes;
  locate : bytes;
  mutable live : int;
}

let book () =
  {
    keys = Bytes.make (8 * capacity) '\000';
    used = Bytes.make capacity '\000';
    side = Bytes.make capacity '\000';
    price = Bytes.make (4 * capacity) '\000';
    shares = Bytes.make (4 * capacity) '\000';
    locate = Bytes.make (2 * capacity) '\000';
    live = 0;
  }

let home k =
  Int64.(to_int (shift_right_logical (mul k 0x9E3779B97F4A7C15L) (64 - bits)))

let key b s = Bytes.get_int64_le b.keys (8 * s)
let is_used b s = Bytes.get b.used s <> '\000'

let slot b k =
  let s = ref (home k) in
  while is_used b !s && not (Int64.equal (key b !s) k) do
    s := (!s + 1) land mask
  done;
  if is_used b !s then !s else -1

let side b s = Char.code (Bytes.get b.side s)

let price b s =
  Int32.to_int (Bytes.get_int32_le b.price (4 * s)) land 0xFFFF_FFFF

let shares b s =
  Int32.to_int (Bytes.get_int32_le b.shares (4 * s)) land 0xFFFF_FFFF

let locate b s = Bytes.get_uint16_le b.locate (2 * s)

let move b ~src ~dst =
  Bytes.set_int64_le b.keys (8 * dst) (key b src);
  Bytes.set b.side dst (Bytes.get b.side src);
  Bytes.set_int32_le b.price (4 * dst) (Bytes.get_int32_le b.price (4 * src));
  Bytes.set_int32_le b.shares (4 * dst) (Bytes.get_int32_le b.shares (4 * src));
  Bytes.set_uint16_le b.locate (2 * dst) (locate b src)

let add b k ~side ~price ~shares ~locate =
  if 4 * b.live >= 3 * capacity then false
  else begin
    let s = ref (home k) in
    while is_used b !s do
      s := (!s + 1) land mask
    done;
    let s = !s in
    Bytes.set_int64_le b.keys (8 * s) k;
    Bytes.set b.used s '\001';
    Bytes.set b.side s (Char.chr side);
    Bytes.set_int32_le b.price (4 * s) (Int32.of_int price);
    Bytes.set_int32_le b.shares (4 * s) (Int32.of_int shares);
    Bytes.set_uint16_le b.locate (2 * s) locate;
    b.live <- b.live + 1;
    true
  end

let delete b s =
  let hole = ref s and j = ref ((s + 1) land mask) in
  while is_used b !j do
    let h = home (key b !j) in
    (* The order at [j] stays unless its home lies cyclically outside
       (hole, j]. *)
    let stays =
      if !hole <= !j then !hole < h && h <= !j else !hole < h || h <= !j
    in
    if not stays then begin
      move b ~src:!j ~dst:!hole;
      hole := !j
    end;
    j := (!j + 1) land mask
  done;
  Bytes.set b.used !hole '\000';
  b.live <- b.live - 1

let reduce b s n =
  let left = shares b s - n in
  if left <= 0 then delete b s
  else Bytes.set_int32_le b.shares (4 * s) (Int32.of_int left)

(* {1 The handler} *)

let ring = 4096

type t = {
  book : book;
  stocks : string array;
  watched : bytes;
  out : bytes;
  mutable orders : int;
  mutable messages : int;
  mutable events : int;
  mutable trades : int;
  mutable volume : int;
}

let v () =
  {
    book = book ();
    stocks = Array.make 65536 "        ";
    watched = Bytes.make 65536 '\000';
    out = Bytes.make (ring * Ouch.size) '\000';
    orders = 0;
    messages = 0;
    events = 0;
    trades = 0;
    volume = 0;
  }

let reset t =
  Bytes.fill t.book.used 0 capacity '\000';
  t.book.live <- 0;
  t.orders <- 0;
  t.messages <- 0;
  t.events <- 0;
  t.trades <- 0;
  t.volume <- 0

let book t = t.book
let system_event t = t.events <- t.events + 1

let stock_directory t ~locate ~stock =
  t.stocks.(locate) <- stock;
  Bytes.set t.watched locate (if locate land 7 = 0 then '\001' else '\000')

let trade t ~shares =
  t.trades <- t.trades + 1;
  t.volume <- t.volume + shares

let watched t s = Bytes.get t.watched (locate t.book s) <> '\000'
let stock t s = t.stocks.(locate t.book s)

let token t =
  let b = Bytes.make 14 '0' in
  let n = ref t.orders in
  for i = 13 downto 0 do
    Bytes.set b i (Char.chr (Char.code '0' + (!n mod 10)));
    n := !n / 10
  done;
  Bytes.to_string b

let order t =
  let off = t.orders mod ring * Ouch.size in
  t.orders <- t.orders + 1;
  off

let out t = t.out

let opposite side =
  if side = Char.code 'B' then Char.code 'S' else Char.code 'B'

let drain step t buf =
  reset t;
  let len = Bytes.length buf in
  let off = ref 0 in
  while !off < len do
    let next = step t buf !off in
    if next < 0 then off := len
    else begin
      t.messages <- t.messages + 1;
      off := next
    end
  done

let stamped step t buf samples =
  reset t;
  let len = Bytes.length buf and n = Array.length samples in
  let off = ref 0 and i = ref 0 in
  while !off < len && !i < n do
    let t0 = Bench_lib.clock_ns () in
    let next = step t buf !off in
    samples.(!i) <- Bench_lib.clock_ns () - t0;
    incr i;
    if next < 0 then off := len
    else begin
      t.messages <- t.messages + 1;
      off := next
    end
  done;
  !i

(* FNV-1a modulo 2^63, as the gateway workload hashes. *)
let hash_int h v = h lxor v * 0x100000001B3
let hash_init = 0x4bf29ce484222325

let pp ppf t =
  let b = t.book in
  let h = ref hash_init in
  for s = 0 to capacity - 1 do
    if is_used b s then begin
      h := hash_int !h (Int64.to_int (key b s));
      h := hash_int !h (side b s);
      h := hash_int !h (price b s);
      h := hash_int !h (shares b s);
      h := hash_int !h (locate b s)
    end
  done;
  let o = ref hash_init in
  Bytes.iter (fun c -> o := hash_int !o (Char.code c)) t.out;
  Fmt.pf ppf
    "messages=%d events=%d live=%d book=%016x orders=%d out=%016x trades=%d \
     volume=%d"
    t.messages t.events b.live !h t.orders !o t.trades t.volume

(* {1 Over Wire.Codec} *)

let send t s ~shares ~price =
  let order_token = token t in
  let off = order t in
  C.encode Ouch.enter_order
    {
      message_type = U8.v (Char.code 'O');
      order_token;
      side = U8.v (opposite (side t.book s));
      shares = U32.of_int shares;
      stock = stock t s;
      price = U32.of_int price;
      time_in_force = U32.zero;
      firm = "WIRE";
      display = U8.v (Char.code 'Y');
      capacity = U8.v (Char.code 'P');
      intermarket_sweep = U8.v (Char.code 'N');
      minimum_quantity = U32.zero;
      cross_type = U8.v (Char.code 'N');
      customer_type = U8.v (Char.code 'N');
    }
    t.out ~off

let executed t s ~shares ~price =
  if watched t s then send t s ~shares ~price;
  reduce t.book s shares

let message t (m : Itch.message) =
  let b = t.book in
  match m with
  | Add_order r ->
      add b (U64.to_int64 r.order_ref) ~side:(U8.to_int r.side)
        ~price:(U32.to_int r.price) ~shares:(U32.to_int r.shares)
        ~locate:(U16.to_int r.stock_locate)
  | Add_order_mpid r ->
      add b (U64.to_int64 r.order_ref) ~side:(U8.to_int r.side)
        ~price:(U32.to_int r.price) ~shares:(U32.to_int r.shares)
        ~locate:(U16.to_int r.stock_locate)
  | Order_executed r ->
      let s = slot b (U64.to_int64 r.order_ref) in
      if s >= 0 then
        executed t s ~shares:(U32.to_int r.executed_shares) ~price:(price b s);
      true
  | Order_executed_price r ->
      let s = slot b (U64.to_int64 r.order_ref) in
      if s >= 0 then
        executed t s
          ~shares:(U32.to_int r.executed_shares)
          ~price:(U32.to_int r.execution_price);
      true
  | Order_cancel r ->
      let s = slot b (U64.to_int64 r.order_ref) in
      if s >= 0 then reduce b s (U32.to_int r.cancelled_shares);
      true
  | Order_delete r ->
      let s = slot b (U64.to_int64 r.order_ref) in
      if s >= 0 then delete b s;
      true
  | Order_replace r ->
      let s = slot b (U64.to_int64 r.original_order_ref) in
      s < 0
      ||
      let side = side b s and locate = locate b s in
      delete b s;
      add b
        (U64.to_int64 r.new_order_ref)
        ~side ~price:(U32.to_int r.price) ~shares:(U32.to_int r.shares) ~locate
  | Trade r ->
      trade t ~shares:(U32.to_int r.shares);
      true
  | Stock_directory r ->
      stock_directory t ~locate:(U16.to_int r.stock_locate) ~stock:r.stock;
      true
  | System_event _ ->
      system_event t;
      true
  | Unclaimed _ -> true

let step t buf off =
  match V.check Itch.codec buf ~off with
  | Error _ -> -1
  | Ok v ->
      if message t (V.get v Itch.f_message) then
        off + 2 + U16.to_int (V.get v Itch.f_length)
      else -1
