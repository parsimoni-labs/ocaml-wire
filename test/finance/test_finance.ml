(* The finance examples against the layouts their Nasdaq specifications give. *)

open Wire

let hex s =
  let s = String.concat "" (String.split_on_char ' ' s) in
  Bytes.init
    (String.length s / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))

(* An Add Order framed as in Nasdaq's binary files: length 36, type 'A',
   stock locate 1, tracking number 2, timestamp 0x010203040506, then the body
   of the add_order test of the itchy crate: order reference 0x584, side 'B',
   100 shares of "ZXZZT", price 1.0000. *)
let add_order =
  "0024 41 0001 0002 010203040506 0000000000000584 42 00000064 \
   5a585a5a54202020 00002710"

let decode buf =
  match Codec.decode Itch.codec buf ~off:0 with
  | Ok m -> m
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_add_order () =
  let buf = hex add_order in
  match decode buf with
  | { message = Add_order r; length; _ } ->
      Alcotest.(check int) "length" 36 (UInt16.to_int length);
      Alcotest.(check int) "locate" 1 (UInt16.to_int r.stock_locate);
      Alcotest.(check int) "tracking" 2 (UInt16.to_int r.tracking_number);
      Alcotest.(check int)
        "timestamp" 0x010203040506
        (Optint.Int63.to_int r.timestamp);
      Alcotest.(check int) "order_ref" 0x584 (UInt64.to_int r.order_ref);
      Alcotest.(check char) "side" 'B' (Char.chr (UInt8.to_int r.side));
      Alcotest.(check int) "shares" 100 (UInt32.to_int r.shares);
      Alcotest.(check string) "stock" "ZXZZT   " r.stock;
      Alcotest.(check int) "price" 10000 (UInt32.to_int r.price);
      Alcotest.(check string)
        "encode" (Bytes.to_string buf)
        (Codec.to_string Itch.codec (decode buf))
  | _ -> Alcotest.fail "not an Add Order"

(* A length other than its type's size, or a type byte the codec has no message
   for, is refused. *)
let test_refused () =
  let refused what buf =
    match Codec.decode Itch.codec buf ~off:0 with
    | Ok _ -> Alcotest.failf "%s: decoded" what
    | Error _ -> ()
  in
  let buf = hex add_order in
  Bytes.set_uint16_be buf 0 35;
  refused "length 35" buf;
  let buf = hex add_order in
  Bytes.set buf 2 'Z';
  refused "type Z" buf;
  let buf = hex add_order in
  Bytes.set buf 21 'X';
  refused "side X" buf

(* The stream of the benchmark holds every message type, each of its size. *)
let test_stream () =
  let buf = Itch_workload.generate 6000 in
  let seen = Hashtbl.create 16 in
  let rec walk off n =
    if off = Bytes.length buf then n
    else
      let m = decode (Bytes.sub buf off (Bytes.length buf - off)) in
      let c = Char.chr (UInt8.to_int m.message_type) in
      Alcotest.(check int)
        (Fmt.str "size of %C" c) (Itch.size_of_type c) (UInt16.to_int m.length);
      Hashtbl.replace seen c ();
      walk (off + 2 + UInt16.to_int m.length) (n + 1)
  in
  Alcotest.(check int) "messages" 6000 (walk 0 0);
  List.iter
    (fun (name, c, _) -> Alcotest.(check bool) name true (Hashtbl.mem seen c))
    Itch.types

(* An Enter Order laid out as OUCH 4.2 lays it out: type, token (14), side,
   shares (4), stock (8), price (4), time in force (4), firm (4), display,
   capacity, intermarket sweep, minimum quantity (4), cross type, customer
   type. *)
let test_enter_order () =
  let r : Ouch.enter_order =
    {
      message_type = UInt8.of_int (Char.code 'O');
      order_token = "00000000000042";
      side = UInt8.of_int (Char.code 'B');
      shares = UInt32.of_int 300;
      stock = "AAPL    ";
      price = UInt32.of_int 1_895_000;
      time_in_force = UInt32.of_int 99998;
      firm = "WIRE";
      display = UInt8.of_int (Char.code 'Y');
      capacity = UInt8.of_int (Char.code 'P');
      intermarket_sweep = UInt8.of_int (Char.code 'N');
      minimum_quantity = UInt32.zero;
      cross_type = UInt8.of_int (Char.code 'N');
      customer_type = UInt8.of_int (Char.code 'R');
    }
  in
  let want =
    hex
      "4f 3030303030303030303030303432 42 0000012c 4141504c20202020 001cea58 \
       0001869e 57495245 59 50 4e 00000000 4e 52"
  in
  Alcotest.(check int) "size" 49 Ouch.size;
  Alcotest.(check string)
    "bytes" (Bytes.to_string want)
    (Codec.to_string Ouch.enter_order r)

let () =
  Alcotest.run "finance"
    [
      ( "itch",
        [
          Alcotest.test_case "Add Order layout" `Quick test_add_order;
          Alcotest.test_case "refused frames" `Quick test_refused;
          Alcotest.test_case "the benchmark's stream" `Quick test_stream;
        ] );
      ( "ouch",
        [ Alcotest.test_case "Enter Order layout" `Quick test_enter_order ] );
    ]
