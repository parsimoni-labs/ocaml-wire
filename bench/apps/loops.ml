(* The application logic over the generated OCaml, as a user of the
   generated modules writes it, on OCaml and on OxCaml alike: frame loss
   through the TM frame module's reduction [frame_loss]; routing through the
   whole-packet module's [iter]; the headers restamp and gateway walk, each
   checked once ([check], at its offset, as [View.check] takes one)
   and then read through the accessors of its view, plain checked indexing,
   and a record that fails its check ends the loop, as the Rust rows' [break]
   does. A record is written by [encode] of a record built where it is
   written, which tests the range of each bitfield. A record's size is the generated
   module's [fixed_size] and a gateway packet [P.fixed_size + 64] bytes
   ([Gateway_workload.pkt_size]), as the Rust rows' [PKT_SIZE] is, so the
   compiler folds both. *)

module P = G_space_packet
module Wp = G_whole_packet
module F = G_tm_frame

(* Routing iterates over the whole packets of the stream with the
   whole-packet module's [iter], which hands [f] the APID of each and stops
   at the packet the end of the buffer cuts; the route table is an argument,
   as the Rust rows take theirs. *)
let routing table buf =
  let counts = Array.make 4 0 in
  (match
     Wp.iter buf ~f:(fun ~apid ->
         let r = table.(apid) in
         counts.(r) <- counts.(r) + 1)
   with
  | Ok () | Error _ -> ());
  (counts.(0), counts.(1), counts.(2), counts.(3))

let gateway buf =
  let open Gateway_workload in
  let hdr = F.fixed_size and pkt_size = P.fixed_size + 64 in
  let data_field_size = cadu_size - hdr in
  let frames = Bytes.length buf / cadu_size in
  let checksum = ref checksum_init in
  let frame = ref 0 and ok = ref true in
  while !ok && !frame < frames do
    let base = !frame * cadu_size in
    match F.check buf ~off:base with
    | Error _ -> ok := false
    | Ok f ->
        let fhp = F.firsthdrptr f in
        checksum := hash_int (hash_int !checksum (F.vcid f)) fhp;
        let data_end = base + hdr + data_field_size in
        let off = ref (base + hdr + fhp) in
        while !ok && !off + pkt_size <= data_end do
          (match P.check buf ~off:!off with
          | Ok p ->
              checksum :=
                hash_int (hash_int !checksum (P.apid p)) (P.seqcount p)
          | Error _ -> ok := false);
          off := !off + pkt_size
        done;
        incr frame
  done;
  !checksum

let restamp buf n out =
  let hdr = P.fixed_size in
  let total = Bytes.length buf in
  (* Each route's next sequence count, wrapped as the Rust rows' [& 0x3FFF]
     wraps it. *)
  let seqs = Array.make 4 0 in
  let off = ref 0 and i = ref 0 in
  while !i < n do
    if !off + hdr > total then off := 0;
    match P.check buf ~off:!off with
    | Ok v ->
        let apid = P.apid v in
        let dlen = P.datalength v in
        let route = Routing_workload.route_of_apid apid in
        let seq = seqs.(route) in
        seqs.(route) <- (seq + 1) land 0x3FFF;
        P.encode
          {
            version = 0;
            type_ = 0;
            sechdrflag = 1;
            apid;
            seqflags = 3;
            seqcount = seq;
            datalength = dlen;
          }
          out ~off:!off;
        off := !off + hdr + (dlen :> int) + 1;
        incr i
    | Error _ -> i := n
  done;
  out

let frame n out =
  let open Gateway_workload in
  let pkt_size = P.fixed_size + 64 in
  let hdr = F.fixed_size in
  let data_field_size = cadu_size - hdr in
  let dlen = Wire_runtime.UInt16.v (pkt_size - P.fixed_size - 1) in
  let carry = ref 0 and p = ref 0 in
  for f = 0 to n - 1 do
    let base = f * cadu_size in
    F.encode
      {
        version = 0;
        scid = 0x1FF;
        vcid = f land 7;
        ocfflag = 1;
        mccount = f land 0xFF;
        vccount = (f lsr 3) land 0xFF;
        sechdrflag = 0;
        syncflag = 0;
        packetorder = 0;
        seglenid = 3;
        firsthdrptr = !carry;
      }
      out ~off:base;
    let off = ref (base + hdr + !carry) in
    while !off + pkt_size <= base + cadu_size do
      P.encode
        {
          version = 0;
          type_ = 0;
          sechdrflag = 1;
          apid = !p land 0x7FF;
          seqflags = 3;
          seqcount = !p land 0x3FFF;
          datalength = dlen;
        }
        out ~off:!off;
      off := !off + pkt_size;
      incr p
    done;
    let trailing = data_field_size - (!off - (base + hdr)) in
    carry := if trailing = 0 then 0 else pkt_size - trailing
  done;
  out

(* Frame loss is the module's reduction over the frames, in slots of a
   frame each; a frame the reduction refuses ends it, as the Rust rows'
   reduction does. *)
let frame_loss buf =
  match F.frame_loss ~stride:Gateway_workload.cadu_size buf with
  | Ok lost | Error (_, lost) -> lost

(* The ITCH handler over the generated modules: [iter] of the framed
   messages, which hands [f] the case of each, its fields through the
   accessors of the case's view, and [encode] of an OUCH Enter Order on an
   execution of a watched stock; the book and the rest are those of the
   [Wire.Codec] row. *)

module I = G_itch
module O = G_ouch
module W = Itch_workload

let u8 = Wire_runtime.UInt8.to_int
let u16 = Wire_runtime.UInt16.to_int
let u32 = Wire_runtime.UInt32.to_int
let key = Wire_runtime.UInt64.to_int

let send t s ~shares ~price =
  let b = W.book t in
  let order_token = W.token t in
  let off = W.order t in
  O.encode
    {
      message_type = Wire_runtime.UInt8.v (Char.code 'O');
      order_token;
      side = Wire_runtime.UInt8.v (W.opposite (W.side b s));
      shares = Wire_runtime.UInt32.v shares;
      stock = W.stock t s;
      price = Wire_runtime.UInt32.v price;
      time_in_force = Wire_runtime.UInt32.zero;
      firm = "WIRE";
      display = Wire_runtime.UInt8.v (Char.code 'Y');
      capacity = Wire_runtime.UInt8.v (Char.code 'P');
      intermarket_sweep = Wire_runtime.UInt8.v (Char.code 'N');
      minimum_quantity = Wire_runtime.UInt32.zero;
      cross_type = Wire_runtime.UInt8.v (Char.code 'N');
      customer_type = Wire_runtime.UInt8.v (Char.code 'N');
    }
    (W.out t) ~off

let executed t s ~shares ~price =
  if W.watched t s then send t s ~shares ~price;
  W.reduce (W.book t) s shares

let message t (m : I.Body.t) =
  let b = W.book t in
  match m with
  | Add_order r ->
      W.add b
        (key (I.Add_order.order_ref r))
        ~side:(u8 (I.Add_order.side r))
        ~price:(u32 (I.Add_order.price r))
        ~shares:(u32 (I.Add_order.shares r))
        ~locate:(u16 (I.Add_order.stock_locate r))
  | Add_order_mpid r ->
      W.add b
        (key (I.Add_order_mpid.order_ref r))
        ~side:(u8 (I.Add_order_mpid.side r))
        ~price:(u32 (I.Add_order_mpid.price r))
        ~shares:(u32 (I.Add_order_mpid.shares r))
        ~locate:(u16 (I.Add_order_mpid.stock_locate r))
  | Order_executed r ->
      let s = W.slot b (key (I.Order_executed.order_ref r)) in
      if s >= 0 then
        executed t s
          ~shares:(u32 (I.Order_executed.executed_shares r))
          ~price:(W.price b s);
      true
  | Order_executed_price r ->
      let s = W.slot b (key (I.Order_executed_price.order_ref r)) in
      if s >= 0 then
        executed t s
          ~shares:(u32 (I.Order_executed_price.executed_shares r))
          ~price:(u32 (I.Order_executed_price.execution_price r));
      true
  | Order_cancel r ->
      let s = W.slot b (key (I.Order_cancel.order_ref r)) in
      if s >= 0 then W.reduce b s (u32 (I.Order_cancel.cancelled_shares r));
      true
  | Order_delete r ->
      let s = W.slot b (key (I.Order_delete.order_ref r)) in
      if s >= 0 then W.delete b s;
      true
  | Order_replace r ->
      let s = W.slot b (key (I.Order_replace.original_order_ref r)) in
      s < 0
      ||
      let side = W.side b s and locate = W.locate b s in
      W.delete b s;
      W.add b
        (key (I.Order_replace.new_order_ref r))
        ~side
        ~price:(u32 (I.Order_replace.price r))
        ~shares:(u32 (I.Order_replace.shares r))
        ~locate
  | Trade r ->
      W.trade t ~shares:(u32 (I.Trade.shares r));
      true
  | Stock_directory r ->
      W.stock_directory t
        ~locate:(u16 (I.Stock_directory.stock_locate r))
        ~stock:(I.Stock_directory.stock r);
      true
  | System_event _ ->
      W.system_event t;
      true
  | Default _ -> true

let itch t buf =
  W.reset t;
  match I.iter buf ~f:(fun ~body -> if message t body then W.count t) with
  | Ok () | Error _ -> ()

let itch_stamped t buf samples =
  W.reset t;
  let n = Array.length samples and i = ref 0 in
  (match
     I.iter buf ~f:(fun ~body ->
         if !i < n then begin
           let t0 = Bench_lib.clock_ns () in
           if message t body then W.count t;
           samples.(!i) <- Bench_lib.clock_ns () - t0;
           incr i
         end
         else if message t body then W.count t)
   with
  | Ok () | Error _ -> ());
  !i
