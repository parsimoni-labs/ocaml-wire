(* The application logic over the generated OCaml, as a user of the
   generated modules writes it, on OCaml and on OxCaml alike: the CLCW words,
   back to back, through the module's [fold]; the headers routing and gateway
   walk, each checked once ([check], at its offset, as [View.check] takes one)
   and then read through the accessors of its view, plain checked indexing,
   and a record that fails its check ends the loop, as the Rust rows' [break]
   does. A record is written by [write], which takes its fields' values and
   tests the range of each bitfield. A record's size is the generated
   module's [min_size] and a gateway packet [P.min_size + 64] bytes
   ([Gateway_workload.pkt_size]), as the Rust rows' [PKT_SIZE] is, so the
   compiler folds both. *)

module P = G_space_packet
module F = G_tm_frame
module C = G_clcw

let routing buf n =
  let hdr = P.min_size in
  let total = Bytes.length buf in
  let counts = Array.make 4 0 in
  let off = ref 0 and i = ref 0 in
  while !i < n do
    if !off + hdr > total then off := 0;
    match P.check buf ~off:!off with
    | Ok v ->
        let route = Routing_workload.route_of_apid (P.apid v) in
        counts.(route) <- counts.(route) + 1;
        off := !off + hdr + (P.datalength v :> int) + 1;
        incr i
    | Error _ -> i := n
  done;
  (counts.(0), counts.(1), counts.(2), counts.(3))

let gateway buf =
  let open Gateway_workload in
  let hdr = F.min_size and pkt_size = P.min_size + 64 in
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
  let hdr = P.min_size in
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
        P.write out ~off:!off ~version:0 ~type_:0 ~sechdrflag:1 ~apid
          ~seqflags:3 ~seqcount:seq ~datalength:dlen;
        off := !off + hdr + (dlen :> int) + 1;
        incr i
    | Error _ -> i := n
  done;
  out

let frame n out =
  let open Gateway_workload in
  let pkt_size = P.min_size + 64 in
  let hdr = F.min_size in
  let data_field_size = cadu_size - hdr in
  let dlen = Wire_runtime.UInt16.v (pkt_size - P.min_size - 1) in
  let carry = ref 0 and p = ref 0 in
  for f = 0 to n - 1 do
    let base = f * cadu_size in
    F.write out ~off:base ~version:0 ~scid:0x1FF ~vcid:(f land 7) ~ocfflag:1
      ~mccount:(f land 0xFF)
      ~vccount:((f lsr 3) land 0xFF)
      ~sechdrflag:0 ~syncflag:0 ~packetorder:0 ~seglenid:3 ~firsthdrptr:!carry;
    let off = ref (base + hdr + !carry) in
    while !off + pkt_size <= base + cadu_size do
      P.write out ~off:!off ~version:0 ~type_:0 ~sechdrflag:1
        ~apid:(!p land 0x7FF) ~seqflags:3 ~seqcount:(!p land 0x3FFF)
        ~datalength:dlen;
      off := !off + pkt_size;
      incr p
    done;
    let trailing = data_field_size - (!off - (base + hdr)) in
    carry := if trailing = 0 then 0 else pkt_size - trailing
  done;
  out

let report n out =
  for i = 0 to n - 1 do
    C.write out ~off:(i * C.min_size) ~controlwordtype:0 ~clcwversion:0
      ~statusfield:0 ~copineffect:1 ~vcid:7 ~spare:0 ~norf:0 ~nobitlock:0
      ~lockout:(((i land 0xFFF) + 1) lsr 12)
      ~wait:(((i land 0x3F) + 1) lsr 6)
      ~retransmit:((i lsr 13) land 1)
      ~farmbcounter:0 ~spare2:0 ~reportvalue:(i land 0xFF)
  done;
  out

(* The polling loop is the fold of the four fields it reads over the words
   back to back; a word the fold refuses ends it, as the Rust rows' fold
   does. *)
let clcw buf =
  let poll (anomalies, expected) ~lockout ~wait ~retransmit ~reportvalue =
    let anomalies =
      if lockout <> 0 || wait <> 0 || retransmit <> 0 || reportvalue <> expected
      then anomalies + 1
      else anomalies
    in
    (anomalies, (reportvalue + 1) land 0xFF)
  in
  match C.fold buf ~init:(0, 0) ~f:poll with
  | Ok (anomalies, _) | Error (_, (anomalies, _)) -> anomalies
