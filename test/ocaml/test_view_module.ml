(* The views a scanner writes: a check and an accessor per field, a module
   per record a field holds. Each field and each sub-record against the codec,
   then the accessors on bytes written after the check, which they read again
   and never past the buffer. *)

open Wire

(* An Ethernet frame of 54 bytes holding IPv4 and TCP: 10.0.0.1:1234 to
   10.0.0.2:80, unfragmented. *)
let capture_frame () =
  let b = Bytes.make 54 '\000' in
  Bytes.set_uint16_be b 12 0x0800;
  Bytes.set_uint8 b 14 0x45;
  Bytes.set_uint16_be b 16 40;
  Bytes.set_uint16_be b 18 0x1234;
  Bytes.set_uint16_be b 20 0x4000;
  Bytes.set_uint8 b 22 64;
  Bytes.set_uint8 b 23 6;
  Bytes.set_int32_be b 26 0x0a000001l;
  Bytes.set_int32_be b 30 0x0a000002l;
  Bytes.set_uint16_be b 34 1234;
  Bytes.set_uint16_be b 36 80;
  Bytes.set_uint8 b 46 0x50;
  b

module C = S_capture

let ports ip =
  match C.Captured_ipv4.tcp ip with
  | Some t ->
      Some
        ( UInt16.to_int (C.Stack_tcp.src_port t),
          UInt16.to_int (C.Stack_tcp.dst_port t) )
  | None -> None

let refused = function Ok _ -> false | Error _ -> true

let test_views () =
  let frame = capture_frame () in
  let p =
    match Codec.decode Packet_stack.capture frame ~off:0 with
    | Ok p -> p
    | Error e -> Alcotest.failf "the frame: %a" Error.pp e
  in
  let ip = Option.get p.ipv4 and tcp = Option.get (Option.get p.ipv4).tcp in
  match C.check frame ~off:0 ~len:54 with
  | Error e -> Alcotest.failf "refused at %d" e.at
  | Ok v -> (
      Alcotest.(check int)
        "ether_type"
        (UInt16.to_int p.ether_type)
        (UInt16.to_int (C.ether_type v));
      Alcotest.(check bool)
        "no ipv6" true
        (match C.ipv6 v with None -> true | Some _ -> false);
      match C.ipv4 v with
      | None -> Alcotest.fail "no ipv4"
      | Some i -> (
          Alcotest.(check int)
            "src" (UInt32.to_int ip.src)
            (UInt32.to_int (C.Captured_ipv4.src i));
          Alcotest.(check int)
            "dst" (UInt32.to_int ip.dst)
            (UInt32.to_int (C.Captured_ipv4.dst i));
          Alcotest.(check int)
            "total_length"
            (UInt16.to_int ip.total_length)
            (UInt16.to_int (C.Captured_ipv4.total_length i));
          Alcotest.(check (option (pair int int)))
            "ports"
            (Some (UInt16.to_int tcp.src_port, UInt16.to_int tcp.dst_port))
            (ports i);
          Alcotest.(check bool)
            "no udp" true
            (match C.Captured_ipv4.udp i with None -> true | Some _ -> false);
          Alcotest.(check bool)
            "short frame" true
            (refused (C.check frame ~off:0 ~len:53));
          Alcotest.(check bool)
            "past the buffer" true
            (refused (C.check frame ~off:1 ~len:54));
          (match C.check frame ~off:(-1) ~len:54 with
          | Ok _ -> Alcotest.fail "a negative offset"
          | Error e ->
              Alcotest.(check int) "a negative offset: at" (-1) e.at;
              Alcotest.(check bool)
                "a negative offset: end of input" true
                (match e.kind with Unexpected_eof _ -> true | _ -> false));
          (* A setter of a nested record writes it in place, as the codec
             reads it back, and the bitfields beside it keep their bits. *)
          (match C.Captured_ipv4.tcp i with
          | None -> Alcotest.fail "no tcp"
          | Some t ->
              C.Stack_tcp.set_src_port t (UInt16.v 4321);
              C.Stack_tcp.set_reserved t 5);
          C.Captured_ipv4.set_ttl i (UInt8.v 9);
          match Codec.decode Packet_stack.capture frame ~off:0 with
          | Error e -> Alcotest.failf "after the writes: %a" Error.pp e
          | Ok p' ->
              let ip' = Option.get p'.ipv4 in
              let tcp' = Option.get ip'.tcp in
              Alcotest.(check int) "src_port" 4321 (UInt16.to_int tcp'.src_port);
              Alcotest.(check int) "reserved" 5 tcp'.reserved;
              Alcotest.(check int)
                "data_offset" tcp.data_offset tcp'.data_offset;
              Alcotest.(check int) "ttl" 9 (UInt8.to_int ip'.ttl);
              Alcotest.(check int)
                "dst_port"
                (UInt16.to_int tcp.dst_port)
                (UInt16.to_int tcp'.dst_port)))

(* The view of the frame [write] rewrites after its check, handed to
   [expect]. *)
let after name write expect =
  let frame = capture_frame () in
  match C.check frame ~off:0 ~len:54 with
  | Error e -> Alcotest.failf "%s: refused at %d" name e.at
  | Ok v ->
      write frame;
      expect name v

(* A sub-record whose bytes change after the check is placed again, and
   refused where it no longer lies in the buffer: no read leaves it. *)
let refused_tcp name v =
  match C.ipv4 v with
  | None -> Alcotest.failf "%s: no ipv4" name
  | Some i ->
      Alcotest.(check (option (pair int int))) (name ^ ": tcp") None (ports i)

let test_views_rewritten () =
  after "ihl 15" (fun f -> Bytes.set_uint8 f 14 0x4f) refused_tcp;
  after "ihl 4" (fun f -> Bytes.set_uint8 f 14 0x44) refused_tcp;
  after "fragment" (fun f -> Bytes.set_uint16_be f 20 0x2000) refused_tcp;
  after "udp"
    (fun f -> Bytes.set_uint8 f 23 17)
    (fun name v ->
      refused_tcp name v;
      match C.ipv4 v with
      | None -> Alcotest.failf "%s: no ipv4" name
      | Some i -> (
          match C.Captured_ipv4.udp i with
          | None -> Alcotest.failf "%s: no udp" name
          | Some u ->
              Alcotest.(check int)
                (name ^ ": udp src_port") 1234
                (UInt16.to_int (C.Stack_udp_header.src_port u))));
  after "ipv6"
    (fun f ->
      Bytes.set_uint16_be f 12 0x86dd;
      Bytes.set_uint8 f 20 6)
    (fun name v ->
      Alcotest.(check bool)
        (name ^ ": ipv4") true
        (match C.ipv4 v with None -> true | Some _ -> false);
      match C.ipv6 v with
      | None -> Alcotest.failf "%s: no ipv6" name
      | Some k ->
          Alcotest.(check bool)
            (name ^ ": tcp past the buffer")
            true
            (match C.Stack_ipv6.tcp k with None -> true | Some _ -> false))

(* A field after a span is placed again from the span's size, and reads as
   absent rather than past the buffer when that size has grown: an accessor
   never raises. *)
let test_views_moved_field () =
  let buf = Bytes.make 9 '\000' in
  Bytes.set_int32_be buf 0 0x0002_0000l;
  Bytes.set_uint8 buf 8 7;
  match S_sized.check buf ~off:0 ~len:9 with
  | Error e -> Alcotest.failf "refused at %d" e.at
  | Ok v ->
      Alcotest.(check bool) "body" true (S_sized.body_present v);
      Alcotest.(check int) "tail" 7 (UInt8.to_int (S_sized.tail v));
      Bytes.set_int32_be buf 0 0x0001_0000l;
      Alcotest.(check bool) "no body" false (S_sized.body_present v);
      Alcotest.(check int)
        "tail without the body" 0
        (UInt8.to_int (S_sized.tail v));
      Bytes.set_int32_be buf 0 0x0010_0000l;
      Alcotest.(check bool)
        "a body past the buffer" true (S_sized.body_present v);
      Alcotest.(check int)
        "a body past the buffer reads empty" 0
        (Bytesrw.Bytes.Slice.length (S_sized.body v));
      Alcotest.(check int)
        "a tail past the buffer reads absent" 0
        (UInt8.to_int (S_sized.tail v))

let suite =
  ( "view_module",
    [
      Alcotest.test_case "views of a capture" `Quick test_views;
      Alcotest.test_case "views of bytes written after the check" `Quick
        test_views_rewritten;
      Alcotest.test_case "a field placed again" `Quick test_views_moved_field;
    ] )
