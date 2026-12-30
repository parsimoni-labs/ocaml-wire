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
  match C.Captured_ipv4.sub_tcp ip with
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
        (match C.sub_ipv6 v with None -> true | Some _ -> false);
      match C.sub_ipv4 v with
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
            (match C.Captured_ipv4.sub_udp i with
            | None -> true
            | Some _ -> false);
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
          (match C.Captured_ipv4.sub_tcp i with
          | None -> Alcotest.fail "no tcp"
          | Some t ->
              C.Stack_tcp.set_src_port t (UInt16.of_int 4321);
              C.Stack_tcp.set_reserved t 5);
          C.Captured_ipv4.set_ttl i (UInt8.of_int 9);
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

(* The fields of a layer the tests compare: an IPv4 header's addresses,
   length and protocol, and the ports of the TCP header it holds. *)
let ip_fields ~src ~dst ~len ~proto =
  (UInt32.to_int src, UInt32.to_int dst, UInt16.to_int len, UInt8.to_int proto)

let tcp_ports ~src ~dst = (UInt16.to_int src, UInt16.to_int dst)
let ip4 = Alcotest.(option (pair (pair (pair int int) int) int))
let flat (a, b, c, d) = (((a, b), c), d)
let tcp4 = Alcotest.(option (pair int int))

(* A field that holds a record has the shape of [View] in both forms: its
   accessor copies the record, as [View.get] does, and [sub_<field>] answers
   its view, as [View.sub] does, which reads the fields [View.get] reads
   through it. *)
let test_held () =
  let frame = capture_frame () in
  let vi =
    match View.check Packet_stack.capture frame ~off:0 with
    | Ok vi -> vi
    | Error e -> Alcotest.failf "the frame: %a" Error.pp e
  in
  let v =
    match C.check frame ~off:0 ~len:54 with
    | Ok v -> v
    | Error e -> Alcotest.failf "refused at %d" e.at
  in
  let module P = Packet_stack in
  let ip_of (r : P.captured_ipv4) =
    flat (ip_fields ~src:r.src ~dst:r.dst ~len:r.total_length ~proto:r.protocol)
  in
  let tcp_of (t : P.tcp) = tcp_ports ~src:t.src_port ~dst:t.dst_port in
  let got = View.get vi P.capture_ipv4 in
  let copied = C.ipv4 v in
  Alcotest.check ip4 "ipv4, copied" (Option.map ip_of got)
    (Option.map
       (fun (r : C.Captured_ipv4.record) ->
         flat
           (ip_fields ~src:r.src ~dst:r.dst ~len:r.total_length
              ~proto:r.protocol))
       copied);
  Alcotest.check tcp4 "tcp, copied"
    (Option.map tcp_of (Option.bind got (fun r -> r.tcp)))
    (Option.map
       (fun (t : C.Stack_tcp.record) ->
         tcp_ports ~src:t.src_port ~dst:t.dst_port)
       (Option.bind copied (fun (r : C.Captured_ipv4.record) -> r.tcp)));
  Alcotest.(check bool)
    "ipv6, copied" true
    (View.get vi P.capture_ipv6 = None && C.ipv6 v = None);
  let si = View.sub vi (Codec.opt_layer P.capture_ipv4) in
  let s = C.sub_ipv4 v in
  Alcotest.check ip4 "ipv4, its view"
    (Option.map
       (fun si ->
         flat
           (ip_fields
              ~src:(View.get si P.captured_ipv4_src)
              ~dst:(View.get si P.captured_ipv4_dst)
              ~len:(View.get si P.captured_ipv4_total_length)
              ~proto:(View.get si P.captured_ipv4_protocol)))
       si)
    (Option.map
       (fun s ->
         flat
           (ip_fields ~src:(C.Captured_ipv4.src s) ~dst:(C.Captured_ipv4.dst s)
              ~len:(C.Captured_ipv4.total_length s)
              ~proto:(C.Captured_ipv4.protocol s)))
       s);
  Alcotest.check tcp4 "tcp, copied from its view"
    (Option.map tcp_of
       (Option.bind si (fun si -> View.get si P.captured_ipv4_tcp)))
    (Option.map
       (fun (t : C.Stack_tcp.record) ->
         tcp_ports ~src:t.src_port ~dst:t.dst_port)
       (Option.bind s C.Captured_ipv4.tcp));
  Alcotest.check tcp4 "tcp, its view"
    (Option.map tcp_of
       (Option.bind si (fun si -> View.get si P.captured_ipv4_tcp)))
    (Option.bind s ports)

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
   refused where it falls outside the buffer: no read leaves it. *)
let refused_tcp name v =
  match C.sub_ipv4 v with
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
      match C.sub_ipv4 v with
      | None -> Alcotest.failf "%s: no ipv4" name
      | Some i -> (
          match C.Captured_ipv4.sub_udp i with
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
        (match C.sub_ipv4 v with None -> true | Some _ -> false);
      match C.sub_ipv6 v with
      | None -> Alcotest.failf "%s: no ipv6" name
      | Some k ->
          Alcotest.(check bool)
            (name ^ ": tcp past the buffer")
            true
            (match C.Stack_ipv6.sub_tcp k with None -> true | Some _ -> false))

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
      Alcotest.(check bool) "body" true (Option.is_some (S_sized.body v));
      Alcotest.(check int) "tail" 7 (UInt8.to_int (S_sized.tail v));
      Bytes.set_int32_be buf 0 0x0001_0000l;
      Alcotest.(check bool) "no body" true (Option.is_none (S_sized.body v));
      Alcotest.(check int)
        "tail without the body" 0
        (UInt8.to_int (S_sized.tail v));
      Bytes.set_int32_be buf 0 0x0010_0000l;
      Alcotest.(check bool)
        "a body past the buffer reads absent" true
        (Option.is_none (S_sized.body v));
      Alcotest.(check int)
        "a tail past the buffer reads absent" 0
        (UInt8.to_int (S_sized.tail v))

(* An optional field's accessor answers the option [View.get] answers:
   [Some] where the field is present, [None] where it is absent, and [None]
   where bytes written since the check turn it off. *)
let test_views_optional () =
  let int8 = Option.map UInt8.to_int in
  let check_skipped name buf =
    match
      (S_skipped.check buf ~off:0, View.check Schemas.skipped buf ~off:0)
    with
    | Error e, _ | _, Error e -> Alcotest.failf "%s: refused at %d" name e.at
    | Ok v, Ok i ->
        let agree () =
          Alcotest.(check (option int))
            (name ^ ": a")
            (int8 (View.get i Schemas.skipped_a))
            (int8 (S_skipped.a v));
          Alcotest.(check (option int))
            (name ^ ": b")
            (int8 (View.get i Schemas.skipped_b))
            (int8 (S_skipped.b v))
        in
        agree ();
        (* [x] rewritten turns [a] off, or on. *)
        Bytes.set_uint8 buf 4 (if Bytes.get_uint8 buf 4 = 4 then 0 else 4);
        agree ()
  in
  let skipped ~n ~x =
    let b = Bytes.make 7 '\000' in
    Bytes.set_int32_be b 0 n;
    Bytes.set_uint8 b 4 x;
    Bytes.set_uint8 b 5 0xa5;
    Bytes.set_uint8 b 6 0x5a;
    b
  in
  check_skipped "a present" (skipped ~n:1l ~x:4);
  check_skipped "both absent" (skipped ~n:1l ~x:0);
  check_skipped "b present" (skipped ~n:0x8000_0000l ~x:3);
  let slice = Option.map Bytesrw.Bytes.Slice.to_string in
  let check_sized name buf =
    match
      ( S_sized.check buf ~off:0 ~len:(Bytes.length buf),
        View.check Schemas.sized buf ~off:0 )
    with
    | Error e, _ | _, Error e -> Alcotest.failf "%s: refused at %d" name e.at
    | Ok v, Ok i ->
        Alcotest.(check (option string))
          (name ^ ": body")
          (slice (View.get i Schemas.sized_body))
          (slice (S_sized.body v))
  in
  let sized n =
    let b = Bytes.make 9 '\007' in
    Bytes.set_int32_be b 0 n;
    b
  in
  check_sized "body present" (sized 0x0002_0000l);
  check_sized "body absent" (sized 0x0001_0000l)

(* A {!Schemas.tails} record: the name [ab], a body of 3 bytes, the note
   [hi] and 2 zeros. *)
let tails_frame () = Bytes.of_string "\001\003ab\000\000\007xyhi\000\000\000"

module T = S_tails

(* What [View.get] answers for the field [f] of the record at 0 of [buf],
   checked in its first [len] bytes. *)
let interpreted ?len f buf =
  View.get (Result.get_ok (View.check ?len Schemas.tails buf ~off:0)) f

(* A field that takes the rest of its bytes, or ends at a zero byte, reads as
   [View.get] reads it: up to the end of the view's window, or of the region
   around it, the zero byte left out. *)
let test_tails () =
  let buf = tails_frame () in
  match T.check buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v -> (
      let str = Alcotest.string in
      Alcotest.(check str) "name" "ab" (T.name v);
      Alcotest.(check str)
        "name"
        (interpreted Schemas.tails_name buf)
        (T.name v);
      Alcotest.(check str) "pad" "\000\000" (T.pad v);
      Alcotest.(check str) "pad" (interpreted Schemas.tails_pad buf) (T.pad v);
      (match T.sub_note v with
      | None -> Alcotest.fail "no note"
      | Some n -> Alcotest.(check str) "note" "hi" (T.Tails_note.text n));
      match T.sub_body v with
      | None -> Alcotest.fail "no body"
      | Some b ->
          Alcotest.(check int) "kind" 7 (UInt8.to_int (T.Tails_body.kind b));
          (* The view of the body ends where its region does. *)
          Alcotest.(check str)
            "rest, from a view of the body" "xy" (T.Tails_body.rest b))

(* [decode] reads a record that ends where its region does in that region, as
   the codec does, and [encode] writes it back. *)
let test_tails_values () =
  let buf = tails_frame () in
  let want = Result.get_ok (Codec.decode Schemas.tails buf ~off:0) in
  match T.decode buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok r ->
      let str = Alcotest.string in
      Alcotest.(check str) "name" want.name r.name;
      Alcotest.(check str) "rest" "xy" r.body.T.Tails_body.rest;
      Alcotest.(check str) "rest" (snd want.body) r.body.T.Tails_body.rest;
      Alcotest.(check (option str))
        "note" want.note
        (Option.map (fun (n : T.Tails_note.record) -> n.text) r.note);
      Alcotest.(check str) "pad" want.pad r.pad;
      Alcotest.(check int) "size" (Bytes.length buf) (T.size r);
      let out = Bytes.make (Bytes.length buf) '\xaa' in
      T.encode r out ~off:0;
      Alcotest.(check str) "encode" (Bytes.to_string buf) (Bytes.to_string out);
      let refused what r =
        match T.encode r (Bytes.make 64 '\xaa') ~off:0 with
        | () -> Alcotest.failf "%s: encoded" what
        | exception Invalid_argument _ -> ()
      in
      refused "a pad that is not zeros" { r with pad = "\000\001" };
      refused "a name with a zero byte" { r with name = "a\000" };
      refused "a name that fills its bytes" { r with name = "abcd" };
      refused "a note with a zero byte"
        { r with note = Some { T.Tails_note.text = "h\000i" } }

(* A decode in a window reads no byte after it, as [Codec.decode ~len] does:
   a field to the end ends at the window whatever bytes follow it, and a
   record whose size runs past the window is the end of input [check ~len]
   answers. Without [len] the window is the rest of the buffer. *)
let test_decode_window () =
  let error = Alcotest.testable Error.pp Error.equal in
  let shown pp = function
    | Ok r -> Fmt.str "%a" pp r
    | Error e -> Fmt.str "%a" Error.pp e
  in
  let frame = Bytes.to_string (tails_frame ()) in
  let len = String.length frame in
  let want = shown T.pp (T.decode (Bytes.of_string frame) ~off:0) in
  List.iter
    (fun after ->
      let buf = Bytes.of_string (frame ^ after) in
      Alcotest.(check string)
        (Fmt.str "fields to the end of the window, then %S" after)
        want
        (shown T.pp (T.decode ~len buf ~off:0)))
    [ ""; "zz"; "\000\000zz"; "\000\000\000" ];
  (* At 1, a body of 4 bytes, then the tail: 9 bytes, then 2 more. *)
  let buf = Bytes.make 12 '\007' in
  Bytes.set_int32_be buf 1 0x0002_0000l;
  List.iter
    (fun len ->
      let what = Fmt.str "a window of %d bytes" len in
      match
        ( S_sized.decode ~len buf ~off:1,
          S_sized.check ~len buf ~off:1,
          Codec.decode ~len Schemas.sized buf ~off:1 )
      with
      | Error ({ kind = Unexpected_eof _; _ } as e), Error c, Error i ->
          Alcotest.check error (what ^ ": check") c e;
          Alcotest.check error (what ^ ": Codec.decode") i e
      | Ok _, _, _ -> Alcotest.failf "%s: read past the window" what
      | Error e, _, _ -> Alcotest.failf "%s: %a" what Error.pp e)
    [ 0; 4; 8; 12 ];
  Alcotest.(check bool)
    "a window the record fills" true
    (Result.is_ok (S_sized.decode ~len:9 buf ~off:1));
  Alcotest.(check string)
    "a window the record fills, and the rest of the buffer"
    (shown S_sized.pp (S_sized.decode buf ~off:1))
    (shown S_sized.pp (S_sized.decode ~len:9 buf ~off:1))

(* Bytes written after the check are read again, as [View.get] reads them:
   a field whose new bytes do not fit its shape reads as empty, and no read
   leaves the buffer. *)
let test_tails_rewritten () =
  let str = Alcotest.string in
  let after what change read want =
    let buf = tails_frame () in
    match T.check buf ~off:0 with
    | Error e -> Alcotest.failf "refused: %a" Error.pp e
    | Ok v ->
        change buf;
        Alcotest.(check str) what want (read v)
  in
  after "a pad byte that is not zero"
    (fun b -> Bytes.set b (Bytes.length b - 1) 'x')
    T.pad "";
  after "a name with no zero byte"
    (fun b -> Bytes.blit_string "abcd" 0 b 2 4)
    T.name "";
  after "a shorter name" (fun b -> Bytes.set b 3 '\000') T.name "a";
  after "a pad after a body past the buffer"
    (fun b -> Bytes.set_uint8 b 1 200)
    T.pad "";
  (* A record checked in a window of its buffer: the view reads its last
     field to the end of the window. *)
  let buf = Bytes.cat (tails_frame ()) (Bytes.of_string "\000\000zz") in
  let len = Bytes.length buf - 4 in
  (match T.check buf ~off:0 ~len with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v ->
      Alcotest.(check str)
        "zeros then other bytes after the window"
        (interpreted ~len Schemas.tails_pad buf)
        (T.pad v));
  let buf = Bytes.cat (tails_frame ()) (Bytes.make 3 '\000') in
  let len = Bytes.length buf - 3 in
  match T.check buf ~off:0 ~len with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v ->
      Alcotest.(check str) "zeros after the window" "\000\000" (T.pad v);
      Alcotest.(check str)
        "zeros after the window"
        (interpreted ~len Schemas.tails_pad buf)
        (T.pad v)

(* A record checked in a window of its buffer, bytes after it: no field
   reads a byte after the window, nor a field of a record a region holds one
   after the region. Each reads as [View.get] reads it, from the view
   [View.sub] answers and through a path. *)
let test_tails_window () =
  let str = Alcotest.string in
  let body = Codec.layer Schemas.tails_body_field in
  let note = Codec.opt_layer Schemas.tails_note_field in
  List.iter
    (fun after ->
      let frame = tails_frame () in
      let len = Bytes.length frame in
      let buf = Bytes.cat frame (Bytes.of_string after) in
      match
        (T.check buf ~off:0 ~len, View.check ~len Schemas.tails buf ~off:0)
      with
      | Error e, _ | _, Error e -> Alcotest.failf "refused: %a" Error.pp e
      | Ok v, Ok i ->
          let sub l f = Option.map (fun s -> View.get s f) (View.sub i l) in
          let rest = Option.map T.Tails_body.rest (T.sub_body v) in
          Alcotest.(check (option str)) "rest, in its region" (Some "xy") rest;
          let text = Option.map T.Tails_note.text (T.sub_note v) in
          Alcotest.(check (option str))
            "rest, as View.sub"
            (sub body Schemas.tails_rest)
            rest;
          Alcotest.(check (option str))
            "rest, as a path"
            (View.get i Codec.(body / Schemas.tails_rest))
            rest;
          Alcotest.(check (option str))
            "text, as View.sub"
            (sub note Schemas.tails_text)
            text;
          Alcotest.(check (option str))
            "text, as a path"
            (View.get i Codec.(note / Schemas.tails_text))
            text;
          Alcotest.(check str) "pad" (View.get i Schemas.tails_pad) (T.pad v))
    [ ""; "zz"; "\000\000zz"; "\000\000\000" ]

(* An optional field with a default answers its value where it is present
   and its default where it is absent, as [View.get] does, and has no
   presence of its own; the module's record holds the value or the default,
   and its encoder writes the field where its condition holds. *)
let test_defaults () =
  let rand = Random.State.make [| 5 |] in
  let show_ok f =
    match f () with s -> s | exception Invalid_argument m -> m
  in
  for _ = 1 to 2000 do
    let len = Random.State.int rand 7 in
    let buf = Bytes.init len (fun _ -> Char.chr (Random.State.int rand 256)) in
    let expected =
      match View.check Schemas.defaults buf ~off:0 with
      | Error e -> Fmt.str "%a" Error.pp e
      | Ok _ -> (
          match Codec.decode Schemas.defaults buf ~off:0 with
          | Ok r ->
              Fmt.str "%d %d %d %b %S" (UInt8.to_int r.kind)
                (UInt8.to_int r.small) (UInt16.to_int r.wide) r.on
                (Codec.to_string Schemas.defaults r)
          | Error e -> Fmt.str "%a" Error.pp e)
    in
    let got =
      show_ok (fun () ->
          match G_defaults.check buf ~off:0 with
          | Error e -> Fmt.str "%a" Error.pp e
          | Ok v ->
              let r = Result.get_ok (G_defaults.decode buf ~off:0) in
              let out = Bytes.create (G_defaults.size r) in
              G_defaults.encode r out ~off:0;
              Fmt.str "%d %d %d %b %S"
                (UInt8.to_int (G_defaults.kind v))
                (UInt8.to_int (G_defaults.small v))
                (UInt16.to_int (G_defaults.wide v))
                (G_defaults.on v) (Bytes.to_string out))
    in
    Alcotest.(check string) (Fmt.str "%S" (Bytes.to_string buf)) expected got
  done;
  let intf = Wire_ocaml.(to_mli (make ~target:`OCaml Schemas.defaults)) in
  let contains sub =
    let n = String.length sub in
    let rec go i =
      i + n <= String.length intf && (String.sub intf i n = sub || go (i + 1))
    in
    go 0
  in
  List.iter
    (fun (needle, want) -> Alcotest.(check bool) needle want (contains needle))
    [
      ("val small : t -> Wire_runtime.UInt8.t", true);
      ("val on : t -> bool", true);
      ("  small : Wire_runtime.UInt8.t;", true);
      ("small_present", false);
    ]

(* An {!Schemas.elems} record: words [1; 2; 0xbeef], colours [1; 2; 3], the
   points [(7, 999); (8, 1)], levels [10; 100] and [0x55]. *)
let elems_frame () =
  Bytes.of_string
    "\003\006\000\001\000\002\xbe\xef\001\002\003\007\003\xe7\008\000\001\010\100\x55"

module E = S_elems

let ints f l = List.map f l

(* Each array and repeat reads the list [View.get] reads, a record's
   elements as views of it. *)
let test_elems () =
  let buf = elems_frame () in
  match (E.check buf ~off:0, View.check Schemas.elems buf ~off:0) with
  | Error e, _ | _, Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v, Ok i ->
      let ilist = Alcotest.(list int) in
      Alcotest.(check ilist)
        "words"
        (ints UInt16.to_int (View.get i Schemas.elems_words))
        (ints UInt16.to_int (E.words v));
      Alcotest.(check ilist)
        "words" [ 1; 2; 0xbeef ]
        (ints UInt16.to_int (E.words v));
      Alcotest.(check ilist)
        "colours"
        (ints UInt8.to_int (View.get i Schemas.elems_colours))
        (ints UInt8.to_int (E.colours v));
      Alcotest.(check (list (pair int int)))
        "points"
        (List.map
           (fun (x, y) -> (UInt8.to_int x, UInt16.to_int y))
           (View.get i Schemas.elems_points))
        (List.map
           (fun p ->
             ( UInt8.to_int (E.Elems_point.x p),
               UInt16.to_int (E.Elems_point.y p) ))
           (E.points v));
      Alcotest.(check ilist)
        "levels"
        (ints UInt8.to_int (View.get i Schemas.elems_levels))
        (ints (fun l -> UInt8.to_int (E.Elems_level.v l)) (E.levels v))

(* [decode] reads the lists the codec decodes, and [encode] writes them
   back; a list that does not fill its bytes is refused. *)
let test_elems_values () =
  let buf = elems_frame () in
  let want = Result.get_ok (Codec.decode Schemas.elems buf ~off:0) in
  match E.decode buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok r ->
      let ilist = Alcotest.(list int) in
      Alcotest.(check ilist)
        "words"
        (ints UInt16.to_int want.words)
        (ints UInt16.to_int r.words);
      Alcotest.(check ilist)
        "colours"
        (ints UInt8.to_int want.colours)
        (ints UInt8.to_int r.colours);
      Alcotest.(check (list (pair int int)))
        "points"
        (List.map (fun (x, y) -> (UInt8.to_int x, UInt16.to_int y)) want.points)
        (List.map
           (fun (p : E.Elems_point.record) ->
             (UInt8.to_int p.x, UInt16.to_int p.y))
           r.points);
      Alcotest.(check int) "size" (Bytes.length buf) (E.size r);
      let out = Bytes.make (Bytes.length buf) '\xaa' in
      E.encode r out ~off:0;
      Alcotest.(check string)
        "encode" (Bytes.to_string buf) (Bytes.to_string out);
      let refused what r =
        match E.encode r (Bytes.make 64 '\xaa') ~off:0 with
        | () -> Alcotest.failf "%s: encoded" what
        | exception Invalid_argument _ -> ()
      in
      refused "two words of three" { r with words = List.tl r.words };
      refused "colours past their count"
        { r with colours = r.colours @ r.colours };
      refused "a colour no case has"
        { r with colours = [ UInt8.of_int 1; UInt8.of_int 4; UInt8.of_int 2 ] };
      refused "a level out of its range"
        {
          r with
          levels = [ { E.Elems_level.v = UInt8.of_int 5 }; List.hd r.levels ];
        }

(* The check refuses what [View.check] refuses, with its error: a colour no
   case has, a point out of range, a level out of range, points that are not
   a whole number of them, and bytes the record does not have. *)
let test_elems_errors () =
  let changed at x =
    let b = elems_frame () in
    Bytes.set_uint8 b at x;
    b
  in
  List.iter
    (fun (what, buf) ->
      let show = function Ok _ -> "ok" | Error e -> Fmt.str "%a" Error.pp e in
      Alcotest.(check string)
        what
        (show (View.check Schemas.elems buf ~off:0))
        (show (E.check buf ~off:0));
      Alcotest.(check string)
        what
        (show (Codec.decode Schemas.elems buf ~off:0))
        (show (E.decode buf ~off:0)))
    [
      ("a colour no case has", changed 9 0);
      ("a point out of range", changed 12 0xff);
      ("a level out of range", changed 17 5);
      ("points of 5 bytes", changed 1 5);
      ("points past the record", changed 1 60);
      ("a count past the record", changed 0 60);
      ("a short record", Bytes.sub (elems_frame ()) 0 10);
    ]

(* Bytes written after the check are read again: a size past the buffer
   reads no element, and no read leaves the buffer. *)
let test_elems_rewritten () =
  let buf = elems_frame () in
  match E.check buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v ->
      Bytes.set_uint8 buf 1 200;
      Alcotest.(check int) "points past the buffer" 0 (List.length (E.points v));
      Bytes.set_uint8 buf 1 4;
      Alcotest.(check int) "points of 4 bytes" 1 (List.length (E.points v))

(* An {!Schemas.elems_where} record: the names [(1, "abc"); (2, "xyz")],
   more names [(3, "ABC"); (4, " ~!")] and [0x55]. *)
let elems_where_frame () =
  Bytes.of_string "\008abc\001xyz\002ABC\003 ~!\004\x55"

module EW = S_elems_where

let names l = List.map (fun (id, name) -> (UInt8.to_int id, name)) l

let ew_names l =
  List.map
    (fun n -> (UInt8.to_int (EW.Elems_name.id n), EW.Elems_name.name n))
    l

(* The elements of a record whose elements hold a [byte_array_where] read as
   [View.get] reads them, and [decode] and [encode] as the codec does; an
   element with a byte that breaks its condition is refused. *)
let test_elems_where () =
  let buf = elems_where_frame () in
  let pairs = Alcotest.(list (pair int string)) in
  (match (EW.check buf ~off:0, View.check Schemas.elems_where buf ~off:0) with
  | Error e, _ | _, Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v, Ok i ->
      Alcotest.check pairs "names"
        (names (View.get i Schemas.elems_where_names))
        (ew_names (EW.names v));
      Alcotest.check pairs "more"
        (names (View.get i Schemas.elems_where_more))
        (ew_names (EW.more v)));
  let want = Result.get_ok (Codec.decode Schemas.elems_where buf ~off:0) in
  match EW.decode buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok r -> (
      let record (n : EW.Elems_name.record) = (UInt8.to_int n.id, n.name) in
      Alcotest.check pairs "decoded names" (names want.names)
        (List.map record r.names);
      Alcotest.check pairs "decoded more" (names want.more)
        (List.map record r.more);
      let out = Bytes.make (Bytes.length buf) '\xaa' in
      EW.encode r out ~off:0;
      Alcotest.(check string)
        "encode" (Bytes.to_string buf) (Bytes.to_string out);
      let bad =
        {
          r with
          names = [ List.hd r.names; { (List.hd r.names) with name = "a\tb" } ];
        }
      in
      match EW.encode bad (Bytes.make 64 '\xaa') ~off:0 with
      | () -> Alcotest.fail "a name with a tab: encoded"
      | exception Invalid_argument _ -> ())

(* The check refuses what [View.check] refuses, with its error: a byte that
   breaks its condition in an element of the array, then of the repeat,
   elements that are not a whole number of them, and bytes the record does
   not have. *)
let test_elems_where_errors () =
  let changed at x =
    let b = elems_where_frame () in
    Bytes.set_uint8 b at x;
    b
  in
  List.iter
    (fun (what, buf) ->
      let show = function Ok _ -> "ok" | Error e -> Fmt.str "%a" Error.pp e in
      Alcotest.(check string)
        what
        (show (View.check Schemas.elems_where buf ~off:0))
        (show (EW.check buf ~off:0));
      Alcotest.(check string)
        what
        (show (Codec.decode Schemas.elems_where buf ~off:0))
        (show (EW.decode buf ~off:0)))
    [
      ("a byte of the second name", changed 6 0x7f);
      ("a byte of the first more", changed 10 0x1f);
      ("more of 6 bytes", changed 0 6);
      ("more past the record", changed 0 60);
      ("a short record", Bytes.sub (elems_where_frame ()) 0 6);
    ]

(* An {!Schemas.elems_nested} record: the rows [1], [2] and the extra row
   [3], each with two levels, two colours and one point, then [0x55]. *)
let elems_nested_frame () =
  Bytes.of_string
    "\008\001\x0a\x64\001\002\005\x00\x07\002\x20\x30\003\001\006\x03\xe7\003\x11\x12\002\002\009\x00\x01\x55"

module EN = S_elems_nested

let row (r : Schemas.elems_row) =
  ( UInt8.to_int r.tag,
    ( List.map UInt8.to_int r.levels,
      ( List.map UInt8.to_int r.hues,
        List.map (fun (x, y) -> (UInt8.to_int x, UInt16.to_int y)) r.spots ) )
  )

let en_row v =
  ( UInt8.to_int (EN.Elems_row.tag v),
    ( List.map
        (fun l -> UInt8.to_int (EN.Elems_level.v l))
        (EN.Elems_row.levels v),
      ( List.map UInt8.to_int (EN.Elems_row.hues v),
        List.map
          (fun p ->
            ( UInt8.to_int (EN.Elems_point.x p),
              UInt16.to_int (EN.Elems_point.y p) ))
          (EN.Elems_row.spots v) ) ) )

let rows_t =
  Alcotest.(
    list (pair int (pair (list int) (pair (list int) (list (pair int int))))))

(* The elements of a record whose elements hold arrays read as [View.get]
   reads them, and [decode] and [encode] as the codec does; an element whose
   array breaks a check is refused. *)
let test_elems_nested () =
  let buf = elems_nested_frame () in
  let want = Result.get_ok (Codec.decode Schemas.elems_nested buf ~off:0) in
  (match (EN.check buf ~off:0, View.check Schemas.elems_nested buf ~off:0) with
  | Error e, _ | _, Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v, Ok i ->
      Alcotest.check rows_t "rows"
        (List.map row (View.get i Schemas.elems_nested_rows))
        (List.map en_row (EN.rows v));
      Alcotest.check rows_t "extra"
        (List.map row (View.get i Schemas.elems_nested_extra))
        (List.map en_row (EN.extra v));
      Alcotest.check rows_t "decoded rows" (List.map row want.rows)
        (List.map en_row (EN.rows v)));
  match EN.decode buf ~off:0 with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok r -> (
      let record (n : EN.Elems_row.record) =
        ( UInt8.to_int n.tag,
          ( List.map
              (fun (l : EN.Elems_level.record) -> UInt8.to_int l.v)
              n.levels,
            ( List.map UInt8.to_int n.hues,
              List.map
                (fun (p : EN.Elems_point.record) ->
                  (UInt8.to_int p.x, UInt16.to_int p.y))
                n.spots ) ) )
      in
      Alcotest.check rows_t "decoded" (List.map row want.rows)
        (List.map record r.rows);
      Alcotest.check rows_t "decoded extra" (List.map row want.extra)
        (List.map record r.extra);
      let out = Bytes.make (Bytes.length buf) '\xaa' in
      EN.encode r out ~off:0;
      Alcotest.(check string)
        "encode" (Bytes.to_string buf) (Bytes.to_string out);
      let first = List.hd r.rows in
      let bad =
        { r with rows = [ first; { first with hues = [ UInt8.of_int 9 ] } ] }
      in
      match EN.encode bad (Bytes.make 64 '\xaa') ~off:0 with
      | () -> Alcotest.fail "a row of one colour: encoded"
      | exception Invalid_argument _ -> ())

(* The check refuses what [View.check] refuses, with its error: a level out
   of its range in an element of the array, a colour no case has in an
   element of the repeat, a point out of its range, elements that are not a
   whole number of them, and bytes the record does not have. *)
let test_elems_nested_errors () =
  let changed at x =
    let b = elems_nested_frame () in
    Bytes.set_uint8 b at x;
    b
  in
  List.iter
    (fun (what, buf) ->
      let show = function Ok _ -> "ok" | Error e -> Fmt.str "%a" Error.pp e in
      Alcotest.(check string)
        what
        (show (View.check Schemas.elems_nested buf ~off:0))
        (show (EN.check buf ~off:0));
      Alcotest.(check string)
        what
        (show (Codec.decode Schemas.elems_nested buf ~off:0))
        (show (EN.decode buf ~off:0)))
    [
      ("a level of the second row", changed 10 5);
      ("a colour of the extra row", changed 20 7);
      ("a point of the first row", changed 6 0x10);
      ("extra of 10 bytes", changed 0 10);
      ("extra past the record", changed 0 60);
      ("a short record", Bytes.sub (elems_nested_frame ()) 0 12);
    ]

(* {!Schemas.params} with its inputs: the generated module takes each as a
   label, the interpreted one in its environment. *)
module P = S_params

let params_env ~n ~total =
  Codec.env Schemas.params
  |> Param.bind Schemas.params_n (UInt8.of_int n)
  |> Param.bind Schemas.params_total (UInt16.of_int total)

let show_error = function Ok _ -> "ok" | Error e -> Fmt.str "%a" Error.pp e

(* A kind, then [n] bytes of data and [total - 1] bytes of tail. *)
let params_frame kind ~n ~total =
  let b = Bytes.make (n + total) 'x' in
  Bytes.set_uint8 b 0 kind;
  b

let params_cases =
  [
    ("a kind of 3", 3, 2, 4, 0);
    ("no data", 9, 0, 1, 0);
    ("a kind of 0 aborts", 0, 2, 4, 0);
    ("a kind above 200 fails", 201, 1, 3, 0);
    ("a kind of 7 fails", 7, 1, 3, 0);
    ("a short record", 3, 4, 4, 2);
    ("a total of 0", 3, 1, 0, 0);
  ]

(* The check, the output and the values against the codec, with the same
   inputs: the error of a refused record, the output [Param.get] reads once
   [Codec.decode] has set it, and the record [decode] answers. *)
let test_params () =
  List.iter
    (fun (what, kind, n, total, cut) ->
      let buf = params_frame kind ~n ~total in
      let buf = Bytes.sub buf 0 (Bytes.length buf - cut) in
      let env = params_env ~n ~total in
      let un = UInt8.of_int n and ut = UInt16.of_int total in
      let interpreted = View.check ~env Schemas.params buf ~off:0 in
      let generated = P.check buf ~off:0 ~n:un ~total:ut in
      Alcotest.(check string)
        (what ^ ": check") (show_error interpreted) (show_error generated);
      let env = params_env ~n ~total in
      let decoded = Codec.decode ~env Schemas.params buf ~off:0 in
      Alcotest.(check string)
        (what ^ ": decode") (show_error decoded)
        (show_error (P.decode buf ~off:0 ~n:un ~total:ut));
      match (decoded, generated, P.decode buf ~off:0 ~n:un ~total:ut) with
      | Ok want, Ok v, Ok r ->
          Alcotest.(check int)
            (what ^ ": score")
            (UInt16.to_int (Param.get env Schemas.params_score))
            (UInt16.to_int (P.score v));
          Alcotest.(check int)
            (what ^ ": kind") (UInt8.to_int want.kind)
            (UInt8.to_int (P.kind v));
          Alcotest.(check string) (what ^ ": data") want.data (P.data v);
          Alcotest.(check string) (what ^ ": tail") want.tail (P.tail v);
          Alcotest.(check string) (what ^ ": decoded data") want.data r.data;
          Alcotest.(check string) (what ^ ": decoded tail") want.tail r.tail;
          Alcotest.(check int)
            (what ^ ": size") (Bytes.length buf) (P.size ~n:un ~total:ut r);
          let out = Bytes.make (Bytes.length buf) '\xaa' in
          P.encode r out ~off:0 ~n:un ~total:ut;
          Alcotest.(check string)
            (what ^ ": encode") (Bytes.to_string buf) (Bytes.to_string out)
      | _ -> ())
    params_cases

(* Random bytes and inputs: the check, its error, the output and the values
   against the codec's, where each [Random] draw is seeded for the run to
   repeat. *)
let test_params_random () =
  let st = Random.State.make [| 0x7a3 |] in
  for _ = 1 to 2000 do
    let n = Random.State.int st 6 and total = Random.State.int st 8 in
    let len = Random.State.int st 14 in
    let buf =
      Bytes.init len (fun i ->
          if i = 0 then Char.chr (Random.State.int st 256)
          else Char.chr (Random.State.int st 4))
    in
    let what =
      Fmt.str "%S with n = %d, total = %d" (Bytes.to_string buf) n total
    in
    let un = UInt8.of_int n and ut = UInt16.of_int total in
    let env = params_env ~n ~total in
    let decoded = Codec.decode ~env Schemas.params buf ~off:0 in
    let generated = P.check buf ~off:0 ~n:un ~total:ut in
    Alcotest.(check string) what (show_error decoded) (show_error generated);
    Alcotest.(check string)
      (what ^ ": decode") (show_error decoded)
      (show_error (P.decode buf ~off:0 ~n:un ~total:ut));
    match (decoded, generated) with
    | Ok want, Ok v ->
        Alcotest.(check int)
          (what ^ ": score")
          (UInt16.to_int (Param.get env Schemas.params_score))
          (UInt16.to_int (P.score v));
        Alcotest.(check string) (what ^ ": tail") want.tail (P.tail v)
    | _ -> ()
  done

(* Parameters and actions outside what the module takes are refused when it
   is generated, naming why. *)
let test_params_refused () =
  let contains s sub =
    let n = String.length sub in
    let rec go i =
      i + n <= String.length s
      && (String.equal (String.sub s i n) sub || go (i + 1))
    in
    go 0
  in
  let refused what ?folds c reason =
    match Wire_ocaml.make ?folds c with
    | _ -> Alcotest.failf "%s: generated" what
    | exception Invalid_argument m ->
        if not (contains m reason) then
          Alcotest.failf "%s: %S does not say %S" what m reason
  in
  let input name typ =
    let p = Param.input name typ in
    Codec.make "In" Fun.id
      Codec.
        [
          Field.make "x" uint8 ~where:(fun x ->
              Expr.(Field.ref x <= Param.expr p))
          $ Fun.id;
        ]
  in
  refused "a parameter of 64 bits" (input "lim" uint64be)
    "not an integer of at most 32 bits";
  refused "an input named off" (input "off" uint8) "name the module's functions";
  refused "a record with parameters inside another"
    (Codec.make "Out" Fun.id
       Codec.[ Field.make "inner" (codec (input "lim" uint8)) $ Fun.id ])
    "inside another";
  refused "a fold of a codec with inputs"
    ~folds:[ Wire_gen.fold_paths [ "x" ] ]
    (input "lim" uint8) "a fold of a record with input parameters";
  let abort = Action.on_success [ Action.abort ] in
  refused "an action on a bitfield that shares its word"
    (Codec.make "Bits"
       (fun a b -> (a, b))
       Codec.
         [
           Field.make "a" ~action:abort (bits ~width:4 U8) $ fst;
           Field.make "b" (bits ~width:4 U8) $ snd;
         ])
    "an action on a bitfield";
  refused "an action on a field of variable offset"
    (Codec.make "Late" Fun.id
       Codec.[ Field.make "s" ~action:abort zeroterm $ Fun.id ])
    "an action on a field of variable offset"

(* [encode] runs no action, as [Codec.encode] does not, and refuses data
   that its input does not size. *)
let test_params_encode () =
  let r = { P.kind = UInt8.of_int 0; data = "ab"; tail = "xyz" } in
  let out = Bytes.make 6 '\xaa' in
  P.encode r out ~off:0 ~n:(UInt8.of_int 2) ~total:(UInt16.of_int 4);
  Alcotest.(check string)
    "a kind the action refuses" "\000abxyz" (Bytes.to_string out);
  match P.encode r out ~off:0 ~n:(UInt8.of_int 3) ~total:(UInt16.of_int 4) with
  | () -> Alcotest.fail "data of 2 bytes encoded with n = 3"
  | exception Invalid_argument _ -> ()

(* The output is computed again from the view: the field the action reads
   has no setter, which would leave the output as the check did not see
   it. *)
let test_params_view () =
  let buf = params_frame 3 ~n:2 ~total:4 in
  match P.check buf ~off:0 ~n:(UInt8.of_int 2) ~total:(UInt16.of_int 4) with
  | Error e -> Alcotest.failf "refused: %a" Error.pp e
  | Ok v ->
      Alcotest.(check int) "score" 7 (UInt16.to_int (P.score v));
      Bytes.set_uint8 buf 0 50;
      Alcotest.(check int)
        "score of bytes written since" 101
        (UInt16.to_int (P.score v))

let suite =
  ( "view_module",
    [
      Alcotest.test_case "parameters and an action" `Quick test_params;
      Alcotest.test_case "parameters on random bytes" `Quick test_params_random;
      Alcotest.test_case "encode with parameters" `Quick test_params_encode;
      Alcotest.test_case "parameters and actions refused" `Quick
        test_params_refused;
      Alcotest.test_case "an output read again" `Quick test_params_view;
      Alcotest.test_case "arrays and repeats" `Quick test_elems;
      Alcotest.test_case "values of arrays and repeats" `Quick test_elems_values;
      Alcotest.test_case "errors of arrays and repeats" `Quick test_elems_errors;
      Alcotest.test_case "arrays and repeats, written after the check" `Quick
        test_elems_rewritten;
      Alcotest.test_case "elements that hold a byte_array_where" `Quick
        test_elems_where;
      Alcotest.test_case "errors of elements that hold a byte_array_where"
        `Quick test_elems_where_errors;
      Alcotest.test_case "elements that hold arrays" `Quick test_elems_nested;
      Alcotest.test_case "errors of elements that hold arrays" `Quick
        test_elems_nested_errors;
      Alcotest.test_case "optional fields with a default" `Quick test_defaults;
      Alcotest.test_case "views of a capture" `Quick test_views;
      Alcotest.test_case "a held record and its view" `Quick test_held;
      Alcotest.test_case "tails of held records in a window" `Quick
        test_tails_window;
      Alcotest.test_case "views of bytes written after the check" `Quick
        test_views_rewritten;
      Alcotest.test_case "a field placed again" `Quick test_views_moved_field;
      Alcotest.test_case "optional fields as options" `Quick test_views_optional;
      Alcotest.test_case "fields to the end and to a zero byte" `Quick
        test_tails;
      Alcotest.test_case "values of fields to the end" `Quick test_tails_values;
      Alcotest.test_case "decode in a window" `Quick test_decode_window;
      Alcotest.test_case "fields to the end, written after the check" `Quick
        test_tails_rewritten;
    ] )
