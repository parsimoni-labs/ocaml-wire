(* The folds of the module generated from [Packet_stack.capture] hand their
   [f] what the codec decodes, frame by frame, on a corpus of frames: in an
   index, in slots and one frame at a time. [fold] and [classify] are two
   folds of one module over the same fields, and both see what
   [View.fold] sees. *)

open Wire

(* The fields the module's folds hand out, as the generator names them. *)
let show proto src dst tcp udp next dst3 =
  let o f = function Some x -> string_of_int (f x) | None -> "-" in
  String.concat " "
    [
      o UInt8.to_int proto;
      o UInt32.to_int src;
      o UInt32.to_int dst;
      o UInt16.to_int tcp;
      o UInt16.to_int udp;
      o UInt8.to_int next;
      o UInt32.to_int dst3;
    ]

(* The same fields of the record the codec decodes from the frame alone, or
   ["invalid"]. *)
let decoded buf off len =
  if off < 0 || len < 0 || off > Bytes.length buf - len then "invalid"
  else
    match Codec.decode Packet_stack.capture (Bytes.sub buf off len) ~off:0 with
    | Error _ -> "invalid"
    | Ok (r : Packet_stack.capture) ->
        let ipv4 f = Option.map f r.ipv4 and ipv6 f = Option.map f r.ipv6 in
        let ( >>= ) = Option.bind in
        show
          (ipv4 (fun (i : Packet_stack.captured_ipv4) -> i.protocol))
          (ipv4 (fun (i : Packet_stack.captured_ipv4) -> i.src))
          (ipv4 (fun (i : Packet_stack.captured_ipv4) -> i.dst))
          ( r.ipv4 >>= fun (i : Packet_stack.captured_ipv4) ->
            Option.map (fun (t : Packet_stack.tcp) -> t.dst_port) i.tcp )
          ( r.ipv4 >>= fun (i : Packet_stack.captured_ipv4) ->
            Option.map (fun (u : Packet_stack.udp_header) -> u.dst_port) i.udp
          )
          (ipv6 (fun (i : Packet_stack.ipv6) -> i.next_header))
          (ipv6 (fun (i : Packet_stack.ipv6) -> i.dst3))

let invalid acc = "invalid" :: acc

let f acc ~ipv4_protocol ~ipv4_src ~ipv4_dst ~ipv4_tcp_dst_port
    ~ipv4_udp_dst_port ~ipv6_next_header ~ipv6_dst3 =
  show ipv4_protocol ipv4_src ipv4_dst ipv4_tcp_dst_port ipv4_udp_dst_port
    ipv6_next_header ipv6_dst3
  :: acc

(* The folds over an index and over slots, each of them answering the frames
   it saw in order. *)
type folds = {
  index : bytes -> offs:int array -> lens:int array -> string list;
  slots : bytes -> stride:int -> string list;
}

let seen what = function
  | Ok l -> List.rev l
  | Error _ -> Alcotest.failf "%s: an error with invalid" what

let fold =
  {
    index =
      (fun buf ~offs ~lens ->
        seen "index" (S_capture_step.fold buf ~offs ~lens ~invalid ~init:[] ~f));
    slots =
      (fun buf ~stride ->
        seen "slots" (S_capture_step.fold buf ~stride ~invalid ~init:[] ~f));
  }

let classify =
  {
    index =
      (fun buf ~offs ~lens ->
        seen "index"
          (S_capture_step.classify buf ~offs ~lens ~invalid ~init:[] ~f));
    slots =
      (fun buf ~stride ->
        seen "slots" (S_capture_step.classify buf ~stride ~invalid ~init:[] ~f));
  }

(* [View.fold] of the same fields. *)
let interpreted =
  let open Packet_stack in
  let ipv4 = Codec.opt_layer capture_ipv4
  and ipv6 = Codec.opt_layer capture_ipv6 in
  let fields =
    Codec.
      [
        ipv4 / captured_ipv4_protocol;
        ipv4 / captured_ipv4_src;
        ipv4 / captured_ipv4_dst;
        ipv4 // opt_layer captured_ipv4_tcp / tcp_dst_port;
        ipv4 // opt_layer captured_ipv4_udp / udp_header_dst_port;
        ipv6 / ipv6_next_header;
        ipv6 / ipv6_dst3;
      ]
  in
  let f acc a b c d e g h = show a b c d e g h :: acc in
  {
    index =
      (fun buf ~offs ~lens ->
        seen "index"
          (View.fold ~offs ~lens ~invalid capture fields buf ~init:[] ~f));
    slots =
      (fun buf ~stride ->
        seen "slots" (View.fold ~stride ~invalid capture fields buf ~init:[] ~f));
  }

(* {1 The corpus} *)

let hex s =
  let s = String.concat "" (String.split_on_char ' ' s) in
  Bytes.init
    (String.length s / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))

let eth ty = "000102030405 060708090a0b " ^ ty

(* IPv4 header of 20 bytes with protocol [p], flags and offset [fo]. *)
let ipv4 ?(fo = "0000") p =
  "45000028 1234 " ^ fo ^ " 40" ^ p ^ "0000 c0a80001 0a000002"

let tcp = "1f90 0050 00000001 00000002 5012 ffff 0000 0000"
let udp = "0035 d431 001c 0000"

let ipv6 nh =
  "60000000 0014 " ^ nh
  ^ "40 20010db8000000000000000000000001 20010db80000000000000000deadbeef"

let frames =
  List.map hex
    [
      eth "0800" ^ " " ^ ipv4 "06" ^ " " ^ tcp;
      eth "0800" ^ " " ^ ipv4 "11" ^ " " ^ udp;
      eth "0800" ^ " " ^ ipv4 ~fo:"2001" "06" ^ " " ^ tcp;
      eth "0800" ^ " " ^ ipv4 "01" ^ " 0800f7ff00000000";
      eth "86dd" ^ " " ^ ipv6 "06" ^ " " ^ tcp;
      eth "86dd" ^ " " ^ ipv6 "11" ^ " " ^ udp;
      eth "86dd" ^ " " ^ ipv6 "3a" ^ " 8000000000000000";
      eth "0806" ^ " 0001080006040001";
      eth "0800" ^ " 46000028";
    ]
  |> List.map (fun f ->
      let b = Bytes.make 64 '\000' in
      Bytes.blit f 0 b 0 (min 64 (Bytes.length f));
      b)

(* Each frame, and copies with one byte flipped, cut short or both. *)
let corpus =
  let rand = Random.State.make [| 7 |] in
  List.concat_map
    (fun f ->
      f
      :: List.init 40 (fun _ ->
          let g = Bytes.copy f in
          let i = Random.State.int rand 64 in
          Bytes.set g i (Char.chr (Random.State.int rand 256));
          g))
    frames

let stride = 64
let buf = Bytes.concat Bytes.empty corpus
let n = List.length corpus

let lens =
  let rand = Random.State.make [| 9 |] in
  Array.init n (fun _ -> Random.State.int rand (stride + 1))

let offs = Array.init n (fun i -> i * stride)

let test_same folds () =
  let seen = Alcotest.(list string) in
  Alcotest.check seen "index"
    (List.init n (fun i -> decoded buf offs.(i) lens.(i)))
    (folds.index buf ~offs ~lens);
  Alcotest.check seen "slots"
    (List.init n (fun i -> decoded buf (i * stride) stride))
    (folds.slots buf ~stride);
  List.iter
    (fun (off, len) ->
      Alcotest.check seen
        (Fmt.str "frame %d %d" off len)
        [ decoded buf off len ]
        (folds.index buf ~offs:[| off |] ~lens:[| len |]))
    [ (0, 64); (-1, 64); (0, -1); (Bytes.length buf - 10, 20); (64, 0) ];
  let valid = List.filter (( <> ) "invalid") (folds.slots buf ~stride) in
  let kinds = List.length (List.sort_uniq String.compare valid) in
  if kinds < 8 then Alcotest.failf "only %d kinds of valid frames" kinds

(* Without [invalid], each fold stops at the first frame it refuses, with
   the error and the frames before it. *)
let test_stops () =
  let stopped = function
    | Ok _ -> Alcotest.fail "no error"
    | Error (e, acc) -> (Fmt.str "%a" Error.pp e, List.rev acc)
  in
  let pair = Alcotest.(pair string (list string)) in
  Alcotest.check pair "classify and fold"
    (stopped (S_capture_step.fold buf ~stride ~init:[] ~f))
    (stopped (S_capture_step.classify buf ~stride ~init:[] ~f));
  (* A frame the buffer does not hold is refused with the error [View.fold]
     names, the end of input at its offset with the bytes the buffer holds
     from there, as [View.check ~len] answers, also where those bytes are a
     record. *)
  let one = Bytes.sub buf 0 stride in
  let interpreted ~offs ~lens =
    let open Packet_stack in
    View.fold ~offs ~lens capture
      Codec.[ opt_layer capture_ipv4 / captured_ipv4_protocol ]
      one ~init:[]
      ~f:(fun acc _ -> acc)
  in
  List.iter
    (fun (off, len) ->
      let offs = [| off |] and lens = [| len |] in
      Alcotest.check pair
        (Fmt.str "frame %d %d" off len)
        (stopped (interpreted ~offs ~lens))
        (stopped (S_capture_step.fold one ~offs ~lens ~init:[] ~f)))
    [ (0, stride + 1); (0, -1); (stride, 0); (stride + 1, 0); (-1, 4); (0, 10) ];
  let outside off len =
    let kind (e : Error.t) = (e.at, e.kind) in
    let folded =
      match
        S_capture_step.fold one ~offs:[| off |] ~lens:[| len |] ~init:[] ~f
      with
      | Error (e, _) -> kind e
      | Ok _ -> Alcotest.fail "no error"
    in
    let checked =
      match View.check ~len Packet_stack.capture one ~off with
      | Error e -> kind e
      | Ok _ -> Alcotest.fail "no error"
    in
    if folded <> checked then
      Alcotest.failf "frame %d %d: fold and check ~len name different errors"
        off len;
    match folded with
    | at, Unexpected_eof { got; _ } -> (at, got)
    | _ -> Alcotest.failf "frame %d %d: not the end of input" off len
  in
  Alcotest.(check (pair int int))
    "past the end" (0, stride)
    (outside 0 (stride + 1));
  Alcotest.(check (pair int int)) "negative length" (0, stride) (outside 0 (-1));
  Alcotest.(check (pair int int))
    "after the end"
    (stride + 1, 0)
    (outside (stride + 1) 0)

(* A tag whose enum and where clause the cases of a union test: the check
   dispatches on the tag first, and each case tests the length its tag fixes
   as a constant, with neither the enum nor the chain of the where clause;
   only the default, which no constant fixes, keeps them. *)
type tagged_body = One of UInt8.t | Two of UInt16.t | Other of UInt8.t

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let test_tag_checks () =
  let len = Field.make "len" uint8 in
  let tag =
    Field.make "tag"
      ~where:(fun t ->
        Expr.(
          Field.ref len
          = if_then_else
              (Field.ref t = int 1)
              (int 2)
              (if_then_else (Field.ref t = int 2) (int 3) (int 0))))
      (enum "Tag" [ ("one", 1); ("two", 2) ] uint8)
  in
  let body =
    Field.union "body" ~on:tag ~casetype:"_tagged_body"
      [
        case ~index:(UInt8.of_int 1) uint8
          ~inject:(fun v -> One v)
          ~project:(function One v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) uint16be
          ~inject:(fun v -> Two v)
          ~project:(function Two v -> Some v | _ -> None);
        default empty
          ~inject:(fun t () -> Other t)
          ~project:(function Other t -> Some (t, ()) | _ -> None);
      ]
  in
  let c =
    Codec.make "Tagged"
      (fun l t b -> (l, t, b))
      Codec.
        [
          (len $ fun (l, _, _) -> l);
          (tag $ fun (_, t, _) -> t);
          (body $ fun (_, _, b) -> b);
        ]
  in
  List.iter
    (fun target ->
      let src = Wire_ocaml.(to_ml (make ~target c)) in
      let test n =
        match target with
        | `OCaml -> Fmt.str "if (not ((f1_len : int) = %d)) then" n
        | `OxCaml -> Fmt.str "if (not (U.compare f1_len #%dL = 0)) then" n
      in
      Alcotest.(check bool)
        "len = 2 where the tag is 1" true
        (contains src (test 2));
      Alcotest.(check bool)
        "len = 3 where the tag is 2" true
        (contains src (test 3)))
    [ `OCaml; `OxCaml ]

let suite =
  ( "scan",
    [
      Alcotest.test_case "fold against the codec" `Quick (test_same fold);
      Alcotest.test_case "a second fold against the codec" `Quick
        (test_same classify);
      Alcotest.test_case "View.fold against the codec" `Quick
        (test_same interpreted);
      Alcotest.test_case "two folds stop at one frame" `Quick test_stops;
      Alcotest.test_case "checks of a union's tag in its cases" `Quick
        test_tag_checks;
    ] )
