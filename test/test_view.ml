(* Tests of View: checks that never raise, reads by the bound field, and
   writes that keep the record valid or leave its bytes as they were. *)

open Wire

let error = Alcotest.testable Error.pp ( = )

let check_bytes msg ~before buf =
  Alcotest.(check string) msg (Bytes.to_string before) (Bytes.to_string buf)

let view c buf =
  match View.check c buf ~off:0 with
  | Ok v -> v
  | Error e -> Alcotest.failf "check: %a" Error.pp e

let refused msg ~before buf r =
  match r with
  | Ok () -> Alcotest.failf "%s: the write was accepted" msg
  | Error e ->
      check_bytes (msg ^ ": bytes unchanged") ~before buf;
      e

(* A version byte that must be 4, a closed enum, and a length that sizes the
   payload after it, checked against the version. *)
let f_version =
  Field.make "version" uint8 ~where:(fun v -> Expr.(Field.ref v = int 4))

let f_kind = Field.make "kind" (enum "Kind" [ ("A", 1); ("B", 2) ] uint8)

let f_len =
  Field.make "len" uint8 ~where:(fun len ->
      Expr.(Field.ref len <= Field.ref f_version))

let f_tag = Field.make "tag" uint8
let f_data = Field.make "data" (byte_array ~size:(Field.ref f_len))
let f_last = Field.make "last" uint8
let version = Codec.(f_version $ fun (v, _, _, _, _, _) -> v)
let kind = Codec.(f_kind $ fun (_, k, _, _, _, _) -> k)
let len = Codec.(f_len $ fun (_, _, l, _, _, _) -> l)
let tag = Codec.(f_tag $ fun (_, _, _, t, _, _) -> t)
let data = Codec.(f_data $ fun (_, _, _, _, d, _) -> d)
let last = Codec.(f_last $ fun (_, _, _, _, _, l) -> l)

let header =
  Codec.make "Header"
    (fun v k l t d x -> (v, k, l, t, d, x))
    Codec.[ version; kind; len; tag; data; last ]

let bytes () = Bytes.of_string "\x04\x01\x02\x07ab\x09"

let test_check_never_raises () =
  let buf = bytes () in
  let eof off =
    match View.check header buf ~off with
    | Ok _ -> Alcotest.failf "off %d: accepted" off
    | Error { kind = Unexpected_eof _; at; _ } ->
        Alcotest.(check int) "at the offset" off at
    | Error e -> Alcotest.failf "off %d: %a" off Error.pp e
  in
  eof (-1);
  eof min_int;
  eof (Bytes.length buf + 1);
  eof max_int;
  (match View.check ~len:(-1) header buf ~off:0 with
  | Ok _ -> Alcotest.fail "negative len accepted"
  | Error _ -> ());
  match View.check ~len:100 header buf ~off:0 with
  | Ok _ -> Alcotest.fail "a window past the buffer accepted"
  | Error _ -> ()

let test_check_error_is_decode_error () =
  let buf = bytes () in
  Bytes.set_uint8 buf 0 5;
  let e = Result.get_error (View.check header buf ~off:0) in
  let e' = Result.get_error (Codec.decode header buf ~off:0) in
  Alcotest.check error "the error of decode" e' e

let test_get () =
  let v = view header (bytes ()) in
  Alcotest.(check int) "version" 4 (UInt8.to_int (View.get v version));
  Alcotest.(check string) "data" "ab" (View.get v data);
  Alcotest.(check int) "after the payload" 9 (UInt8.to_int (View.get v last))

(* A field that no check reads is one store. *)
let test_set_store () =
  let buf = bytes () in
  let v = view header buf in
  Alcotest.(check (result unit error))
    "set" (Ok ())
    (View.set v tag (UInt8.of_int 0xAA));
  Alcotest.(check int) "read back" 0xAA (UInt8.to_int (View.get v tag))

(* A field after a field of variable size is written too. *)
let test_set_after_variable () =
  let buf = bytes () in
  let v = view header buf in
  Alcotest.(check (result unit error))
    "set" (Ok ())
    (View.set v last (UInt8.of_int 0x42));
  Alcotest.(check int) "read back" 0x42 (UInt8.to_int (View.get v last));
  Alcotest.(check int) "its byte" 0x42 (Bytes.get_uint8 buf 6)

let test_set_own_constraint () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  let e =
    refused "version 5" ~before buf (View.set v version (UInt8.of_int 5))
  in
  match e with
  | { kind = Constraint_failed { which = Field; _ }; at = 0; field; _ } ->
      Alcotest.(check (list string)) "field" [ "version" ] field
  | e -> Alcotest.failf "version 5: %a" Error.pp e

(* [len <= version]: lowering the version breaks the constraint of a later
   field. *)
let test_set_later_constraint () =
  let buf = Bytes.of_string "\x04\x01\x04\x07abcd\x09" in
  let f_version = Field.make "version" uint8 in
  let version = Codec.(f_version $ fun (v, _, _, _, _, _) -> v) in
  let f_len =
    Field.make "len" uint8 ~where:(fun len ->
        Expr.(Field.ref len <= Field.ref f_version))
  in
  let len = Codec.(f_len $ fun (_, _, l, _, _, _) -> l) in
  let data =
    Codec.(
      Field.make "data" (byte_array ~size:(Field.ref f_len))
      $ fun (_, _, _, _, d, _) -> d)
  in
  let c =
    Codec.make "Later"
      (fun v k l t d x -> (v, k, l, t, d, x))
      Codec.[ version; kind; len; tag; data; last ]
  in
  let before = Bytes.copy buf in
  let v = view c buf in
  let e =
    refused "version 3" ~before buf (View.set v version (UInt8.of_int 3))
  in
  match e with
  | { kind = Constraint_failed { which = Field; _ }; field; _ } ->
      Alcotest.(check (list string)) "the later field" [ "len" ] field
  | e -> Alcotest.failf "version 3: %a" Error.pp e

let test_set_enum () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  match refused "kind 3" ~before buf (View.set v kind (UInt8.of_int 3)) with
  | { kind = Invalid_enum _; at = 1; _ } -> ()
  | e -> Alcotest.failf "kind 3: %a" Error.pp e

(* A length the bytes of the record do not hold. *)
let test_set_size () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  match refused "len 4" ~before buf (View.set v len (UInt8.of_int 4)) with
  | { kind = Unexpected_eof _ | Constraint_failed _; _ } -> ()
  | e -> Alcotest.failf "len 4: %a" Error.pp e

let test_set_width () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  match refused "data abc" ~before buf (View.set v data "abc") with
  | { kind = Unexpected_eof { expected = 3; got = 2 }; at = 4; _ } -> ()
  | e -> Alcotest.failf "data abc: %a" Error.pp e

let test_set_optional () =
  let f_flag = Field.make "flag" uint8 in
  let flag = Codec.(f_flag $ fst) in
  let opt =
    Codec.(
      Field.optional "opt" ~present:Expr.(Field.ref f_flag = int 1) uint16be
      $ snd)
  in
  let c = Codec.make "Opt" (fun f o -> (f, o)) Codec.[ flag; opt ] in
  let buf = Bytes.of_string "\x00" in
  let before = Bytes.copy buf in
  let v = view c buf in
  (match
     refused "Some" ~before buf (View.set v opt (Some (UInt16.of_int 7)))
   with
  | { kind = Unexpected_eof { expected = 2; got = 0 }; field = [ "opt" ]; _ } ->
      ()
  | e -> Alcotest.failf "Some: %a" Error.pp e);
  Alcotest.(check (result unit error)) "None" (Ok ()) (View.set v opt None)

(* A value the type cannot hold whatever the bytes is a misuse. *)
let test_set_wide_bitfield () =
  let f_hi = Field.make "hi" (bits ~width:4 U8) in
  let f_lo = Field.make "lo" (bits ~width:4 U8) in
  let hi = Codec.(f_hi $ fst) in
  let c = Codec.make "Nibbles" (fun h l -> (h, l)) Codec.[ hi; f_lo $ snd ] in
  let buf = Bytes.of_string "\x12" in
  let before = Bytes.copy buf in
  let v = view c buf in
  (match View.set v hi 0x1F with
  | Ok () | Error _ -> Alcotest.fail "0x1F: no Invalid_argument"
  | exception Invalid_argument _ -> ());
  check_bytes "bytes unchanged" ~before buf

let raises_invalid msg f =
  match f () with
  | _ -> Alcotest.failf "%s: no Invalid_argument" msg
  | exception Invalid_argument _ -> ()

(* The view finds a field by the [Field.t] it binds: a binding of the same
   field in another codec reads its place in this one. *)
let test_get_other_binding () =
  let f_a = Field.make "a" uint8 and f_b = Field.make "b" uint8 in
  let ab = Codec.make "AB" (fun a b -> (a, b)) Codec.[ f_a $ fst; f_b $ snd ] in
  let b_of_ba = Codec.(f_b $ fst) in
  let _ba = Codec.make "BA" (fun b a -> (b, a)) Codec.[ b_of_ba; f_a $ snd ] in
  let v = view ab (Bytes.of_string "\x01\x02") in
  Alcotest.(check int) "b" 2 (UInt8.to_int (View.get v b_of_ba))

let test_get_foreign_field () =
  let v = view header (bytes ()) in
  let other = Codec.(Field.make "other" uint8 $ fun (v, _, _, _, _, _) -> v) in
  raises_invalid "get" (fun () -> View.get v other);
  raises_invalid "set" (fun () -> View.set v other (UInt8.of_int 0))

let test_set_path () =
  let f_x = Field.make "x" uint8 in
  let x = Codec.(f_x $ Fun.id) in
  let inner = Codec.make "Inner" Fun.id Codec.[ x ] in
  let f_in = Field.make "in" (codec inner) in
  let in_ = Codec.(f_in $ Fun.id) in
  let outer = Codec.make "Outer" Fun.id Codec.[ in_ ] in
  let path = Codec.(layer in_ / x) in
  let v = view outer (Bytes.of_string "\x05") in
  Alcotest.(check (option int))
    "get" (Some 5)
    (Option.map UInt8.to_int (View.get v path));
  (match View.sub v (Codec.layer in_) with
  | Some s -> Alcotest.(check int) "sub" 5 (UInt8.to_int (View.get s x))
  | None -> Alcotest.fail "sub: absent");
  raises_invalid "set a path" (fun () ->
      View.set v path (Some (UInt8.of_int 1)))

(* A field a parameter places is read with the parameters of the view. *)
let test_get_param_placed () =
  let n = Param.input "n" uint8 in
  let f_pad = Field.make "pad" (byte_array ~size:(Param.expr n)) in
  let f_x = Field.make "x" uint8 in
  let x = Codec.(f_x $ snd) in
  let c = Codec.make "Placed" (fun p x -> (p, x)) Codec.[ f_pad $ fst; x ] in
  let env = Codec.env c |> Param.bind n (UInt8.of_int 2) in
  match View.check ~env c (Bytes.of_string "\x00\x00\x2A") ~off:0 with
  | Ok v -> Alcotest.(check int) "x" 42 (UInt8.to_int (View.get v x))
  | Error e -> Alcotest.failf "check: %a" Error.pp e

(* A record a parameter places, or whose presence a parameter decides, is
   found with the parameters of the view, where [decode] finds it. *)
let test_sub_param_placed () =
  let f_y = Field.make "y" uint8 in
  let y = Codec.(f_y $ Fun.id) in
  let inner = Codec.make "Inner" Fun.id Codec.[ y ] in
  let n = Param.input "n" uint8 in
  let f_pad = Field.make "pad" (byte_array ~size:(Param.expr n)) in
  let f_in = Field.make "in" (codec inner) in
  let in_ = Codec.(f_in $ fun (_, i, _) -> i) in
  let f_opt =
    Field.optional "opt" ~present:Expr.(Param.expr n = int 2) (codec inner)
  in
  let opt = Codec.(f_opt $ fun (_, _, o) -> o) in
  let c =
    Codec.make "Placed"
      (fun p i o -> (p, i, o))
      Codec.[ (f_pad $ fun (p, _, _) -> p); in_; opt ]
  in
  let env = Codec.env c |> Param.bind n (UInt8.of_int 2) in
  let buf = Bytes.of_string "\x00\x00\x2A\x07" in
  let decoded =
    match Codec.decode ~env c buf ~off:0 with
    | Ok (_, i, o) -> (Some (UInt8.to_int i), Option.map UInt8.to_int o)
    | Error e -> Alcotest.failf "decode: %a" Error.pp e
  in
  match View.check ~env c buf ~off:0 with
  | Error e -> Alcotest.failf "check: %a" Error.pp e
  | Ok v ->
      let int = Option.map UInt8.to_int in
      let sub l =
        Option.map (fun s -> UInt8.to_int (View.get s y)) (View.sub v l)
      in
      let opt_int = Alcotest.(pair (option int) (option int)) in
      Alcotest.check opt_int "sub" decoded
        (sub (Codec.layer in_), sub (Codec.opt_layer opt));
      Alcotest.check opt_int "path" decoded
        ( int (View.get v Codec.(layer in_ / y)),
          int (View.get v Codec.(opt_layer opt / y)) )

(* A record whose fields end where their bytes do: a name a zero byte ends
   in at most 4 bytes, a region of [len] bytes holding a kind and the rest of
   the region, a note a zero byte ends, and zeros to the end. *)
type window = {
  tag : UInt8.t;
  len : UInt8.t;
  name : string;
  body : UInt8.t * string;
  note : string option;
  pad : string;
}

let w_rest = Codec.(Field.make "rest" all_bytes $ snd)

let w_body_codec =
  Codec.make "WindowBody"
    (fun kind rest -> (kind, rest))
    Codec.[ Field.make "kind" uint8 $ fst; w_rest ]

let w_text = Codec.(Field.make "text" zeroterm $ Fun.id)
let w_note_codec = Codec.make "WindowNote" Fun.id Codec.[ w_text ]
let w_f_tag = Field.make "tag" uint8
let w_f_len = Field.make "len" uint8

let w_name =
  Codec.(Field.make "name" (zeroterm_at_most ~size:(int 4)) $ fun r -> r.name)

let w_body =
  Codec.(
    Field.make "body" (nested ~size:(Field.ref w_f_len) (codec w_body_codec))
    $ fun r -> r.body)

let w_note =
  Codec.(
    Field.optional "note"
      ~present:Expr.(Field.ref w_f_tag land int 1 <> int 0)
      (codec w_note_codec)
    $ fun r -> r.note)

let w_pad = Codec.(Field.make "pad" all_zeros $ fun r -> r.pad)

let window =
  Codec.make "Window"
    (fun tag len name body note pad -> { tag; len; name; body; note; pad })
    Codec.
      [
        (w_f_tag $ fun r -> r.tag);
        (w_f_len $ fun r -> r.len);
        w_name;
        w_body;
        w_note;
        w_pad;
      ]

(* A view checked in a window of its buffer reads no byte after the window,
   and a record a region holds none after the region: [get] answers what
   [decode] of the window answers, whatever the bytes after it. *)
let test_get_window () =
  let frame = "\001\003ab\000\000\007xyhi\000\000\000" in
  let len = String.length frame in
  let r =
    match Codec.decode window (Bytes.of_string frame) ~off:0 with
    | Ok r -> r
    | Error e -> Alcotest.failf "decode: %a" Error.pp e
  in
  let body = Codec.layer w_body and note = Codec.opt_layer w_note in
  let str = Alcotest.string in
  List.iter
    (fun after ->
      let buf = Bytes.of_string (frame ^ after) in
      let v =
        match View.check ~len window buf ~off:0 with
        | Ok v -> v
        | Error e -> Alcotest.failf "check: %a" Error.pp e
      in
      let sub l f = Option.map (fun s -> View.get s f) (View.sub v l) in
      Alcotest.(check str) "name" r.name (View.get v w_name);
      Alcotest.(check str) "pad" r.pad (View.get v w_pad);
      Alcotest.(check str) "body" (snd r.body) (snd (View.get v w_body));
      Alcotest.(check (option str))
        "rest, from sub"
        (Some (snd r.body))
        (sub body w_rest);
      Alcotest.(check (option str))
        "rest, by a path"
        (Some (snd r.body))
        (View.get v Codec.(body / w_rest));
      Alcotest.(check (option str)) "note" r.note (View.get v w_note);
      Alcotest.(check (option str)) "text, from sub" r.note (sub note w_text);
      Alcotest.(check (option str))
        "text, by a path" r.note
        (View.get v Codec.(note / w_text)))
    [ ""; "zz"; "\000\000zz"; "\000\000\000" ]

(* A decode in a window reads no byte after it, as a check in it does: a
   length that runs past the window is the end of input [View.check ~len]
   answers, a field that ends where its input does ends at the window, and
   [`All] ends the record there. Without [len] the window is the rest of the
   buffer. *)
let test_decode_window () =
  let frame = "\004\001\002\007ab\009" in
  let buf = Bytes.of_string ("\238" ^ frame ^ "zz") in
  let whole = Codec.decode header (Bytes.of_string frame) ~off:0 in
  let decode ?consume len = Codec.decode ?consume ~len header buf ~off:1 in
  let eof what len =
    match (decode len, View.check ~len header buf ~off:1) with
    | Error ({ kind = Unexpected_eof _; _ } as e), Error e' ->
        Alcotest.check error what e' e
    | Error e, _ -> Alcotest.failf "%s: %a" what Error.pp e
    | Ok _, _ -> Alcotest.failf "%s: read past the window" what
  in
  eof "data past the window" 5;
  eof "the last field past the window" 6;
  eof "a window past the buffer" 10;
  eof "a negative window" (-1);
  let same what r = Alcotest.(check bool) what true (r = whole) in
  same "a window the record fills" (decode 7);
  same "the rest of the buffer" (Codec.decode header buf ~off:1);
  same "`All in a window the record fills" (decode ~consume:`All 7);
  (match decode ~consume:`All 8 with
  | Error { kind = Trailing_bytes 1; at = 8; _ } -> ()
  | Error e -> Alcotest.failf "`All before the end of the window: %a" Error.pp e
  | Ok _ -> Alcotest.fail "`All accepts a byte left in the window");
  let pair =
    Codec.make "Pair"
      (fun a b -> (a, b))
      Codec.[ Field.make "a" uint16be $ fst; Field.make "b" uint8 $ snd ]
  in
  (match
     Codec.decode ~len:2 pair (Bytes.of_string "\001\002\003\004") ~off:0
   with
  | Error { kind = Unexpected_eof { expected = 3; got = 2 }; at = 0; _ } -> ()
  | Error e -> Alcotest.failf "a record of constant size: %a" Error.pp e
  | Ok _ -> Alcotest.fail "a record of constant size read past its window");
  let frame = "\001\003ab\000\000\007xyhi\000\000\000" in
  let len = String.length frame in
  let want = Codec.decode window (Bytes.of_string frame) ~off:0 in
  List.iter
    (fun after ->
      let buf = Bytes.of_string (frame ^ after) in
      Alcotest.(check bool)
        (Fmt.str "fields to the end of the window, then %S" after)
        true
        (Codec.decode ~len window buf ~off:0 = want))
    [ ""; "zz"; "\000\000zz"; "\000\000\000" ]

(* A record of variable size whose sub-record does not fit its window: the
   check of the window names the first check that fails on a field that fits,
   as the check and the decode of a copy of the window name it. *)
let w_inner =
  Codec.make "WInner"
    (fun a b -> (a, b))
    Codec.
      [
        Field.make "a" uint8 ~where:(fun a -> Expr.(Field.ref a <= int 200))
        $ fst;
        Field.make "b" uint32 $ snd;
      ]

let w_outer =
  Codec.make "WOuter"
    (fun h i -> (h, i))
    Codec.
      [
        Field.make "h" (nested ~size:(int 1) uint8) $ fst;
        Field.make "i" (codec w_inner) $ snd;
      ]

(* A bitpack in a region, then a record of eight scalars whose seventh holds
   243 where its constraint allows 200. *)
let w_pack =
  let a = Field.make "a" (bits ~bit_order:Msb_first ~width:5 U8) in
  let b = Field.make "b" (bits ~bit_order:Msb_first ~width:5 U8) in
  Codec.make "WPack" (fun a b -> (a, b)) Codec.[ a $ fst; b $ snd ]

let w_wide =
  let rng =
    Field.make "c6" uint8 ~where:(fun r ->
        Expr.(Field.ref r >= int 0 && Field.ref r <= int 200))
  in
  Codec.make "WWide"
    (fun a b c d e f g h -> (a, b, c, d, e, f, g, h))
    Codec.
      [
        (Field.make "c0" uint8 $ fun (a, _, _, _, _, _, _, _) -> a);
        (Field.make "c1" uint16be $ fun (_, b, _, _, _, _, _, _) -> b);
        (Field.make "c2" int8 $ fun (_, _, c, _, _, _, _, _) -> c);
        (Field.make "c3" uint16 $ fun (_, _, _, d, _, _, _, _) -> d);
        (Field.make "c4" uint32be $ fun (_, _, _, _, e, _, _, _) -> e);
        (Field.make "c5" int16be $ fun (_, _, _, _, _, f, _, _) -> f);
        (rng $ fun (_, _, _, _, _, _, g, _) -> g);
        (Field.make "c7" uint32 $ fun (_, _, _, _, _, _, _, h) -> h);
      ]

let w_composed =
  Codec.make "WComposed"
    (fun x y z -> (x, y, z))
    Codec.
      [
        (Field.make "x" (byte_array ~size:(int 0)) $ fun (x, _, _) -> x);
        ( Field.make "y" (nested ~size:(int 2) (codec w_pack)) $ fun (_, y, _) ->
          y );
        (Field.make "z" (codec w_wide) $ fun (_, _, z) -> z);
      ]

let window_errors name c buf ~at ~field lens =
  let answer what = function
    | Ok _ -> Alcotest.failf "%s: a refused record is accepted" what
    | Error e -> e
  in
  List.iter
    (fun len ->
      let what = Fmt.str "%s, a window of %d bytes" name len in
      let copy = Bytes.sub buf 0 len in
      let viewed = answer what (View.check ~len c buf ~off:0) in
      Alcotest.check error (what ^ ": its copy")
        (answer what (View.check c copy ~off:0))
        viewed;
      Alcotest.check error (what ^ ": decode")
        (answer what (Codec.decode c copy ~off:0))
        viewed;
      match viewed with
      | { kind = Constraint_failed { which = Field; _ }; at = a; field = f; _ }
        when a = at ->
          Alcotest.(check (list string)) (what ^ ": field") field f
      | e -> Alcotest.failf "%s: %a" what Error.pp e)
    lens

let test_check_window_error () =
  window_errors "sub-record" w_outer
    (Bytes.of_string "\000\243\001\002\003\004\005\006")
    ~at:1 ~field:[ "i"; "a" ] [ 2; 3; 4; 5; 6 ];
  window_errors "composed" w_composed
    (Bytes.of_string
       "\243\161\201(\017\189\2422\128\012\237_\232\180\243\247I\024\193~\248")
    ~at:14 ~field:[ "z"; "c6" ] [ 15; 16; 17; 18; 19; 21 ]

(* A fold reads each record in its frame: the fields that take the rest of
   their bytes end where the frame does, as [decode] of the frame reads
   them, whatever bytes follow it, in a frame of an index and in a slot. *)
let test_fold_window () =
  let frame = "\001\003ab\000\000\007xyhi\000\000\000" in
  let len = String.length frame in
  let r =
    match Codec.decode window (Bytes.of_string frame) ~off:0 with
    | Ok r -> r
    | Error e -> Alcotest.failf "decode: %a" Error.pp e
  in
  let body = Codec.layer w_body in
  let fields = Codec.[ w_name; w_pad; body / w_rest ] in
  let want = [ (r.name, r.pad, Some (snd r.body)) ] in
  let read = Alcotest.(list (triple string string (option string))) in
  let f acc name pad rest = (name, pad, rest) :: acc in
  let folded what = function
    | Ok l -> Alcotest.check read what want l
    | Error (e, _) -> Alcotest.failf "%s: %a" what Error.pp e
  in
  List.iter
    (fun after ->
      let buf = Bytes.of_string (frame ^ after) in
      folded "a frame of an index"
        (View.fold ~offs:[| 0 |] ~lens:[| len |] window fields buf ~init:[] ~f))
    [ ""; "zz"; "\000\000zz"; "\000\000\000" ];
  (* A second slot holds bytes that are no record. *)
  let slots = Bytes.of_string (frame ^ String.make len 'z') in
  folded "a slot"
    (View.fold ~stride:len
       ~invalid:(fun acc -> acc)
       window fields slots ~init:[] ~f)

(* A record a region holds lies in the region: where bytes written after the
   check shrink the region under the record's frame, [sub] and a path
   answer no record, as they do for one moved out of the buffer. *)
let test_sub_frame_in_region () =
  let f_n = Field.make "n" uint8 in
  let a = Codec.(Field.make "a" uint8 $ fst) in
  let pair =
    Codec.make "RegionPair"
      (fun a b -> (a, b))
      Codec.[ a; Field.make "b" uint8 $ snd ]
  in
  let held =
    Codec.(Field.make "held" (nested ~size:(Field.ref f_n) (codec pair)) $ snd)
  in
  let c =
    Codec.make "RegionHolder"
      (fun n held -> (n, held))
      Codec.[ f_n $ fst; held ]
  in
  let held_l = Codec.layer held in
  let buf = Bytes.of_string "\002\007\008\009" in
  let v = view c buf in
  let present what want =
    Alcotest.(check bool)
      (what ^ ", sub") want
      (Option.is_some (View.sub v held_l));
    Alcotest.(check bool)
      (what ^ ", a path") want
      (Option.is_some (View.get v Codec.(held_l / a)))
  in
  present "checked" true;
  Bytes.set_uint8 buf 0 1;
  present "its region one byte" false

(* Bytes written after the check are input: a read never raises on them, and
   a field they no longer hold reads as the zero of its type. *)
type body = Short of UInt16.t | Long of UInt32.t

let f_head = Field.make "head" uint8

let f_body =
  Field.make "body"
    (casetype "Body" uint8
       [
         case ~index:(UInt8.of_int 1) uint16be
           ~inject:(fun v -> Short v)
           ~project:(function Short v -> Some v | Long _ -> None);
         case ~index:(UInt8.of_int 2) uint32be
           ~inject:(fun v -> Long v)
           ~project:(function Long v -> Some v | Short _ -> None);
       ])

let tagged =
  Codec.make "Tagged" (fun h b -> (h, b)) Codec.[ f_head $ fst; f_body $ snd ]

let pp_body ppf = function
  | Short v -> Fmt.pf ppf "Short %d" (UInt16.to_int v)
  | Long v -> Fmt.pf ppf "Long %d" (UInt32.to_int v)

let body_t = Alcotest.testable pp_body ( = )

let test_get_case_after_write () =
  let buf = Bytes.of_string "\x09\x02\x00\x00\x00\x07" in
  let v = view tagged buf in
  let body = Codec.(f_body $ snd) in
  Alcotest.check body_t "checked" (Long (UInt32.of_int 7)) (View.get v body);
  Bytes.set_uint8 buf 1 3;
  Alcotest.check body_t "a tag no case has: the first case, its zero"
    (Short UInt16.zero) (View.get v body)

let f_x = Field.make "x" uint8 ~where:(fun x -> Expr.(Field.ref x <= int 9))
let inner = Codec.make "Inner" (fun x -> x) Codec.[ (f_x $ fun x -> x) ]
let f_inner = Field.make "inner" (codec inner)

let outer =
  Codec.make "Outer" (fun h i -> (h, i)) Codec.[ f_head $ fst; f_inner $ snd ]

let test_get_sub_record_after_write () =
  let buf = Bytes.of_string "\x01\x05" in
  let v = view outer buf in
  let held = Codec.(f_inner $ snd) in
  Alcotest.(check int) "checked" 5 (UInt8.to_int (View.get v held));
  Bytes.set_uint8 buf 1 200;
  Alcotest.(check int)
    "a record its check refuses: each field its zero" 0
    (UInt8.to_int (View.get v held))

(* What a map's [decode] raises on bytes written after the check comes from
   the map, not from a read past the buffer. *)
let f_n = Field.make "n" uint8
let f_span = Field.make "span" (byte_array ~size:(Field.ref f_n))

let f_m =
  Field.make "m"
    (map
       ~decode:(fun x ->
         if UInt8.to_int x = 7 then invalid_arg "seven" else UInt8.to_int x)
       ~encode:UInt8.of_int uint8)

let mapped =
  Codec.make "Mapped"
    (fun n s m -> (n, s, m))
    Codec.
      [
        (f_n $ fun (n, _, _) -> n);
        (f_span $ fun (_, s, _) -> s);
        (f_m $ fun (_, _, m) -> m);
      ]

let test_get_map_raises_its_own () =
  let buf = Bytes.of_string "\x01a\x05" in
  let v = view mapped buf in
  let m = Codec.(f_m $ fun (_, _, m) -> m) in
  Alcotest.(check int) "checked" 5 (View.get v m);
  Bytes.set_uint8 buf 2 7;
  Alcotest.check_raises "the decoder's own exception" (Invalid_argument "seven")
    (fun () -> ignore (View.get v m : int))

(* [View.check] calls no map's [decode]. In a record its bytes do not hold,
   it names the first check that fails on a field that fits, the index of the
   lookup past its cases, though the decoder raises on a field before: one of
   the record, or one an optional field holds. *)
let f_l = Field.make "l" (lookup [ () ] uint8)

let mapped_first =
  Codec.make "Mapped_first"
    (fun m l _ -> (m, l))
    Codec.
      [
        (f_m $ fun (m, _) -> m);
        (f_l $ fun (_, l) -> l);
        (Field.make "x" uint16be $ fun _ -> UInt16.of_int 0);
      ]

let mapped_optional =
  Codec.make "Mapped_optional"
    (fun n m l _ -> (n, m, l))
    Codec.
      [
        (f_n $ fun (n, _, _) -> n);
        ( Field.optional "o"
            ~present:Expr.(Field.ref f_n = int 1)
            (Field.typ f_m)
        $ fun (_, m, _) -> m );
        (f_l $ fun (_, _, l) -> l);
        (Field.make "x" uint16be $ fun _ -> UInt16.of_int 0);
      ]

let test_check_calls_no_map () =
  let refused name c s =
    match View.check c (Bytes.of_string s) ~off:0 with
    | Ok _ -> Alcotest.failf "%s: accepted" name
    | Error e ->
        Alcotest.(check bool)
          (name ^ ": the lookup's index")
          true
          (match e.kind with Invalid_tag 5L -> true | _ -> false)
    | exception Invalid_argument m ->
        Alcotest.failf "%s: the map raised %S" name m
  in
  refused "a field" mapped_first "\x07\x05\x00";
  refused "an optional field" mapped_optional "\x01\x07\x05\x00"

(* Nor in the body of a case or the elements of an array or a repeat, of a
   record it accepts or of one it refuses at the lookup after them. *)
let after_mapped name x =
  Codec.make name
    (fun n x l _ -> (n, x, l))
    Codec.
      [
        (f_n $ fun (n, _, _) -> n);
        (x $ fun (_, x, _) -> x);
        (f_l $ fun (_, _, l) -> l);
        (Field.make "y" uint16be $ fun _ -> UInt16.of_int 0);
      ]

let test_check_calls_no_map_inside () =
  let m = Field.typ f_m in
  let checked name c s ~accepts =
    match View.check c (Bytes.of_string s) ~off:0 with
    | Ok _ -> if not accepts then Alcotest.failf "%s: accepted" name
    | Error e ->
        if accepts then Alcotest.failf "%s: %a" name Error.pp e
        else
          Alcotest.(check bool)
            (name ^ ": the lookup's index")
            true
            (match e.kind with Invalid_tag 5L -> true | _ -> false)
    | exception Invalid_argument m ->
        Alcotest.failf "%s: the map raised %S" name m
  in
  let both name x s =
    checked name (after_mapped name x) (s ^ "\x00\x00\x00") ~accepts:true;
    checked name (after_mapped name x) (s ^ "\x05\x00\x00") ~accepts:false
  in
  let cases =
    [
      case ~index:(UInt8.of_int 1) m ~inject:Fun.id ~project:Option.some;
      default m
        ~inject:(fun _ x -> x)
        ~project:(fun x -> Some (UInt8.of_int 2, x));
    ]
  in
  let union = Field.union "x" ~on:f_n ~casetype:"Union" cases in
  both "a case" (Field.make "x" (casetype "Cases" uint8 cases)) "\x00\x01\x07";
  both "a default case"
    (Field.make "x" (casetype "Cases" uint8 cases))
    "\x00\x02\x07";
  both "a union's case" union "\x01\x07";
  both "a union's default" union "\x02\x07";
  both "elements" (Field.make "x" (array ~len:(Field.ref f_n) m)) "\x02\x05\x07";
  both "a repeat" (Field.repeat "x" ~size:(Field.ref f_n) m) "\x02\x05\x07"

type colour = Red | Green

let f_colour =
  Field.make "colour"
    (variants "Colour" [ ("Red", Red); ("Green", Green) ] uint8)

let coloured =
  Codec.make "Coloured" (fun c -> c) Codec.[ (f_colour $ fun c -> c) ]

let test_get_variants_after_write () =
  let buf = Bytes.of_string "\x01" in
  let v = view coloured buf in
  let c = Codec.(f_colour $ fun c -> c) in
  Alcotest.(check bool) "checked" true (View.get v c = Green);
  Bytes.set_uint8 buf 0 9;
  Alcotest.(check bool)
    "a value no case has: the first case" true
    (View.get v c = Red)

(* A union's case is the tag field's: a tag written after the check selects
   a case whose body the bytes no longer hold, and a length written after it
   moves the union past them. Either reads as the union's zero. *)
let f_utag = Field.make "utag" uint8
let f_ulen = Field.make "ulen" uint8
let f_uspan = Field.make "uspan" (byte_array ~size:(Field.ref f_ulen))

let f_ubody =
  Field.union "ubody" ~on:f_utag ~casetype:"UBody"
    [
      case ~index:(UInt8.of_int 1) uint16be
        ~inject:(fun v -> Short v)
        ~project:(function Short v -> Some v | Long _ -> None);
      case ~index:(UInt8.of_int 2) uint32be
        ~inject:(fun v -> Long v)
        ~project:(function Long v -> Some v | Short _ -> None);
    ]

let f_utail = Field.make "utail" uint8

let short_or_long (_, b, _) =
  match b with Short _ -> UInt8.of_int 1 | Long _ -> UInt8.of_int 2

let union_after_span =
  Codec.make "UnionAfterSpan"
    (fun _ _ s b t -> (s, b, t))
    Codec.
      [
        f_utag $ short_or_long;
        (f_ulen $ fun (s, _, _) -> UInt8.of_int (String.length s));
        (f_uspan $ fun (s, _, _) -> s);
        (f_ubody $ fun (_, b, _) -> b);
        (f_utail $ fun (_, _, t) -> t);
      ]

let test_get_union_after_write () =
  let buf = Bytes.of_string "\x01\x00\x00\x07\x09" in
  let v = view union_after_span buf in
  let body = Codec.(f_ubody $ fun (_, b, _) -> b) in
  Alcotest.check body_t "checked" (Short (UInt16.of_int 7)) (View.get v body);
  Bytes.set_uint8 buf 0 2;
  Alcotest.check body_t "a case longer than the bytes: the first case, its zero"
    (Short UInt16.zero) (View.get v body);
  Bytes.set_uint8 buf 0 1;
  Bytes.set_uint8 buf 1 9;
  Alcotest.check body_t "a span that moves the union past the bytes"
    (Short UInt16.zero) (View.get v body)

type literal = Copy of string | Filler of UInt8.t * string

let f_lbody =
  Field.union "lbody" ~on:f_utag ~casetype:"LBody"
    [
      case ~index:(UInt8.of_int 1)
        (byte_array ~size:(int 3))
        ~inject:(fun v -> Copy v)
        ~project:(function Copy v -> Some v | Filler _ -> None);
      default
        (byte_array ~size:(int 1))
        ~inject:(fun t v -> Filler (t, v))
        ~project:(function Filler (t, v) -> Some (t, v) | Copy _ -> None);
    ]

let copy_or_filler (b, _) =
  match b with Copy _ -> UInt8.of_int 1 | Filler (t, _) -> t

let union_literal =
  Codec.make "UnionLiteral"
    (fun _ b t -> (b, t))
    Codec.
      [
        f_utag $ copy_or_filler;
        (f_lbody $ fun (b, _) -> b);
        (f_utail $ fun (_, t) -> t);
      ]

let test_get_union_literal_after_write () =
  let buf = Bytes.of_string "\xfeg\xe3" in
  let v = view union_literal buf in
  let body = Codec.(f_lbody $ fun (b, _) -> b) in
  Alcotest.(check bool)
    "checked" true
    (View.get v body = Filler (UInt8.of_int 0xfe, "g"));
  Bytes.set_uint8 buf 0 1;
  Alcotest.(check bool)
    "a literal size past the bytes: the first case, its zero" true
    (View.get v body = Copy "")

let f_dtag = Field.make "dtag" uint8

let f_dbody =
  Field.union "dbody" ~on:f_dtag ~casetype:"DBody"
    [
      case ~index:(UInt8.of_int 1) uint16be
        ~inject:(fun v -> Short v)
        ~project:(function Short v -> Some v | Long _ -> None);
    ]

let tag_after_span =
  Codec.make "TagAfterSpan"
    (fun _ s _ b -> (s, b))
    Codec.
      [
        (f_ulen $ fun (s, _) -> UInt8.of_int (String.length s));
        (f_uspan $ fun (s, _) -> s);
        (f_dtag $ fun _ -> UInt8.of_int 1);
        (f_dbody $ fun (_, b) -> b);
      ]

let test_get_union_tag_after_write () =
  let buf = Bytes.of_string "\x00\x01\x00\x07" in
  let v = view tag_after_span buf in
  let body = Codec.(f_dbody $ fun (_, b) -> b) in
  Alcotest.check body_t "checked" (Short (UInt16.of_int 7)) (View.get v body);
  Bytes.set_uint8 buf 0 3;
  Alcotest.check body_t "a span that moves the tag past the bytes"
    (Short UInt16.zero) (View.get v body)

(* A parameter is found in the slots of its codec, and a context that does
   not hold one is refused by name rather than read or written as 0. *)
let test_unbound_param () =
  let n = Param.input "n" uint8 in
  let f_d = Field.make "d" (byte_array ~size:(Param.expr n)) in
  let c = Codec.make "Sized" (fun d -> d) Codec.[ (f_d $ fun d -> d) ] in
  let env = Codec.env c |> Param.bind n (UInt8.of_int 2) in
  let buf = Bytes.of_string "ab" in
  (match Codec.decode ~env c buf ~off:0 with
  | Ok d -> Alcotest.(check string) "d" "ab" d
  | Error e -> Alcotest.failf "decode: %a" Error.pp e);
  let env = { env with Private.Types.names = [| "renamed" |] } in
  Alcotest.check_raises "a context without the parameter"
    (Invalid_argument "Codec: unbound parameter \"n\"") (fun () ->
      match Codec.decode ~env c buf ~off:0 with Ok _ | Error _ -> ())

let suite =
  ( "view",
    List.map
      (fun (n, f) -> Alcotest.test_case n `Quick f)
      [
        ("check never raises", test_check_never_raises);
        ("check answers the error of decode", test_check_error_is_decode_error);
        ("check calls no map", test_check_calls_no_map);
        ("check calls no map inside", test_check_calls_no_map_inside);
        ("get", test_get);
        ("set: one store", test_set_store);
        ("set: after a variable-size field", test_set_after_variable);
        ("set: own constraint restores", test_set_own_constraint);
        ("set: later constraint restores", test_set_later_constraint);
        ("set: closed enum restores", test_set_enum);
        ("set: size restores", test_set_size);
        ("set: value of another width", test_set_width);
        ("set: Some on an absent optional", test_set_optional);
        ("set: bitfield too wide raises", test_set_wide_bitfield);
        ("get: binding of another codec", test_get_other_binding);
        ("get and set: foreign field raise", test_get_foreign_field);
        ("paths and sub", test_set_path);
        ("get: field a parameter places", test_get_param_placed);
        ("sub: record a parameter places", test_sub_param_placed);
        ("get: a window and a region end a field", test_get_window);
        ("check: a window names the error of its copy", test_check_window_error);
        ("decode: a window bounds the record", test_decode_window);
        ("fold: a frame ends a field", test_fold_window);
        ("sub: a record lies in its region", test_sub_frame_in_region);
        ("get: a case written after the check", test_get_case_after_write);
        ( "get: a sub-record written after the check",
          test_get_sub_record_after_write );
        ("get: a map raises its own", test_get_map_raises_its_own);
        ("get: a variant written after the check", test_get_variants_after_write);
        ("get: a union written after the check", test_get_union_after_write);
        ( "get: a literal union written after the check",
          test_get_union_literal_after_write );
        ( "get: a union whose tag moves after the check",
          test_get_union_tag_after_write );
        ("params: a context without one", test_unbound_param);
      ] )
