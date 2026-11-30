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
  Field.v "version" uint8 ~where:(fun v -> Expr.(Field.ref v = int 4))

let f_kind = Field.v "kind" (enum "Kind" [ ("A", 1); ("B", 2) ] uint8)

let f_len =
  Field.v "len" uint8 ~where:(fun len ->
      Expr.(Field.ref len <= Field.ref f_version))

let f_tag = Field.v "tag" uint8
let f_data = Field.v "data" (byte_array ~size:(Field.ref f_len))
let f_last = Field.v "last" uint8
let version = Codec.(f_version $ fun (v, _, _, _, _, _) -> v)
let kind = Codec.(f_kind $ fun (_, k, _, _, _, _) -> k)
let len = Codec.(f_len $ fun (_, _, l, _, _, _) -> l)
let tag = Codec.(f_tag $ fun (_, _, _, t, _, _) -> t)
let data = Codec.(f_data $ fun (_, _, _, _, d, _) -> d)
let last = Codec.(f_last $ fun (_, _, _, _, _, l) -> l)

let header =
  Codec.v "Header"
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
    (View.set v tag (UInt8.v 0xAA));
  Alcotest.(check int) "read back" 0xAA (UInt8.to_int (View.get v tag))

(* A field after a field of variable size is written too. *)
let test_set_after_variable () =
  let buf = bytes () in
  let v = view header buf in
  Alcotest.(check (result unit error))
    "set" (Ok ())
    (View.set v last (UInt8.v 0x42));
  Alcotest.(check int) "read back" 0x42 (UInt8.to_int (View.get v last));
  Alcotest.(check int) "its byte" 0x42 (Bytes.get_uint8 buf 6)

let test_set_own_constraint () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  let e = refused "version 5" ~before buf (View.set v version (UInt8.v 5)) in
  match e with
  | { kind = Constraint_failed { which = Field; _ }; at = 0; field; _ } ->
      Alcotest.(check (list string)) "field" [ "version" ] field
  | e -> Alcotest.failf "version 5: %a" Error.pp e

(* [len <= version]: lowering the version breaks the constraint of a later
   field. *)
let test_set_later_constraint () =
  let buf = Bytes.of_string "\x04\x01\x04\x07abcd\x09" in
  let f_version = Field.v "version" uint8 in
  let version = Codec.(f_version $ fun (v, _, _, _, _, _) -> v) in
  let f_len =
    Field.v "len" uint8 ~where:(fun len ->
        Expr.(Field.ref len <= Field.ref f_version))
  in
  let len = Codec.(f_len $ fun (_, _, l, _, _, _) -> l) in
  let data =
    Codec.(
      Field.v "data" (byte_array ~size:(Field.ref f_len))
      $ fun (_, _, _, _, d, _) -> d)
  in
  let c =
    Codec.v "Later"
      (fun v k l t d x -> (v, k, l, t, d, x))
      Codec.[ version; kind; len; tag; data; last ]
  in
  let before = Bytes.copy buf in
  let v = view c buf in
  let e = refused "version 3" ~before buf (View.set v version (UInt8.v 3)) in
  match e with
  | { kind = Constraint_failed { which = Field; _ }; field; _ } ->
      Alcotest.(check (list string)) "the later field" [ "len" ] field
  | e -> Alcotest.failf "version 3: %a" Error.pp e

let test_set_enum () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  match refused "kind 3" ~before buf (View.set v kind (UInt8.v 3)) with
  | { kind = Invalid_enum _; at = 1; _ } -> ()
  | e -> Alcotest.failf "kind 3: %a" Error.pp e

(* A length the bytes of the record do not hold. *)
let test_set_size () =
  let buf = bytes () in
  let before = Bytes.copy buf in
  let v = view header buf in
  match refused "len 4" ~before buf (View.set v len (UInt8.v 4)) with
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
  let f_flag = Field.v "flag" uint8 in
  let flag = Codec.(f_flag $ fst) in
  let opt =
    Codec.(
      Field.optional "opt" ~present:Expr.(Field.ref f_flag = int 1) uint16be
      $ snd)
  in
  let c = Codec.v "Opt" (fun f o -> (f, o)) Codec.[ flag; opt ] in
  let buf = Bytes.of_string "\x00" in
  let before = Bytes.copy buf in
  let v = view c buf in
  (match refused "Some" ~before buf (View.set v opt (Some (UInt16.v 7))) with
  | { kind = Unexpected_eof { expected = 2; got = 0 }; field = [ "opt" ]; _ } ->
      ()
  | e -> Alcotest.failf "Some: %a" Error.pp e);
  Alcotest.(check (result unit error)) "None" (Ok ()) (View.set v opt None)

(* A value the type cannot hold whatever the bytes is a misuse. *)
let test_set_wide_bitfield () =
  let f_hi = Field.v "hi" (bits ~width:4 U8) in
  let f_lo = Field.v "lo" (bits ~width:4 U8) in
  let hi = Codec.(f_hi $ fst) in
  let c = Codec.v "Nibbles" (fun h l -> (h, l)) Codec.[ hi; f_lo $ snd ] in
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
  let f_a = Field.v "a" uint8 and f_b = Field.v "b" uint8 in
  let ab = Codec.v "AB" (fun a b -> (a, b)) Codec.[ f_a $ fst; f_b $ snd ] in
  let b_of_ba = Codec.(f_b $ fst) in
  let _ba = Codec.v "BA" (fun b a -> (b, a)) Codec.[ b_of_ba; f_a $ snd ] in
  let v = view ab (Bytes.of_string "\x01\x02") in
  Alcotest.(check int) "b" 2 (UInt8.to_int (View.get v b_of_ba))

let test_get_foreign_field () =
  let v = view header (bytes ()) in
  let other = Codec.(Field.v "other" uint8 $ fun (v, _, _, _, _, _) -> v) in
  raises_invalid "get" (fun () -> View.get v other);
  raises_invalid "set" (fun () -> View.set v other (UInt8.v 0))

let test_set_path () =
  let f_x = Field.v "x" uint8 in
  let x = Codec.(f_x $ Fun.id) in
  let inner = Codec.v "Inner" Fun.id Codec.[ x ] in
  let f_in = Field.v "in" (codec inner) in
  let in_ = Codec.(f_in $ Fun.id) in
  let outer = Codec.v "Outer" Fun.id Codec.[ in_ ] in
  let path = Codec.(layer in_ / x) in
  let v = view outer (Bytes.of_string "\x05") in
  Alcotest.(check (option int))
    "get" (Some 5)
    (Option.map UInt8.to_int (View.get v path));
  (match View.sub v (Codec.layer in_) with
  | Some s -> Alcotest.(check int) "sub" 5 (UInt8.to_int (View.get s x))
  | None -> Alcotest.fail "sub: absent");
  raises_invalid "set a path" (fun () -> View.set v path (Some (UInt8.v 1)))

(* A field a parameter places is read with the parameters of the view. *)
let test_get_param_placed () =
  let n = Param.input "n" uint8 in
  let f_pad = Field.v "pad" (byte_array ~size:(Param.expr n)) in
  let f_x = Field.v "x" uint8 in
  let x = Codec.(f_x $ snd) in
  let c = Codec.v "Placed" (fun p x -> (p, x)) Codec.[ f_pad $ fst; x ] in
  let env = Codec.env c |> Param.bind n (UInt8.v 2) in
  match View.check ~env c (Bytes.of_string "\x00\x00\x2A") ~off:0 with
  | Ok v -> Alcotest.(check int) "x" 42 (UInt8.to_int (View.get v x))
  | Error e -> Alcotest.failf "check: %a" Error.pp e

let suite =
  ( "view",
    List.map
      (fun (n, f) -> Alcotest.test_case n `Quick f)
      [
        ("check never raises", test_check_never_raises);
        ("check answers the error of decode", test_check_error_is_decode_error);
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
      ] )
