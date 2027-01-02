(* The one module Wire_ocaml writes for a codec, whatever its shape: the
   members of a fixed record beside the folds, the check and the views, each
   agreeing with the others and with the codec; the names they take. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let rand = Random.State.make [| 11 |]

(* A record of [Schemas.checked], 5 bytes, whose first byte is often the
   version 4 and an IHL in range, so that many pass, in a buffer of a few more
   bytes at a random offset. *)
let input () =
  let len = Random.State.int rand 12 in
  let buf = Bytes.init len (fun _ -> Char.chr (Random.State.int rand 256)) in
  let off = Random.State.int rand (len + 1) in
  if off < len && Random.State.bool rand then
    Bytes.set_uint8 buf off (0x40 lor Random.State.int rand 16);
  if off + 2 < len && Random.State.bool rand then
    Bytes.set_uint16_be buf (off + 1) (Random.State.int rand 80);
  (buf, off)

(* The check, the fold and the accessors of the module of a fixed record
   accept what its record members accept and read what they read. *)
(* [ok r] is the value of [r], or raises its error as a generated getter
   does, so the two outcomes compare equal. *)
let ok = function Ok v -> v | Error e -> Wire_runtime.Errors.fail e

let test_fixed () =
  for _ = 1 to 2000 do
    let buf, off = input () in
    let len = Bytes.length buf - off in
    let valid = Result.is_ok (View.check Schemas.checked buf ~off) in
    let folded =
      match
        G_checked.fold buf ~offs:[| off |] ~lens:[| len |]
          ~invalid:(fun acc -> None :: acc)
          ~init:[]
          ~f:(fun acc ~version ~ihl ~length ~ttl ~proto ->
            Some
              [
                version;
                ihl;
                UInt16.to_int length;
                UInt8.to_int ttl;
                UInt8.to_int proto;
              ]
            :: acc)
      with
      | Ok [ outputs ] -> outputs
      | _ -> Alcotest.fail "fold: one answer for one record"
    in
    Alcotest.(check bool) "fold" valid (Option.is_some folded);
    match G_checked.check buf ~off with
    | Error e ->
        Alcotest.(check bool) "check" valid false;
        Alcotest.(check (option int))
          "where the codec's error is"
          (match View.check Schemas.checked buf ~off with
          | Ok _ -> None
          | Error e -> Some e.at)
          (Some e.at)
    | Ok v ->
        Alcotest.(check bool) "check" valid true;
        let read =
          [
            G_checked.version v;
            G_checked.ihl v;
            UInt16.to_int (G_checked.length v);
            UInt8.to_int (G_checked.ttl v);
            UInt8.to_int (G_checked.proto v);
          ]
        and get =
          let r = ok (G_checked.decode buf ~off) in
          [
            r.version;
            r.ihl;
            UInt16.to_int r.length;
            UInt8.to_int r.ttl;
            UInt8.to_int r.proto;
          ]
        in
        Alcotest.(check (list int)) "accessors" get read;
        Alcotest.(check (option (list int))) "fold" (Some get) folded
  done

let outcome f =
  match f () with
  | s -> "ok " ^ s
  | exception exn when Wire.Private.Types.is_parse_error exn ->
      let e = Wire.Private.Types.parse_error_of exn in
      Fmt.str "parse error %a" Error.pp e
  | exception Invalid_argument m -> "invalid " ^ m

let byte () = Char.chr (Random.State.int rand 256)

(* A record of [Schemas.checked] that passes its constraints. *)
let fix_checked buf off =
  Bytes.set_uint8 buf off 0x45;
  Bytes.set_uint8 buf (off + 3) (1 + Random.State.int rand 255);
  Bytes.set_uint8 buf (off + 4)
    (List.nth [ 1; 6; 17 ] (Random.State.int rand 3))

(* The accessors of a record checked at offset 0 read what [Codec.decode]
   reads, where [View.check] accepts the record; [read buf] raises the
   codec's error otherwise. *)
let viewed ?(fix = fun _ _ -> ()) codec ~read ~get =
  let size = Codec.min_size codec in
  for _ = 1 to 2000 do
    let len = size + Random.State.int rand 4 - 1 in
    let buf = Bytes.init (max 0 len) (fun _ -> byte ()) in
    if Random.State.bool rand && len >= size then fix buf 0;
    let expected =
      outcome (fun () ->
          String.concat "," (get (ok (Codec.decode codec buf ~off:0))))
    in
    let got = outcome (fun () -> String.concat "," (read buf)) in
    Alcotest.(check string) "view" expected got
  done

let test_accessors () =
  let i32 v = string_of_int (SInt32.to_int v) in
  let u32 v = string_of_int (UInt32.to_int v) in
  let u16 v = string_of_int (UInt16.to_int v) in
  viewed Schemas.ipv4
    ~get:(fun (_, _, _, _, frag, _, _, _, src, dst) ->
      [ u16 frag; i32 src; u32 dst ])
    ~read:(fun buf ->
      match G_ipv4.check buf ~off:0 with
      | Ok v -> [ u16 (G_ipv4.frag v); i32 (G_ipv4.src v); u32 (G_ipv4.dst v) ]
      | Error e ->
          ok (Error e : (unit, Error.t) result);
          []);
  viewed ~fix:fix_checked Schemas.checked
    ~get:(fun (_, _, _, _, proto) -> [ string_of_int (UInt8.to_int proto) ])
    ~read:(fun buf ->
      match G_checked.check buf ~off:0 with
      | Ok v -> [ string_of_int (UInt8.to_int (G_checked.proto v)) ]
      | Error e ->
          ok (Error e : (unit, Error.t) result);
          []);
  viewed Schemas.mixed
    ~get:(fun (_, _, _, _, _, f, _, h) -> [ i32 f; string_of_int h ])
    ~read:(fun buf ->
      match G_mixed.check buf ~off:0 with
      | Ok v -> [ i32 (G_mixed.f v); string_of_int (G_mixed.h v) ]
      | Error e ->
          ok (Error e : (unit, Error.t) result);
          []);
  viewed Schemas.eth
    ~get:(fun (_, src, _) -> [ src ])
    ~read:(fun buf ->
      match G_eth.check buf ~off:0 with
      | Ok v -> [ G_eth.src v ]
      | Error e ->
          ok (Error e : (unit, Error.t) result);
          [])

(* The module of [c] for the OCaml target, with no fold ([ml]) or with a
   fold of the fields [fold] ([scanner]). *)
let ml c = Wire_ocaml.(to_ml (make ~target:`OCaml c))

let scanner ~fold:paths c =
  Wire_ocaml.(
    to_ml (make ~target:`OCaml ~folds:[ Wire_gen.fold_paths paths ] c))

let pair n1 n2 =
  Codec.make "Pair"
    (fun a b -> (a, b))
    Codec.[ Field.make n1 uint8 $ fst; Field.make n2 uint8 $ snd ]

(* A field named as a value the module defines takes a trailing ['_'] as its
   accessor, as a keyword does, and a fold names it by its accessor. *)
let test_escaped () =
  let src = scanner ~fold:[ "size_"; "size__" ] (pair "size" "size_") in
  List.iter
    (fun name ->
      Alcotest.(check bool)
        name true
        (contains src ("let[@inline always] " ^ name ^ " ")))
    [ "size_"; "size__" ];
  let src = scanner ~fold:[ "check_"; "b" ] (pair "check" "b") in
  Alcotest.(check bool)
    "check_" true
    (contains src "let[@inline always] check_ ");
  (match scanner ~fold:[ "check" ] (pair "check" "b") with
  | _ -> Alcotest.fail "a fold of the field check named as such"
  | exception Invalid_argument _ -> ());
  (* A fold of the field itself labels it by its accessor. *)
  let size_f = Codec.(Field.make "size" uint8 $ fst) in
  let c =
    Codec.make "Pair"
      (fun a b -> (a, b))
      Codec.[ size_f; Field.make "b" uint8 $ snd ]
  in
  let intf =
    Wire_ocaml.(to_mli (make ~folds:[ Wire_gen.fold Codec.[ size_f ] ] c))
  in
  Alcotest.(check bool)
    "the field size is ~size_" true
    (contains intf "f:('a -> size_:Wire_runtime.UInt8.t -> 'a)")

(* A record with views has no getters, so a field named as a getter's helper
   defines nothing twice. *)
let test_record_clash () =
  let src = ml (pair "cast" "b") in
  Alcotest.(check bool)
    "views" true
    (contains src "let[@inline] check (buf : bytes)");
  Alcotest.(check bool) "no getters" false (contains src "module Get")

(* The fields of the record [v] that a setter writes. *)
let fields v =
  [
    UInt16.to_int (G_mixed.a v);
    UInt32.to_int (G_mixed.e v);
    G_mixed.g v;
    G_mixed.h v;
  ]

(* A setter writes its field in place and leaves the bytes of every other
   field as they were; a bitfield too wide for its field is refused, the
   bytes untouched. *)
let test_setters () =
  for _ = 1 to 2000 do
    let buf = Bytes.init (Codec.min_size Schemas.mixed) (fun _ -> byte ()) in
    match G_mixed.check buf ~off:0 with
    | Error e -> Alcotest.failf "refused at %d" e.at
    | Ok v ->
        let before = fields v in
        let i = Random.State.int rand 4 in
        let x = Random.State.int rand (if i = 2 then 32 else 2048) in
        (match i with
        | 0 -> G_mixed.set_a v (UInt16.of_int (x * 31))
        | 1 -> G_mixed.set_e v (UInt32.of_int (x * 1_000_003))
        | 2 -> G_mixed.set_g v x
        | _ -> G_mixed.set_h v x);
        let want =
          List.mapi
            (fun j y ->
              if j <> i then y
              else if i = 0 then x * 31
              else if i = 1 then x * 1_000_003
              else x)
            before
        in
        Alcotest.(check (list int)) "set" want (fields v);
        let copy = Bytes.copy buf in
        (match G_mixed.set_g v 32 with
        | () -> Alcotest.fail "set_g 32"
        | exception Invalid_argument _ -> ());
        Alcotest.(check bytes) "refused" copy buf
  done

(* A field that a constraint, an enum, a size, a presence or a where clause
   reads has no setter: a store could make the record fail its check, which
   [encode] keeps. *)
let test_no_setter () =
  let setters c =
    let intf = Wire_ocaml.(to_mli (make ~target:`OCaml c)) in
    List.filter_map
      (fun l ->
        let l = String.trim l in
        if String.starts_with ~prefix:"val set_" l then
          Some
            (List.hd
               (String.split_on_char ' ' (String.sub l 4 (String.length l - 4))))
        else None)
      (String.split_on_char '\n' intf)
  in
  Alcotest.(check (list string)) "checked" [] (setters Schemas.checked);
  Alcotest.(check (list string))
    "packet stack"
    [
      "set_src_port";
      "set_dst_port";
      "set_seq";
      "set_ack";
      "set_reserved";
      "set_flags";
      "set_window";
      "set_checksum";
      "set_urgent";
      "set_src_port";
      "set_dst_port";
      "set_checksum";
      "set_dscp";
      "set_ecn";
      "set_identification";
      "set_ttl";
      "set_checksum";
      "set_src";
      "set_dst";
    ]
    (setters Packet_stack.codec)

(* The iter beside a fold is named [iter] beside [fold], [<name>_iter]
   beside any other, apart from every other name, and runs the fold. *)
let test_iters () =
  let a = Field.make "a" uint8 in
  let ab =
    Codec.make "Pair"
      (fun a b -> (a, b))
      Codec.[ a $ fst; Field.make "b" uint8 $ snd ]
  in
  let f = Codec.[ Codec.(a $ fst) ] in
  let refused what folds needle =
    match Wire_ocaml.make ~folds ab with
    | _ -> Alcotest.failf "%s: generated" what
    | exception Invalid_argument m ->
        Alcotest.(check bool) (what ^ ": " ^ m) true (contains m needle)
  in
  refused "a fold named as the iter of another"
    Wire_gen.[ fold ~name:"count" f; fold ~name:"count_iter" f ]
    "count_iter";
  refused "a fold named as the iter of the fold"
    Wire_gen.[ fold f; fold ~name:"iter" f ]
    "\"iter\"";
  let src =
    Wire_ocaml.(
      to_ml (make ~folds:Wire_gen.[ fold f; fold ~name:"count" f ] ab))
  in
  List.iter
    (fun (what, needle) ->
      Alcotest.(check bool) what true (contains src needle))
    [
      ("the iter", "let[@inline] iter ?stride ");
      ("the iter of count", "let[@inline] count_iter ?stride ");
      ( "the iter runs the fold",
        "(match (count ?stride ?offs ?lens ?invalid buf ~init:()" );
    ]

(* A module binds [mask32] where its own code reads it, and not where it reads
   the runtime's alone, as the encoder of a 32-bit float does: the compiler
   would warn of an unused value. *)
let test_mask32 () =
  let after_bytes typ =
    let n = Field.make "n" uint8 in
    ml
      (Codec.make "M"
         (fun _ _ x -> x)
         Codec.
           [
             (n $ fun _ -> UInt8.of_int 0);
             (Field.make "b" (byte_array ~size:(Field.ref n)) $ fun _ -> "");
             Field.make "x" typ $ Fun.id;
           ])
  in
  let binds src = contains src "let mask32" in
  Alcotest.(check bool) "a uint32" true (binds (after_bytes uint32be));
  let float = after_bytes float32be in
  Alcotest.(check bool)
    "a float32 reads the runtime's" true
    (contains float "Wire_runtime.Float32.to_bits");
  Alcotest.(check bool) "a float32 binds none" false (binds float)

let suite =
  ( "writer",
    [
      Alcotest.test_case "setters" `Quick test_setters;
      Alcotest.test_case "no setter of a checked field" `Quick test_no_setter;
      Alcotest.test_case "a fixed record's views and folds" `Quick test_fixed;
      Alcotest.test_case "accessors" `Quick test_accessors;
      Alcotest.test_case "accessors named apart" `Quick test_escaped;
      Alcotest.test_case "a record's clashing names" `Quick test_record_clash;
      Alcotest.test_case "iters beside the folds" `Quick test_iters;
      Alcotest.test_case "mask32 where it is read" `Quick test_mask32;
    ] )
