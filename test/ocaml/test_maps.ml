(* A map [~maps] does not name, against the codec: the module reads its value
   on the wire and calls none of its functions, so it links no [wire]. A [bit]
   is the [bool] it decodes to, as the codec decodes it, and is written as [1]
   for [true]; the bound of a [lookup] and the cases of [variants] are checks
   of the wire value. A map [~maps] names, in a record of variable size, in a
   case or in the elements of an array: the module checks its value on the
   wire, and its accessors, [decode], [encode] and fold go through the map. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let ok = function Ok v -> v | Error e -> Wire_runtime.Errors.fail e

let outcome f =
  match f () with
  | s -> "ok " ^ s
  | exception exn when Wire.Private.Types.is_parse_error exn ->
      Fmt.str "parse error %a" Error.pp (Wire.Private.Types.parse_error_of exn)
  | exception Invalid_argument m -> "invalid " ^ m
  | exception Failure m -> "failure " ^ m

let ml c = Wire_ocaml.(to_ml (make ~target:`OCaml c))
let mli ?(target = `OCaml) c = Wire_ocaml.(to_mli (make ~target c))
let rand = Random.State.make [| 11 |]
let kind_index = function `A -> 0 | `B -> 1 | `C -> 2
let code_index c = Char.code c - Char.code 'a'

(* The record at [off] in random bytes, as the codec decodes it and writes
   it back, and as the generated [decode] and [encode] do; [check] against
   [View.check], then [show], against [expect] of the codec's record. *)
let compare codec ~decode ~encode ~check ~show ~expect =
  let size = Codec.min_size codec in
  for _ = 1 to 3000 do
    let len = size + Random.State.int rand 4 in
    let buf = Bytes.init len (fun _ -> Char.chr (Random.State.int rand 256)) in
    let off = Random.State.int rand (len - size + 2) in
    let written decode encode =
      outcome (fun () ->
          let out = Bytes.make size '\000' in
          encode (ok (decode buf ~off)) out ~off:0;
          Bytes.to_string out)
    in
    Alcotest.(check string)
      "decode"
      (written (Codec.decode codec) (Codec.encode codec))
      (written decode encode);
    Alcotest.(check string)
      "check"
      (outcome (fun () ->
           ignore (ok (View.check codec buf ~off));
           ""))
      (outcome (fun () ->
           ignore (ok (check buf ~off));
           ""));
    Alcotest.(check string)
      "check then each accessor"
      (outcome (fun () -> expect (ok (Codec.decode codec buf ~off))))
      (outcome (fun () -> show (ok (check buf ~off))))
  done

let test_flags () =
  compare Schemas.flags ~decode:G_flags.decode ~encode:G_flags.encode
    ~check:G_flags.check
    ~show:(fun v ->
      Fmt.str "%b %b %d %b %b %d" (G_flags.ack v) (G_flags.syn v)
        (UInt8.to_int (G_flags.kind v))
        (G_flags.on v) (G_flags.wide v)
        (UInt8.to_int (G_flags.code v)))
    ~expect:(fun (r : Schemas.flags) ->
      Fmt.str "%b %b %d %b %b %d" r.ack r.syn (kind_index r.kind) r.on r.wide
        (code_index r.code));
  (* [encode] stores what the codec encodes. *)
  List.iter
    (fun (r : Schemas.flags) ->
      let buf = Bytes.make 6 '\xaa' and out = Bytes.make 6 '\xaa' in
      Codec.encode Schemas.flags r buf ~off:0;
      G_flags.encode
        {
          G_flags.ack = r.ack;
          syn = r.syn;
          kind = UInt8.of_int (kind_index r.kind);
          on = r.on;
          wide = r.wide;
          code = UInt8.of_int (code_index r.code);
        }
        out ~off:0;
      Alcotest.(check string)
        "write" (Bytes.to_string buf) (Bytes.to_string out))
    [
      {
        ack = true;
        syn = false;
        kind = `C;
        on = true;
        wide = false;
        code = 'b';
      };
      {
        ack = false;
        syn = true;
        kind = `A;
        on = false;
        wide = true;
        code = 'c';
      };
    ]

let test_unmapped () =
  compare Schemas.mapped ~decode:G_unmapped.decode ~encode:G_unmapped.encode
    ~check:G_unmapped.check
    ~show:(fun v ->
      Fmt.str "%d %d"
        (UInt16.to_int (G_unmapped.len v))
        (UInt8.to_int (G_unmapped.proto v)))
    ~expect:(fun (len, _, p, _, _) ->
      Fmt.str "%d %d" len (match p with `Icmp -> 0 | `Tcp -> 1 | `Udp -> 2))

let proto = function `Icmp -> "icmp" | `Tcp -> "tcp" | `Udp -> "udp"

let show_kind_sized (r : Schemas.kind_sized) =
  Fmt.str "%d %S %s %ld %d" r.kind r.body (proto r.proto) r.addr r.port

(* Random bytes, the length often one the window holds, [fix] setting some
   of them: [check] against [View.check], then [decode] and [encode] against
   the codec's and each accessor, [show], against the codec's record,
   [expect]. A map's decoder that raises does so in [Codec.decode] and in the
   module's [decode] and accessor alike where the check accepts the record;
   where it does not, the module's [decode] answers the check's error before
   it reads a field. *)
let variable codec ~fix ~decode ~encode ~check ~show ~expect =
  let size = Codec.min_size codec in
  for _ = 1 to 3000 do
    let len = size + Random.State.int rand 8 in
    let buf = Bytes.init len (fun _ -> Char.chr (Random.State.int rand 256)) in
    let off = Random.State.int rand (len - size + 2) in
    fix buf ~off ~room:(len - off);
    let checked () = ignore (ok (View.check codec buf ~off)) in
    let written decode encode =
      outcome (fun () ->
          let out = Bytes.make 64 '\000' in
          encode (ok (decode buf ~off)) out ~off:0;
          Bytes.to_string out)
    in
    Alcotest.(check string)
      "decode"
      (written
         (fun buf ~off ->
           checked ();
           Codec.decode codec buf ~off)
         (Codec.encode codec))
      (written decode encode);
    Alcotest.(check string)
      "check"
      (outcome (fun () ->
           checked ();
           ""))
      (outcome (fun () ->
           ignore (ok (check buf ~off));
           ""));
    Alcotest.(check string)
      "check then each accessor"
      (outcome (fun () ->
           checked ();
           expect (ok (Codec.decode codec buf ~off))))
      (outcome (fun () -> show (ok (check buf ~off))))
  done

(* A kind of [0xff], the length often one that fits. *)
let test_variable () =
  let fix buf ~off ~room =
    if room > 1 && Random.State.bool rand then
      Bytes.set_uint8 buf (off + 1)
        (Random.State.int rand
           (max 1 (room - Codec.min_size Schemas.kind_sized + 1)));
    if room > 0 && Random.State.int rand 8 = 0 then Bytes.set_uint8 buf off 0xff
  in
  variable Schemas.kind_sized ~fix
    ~decode:(fun buf ~off -> G_kind_sized.decode buf ~off)
    ~encode:G_kind_sized.encode
    ~check:(fun buf ~off -> G_kind_sized.check buf ~off)
    ~show:(fun v ->
      Fmt.str "%d %S %s %ld %d" (G_kind_sized.kind v) (G_kind_sized.body v)
        (proto (G_kind_sized.proto v))
        (G_kind_sized.addr v) (G_kind_sized.port v))
    ~expect:show_kind_sized

(* An optional field under a map, present where the first byte is [1], and a
   held record of fields under maps. *)
let test_held () =
  let fix buf ~off ~room =
    if room > 0 && Random.State.bool rand then
      Bytes.set_uint8 buf off (Random.State.int rand 2);
    if room > 2 && Random.State.bool rand then
      Bytes.set_uint8 buf (off + 2) (Random.State.int rand 3);
    if room > 1 && Random.State.int rand 8 = 0 then
      Bytes.set_uint8 buf (off + 1) 0xff
  in
  let show_opt = function None -> "-" | Some n -> string_of_int n in
  variable Schemas.mapped_held ~fix
    ~decode:(fun buf ~off -> G_mapped_held.decode buf ~off)
    ~encode:G_mapped_held.encode
    ~check:(fun buf ~off -> G_mapped_held.check buf ~off)
    ~show:(fun v ->
      match G_mapped_held.sub_inner v with
      | None -> "no inner"
      | Some i ->
          Fmt.str "%d %s %s %d"
            (UInt8.to_int (G_mapped_held.on v))
            (show_opt (G_mapped_held.opt v))
            (proto (G_mapped_held.Mapped_inner.code i))
            (G_mapped_held.Mapped_inner.port i))
    ~expect:(fun (r : Schemas.mapped_held) ->
      Fmt.str "%d %s %s %d" (UInt8.to_int r.on) (show_opt r.opt)
        (proto r.inner.code) r.inner.port)

(* A kind the map's decoder raises on: [check] accepts the record, as
   [View.check] does, and neither calls the map; [decode], the accessor and a
   fold that hands the field out raise what the decoder raises, as
   [Codec.decode] and [View.fold] do. *)
let test_raising () =
  let r =
    {
      Schemas.kind = 0xff;
      body = "ab";
      proto = `Udp;
      addr = -2l;
      port = 0xfffe;
    }
  in
  let size = Codec.size Schemas.kind_sized r in
  let buf = Bytes.make size '\000' in
  Codec.encode Schemas.kind_sized { r with kind = 0 } buf ~off:0;
  Bytes.set_uint8 buf 0 0xff;
  Alcotest.(check bool)
    "View.check" true
    (Result.is_ok (View.check Schemas.kind_sized buf ~off:0));
  let v =
    match G_kind_sized.check buf ~off:0 with
    | Ok v -> v
    | Error e -> Alcotest.failf "check: %a" Error.pp e
  in
  let raised f =
    outcome (fun () ->
        ignore (f ());
        "")
  in
  let expected = "failure Schemas.raising_kind: 0xff" in
  Alcotest.(check string)
    "Codec.decode" expected
    (raised (fun () -> Codec.decode Schemas.kind_sized buf ~off:0));
  Alcotest.(check string)
    "decode" expected
    (raised (fun () -> G_kind_sized.decode buf ~off:0));
  Alcotest.(check string)
    "accessor" expected
    (raised (fun () -> G_kind_sized.kind v));
  Alcotest.(check int) "port" 0xfffe (G_kind_sized.port v);
  Alcotest.(check string)
    "fold" expected
    (raised (fun () ->
         G_kind_sized.fold buf ~init:() ~f:(fun () ~kind:_ ~len:_ ~port:_ -> ())))

let show_msg = function
  | `Port n -> Fmt.str "port %d" n
  | `Addr a -> Fmt.str "addr %ld" a
  | `Proto p -> "proto " ^ proto p
  | `Other (t, k) -> Fmt.str "other %d %d" (UInt8.to_int t) k

let msg_of_view : G_mapped_cases.Msg.t -> Schemas.msg = function
  | Case_1 n -> `Port n
  | Case_2 a -> `Addr a
  | Case_3 p -> `Proto p
  | Default (t, k) -> `Other (t, k)

(* The size of the body of the union [mapped_cases] holds, by its tag. *)
let msg_size = function 1 -> 2 | 2 -> 4 | _ -> 1

(* A tag often one a case claims, a lookup often in its bound, and a length
   often one that fits, where the body ends; a default's byte [0xff], which
   its map's decoder raises on, only where [raising]. *)
let cases_fix ~raising buf ~off ~room =
  if room > 0 && Random.State.int rand 4 > 0 then
    Bytes.set_uint8 buf off (Random.State.int rand 5);
  let tag = if room > 0 then Bytes.get_uint8 buf off else 0 in
  if room > 1 && tag = 3 && Random.State.int rand 4 > 0 then
    Bytes.set_uint8 buf (off + 1) (Random.State.int rand 3);
  if room > 1 && tag > 3 && Bytes.get_uint8 buf (off + 1) = 0xff && not raising
  then Bytes.set_uint8 buf (off + 1) 0;
  let at = off + 1 + msg_size tag in
  if at < off + room && Random.State.bool rand then
    Bytes.set_uint8 buf at (Random.State.int rand (max 1 (off + room - at)))

(* The union's bodies under maps [~maps] does not name: each is its value on
   the wire, and an error names it by the union's field, as the codec
   does. *)
let test_unmapped_cases () =
  let wire = function
    | `Port n -> n
    | `Addr a -> Int32.to_int a
    | `Proto p -> ( match p with `Icmp -> 0 | `Tcp -> 1 | `Udp -> 2)
    | `Other (_, k) -> k
  in
  variable Schemas.mapped_cases ~fix:(cases_fix ~raising:false)
    ~decode:(fun buf ~off -> G_unmapped_cases.decode buf ~off)
    ~encode:G_unmapped_cases.encode
    ~check:(fun buf ~off -> G_unmapped_cases.check buf ~off)
    ~show:(fun v ->
      match G_unmapped_cases.msg v with
      | Some (Case_1 n) -> string_of_int (UInt16.to_int n)
      | Some (Case_2 a) -> string_of_int (SInt32.to_int a)
      | Some (Case_3 p) | Some (Default (_, p)) ->
          string_of_int (UInt8.to_int p)
      | None -> "none")
    ~expect:(fun (r : Schemas.mapped_cases) -> string_of_int (wire r.msg))

let test_cases () =
  variable Schemas.mapped_cases ~fix:(cases_fix ~raising:true)
    ~decode:(fun buf ~off -> G_mapped_cases.decode buf ~off)
    ~encode:G_mapped_cases.encode
    ~check:(fun buf ~off -> G_mapped_cases.check buf ~off)
    ~show:(fun v ->
      Fmt.str "%d %s %d %S"
        (UInt8.to_int (G_mapped_cases.tag v))
        (match G_mapped_cases.msg v with
        | Some m -> show_msg (msg_of_view m)
        | None -> "none")
        (UInt8.to_int (G_mapped_cases.len v))
        (G_mapped_cases.rest v))
    ~expect:(fun (r : Schemas.mapped_cases) ->
      Fmt.str "%d %s %d %S" (UInt8.to_int r.tag) (show_msg r.msg)
        (String.length r.rest) r.rest)

let show_tagged = function
  | `A x -> Fmt.str "a %d" (UInt8.to_int x)
  | `D (t, n) -> Fmt.str "d %d %d" t n

let alt_of_view : G_mapped_tags.Alt.t -> Schemas.tagged = function
  | Case_1 x -> `A x
  | Default (t, n) -> `D (t, n)

let own_of_view : G_mapped_tags.Own.t -> Schemas.tagged = function
  | Case_1 x -> `A x
  | Default (t, n) -> `D (t, n)

(* Tags under a map: the kind, which a union selects on, and the casetype's
   own, often [1], which the map decodes to the case's [101]; a default case
   carries the tag the map decodes, and the union's body raises on [0xff]. *)
let test_tags () =
  let fix buf ~off ~room =
    if room > 0 && Random.State.bool rand then Bytes.set_uint8 buf off 1;
    if room > 1 && Random.State.int rand 8 = 0 then
      Bytes.set_uint8 buf (off + 1) 0xff;
    if room > 2 && Random.State.bool rand then Bytes.set_uint8 buf (off + 2) 1
  in
  let show_opt f = function Some x -> show_tagged (f x) | None -> "none" in
  variable Schemas.mapped_tags ~fix
    ~decode:(fun buf ~off -> G_mapped_tags.decode buf ~off)
    ~encode:G_mapped_tags.encode
    ~check:(fun buf ~off -> G_mapped_tags.check buf ~off)
    ~show:(fun v ->
      Fmt.str "%d %s %s" (G_mapped_tags.kind v)
        (show_opt alt_of_view (G_mapped_tags.alt v))
        (show_opt own_of_view (G_mapped_tags.own v)))
    ~expect:(fun (r : Schemas.mapped_tags) ->
      Fmt.str "%d %s %s" r.kind (show_tagged r.alt) (show_tagged r.own))

let show_by_length = function
  | `S s -> Fmt.str "s %S" s
  | `T (t, s) -> Fmt.str "t %d %S" t s

let opened_of_view : G_folded_tags.Opened.t -> Schemas.tagged = function
  | Case_1 x -> `A x
  | Default (t, n) -> `D (t, n)

let closed_of_view : G_folded_tags.Closed.t -> Schemas.tagged = function
  | Case_1 x -> `A x
  | Case_3 n -> `D (3, n)

let sized_of_view : G_folded_tags.Sized.t -> Schemas.by_length = function
  | Case_1 s -> `S s
  | Default (t, s) -> `T (t, s)

(* The tag of a casetype under a map selects its case by its value on the
   wire, as the label of each case in 3D's switch is: [2], which the map
   reads as [1], is the default's or no case's, and [0xff], which the map's
   decoder raises on, is checked without it. Each tag is often one of these,
   the length often one that fits. *)
let test_folded () =
  let tags = [| 0; 1; 2; 3; 0xff |] in
  let fix buf ~off ~room =
    let set at v = if at < off + room then Bytes.set_uint8 buf at v in
    let tag at =
      if Random.State.int rand 4 > 0 then set at tags.(Random.State.int rand 5)
    in
    let label at = if at < off + room then Bytes.get_uint8 buf at else 0 in
    tag off;
    let at = off + 1 + if label off = 1 then 1 else 2 in
    tag at;
    let at = at + 1 + if label at = 1 then 1 else 2 in
    set at (Random.State.int rand 4);
    tag (at + 1)
  in
  let show_opt f show = function Some x -> show (f x) | None -> "none" in
  variable Schemas.folded_tags ~fix
    ~decode:(fun buf ~off -> G_folded_tags.decode buf ~off)
    ~encode:G_folded_tags.encode
    ~check:(fun buf ~off -> G_folded_tags.check buf ~off)
    ~show:(fun v ->
      Fmt.str "%s %s %s"
        (show_opt opened_of_view show_tagged (G_folded_tags.opened v))
        (show_opt closed_of_view show_tagged (G_folded_tags.closed v))
        (show_opt sized_of_view show_by_length (G_folded_tags.sized v)))
    ~expect:(fun (r : Schemas.folded_tags) ->
      Fmt.str "%s %s %s" (show_tagged r.opened) (show_tagged r.closed)
        (show_by_length r.sized))

(* 3D labels the cases of a tag under a map with the values their tags have
   on the wire, [1] and [3]. [View.check] selects a case as those labels do,
   and calls no decoder; [decode] hands a default the tag the map decodes. *)
let test_folded_labels () =
  let src =
    Wire.Private.Everparse.Raw.to_3d
      (Wire.Private.Everparse.module_
         (Wire.Everparse.project ~mode:`Standalone Schemas.folded_tags))
  in
  List.iter
    (fun (what, needle, expected) ->
      Alcotest.(check bool) what expected (contains src needle))
    [
      ("the label of [1]", "case 1:", true);
      ("the label of [3]", "case 3:", true);
      ("no label of [2]", "case 2:", false);
    ];
  let checked bytes =
    match View.check Schemas.folded_tags (Bytes.of_string bytes) ~off:0 with
    | Ok _ -> "ok"
    | Error e -> Fmt.str "%a at %d" Error.pp_kind e.kind e.at
    | exception Failure m -> "failure " ^ m
  in
  let decoded bytes =
    outcome (fun () ->
        let r =
          ok (Codec.decode Schemas.folded_tags (Bytes.of_string bytes) ~off:0)
        in
        Fmt.str "%s %s %s" (show_tagged r.opened) (show_tagged r.closed)
          (show_by_length r.sized))
  in
  let invalid_tag tag ~at =
    Fmt.str "%a at %d" Error.pp_kind (Invalid_tag tag) at
  in
  Alcotest.(check string)
    "[2] is the default's" "ok d 1 7 a 9 s \"x\""
    (decoded "\x02\x00\x07\x01\x09\x01\x01x");
  Alcotest.(check string)
    "[2] is no case's" (invalid_tag 2L ~at:2)
    (checked "\x01\x05\x02\x09\x01\x01x");
  Alcotest.(check string)
    "[0xff] is checked without the decoder" "ok"
    (checked "\xff\x00\x07\x01\x09\x01\xffx");
  Alcotest.(check string)
    "[0xff] is no case's" (invalid_tag 0xffL ~at:2)
    (checked "\x01\x05\xff\x09\x01\x01x");
  Alcotest.(check string)
    "[0xff] is decoded by the decoder" "failure Schemas.folded: 0xff"
    (decoded "\xff\x00\x07\x01\x09\x01\x01x")

(* A count of a few elements, their lookups often in their bound, and the
   inner record's count often one that fits. *)
let test_elems () =
  let fix buf ~off ~room =
    let set at v = if at < off + room then Bytes.set_uint8 buf at v in
    let n = Random.State.int rand 4 in
    set off n;
    for i = 0 to n - 1 do
      if Random.State.int rand 8 > 0 then
        set (off + 1 + (4 * n) + i) (Random.State.int rand 3)
    done;
    if Random.State.bool rand then
      set (off + 1 + (6 * n)) (Random.State.int rand 3)
  in
  let ints l = String.concat "," (List.map string_of_int l) in
  let show ~addrs ~protos ~kinds ~ports =
    Fmt.str "%s %s %s %s"
      (String.concat "," (List.map Int32.to_string addrs))
      (String.concat "," (List.map proto protos))
      (ints kinds) (ints ports)
  in
  variable Schemas.mapped_elems ~fix
    ~decode:(fun buf ~off -> G_mapped_elems.decode buf ~off)
    ~encode:G_mapped_elems.encode
    ~check:(fun buf ~off -> G_mapped_elems.check buf ~off)
    ~show:(fun v ->
      show ~addrs:(G_mapped_elems.addrs v) ~protos:(G_mapped_elems.protos v)
        ~kinds:(G_mapped_elems.kinds v)
        ~ports:
          (match G_mapped_elems.sub_inner v with
          | Some i -> G_mapped_elems.Mapped_elems_inner.ports i
          | None -> []))
    ~expect:(fun (r : Schemas.mapped_elems) ->
      show ~addrs:r.addrs ~protos:r.protos ~kinds:r.kinds ~ports:r.inner.ports)

(* The fold hands each field in its accessor's type: a field under a map is
   the value the map decodes, read in the walk that checks the record. *)
let test_fold () =
  let records =
    List.init 20 (fun i ->
        {
          Schemas.kind = i * 7 mod 0xff;
          body = String.make (i mod 5) 'x';
          proto = (match i mod 3 with 0 -> `Icmp | 1 -> `Tcp | _ -> `Udp);
          addr = Int32.of_int (-i);
          port = i * 1031;
        })
  in
  let buf =
    String.concat ""
      (List.map
         (fun r ->
           let b = Bytes.make (Codec.size Schemas.kind_sized r) '\000' in
           Codec.encode Schemas.kind_sized r b ~off:0;
           Bytes.to_string b)
         records)
  in
  let got =
    G_kind_sized.fold (Bytes.of_string buf) ~init:[]
      ~f:(fun acc ~kind ~len ~port -> (kind, UInt8.to_int len, port) :: acc)
  in
  Alcotest.(check (result (list (triple int int int)) reject))
    "fold"
    (Ok
       (List.rev_map
          (fun (r : Schemas.kind_sized) ->
            (r.kind, String.length r.body, r.port))
          records))
    (Result.map_error ignore got)

(* The folds hand a union whose bodies, or whose tag, are under maps, each
   case's body and a default's tag as the map decodes them. *)
let test_fold_cases () =
  let encoded codec records =
    Bytes.of_string
      (String.concat ""
         (List.map
            (fun r ->
              let b = Bytes.make (Codec.size codec r) '\000' in
              Codec.encode codec r b ~off:0;
              Bytes.to_string b)
            records))
  in
  let msgs : Schemas.msg list =
    [ `Port 0xbeef; `Addr (-7l); `Proto `Udp; `Other (UInt8.of_int 9, 42) ]
  in
  let tag = function
    | `Port _ -> 1
    | `Addr _ -> 2
    | `Proto _ -> 3
    | `Other (t, _) -> UInt8.to_int t
  in
  let cases =
    List.mapi
      (fun i msg ->
        {
          Schemas.tag = UInt8.of_int (tag msg);
          msg;
          rest = String.make (i mod 3) 'r';
        })
      msgs
  in
  let got =
    G_mapped_cases.fold (encoded Schemas.mapped_cases cases) ~init:[]
      ~f:(fun acc ~tag:_ ~msg ~len ->
        (show_msg (msg_of_view msg), UInt8.to_int len) :: acc)
  in
  Alcotest.(check (result (list (pair string int)) reject))
    "the union's bodies"
    (Ok
       (List.rev_map
          (fun (r : Schemas.mapped_cases) ->
            (show_msg r.msg, String.length r.rest))
          cases))
    (Result.map_error ignore got);
  let tags : Schemas.mapped_tags list =
    [
      { kind = 101; alt = `A (UInt8.of_int 3); own = `D (150, 7) };
      { kind = 120; alt = `D (120, 5); own = `A (UInt8.of_int 1) };
    ]
  in
  let got =
    G_mapped_tags.fold (encoded Schemas.mapped_tags tags) ~init:[]
      ~f:(fun acc ~kind ~alt -> (kind, show_tagged (alt_of_view alt)) :: acc)
  in
  Alcotest.(check (result (list (pair int string)) reject))
    "the union's default tag"
    (Ok
       (List.rev_map
          (fun (r : Schemas.mapped_tags) -> (r.kind, show_tagged r.alt))
          tags))
    (Result.map_error ignore got)

(* A field under a map [~maps] names that the module cannot hand out through
   the map is refused, naming it: a 64-bit integer. *)
let test_refused () =
  let m64 = map ~decode:Fun.id ~encode:Fun.id uint64be in
  let refused what c maps needle =
    match Wire_ocaml.(to_ml (make ~target:`OCaml ~maps c)) with
    | _ -> Alcotest.failf "%s: generated" what
    | exception Invalid_argument m ->
        if not (contains m needle) then Alcotest.failf "%s: %s" what m
  in
  refused "64 bits"
    (Codec.make "WideMapped"
       (fun a b -> (a, b))
       Codec.[ Field.make "w" m64 $ fst; Field.make "rest" all_bytes $ snd ])
    [ Wire_gen.map "M.m64" ~typ:"int64" m64 ]
    "field w: a map of a 64-bit integer"

let test_source () =
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let lacks what src needle =
    if contains src needle then
      Alcotest.failf "%s: %S is in the module" what needle
  in
  let intf = mli Schemas.flags in
  has "a bit" intf "val ack : t -> bool";
  has "a bit over a byte" intf "val on : t -> bool";
  has "variants" intf "val kind : t -> Wire_runtime.UInt8.t";
  has "a lookup" intf "val code : t -> Wire_runtime.UInt8.t";
  has "a bit's setter" intf "val set_on : t -> bool -> unit";
  has "a bit in the record" intf "  wide : bool;";
  lacks "the setter of a lookup" intf "val set_code";
  has "a map over 16 bits" (mli Schemas.mapped)
    "val len : t -> Wire_runtime.UInt16.t";
  let src = ml Schemas.mapped in
  lacks "a map's functions" src "Wire.Private";
  has "the bound of a lookup" src "Wire_runtime.Error.Invalid_tag";
  has "OxCaml: a bit allocates nothing"
    (mli ~target:`OxCaml Schemas.flags)
    "val[@zero_alloc] ack : t @ local -> bool"

let suite =
  ( "maps",
    [
      Alcotest.test_case "bit, variants and lookup" `Quick test_flags;
      Alcotest.test_case "maps read on the wire" `Quick test_unmapped;
      Alcotest.test_case "maps in a record of variable size" `Quick
        test_variable;
      Alcotest.test_case "maps under an option and in a held record" `Quick
        test_held;
      Alcotest.test_case "a map whose decoder raises" `Quick test_raising;
      Alcotest.test_case "maps read on the wire in cases" `Quick
        test_unmapped_cases;
      Alcotest.test_case "maps in the cases of a union" `Quick test_cases;
      Alcotest.test_case "tags under maps" `Quick test_tags;
      Alcotest.test_case "tags under a map, by their value on the wire" `Quick
        test_folded;
      Alcotest.test_case "tags under a map, as 3D labels the cases" `Quick
        test_folded_labels;
      Alcotest.test_case "elements under maps" `Quick test_elems;
      Alcotest.test_case "a fold through maps" `Quick test_fold;
      Alcotest.test_case "a fold of cases through maps" `Quick test_fold_cases;
      Alcotest.test_case "maps the module cannot call" `Quick test_refused;
      Alcotest.test_case "the module's source" `Quick test_source;
    ] )
