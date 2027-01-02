(* The reduction the module generated from [Schemas.checked] declares,
   [G_checked.stats], against [View.reduce] of the same reduction and against
   the same computed by a fold: on random records back to back and in slots,
   with refused records and ragged tails. *)

open Wire

type stats = int * ((int * int) * (int * (bool * bool)))

(* [Schemas.checked_stats] as a fold of the fields it reads. *)
let fold ?stride buf : (stats, Error.t * stats) result =
  let f
      (((gaps, ((sum, mn), (mx, (any, all)))), prev_ttl, prev_len) :
        stats * int * int) ihl len ttl =
    let len = UInt16.to_int len and ttl = UInt8.to_int ttl in
    let gaps = if ttl <> (prev_ttl + 1) land 0xFF then gaps + 1 else gaps in
    ( ( gaps,
        ( (sum + (len - (ihl lsl 2)), min mn ttl),
          (max mx prev_len, (any || ttl = 64, all && ihl >= 5)) ) ),
      ttl,
      len )
  in
  let fields =
    Codec.
      [
        Codec.(Schemas.checked_ihl $ fun (_, x, _, _, _) -> x);
        Codec.(Schemas.checked_len $ fun (_, _, x, _, _) -> x);
        Codec.(Schemas.checked_ttl $ fun (_, _, _, x, _) -> x);
      ]
  in
  let init = ((0, ((0, max_int), (min_int, (false, true)))), 63, 0) in
  match stride with
  | None -> (
      match View.fold Schemas.checked fields buf ~init ~f with
      | Ok (s, _, _) -> Ok s
      | Error (e, (s, _, _)) -> Error (e, s))
  | Some stride -> (
      (* In slots, the fold goes on after a refused record; a reduction
         stops. *)
      let stopped = ref None in
      let invalid acc =
        if Option.is_none !stopped then stopped := Some acc;
        acc
      in
      match View.fold ~stride ~invalid Schemas.checked fields buf ~init ~f with
      | Ok (s, _, _) -> (
          match !stopped with
          | None -> Ok s
          | Some (s, _, _) -> (
              match
                View.reduce ~stride Schemas.checked Schemas.checked_stats buf
              with
              | Error (e, _) -> Error (e, s)
              | Ok _ -> Alcotest.fail "View.reduce accepted a refused slot"))
      | Error _ -> Alcotest.fail "a fold with invalid refused")

let pp_stats ppf ((g, ((s, mn), (mx, (an, al)))) : stats) =
  Fmt.pf ppf "(%d, %d, %d, %d, %b, %b)" g s mn mx an al

let stats = Alcotest.testable pp_stats ( = )
let error = Alcotest.testable Error.pp Error.equal
let result = Alcotest.(result stats (pair error stats))

(* A record [Schemas.checked] accepts, from [i]: version 4, IHL 5 to 15, a
   length past the header, a TTL that steps by one but skips now and then. *)
let record buf off i =
  let ihl = 5 + (i mod 11) in
  Bytes.set_uint8 buf off ((4 lsl 4) lor ihl);
  Bytes.set_uint16_be buf (off + 1) ((ihl lsl 2) + (i * 7 mod 300));
  Bytes.set_uint8 buf (off + 3) (1 + ((i + (i / 13)) mod 255));
  Bytes.set_uint8 buf (off + 4) (if i mod 5 = 0 then 17 else 6)

let size = Codec.min_size Schemas.checked

let buffers () =
  let rnd = Random.State.make [| 640 |] in
  List.concat_map
    (fun n ->
      let good = Bytes.create (n * size) in
      for i = 0 to n - 1 do
        record good (i * size) (Random.State.int rnd 1000 + i)
      done;
      let refused = Bytes.copy good in
      if n > 0 then Bytes.set_uint8 refused (size * (n / 2)) 0x55;
      let ragged = Bytes.cat good (Bytes.make (n mod size) '\004') in
      [ good; refused; ragged ])
    [ 0; 1; 3; 4; 5; 8; 9; 17; 64; 257 ]

let test_back_to_back () =
  List.iter
    (fun buf ->
      let want = View.reduce Schemas.checked Schemas.checked_stats buf in
      Alcotest.check result "View.reduce, the fold" want (fold buf);
      Alcotest.check result "View.reduce, the generated module" want
        (G_checked.stats buf))
    (buffers ())

let test_slots () =
  List.iter
    (fun buf ->
      List.iter
        (fun stride ->
          let wide = Bytes.make (Bytes.length buf / size * stride) '\000' in
          for i = 0 to (Bytes.length buf / size) - 1 do
            Bytes.blit buf (i * size) wide (i * stride) size
          done;
          let want =
            View.reduce ~stride Schemas.checked Schemas.checked_stats wide
          in
          Alcotest.check result "slots: View.reduce, the fold" want
            (fold ~stride wide);
          Alcotest.check result "slots: View.reduce, the generated module" want
            (G_checked.stats ~stride wide))
        [ size; size + 1; 64 ])
    (buffers ())

(* In frames, records in any order and windows that do not hold them. *)
let test_frames () =
  List.iter
    (fun buf ->
      let n = Bytes.length buf / size in
      List.iter
        (fun (offs, lens) ->
          let offs = Array.of_list offs and lens = Array.of_list lens in
          Alcotest.check result "frames: View.reduce, the generated module"
            (View.reduce ~offs ~lens Schemas.checked Schemas.checked_stats buf)
            (G_checked.stats ~offs ~lens buf))
        [
          (List.init n (fun i -> i * size), List.init n (fun _ -> size));
          ( List.init n (fun i -> (n - 1 - i) * size),
            List.init n (fun _ -> size) );
          ([ 0; -1 ], [ size; size ]);
          ([ 0 ], [ size - 1 ]);
          ([ max_int ], [ 1 ]);
        ])
    (buffers ())

(* A value of any type, compared as [( = )] compares it. *)
let value (type a) () : a Alcotest.testable =
  Alcotest.testable (fun ppf _ -> Fmt.string ppf "<value>") ( = )

(* [Schemas.checked_hash] through both forms, at each place. *)
let test_folds () =
  let hash_t = Alcotest.(pair int (pair int int)) in
  let result = Alcotest.(result hash_t (pair error hash_t)) in
  List.iter
    (fun buf ->
      List.iter
        (fun stride ->
          Alcotest.check result "a fold"
            (View.reduce ?stride Schemas.checked Schemas.checked_hash buf)
            (G_checked.hash ?stride buf))
        [ None; Some (size - 1); Some size; Some (3 * size) ];
      let offs = [| size; 0 |] and lens = [| size; size |] in
      Alcotest.check result "a fold of frames"
        (View.reduce ~offs ~lens Schemas.checked Schemas.checked_hash buf)
        (G_checked.hash ~offs ~lens buf))
    (buffers ())

(* The bytes a region leaves out, the value it starts from, and the regions
   the buffer does not hold, on records the walks take one at a time and on
   records the lanes of OxCaml take. *)
let test_regions () =
  let both (type a) what codec (r : a Reduce.t)
      (gen :
        ?stride:int ->
        ?offs:int array ->
        ?lens:int array ->
        ?off:int ->
        ?len:int ->
        ?init:a ->
        bytes ->
        _) ~init size buf =
    let length = Bytes.length buf in
    let result = Alcotest.(result (value ()) (pair error (value ()))) in
    List.iter
      (fun (off, len) ->
        List.iter
          (fun stride ->
            List.iter
              (fun init ->
                Alcotest.check result
                  (Fmt.str "%s: %d bytes at %d of %d, stride %a" what len off
                     length
                     Fmt.(option ~none:(any "none") int)
                     stride)
                  (View.reduce ?stride codec r ~off ~len ?init buf)
                  (gen ?stride ~off ~len ?init buf))
              [ None; Some init ])
          [ None; Some size; Some (size + 3) ])
      [
        (0, length);
        (size, length - size);
        (size, length - (2 * size));
        (2 * size, length - (2 * size) - 1);
        (1, length - 1);
        (length, 0);
        (length, 1);
        (length + 1, 0);
        (0, length + 1);
        (-1, 1);
        (1, -1);
        (size, max_int);
        (min_int, 2);
      ]
  in
  List.iter
    (fun buf ->
      both "hash" Schemas.checked Schemas.checked_hash G_checked.hash
        ~init:(5, (6, 7))
        size buf;
      both "stats" Schemas.checked Schemas.checked_stats G_checked.stats
        ~init:(1, ((2, 3), (4, (true, false))))
        size buf)
    (buffers ());
  let rnd = Random.State.make [| 644 |] in
  let lsize = Codec.min_size Schemas.lanes in
  List.iter
    (fun n ->
      let buf = Bytes.init n (fun _ -> Char.chr (Random.State.int rnd 256)) in
      both "lanes hash" Schemas.lanes Schemas.lanes_hash G_lanes.hash ~init:3
        lsize buf;
      both "lanes byte" Schemas.lanes Schemas.lanes_byte G_lanes.byte
        ~init:(1, ((2, 3), (true, false)))
        lsize buf;
      both "lanes wraps" Schemas.lanes Schemas.lanes_wraps G_lanes.wraps
        ~init:max_int lsize buf)
    [ 0; 8; 16; 64; 72; 133; 1024 + 8 ]

let test_offs_region () =
  let refused what f =
    match f () with
    | (_ : (stats, Error.t * stats) result) ->
        Alcotest.failf "%s: accepted" what
    | exception Invalid_argument _ -> ()
  in
  let offs = [| 0 |] and lens = [| size |] in
  let buf = Bytes.make size '\000' in
  refused "~off with ~offs" (fun () -> G_checked.stats ~offs ~lens ~off:0 buf);
  refused "~len with ~offs" (fun () -> G_checked.stats ~offs ~lens ~len:1 buf)

(* The reductions of [G_lanes], which on OxCaml for arm64 or amd64 read
   records in SIMD registers, four in 32-bit lanes ([stats]) or sixteen in
   8-bit lanes ([byte], [nibbles]), against [View.reduce]: groups and their
   tails, more groups than one block of byte lanes counts, in slots too wide
   and too narrow for a record. *)
let test_lanes () =
  let rnd = Random.State.make [| 641 |] in
  let lsize = Codec.min_size Schemas.lanes in
  let same (type a) name (r : a Reduce.t)
      (gen :
        ?stride:int ->
        ?offs:int array ->
        ?lens:int array ->
        ?off:int ->
        ?len:int ->
        ?init:a ->
        bytes ->
        _) ?stride buf what =
    Alcotest.check
      Alcotest.(result (value ()) (pair error (value ())))
      (Fmt.str "%s, %s" name what)
      (View.reduce ?stride Schemas.lanes r buf)
      (gen ?stride buf)
  in
  List.iter
    (fun n ->
      let buf = Bytes.init n (fun _ -> Char.chr (Random.State.int rnd 256)) in
      let check ?stride what =
        Alcotest.check result what
          (View.reduce ?stride Schemas.lanes Schemas.lanes_stats buf)
          (G_lanes.stats ?stride buf);
        same "byte" Schemas.lanes_byte G_lanes.byte ?stride buf what;
        same "nibbles" Schemas.lanes_nibbles G_lanes.nibbles ?stride buf what;
        same "wraps" Schemas.lanes_wraps G_lanes.wraps ?stride buf what;
        same "hash" Schemas.lanes_hash G_lanes.hash ?stride buf what
      in
      check "back to back";
      List.iter
        (fun stride -> Fmt.kstr (check ~stride) "slots of %d" stride)
        [ lsize - 1; lsize; lsize + 1; 64 ])
    [
      0;
      3;
      4;
      15;
      16;
      17;
      31;
      64;
      4 * 101;
      (4 * 4 * 257) + 5;
      (4 * 16 * 2) + 12;
      (4 * 16 * 255) + (4 * 16 * 3) + 7;
      (64 * 16 * 256) + 64;
    ]

let suite =
  ( "reduce",
    [
      Alcotest.test_case "back to back" `Quick test_back_to_back;
      Alcotest.test_case "slots" `Quick test_slots;
      Alcotest.test_case "frames" `Quick test_frames;
      Alcotest.test_case "lanes" `Quick test_lanes;
      Alcotest.test_case "folds" `Quick test_folds;
      Alcotest.test_case "regions" `Quick test_regions;
      Alcotest.test_case "a region with frames" `Quick test_offs_region;
    ] )
