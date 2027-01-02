(* Tests of Reduce and View.reduce: reductions over records back to back or
   in slots, Expr.previous, the refusal that stops a reduction, and the
   expressions refused where no reduction runs. *)

open Wire

let error = Alcotest.testable Error.pp ( = )

(* A two-byte record: a sequence number and a flag byte that must be below
   16. *)
let f_seq = Field.make "seq" uint8

let f_flags =
  Field.make "flags" uint8 ~where:(fun f -> Expr.(Field.ref f < int 16))

let seq = Codec.(f_seq $ fst)
let flags = Codec.(f_flags $ snd)
let codec = Codec.make "Rec" (fun s f -> (s, f)) Codec.[ seq; flags ]

let records l =
  let buf = Bytes.create (2 * List.length l) in
  List.iteri
    (fun i (s, f) ->
      Bytes.set_uint8 buf (2 * i) s;
      Bytes.set_uint8 buf ((2 * i) + 1) f)
    l;
  buf

(* A record whose sequence number is not one past the one before. *)
let gap =
  Expr.(
    Field.ref f_seq
    <> (Expr.previous ~first:(int 255) (Field.ref f_seq) + int 1) land int 0xFF)

let gaps = Reduce.count gap

(* The same, folded. *)
let fold_gaps buf =
  View.fold codec
    Codec.[ seq ]
    buf ~init:(0, 255)
    ~f:(fun (n, prev) s ->
      let s = UInt8.to_int s in
      ((if s <> (prev + 1) land 0xFF then n + 1 else n), s))

let int_result = Alcotest.(result int (pair error int))

let test_count_previous () =
  let buf = records [ (0, 0); (1, 0); (3, 0); (4, 1); (4, 2); (5, 0) ] in
  Alcotest.check int_result "two gaps" (Ok 2) (View.reduce codec gaps buf);
  match fold_gaps buf with
  | Ok (n, _) -> Alcotest.(check int) "as the fold" n 2
  | Error _ -> Alcotest.fail "fold refused"

let test_pair () =
  let buf = records [ (3, 1); (7, 2); (5, 3) ] in
  let r =
    Reduce.(
      pair
        (pair (sum (Field.ref f_seq)) (min (Field.ref f_seq)))
        (pair
           (max (Field.ref f_flags))
           (pair
              (any Expr.(Field.ref f_flags = int 2))
              (all Expr.(Field.ref f_seq > int 3)))))
  in
  match View.reduce codec r buf with
  | Ok ((sum, min), (max, (any, all))) ->
      Alcotest.(check int) "sum" 15 sum;
      Alcotest.(check int) "min" 3 min;
      Alcotest.(check int) "max" 3 max;
      Alcotest.(check bool) "any" true any;
      Alcotest.(check bool) "all" false all
  | Error (e, _) -> Alcotest.failf "refused: %a" Error.pp e

let test_identities () =
  let r =
    Reduce.(
      pair
        (pair (sum (Field.ref f_seq)) (min (Field.ref f_seq)))
        (pair
           (max (Field.ref f_seq))
           (pair (any (Expr.bool true)) (all (Expr.bool false)))))
  in
  match View.reduce codec r Bytes.empty with
  | Ok ((sum, min), (max, (any, all))) ->
      Alcotest.(check int) "sum" 0 sum;
      Alcotest.(check int) "min" max_int min;
      Alcotest.(check int) "max" min_int max;
      Alcotest.(check bool) "any" false any;
      Alcotest.(check bool) "all" true all
  | Error (e, _) -> Alcotest.failf "refused: %a" Error.pp e

(* A refused record stops the reduction, with the records before it. *)
let test_refused () =
  let buf = records [ (0, 0); (2, 0); (3, 99); (4, 0) ] in
  (match View.reduce codec gaps buf with
  | Error (e, n) ->
      Alcotest.(check int) "the records before" 1 n;
      Alcotest.(check int) "at the refused field" 5 e.Error.at
  | Ok _ -> Alcotest.fail "accepted");
  let ragged = Bytes.sub (records [ (0, 0); (5, 0) ]) 0 3 in
  match View.reduce codec gaps ragged with
  | Error (e, n) ->
      Alcotest.(check int) "a ragged tail: the records before" 0 n;
      Alcotest.(check int) "at the tail" 2 e.Error.at
  | Ok _ -> Alcotest.fail "a ragged tail accepted"

(* In slots, each record is checked in its window and the bytes past the last
   whole slot are not read. *)
let test_slots () =
  let buf = Bytes.make 13 '\000' in
  List.iteri (fun i s -> Bytes.set_uint8 buf (4 * i) s) [ 0; 2; 3 ];
  Alcotest.check int_result "slots of 4" (Ok 1)
    (View.reduce ~stride:4 codec gaps buf);
  Alcotest.check_raises "a stride of 0"
    (Invalid_argument "View.reduce: stride 0 is not positive") (fun () ->
      match View.reduce ~stride:0 codec gaps buf with Ok _ | Error _ -> ())

(* In frames, each record is checked in its window, which may lie outside the
   buffer. *)
let test_frames () =
  let buf = records [ (0, 0); (1, 0); (7, 0) ] in
  Alcotest.check int_result "in order, then back" (Ok 2)
    (View.reduce ~offs:[| 0; 2; 4; 0 |] ~lens:[| 2; 2; 2; 2 |] codec gaps buf);
  (match View.reduce ~offs:[| 0; 6 |] ~lens:[| 2; 2 |] codec gaps buf with
  | Error (e, n) ->
      Alcotest.(check int) "outside: the records before" 0 n;
      Alcotest.(check int) "outside: at its offset" 6 e.Error.at
  | Ok _ -> Alcotest.fail "a window outside the buffer accepted");
  Alcotest.check_raises "offs without lens"
    (Invalid_argument "View.reduce: offs and lens are given together")
    (fun () ->
      match View.reduce ~offs:[| 0 |] codec gaps buf with Ok _ | Error _ -> ())

let raises msg f =
  match f () with
  | _ -> Alcotest.failf "%s: accepted" msg
  | exception Invalid_argument _ -> ()

(* The expressions a reduction does not take. *)
let test_refused_expressions () =
  let reduce e () = View.reduce codec (Reduce.sum e) Bytes.empty in
  raises "lnot" (reduce Expr.(lnot (Field.ref f_seq)));
  raises "a field of another codec" (reduce (Field.ref (Field.make "x" uint8)));
  raises "a first value that reads a field"
    (reduce (Expr.previous ~first:(Field.ref f_seq) (Field.ref f_seq)));
  raises "a previous under another"
    (reduce
       (Expr.previous ~first:(int 0)
          (Expr.previous ~first:(int 0) (Field.ref f_seq))));
  raises "a product past 62 bits"
    (reduce
       Expr.(
         Field.ref f_seq * int 0x7FFF_FFFF * int 0x7FFF_FFFF * int 0x7FFF_FFFF));
  raises "a subtraction then a mask"
    (reduce Expr.((Field.ref f_seq - int 1) land int 0xFF));
  raises "sizeof_this" (reduce sizeof_this);
  let wide = Field.make "w" uint64 in
  let c = Codec.make "W" Fun.id Codec.[ wide $ Fun.id ] in
  raises "a 64-bit field" (fun () ->
      View.reduce c (Reduce.sum (Field.ref wide)) Bytes.empty)

(* A refusal names the expression it refuses, [previous] among them. *)
let test_refusal_text () =
  let seq = Field.ref f_seq in
  Alcotest.check_raises "a previous under another"
    (Invalid_argument
       "Wire.Reduce: (previous ~first:1 seq) is a previous under another")
    (fun () ->
      match
        View.reduce codec
          (Reduce.sum
             (Expr.previous ~first:(int 0) (Expr.previous ~first:(int 1) seq)))
          Bytes.empty
      with
      | Ok _ | Error _ -> ())

(* Expr.previous is read only in a reduction. *)
let test_previous_elsewhere () =
  let lag = Expr.previous ~first:(int 0) (Field.ref f_seq) in
  raises "Field.make ~where" (fun () ->
      Field.make "y" uint8 ~where:(fun y -> Expr.(Field.ref y = lag)));
  let out = Param.output "out" uint8 in
  raises "Action.assign" (fun () -> Action.assign out lag);
  raises "Action.var" (fun () -> Action.var "v" lag);
  raises "Action.if_" (fun () -> Action.if_ Expr.(lag = int 0) []);
  raises "Action.return_bool" (fun () -> Action.return_bool Expr.(lag = int 0));
  raises "Codec.make, a size" (fun () ->
      Codec.make "S" Fun.id
        Codec.[ Field.make "d" (byte_array ~size:lag) $ Fun.id ])

(* {1 Folds} *)

(* [f ()], or, where [int] is narrower than the 63 bits a fold wraps at, the
   refusal of [r]. *)
let wide r f =
  if Sys.int_size >= 63 then f ()
  else raises "a narrow int" (fun () -> View.reduce codec r Bytes.empty)

let digits =
  Reduce.fold ~init:7 Expr.(fun acc -> (acc * int 10) + Field.ref f_seq)

let test_fold_order () =
  wide digits @@ fun () ->
  let check what want l =
    Alcotest.check int_result what (Ok want)
      (View.reduce codec digits (records l))
  in
  check "no record" 7 [];
  check "in order" 7123 [ (1, 0); (2, 0); (3, 0) ];
  check "the other way" 7321 [ (3, 0); (2, 0); (1, 0) ]

let byte = Field.make "b" uint8
let byte_codec = Codec.make "Byte" Fun.id Codec.[ byte $ Fun.id ]

(* The published FNV-1a hashes of "foobar": the 32-bit one, masked at each
   byte, and the low 63 bits of the 64-bit one, which the product wraps at. *)
let test_fold_hash () =
  let fnv ~basis ~prime wrap =
    Reduce.fold ~init:(Int64.to_int basis) (fun acc ->
        wrap Expr.(acc lxor Field.ref byte * int prime))
  in
  let fnv32 =
    fnv ~basis:0x811c9dc5L ~prime:0x01000193 (fun e ->
        Expr.(e land int (Int64.to_int 0xFFFF_FFFFL)))
  and fnv64 =
    fnv ~basis:0xcbf29ce484222325L ~prime:(Int64.to_int 0x100000001b3L) Fun.id
  in
  wide digits @@ fun () ->
  let check what want r =
    Alcotest.check int_result what
      (Ok (Int64.to_int want))
      (View.reduce byte_codec r (Bytes.of_string "foobar"))
  in
  check "FNV-1a, 32 bits" 0xbf9cf968L fnv32;
  check "FNV-1a, 64 bits" 0x85944171f73967e8L fnv64

(* Every operation a step takes on the running value, where it wraps. *)
let test_fold_wraps () =
  let one what want ~init f =
    let r = Reduce.fold ~init f in
    wide r @@ fun () ->
    Alcotest.check int_result what (Ok want)
      (View.reduce codec r (records [ (5, 3) ]))
  in
  let s = Field.ref f_seq in
  one "add" min_int ~init:max_int Expr.(fun a -> a + int 1);
  one "sub" max_int ~init:min_int Expr.(fun a -> a - int 1);
  one "sub from" (-8) ~init:13 Expr.(fun a -> s - a);
  one "mul" (max_int - 2) ~init:max_int Expr.(fun a -> a * int 3);
  one "lsl" (-(1 lsl 61)) ~init:3 Expr.(fun a -> a lsl int 61);
  one "land" 4 ~init:(-4) Expr.(fun a -> a land s);
  one "lor" (-3) ~init:(-4) Expr.(fun a -> a lor s);
  one "lxor" (-7) ~init:(-4) Expr.(fun a -> a lxor s);
  one "the square of the running value" 1 ~init:min_int
    Expr.(fun a -> (a * a) + int 1);
  one "if, then" 15 ~init:3 (fun a ->
      Expr.(if_then_else (s = int 5) (a * s) (a + s)));
  one "if, else" 8 ~init:3 (fun a ->
      Expr.(if_then_else (s = int 6) (a * s) (a + s)));
  one "a step that reads no running value" 10 ~init:3 (fun _ ->
      Expr.(s * int 2))

(* A fold beside the other reductions, and over the record before. *)
let test_fold_pair () =
  let s = Field.ref f_seq in
  let r =
    Reduce.(
      pair (pair digits gaps)
        (pair
           (fold ~init:0
              Expr.(fun a -> (a * int 10) + previous ~first:(int 9) s))
           (sum s)))
  in
  wide digits @@ fun () ->
  match View.reduce codec r (records [ (0, 0); (2, 0); (3, 0) ]) with
  | Ok ((digits, gaps), (before, sum)) ->
      Alcotest.(check int) "the fold" 7023 digits;
      Alcotest.(check int) "the gaps" 1 gaps;
      Alcotest.(check int) "the fold of the records before" 902 before;
      Alcotest.(check int) "the sum" 5 sum
  | Error (e, _) -> Alcotest.failf "refused: %a" Error.pp e

let test_fold_refused () =
  wide digits @@ fun () ->
  match
    View.reduce codec digits (records [ (1, 0); (2, 0); (3, 99); (4, 0) ])
  with
  | Error (e, n) ->
      Alcotest.(check int) "the records before" 712 n;
      Alcotest.(check int) "at the refused field" 5 e.Error.at
  | Ok _ -> Alcotest.fail "accepted"

(* A step may read the running value only where its low 63 bits fix the
   result's. *)
let test_fold_refusals () =
  let s = Field.ref f_seq in
  let refused what why f =
    Alcotest.check_raises what
      (Invalid_argument ("Wire.Reduce: " ^ why))
      (fun () -> ignore (Reduce.fold ~init:0 f : int Reduce.t))
  in
  let outside what e where f =
    refused what
      (Fmt.str
         "%s reads the running value of the fold in %s, which needs the value \
          itself: it is known modulo 2^63"
         e where)
      f
  in
  outside "a comparison" "(if (acc < seq) then 0 else 1)" "a condition"
    (fun a -> Expr.(if_then_else (a < s) (int 0) (int 1)));
  outside "a division" "(acc / 3)" "a division" (fun a -> Expr.(a / int 3));
  outside "a divisor" "(seq / acc)" "a division" (fun a -> Expr.(s / a));
  outside "a remainder" "(acc mod 3)" "a remainder" (fun a ->
      Expr.(a mod int 3));
  outside "a right shift" "(acc lsr 3)" "a right shift" (fun a ->
      Expr.(a lsr int 3));
  outside "a cast" "(to_uint8 acc)" "a cast" (fun a -> Expr.to_uint8 a);
  outside "a lnot" "(lnot acc)" "a lnot" (fun a -> Expr.lnot a);
  outside "a previous" "(previous ~first:0 acc)" "a previous" (fun a ->
      Expr.previous ~first:(int 0) a);
  outside "a shift of the running value" "(acc lsl seq)"
    "a shift by other than a constant" (fun a -> Expr.(a lsl s));
  outside "a shift by the running value" "(seq lsl acc)"
    "a shift by other than a constant" (fun a -> Expr.(s lsl a));
  outside "under an operation it may be under" "(acc / 3)" "a division"
    (fun a -> Expr.(s + (a / int 3)));
  refused "a shift past the int" "(acc lsl 62) shifts by other than 0 to 61"
    (fun a -> Expr.(a lsl int 62));
  refused "the running value of another fold"
    "the step of a fold reads another's running value" (fun a ->
      ignore (Reduce.fold ~init:0 (fun b -> Expr.(a + b)) : int Reduce.t);
      a)

(* The parts of a step that read no running value keep the rules of the other
   reductions, and the running value is read only in its step. *)
let test_fold_expressions () =
  let reduce r () = View.reduce codec r Bytes.empty in
  let s = Field.ref f_seq in
  raises "a product past 62 bits"
    (reduce
       (Reduce.fold ~init:0
          Expr.(
            fun a ->
              a + (s * int 0x7FFF_FFFF * int 0x7FFF_FFFF * int 0x7FFF_FFFF))));
  raises "a field of another codec"
    (reduce (Reduce.fold ~init:0 Expr.(fun a -> a + Field.ref byte)));
  raises "a condition on a field of another codec"
    (reduce
       (Reduce.fold ~init:0 (fun a ->
            Expr.(if_then_else (Field.ref byte = int 0) a (a + int 1)))));
  let leaked = ref (int 0) in
  ignore
    (Reduce.fold ~init:0 (fun a ->
         leaked := a;
         a)
      : int Reduce.t);
  raises "a sum of the running value" (reduce (Reduce.sum !leaked));
  raises "a count of the running value"
    (reduce (Reduce.count Expr.(!leaked = int 0)));
  raises "Field.make ~where" (fun () ->
      Field.make "y" uint8 ~where:(fun y -> Expr.(Field.ref y = !leaked)));
  raises "Action.var" (fun () -> Action.var "v" !leaked);
  raises "Codec.make, a size" (fun () ->
      Codec.make "S" Fun.id
        Codec.[ Field.make "d" (byte_array ~size:!leaked) $ Fun.id ])

(* {1 Starting values and regions} *)

let test_init () =
  let buf = records [ (1, 0); (2, 0) ] in
  let sum = Reduce.sum (Field.ref f_seq) in
  Alcotest.check int_result "a sum" (Ok 13) (View.reduce codec sum ~init:10 buf);
  Alcotest.check int_result "no record" (Ok 10)
    (View.reduce codec sum ~init:10 Bytes.empty);
  let r =
    Reduce.(pair (min (Field.ref f_seq)) (any Expr.(Field.ref f_seq = int 9)))
  in
  Alcotest.(check (result (pair int bool) (pair error (pair int bool))))
    "a pair"
    (Ok (0, true))
    (View.reduce codec r ~init:(0, true) buf);
  wide digits @@ fun () ->
  Alcotest.check int_result "a fold" (Ok 412)
    (View.reduce codec digits ~init:4 buf)

(* The records of a region, and what each place answers outside it. *)
let test_region () =
  let sum = Reduce.sum (Field.ref f_seq) in
  let buf = records [ (1, 99); (2, 0); (3, 0); (4, 99) ] in
  let reduce ?stride ?init off len =
    View.reduce ?stride codec sum ~off ~len ?init buf
  in
  let at what want_at want = function
    | Error (e, n) ->
        Alcotest.(check int) (what ^ ": the records before") want n;
        Alcotest.(check int) (what ^ ": the offset") want_at e.Error.at
    | Ok _ -> Alcotest.failf "%s: accepted" what
  in
  Alcotest.check int_result "the records between" (Ok 5) (reduce 2 4);
  Alcotest.check int_result "slots" (Ok 5) (reduce ~stride:2 2 5);
  Alcotest.check int_result "no byte" (Ok 0) (reduce 8 0);
  Alcotest.check int_result "to the end" (Ok 0)
    (View.reduce codec sum ~off:8 buf);
  at "a refused record" 7 5 (reduce 2 6);
  at "a refused slot" 7 5 (reduce ~stride:2 2 6);
  at "a ragged tail" 4 2 (reduce 2 3);
  List.iter
    (fun (off, len) ->
      at (Fmt.str "%d bytes at %d" len off) off 7 (reduce ~init:7 off len);
      at
        (Fmt.str "slots in %d bytes at %d" len off)
        off 7
        (reduce ~stride:2 ~init:7 off len))
    [ (0, 9); (9, 0); (-1, 2); (2, -1); (4, max_int); (max_int, 2) ];
  raises "~off with ~offs" (fun () ->
      View.reduce ~offs:[| 0 |] ~lens:[| 2 |] codec sum ~off:0 buf);
  raises "~len with ~offs" (fun () ->
      View.reduce ~offs:[| 0 |] ~lens:[| 2 |] codec sum ~len:2 buf)

(* A reduction over two regions goes on from the first one's value, and
   [previous] starts again. *)
let test_goes_on () =
  let buf = records [ (1, 0); (2, 0); (3, 0); (4, 0) ] in
  let on r =
    match View.reduce codec r ~len:4 buf with
    | Ok init -> View.reduce codec r ~off:4 ~init buf
    | Error _ as e -> e
  in
  Alcotest.check int_result "gaps, the first record of each" (Ok 2) (on gaps);
  wide digits @@ fun () ->
  Alcotest.check int_result "a fold" (Ok 71234) (on digits)

let suite =
  ( "reduce",
    List.map
      (fun (n, f) -> Alcotest.test_case n `Quick f)
      [
        ("count with previous", test_count_previous);
        ("pair: sum, min, max, any, all", test_pair);
        ("no record: the identities", test_identities);
        ("a refused record stops it", test_refused);
        ("slots", test_slots);
        ("frames", test_frames);
        ("refused expressions", test_refused_expressions);
        ("the text of a refusal", test_refusal_text);
        ("previous outside a reduction", test_previous_elsewhere);
        ("fold: the order of the records", test_fold_order);
        ("fold: FNV-1a", test_fold_hash);
        ("fold: wraps modulo 2^63", test_fold_wraps);
        ("fold: in a pair", test_fold_pair);
        ("fold: a refused record stops it", test_fold_refused);
        ("fold: refused steps", test_fold_refusals);
        ("fold: refused expressions", test_fold_expressions);
        ("a starting value", test_init);
        ("a region", test_region);
        ("a region after another", test_goes_on);
      ] )
