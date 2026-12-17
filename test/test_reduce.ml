(* Tests of Reduce and View.reduce: reductions over records back to back or
   in slots, Expr.previous, the refusal that stops a reduction, and the
   expressions refused where no reduction runs. *)

open Wire

let error = Alcotest.testable Error.pp ( = )

(* A two-byte record: a sequence number and a flag byte that must be below
   16. *)
let f_seq = Field.v "seq" uint8

let f_flags =
  Field.v "flags" uint8 ~where:(fun f -> Expr.(Field.ref f < int 16))

let seq = Codec.(f_seq $ fst)
let flags = Codec.(f_flags $ snd)
let codec = Codec.v "Rec" (fun s f -> (s, f)) Codec.[ seq; flags ]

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
  raises "a field of another codec" (reduce (Field.ref (Field.v "x" uint8)));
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
  let wide = Field.v "w" uint64 in
  let c = Codec.v "W" Fun.id Codec.[ wide $ Fun.id ] in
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
  raises "Field.v ~where" (fun () ->
      Field.v "y" uint8 ~where:(fun y -> Expr.(Field.ref y = lag)));
  let out = Param.output "out" uint8 in
  raises "Action.assign" (fun () -> Action.assign out lag);
  raises "Action.var" (fun () -> Action.var "v" lag);
  raises "Action.if_" (fun () -> Action.if_ Expr.(lag = int 0) []);
  raises "Action.return_bool" (fun () -> Action.return_bool Expr.(lag = int 0));
  raises "Codec.v, a size" (fun () ->
      Codec.v "S" Fun.id Codec.[ Field.v "d" (byte_array ~size:lag) $ Fun.id ])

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
      ] )
