open Wire
open Test_helpers

(* action semantics *)

let test_action_fires_decode_env () =
  let env =
    Codec.env projection_codec |> Param.bind projection_limit (UInt8.of_int 10)
  in
  let buf = Bytes.of_string "\x05" in
  Alcotest.(check int)
    "outx before" 0
    (UInt8.to_int (Param.get env projection_outx));
  let _v = decode_ok (Codec.decode ~env projection_codec buf ~off:0) in
  Alcotest.(check int)
    "outx after decode_env" 5
    (UInt8.to_int (Param.get env projection_outx))

let test_action_fires_on_check () =
  (* A check runs the field actions: a return_bool action that rejects odd
     values refuses an odd record, and a view of an even one reads it. *)
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:
          (Action.on_success
             [ Action.return_bool Expr.(Field.ref f_ref mod int 2 = int 0) ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "ActionGet" (fun v -> v) [ cf_v ] in
  let get_v = reader codec cf_v in
  Alcotest.(check int)
    "get even" 0x42
    (UInt8.to_int (get_v (Bytes.of_string "\x42") 0));
  Alcotest.(check bool)
    "odd refused" false
    (accepts codec (Bytes.of_string "\x43") 0)

let test_action_validate_does_not_writeback () =
  (* [View.check] runs the actions on scratch storage, so their outputs never
     reach the caller's [env]. *)
  let action_out2 = Param.output "act_out2" uint8 in
  let f_ref2 = Field.make "v" uint8 in
  let cf_v2 =
    Codec.(
      Field.make "v"
        ~action:
          (Action.on_success [ Action.assign action_out2 (Field.ref f_ref2) ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "ActionValidate" (fun v -> v) [ cf_v2 ] in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x42" in
  decode_ok (Result.map ignore (View.check ~env codec buf ~off:0));
  Alcotest.(check int)
    "action output not written back by validate" 0
    (UInt8.to_int (Param.get env action_out2))

let test_get_noaction () =
  let cf_v = Codec.(Field.make "v" uint8 $ fun v -> v) in
  let codec = Codec.make "NoAction" (fun v -> v) [ cf_v ] in
  let buf = Bytes.of_string "\x42" in
  let get_v = reader codec cf_v in
  Alcotest.(check int) "get returns value" 0x42 (UInt8.to_int (get_v buf 0))

let test_check_action_abort_field () =
  let cf_v =
    Codec.(
      Field.make "v" ~action:(Action.on_success [ Action.abort ]) uint8
      $ fun v -> v)
  in
  let codec = Codec.make "AbortGet" (fun v -> v) [ cf_v ] in
  Alcotest.(check bool)
    "refused" false
    (accepts codec (Bytes.of_string "\x42") 0)

(* An action knows no offset: its refusal is placed at its field, after a
   field and in a record that starts at byte 3. *)
let test_abort_placed_at_field () =
  let codec =
    Codec.make "AbortAt"
      (fun _ v -> v)
      Codec.
        [
          (Field.make "u" uint8 $ fun _ -> UInt8.of_int 0);
          Field.make "v" ~action:(Action.on_success [ Action.abort ]) uint8
          $ Fun.id;
        ]
  in
  match Codec.decode codec (Bytes.of_string "zzz\x01\x42") ~off:3 with
  | Ok _ -> Alcotest.fail "an aborting action decoded"
  | Error e ->
      Alcotest.(check string)
        "placed at the field" "v@4: field action violated"
        (Fmt.str "%a" Error.pp e)

let test_get_noaction_ignores_env () =
  let cf_v = Codec.(Field.make "v" uint8 $ fun v -> v) in
  let codec = Codec.make "NoActEnv" (fun v -> v) [ cf_v ] in
  let env = Codec.env codec in
  let get_v = reader ~env codec cf_v in
  Alcotest.(check int)
    "get returns value" 0x42
    (UInt8.to_int (get_v (Bytes.of_string "\x42") 0))

let test_check_action_with_inputparam () =
  (* The action compares against the input param bound in [env]. *)
  let limit = Param.input "limit" uint8 in
  let out = Param.output "result" uint8 in
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:
          (Action.on_success
             [
               Action.assign out (Field.ref f_ref);
               Action.return_bool Expr.(Field.ref f_ref <= Param.expr limit);
             ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "InputParam" (fun v -> v) [ cf_v ] in
  let env = Codec.env codec |> Param.bind limit (UInt8.of_int 50) in
  let buf_ok = Bytes.of_string "\x30" in
  let buf_bad = Bytes.of_string "\x40" in
  let get_v = reader ~env codec cf_v in
  Alcotest.(check int)
    "get with input param" 0x30
    (UInt8.to_int (get_v buf_ok 0));
  Alcotest.(check bool) "over the bound" false (accepts ~env codec buf_bad 0)

let test_check_action_inputparam_noenv () =
  (* An unbound input param has no value to compare against, so the check
     raises rather than reading it as 0. *)
  let limit = Param.input "lim2" uint8 in
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:
          (Action.on_success
             [ Action.return_bool Expr.(Field.ref f_ref <= Param.expr limit) ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "NoEnvInput" (fun v -> v) [ cf_v ] in
  (match accepts codec (Bytes.of_string "\x04") 0 with
  | _ -> Alcotest.fail "expected check to refuse an unbound action param"
  | exception Invalid_argument msg ->
      Alcotest.(check bool)
        "the refusal names the remedy" true (contains ~sub:"?env" msg));
  let env = Wire.Private.Param.bind_by_name "lim2" 4 (Codec.env codec) in
  let get_v = reader ~env codec cf_v in
  Alcotest.(check int)
    "within the bound the value reads back" 4
    (UInt8.to_int (get_v (Bytes.of_string "\x04") 0));
  Alcotest.(check bool)
    "over the bound" false
    (accepts ~env codec (Bytes.of_string "\x05") 0)

(* Param forwarding into embedded sub-codecs *)

(* The input param that sizes an embedded codec's field is bound on the outer
   codec's env, for encode and decode. *)
let test_embed_param_sized () =
  let elen = Param.input "elen" uint8 in
  let sub =
    Codec.make "EmbSub"
      (fun d -> d)
      Codec.[ Field.make "data" (byte_array ~size:(Param.expr elen)) $ Fun.id ]
  in
  let outer =
    Codec.make "EmbOuter"
      (fun s -> s)
      Codec.[ Field.make "s" (codec sub) $ Fun.id ]
  in
  let env = Codec.env outer |> Param.bind elen (UInt8.of_int 3) in
  let n = Codec.size outer "abc" in
  Alcotest.(check int) "wire size" 3 n;
  let buf = Bytes.create n in
  Codec.encode ~env outer "abc" buf ~off:0;
  Alcotest.(check string)
    "roundtrip" "abc"
    (decode_ok (Codec.decode ~env outer buf ~off:0))

(* A fixed-size embedded codec whose constraint reads an input param sees the
   outer codec's env. *)
let test_check_embed_param_fixed () =
  let limit = Param.input "get_embed_limit" uint8 in
  let f_v =
    Field.make "v" uint8 ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr limit))
  in
  let sub = Codec.make "GetEmbedSub" Fun.id Codec.[ f_v $ Fun.id ] in
  let f_sub = Field.make "sub" (codec sub) in
  let cf_sub = Codec.(f_sub $ Fun.id) in
  let outer = Codec.make "GetEmbedOuter" Fun.id Codec.[ cf_sub ] in
  let env = Codec.env outer |> Param.bind limit (UInt8.of_int 10) in
  Alcotest.(check bool)
    "embedded validation sees env" true
    (accepts ~env outer (Bytes.of_string "\x05") 0);
  Alcotest.(check bool)
    "and refuses past the bound" false
    (accepts ~env outer (Bytes.of_string "\x0b") 0)

(* The outer codec inherits the embedded sub-codec's input param, so encoding it
   without an env is rejected. *)
let test_embed_param_requires_env () =
  let elen = Param.input "elen2" uint8 in
  let sub =
    Codec.make "EmbSub2"
      (fun d -> d)
      Codec.[ Field.make "data" (byte_array ~size:(Param.expr elen)) $ Fun.id ]
  in
  let outer =
    Codec.make "EmbOuter2"
      (fun s -> s)
      Codec.[ Field.make "s" (codec sub) $ Fun.id ]
  in
  Alcotest.(check bool)
    "encode without env rejected" true
    (raises_invalid (fun () -> Codec.encode outer "ab" (Bytes.create 8) ~off:0))

(* A sub-codec's constraint is enforced when the sub is embedded, matching its
   standalone behaviour. *)
let test_embed_where_enforced () =
  let f_v =
    Field.make "v" uint8 ~where:(fun v -> Expr.(Field.ref v <= int 10))
  in
  let sub = Codec.make "WSub" (fun v -> v) Codec.[ f_v $ Fun.id ] in
  let outer =
    Codec.make "WOuter"
      (fun s -> s)
      Codec.[ Field.make "s" (codec sub) $ Fun.id ]
  in
  Alcotest.(check bool)
    "violating value rejected when embedded" true
    (match Codec.decode outer (Bytes.make 1 '\xFF') ~off:0 with
    | Ok _ -> false
    | _ -> true);
  Alcotest.(check int)
    "satisfying value accepted" 5
    (UInt8.to_int (decode_ok (Codec.decode outer (Bytes.make 1 '\x05') ~off:0)))

let test_embed_output_param () =
  let out = Param.output "embedded_out" uint8 in
  let f_v = Field.make "v" uint8 in
  let sub_field =
    Codec.(
      Field.make "v"
        ~action:(Action.on_success [ Action.assign out (Field.ref f_v) ])
        uint8
      $ Fun.id)
  in
  let sub = Codec.make "EmbeddedOutputSub" Fun.id Codec.[ sub_field ] in
  let outer =
    Codec.make "EmbeddedOutputOuter" Fun.id
      Codec.[ Field.make "sub" (codec sub) $ Fun.id ]
  in
  let env = Codec.env outer in
  Alcotest.(check int)
    "decoded value" 42
    (UInt8.to_int
       (decode_ok (Codec.decode ~env outer (Bytes.of_string "\x2A") ~off:0)));
  Alcotest.(check int) "forwarded output" 42 (UInt8.to_int (Param.get env out))

(* An output keeps every bit of a [uint64] assigned to it, past the native
   int. *)
let wide_codec name out typ =
  let x = Field.make "x" typ in
  Codec.make name Fun.id
    Codec.
      [
        Field.make "x" typ
          ~action:(Action.on_success [ Action.assign out (Field.ref x) ])
        $ Fun.id;
      ]

let wide_out64 = Param.output "wide_out64" uint64be
let wide_out32 = Param.output "wide_out32" uint32be
let wide_signed = Param.output "wide_signed" int64be
let wide64 = wide_codec "WideOut64" wide_out64 uint64be
let wide32 = wide_codec "WideOut32" wide_out32 uint32be

let wide_embed =
  Codec.make "WideOutOuter" Fun.id
    Codec.[ Field.make "sub" (codec wide64) $ Fun.id ]

let wide_bits = [ 0x4000_0000_0000_0000L; 0x8000_0000_0000_0001L; -1L ]

let bytes64 v =
  let b = Bytes.create 8 in
  Bytes.set_int64_be b 0 v;
  b

let test_output_wide () =
  List.iter
    (fun v ->
      let name = Fmt.str "%Lx" v in
      let env = Codec.env wide64 in
      let x = decode_ok (Codec.decode ~env wide64 (bytes64 v) ~off:0) in
      Alcotest.(check int64) (name ^ " decoded") v (UInt64.to_int64 x);
      Alcotest.(check int64)
        (name ^ " output") v
        (UInt64.to_int64 (Param.get env wide_out64));
      let env = Codec.env wide_embed in
      ignore (decode_ok (Codec.decode ~env wide_embed (bytes64 v) ~off:0));
      Alcotest.(check int64)
        (name ^ " forwarded output")
        v
        (UInt64.to_int64 (Param.get env wide_out64));
      let signed = wide_codec "WideSigned" wide_signed uint64be in
      let env = Codec.env signed in
      ignore (decode_ok (Codec.decode ~env signed (bytes64 v) ~off:0));
      Alcotest.(check int64)
        (name ^ " signed output") v
        (Param.get env wide_signed))
    wide_bits;
  let env = Codec.env wide32 in
  ignore
    (decode_ok
       (Codec.decode ~env wide32 (Bytes.of_string "\xff\xff\xff\xfe") ~off:0));
  Alcotest.(check int32)
    "uint32 output" 0xffff_fffel
    (UInt32.to_int32 (Param.get env wide_out32))

(* The input param of a repeated sub-codec's constraint is forwarded through
   the repeat. *)
let test_embed_param_repeat () =
  let rlim = Param.input "rlim" uint8 in
  let f_v =
    Field.make "v" uint8 ~where:(fun v -> Expr.(Field.ref v <= Param.expr rlim))
  in
  let sub = Codec.make "RSub" (fun v -> v) Codec.[ f_v $ Fun.id ] in
  let f_n = Field.make "n" uint8 in
  let f_items = Field.repeat "items" ~size:(Field.ref f_n) (codec sub) in
  let outer =
    Codec.make "RepOuter"
      (fun n xs -> (n, xs))
      Codec.[ f_n $ fst; f_items $ snd ]
  in
  let v = (UInt8.of_int 3, List.map UInt8.of_int [ 1; 5; 9 ]) in
  let env = Codec.env outer |> Param.bind rlim (UInt8.of_int 100) in
  let n = Codec.size outer v in
  let buf = Bytes.create n in
  Codec.encode ~env outer v buf ~off:0;
  let dn, dxs = decode_ok (Codec.decode ~env outer buf ~off:0) in
  let vn, vxs = v in
  Alcotest.(check bool)
    "roundtrip" true
    (UInt8.equal dn vn && List.equal UInt8.equal dxs vxs)

let test_decode_action_output_only () =
  (* An action that only assigns accepts every value. *)
  let out = Param.output "out_only" uint8 in
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:(Action.on_success [ Action.assign out (Field.ref f_ref) ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "OutOnly" (fun v -> v) [ cf_v ] in
  let env = Codec.env codec in
  let get_v buf off = decode_ok (Codec.decode ~env codec buf ~off) in
  Alcotest.(check int)
    "get 0xFF" 0xFF
    (UInt8.to_int (get_v (Bytes.of_string "\xFF") 0));
  Alcotest.(check int) "output 0xFF" 0xFF (UInt8.to_int (Param.get env out));
  Alcotest.(check int)
    "get 0x00" 0x00
    (UInt8.to_int (get_v (Bytes.of_string "\x00") 0));
  Alcotest.(check int) "output 0x00" 0x00 (UInt8.to_int (Param.get env out))

let test_decode_action_varthen_assign () =
  let out = Param.output "doubled" uint16be in
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:
          (Action.on_success
             [
               Action.var "tmp" Expr.(Field.ref f_ref * int 2);
               Action.assign out (Field.ref (Field.make "tmp" uint8));
             ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "VarAssign" (fun v -> v) [ cf_v ] in
  let env = Codec.env codec in
  let get_v buf off = decode_ok (Codec.decode ~env codec buf ~off) in
  Alcotest.(check int)
    "get value" 21
    (UInt8.to_int (get_v (Bytes.of_string "\x15") 0));
  Alcotest.(check int) "doubled output" 42 (UInt16.to_int (Param.get env out))

let test_decode_action_crossfield_ref () =
  (* The action of [y] reads the earlier field [x]. *)
  let f_x = Field.make "x" uint8 in
  let out = Param.output "sum" uint16be in
  let cf_x = Codec.(f_x $ fun (x, _) -> x) in
  let cf_y =
    Codec.(
      Field.make "y"
        ~action:
          (Action.on_success
             [ Action.assign out Expr.(Field.ref f_x + int 100) ])
        uint8
      $ fun (_, y) -> y)
  in
  let codec = Codec.make "CrossRef" (fun x y -> (x, y)) [ cf_x; cf_y ] in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x0A\x14" in
  let _, y = decode_ok (Codec.decode ~env codec buf ~off:0) in
  Alcotest.(check int) "y value" 0x14 (UInt8.to_int y);
  Alcotest.(check int)
    "cross-field output" 110
    (UInt16.to_int (Param.get env out))

let test_validate_constraint_only () =
  let cf_x =
    Codec.(
      Field.make "x" ~where:(fun x -> Expr.(Field.ref x <= int 10)) uint8
      $ fun v -> v)
  in
  let codec = Codec.make "ConstOnly" (fun v -> v) [ cf_x ] in
  let good = Bytes.of_string "\x05" in
  let bad = Bytes.of_string "\x0B" in
  decode_ok (Result.map ignore (View.check codec good ~off:0));
  expect_constraint_fail (View.check codec bad ~off:0)

let test_validate_where_only () =
  let f_x =
    Field.make "x" uint8 ~where:(fun v -> Expr.(Field.ref v = int 42))
  in
  let cf_x = Codec.(f_x $ fun v -> v) in
  let codec = Codec.make "WhereOnly" (fun v -> v) [ cf_x ] in
  let good = Bytes.of_string "\x2A" in
  let bad = Bytes.of_string "\x00" in
  decode_ok (Result.map ignore (View.check codec good ~off:0));
  expect_constraint_fail (View.check codec bad ~off:0)

(* a field that sizes a later one and sets an output *)

let sized_out = Param.output "sized_out" uint8
let sized_slot = Param.input "sized_slot" uint8
let sized_limit = 9

let sized_sub =
  let f_v =
    Field.make "v" uint8 ~where:(fun v -> Expr.(Field.ref v <= int sized_limit))
  in
  Codec.make "SizedSub" Fun.id Codec.[ f_v $ Fun.id ]

let sized_f_n = Field.make "n" uint8

let sized_n =
  Codec.(
    Field.make "n"
      ~action:
        (Action.on_success [ Action.assign sized_out (Field.ref sized_f_n) ])
      uint8
    $ fun (n, _, _) -> n)

let sized_pad =
  Codec.(
    Field.make "pad" (byte_array ~size:(Field.ref sized_f_n)) $ fun (_, p, _) ->
    p)

let sized_last typ = Codec.(Field.make "s" typ $ fun (_, _, s) -> s)

(* [n] sizes [pad] and sets the output, then a sub-codec with a constraint. *)
let sized_then_sub =
  Codec.make "SizedThenSub"
    (fun n p s -> (n, p, s))
    [ sized_n; sized_pad; sized_last (codec sized_sub) ]

(* The same with a constrained field of the record itself. *)
let sized_then_own =
  let own =
    Codec.(
      Field.make "s"
        ~where:(fun s -> Expr.(Field.ref s <= int sized_limit))
        uint8
      $ fun (_, _, s) -> s)
  in
  Codec.make "SizedThenOwn" (fun n p s -> (n, p, s)) [ sized_n; sized_pad; own ]

let sized_show (n, p, s) =
  Fmt.str "%d %S %d" (UInt8.to_int n) p (UInt8.to_int s)

(* Each decode entry point of [c], paired with the [View.check] of the same
   bytes: at offset 0 with and without an env, at offset 2, as a field of
   another codec, and in a fixed and a param-sized region. *)
let sized_entries name c =
  let field typ = Codec.make (name ^ typ) Fun.id in
  let frame = field "Frame" Codec.[ Field.make "r" (codec c) $ Fun.id ] in
  let region span =
    Codec.[ Field.make "r" (nested_at_most ~size:span (codec c)) $ Fun.id ]
  in
  let fixed = field "Region" (region (int 4)) in
  let sized = field "ParamRegion" (region (Param.expr sized_slot)) in
  let slot () = Codec.env sized |> Param.bind sized_slot (UInt8.of_int 4) in
  fun input ->
    let shifted = Bytes.cat (Bytes.of_string "\xee\xee") input in
    [
      ( "plain",
        (fun () -> Result.map ignore (View.check c input ~off:0)),
        fun () -> Codec.decode c input ~off:0 );
      ( "env",
        (fun () ->
          Result.map ignore (View.check ~env:(Codec.env c) c input ~off:0)),
        fun () -> Codec.decode ~env:(Codec.env c) c input ~off:0 );
      ( "shifted",
        (fun () -> Result.map ignore (View.check c shifted ~off:2)),
        fun () -> Codec.decode c shifted ~off:2 );
      ( "field",
        (fun () -> Result.map ignore (View.check frame input ~off:0)),
        fun () -> Codec.decode frame input ~off:0 );
      ( "field, env",
        (fun () ->
          Result.map ignore
            (View.check ~env:(Codec.env frame) frame input ~off:0)),
        fun () -> Codec.decode ~env:(Codec.env frame) frame input ~off:0 );
      ( "region",
        (fun () -> Result.map ignore (View.check fixed input ~off:0)),
        fun () -> Codec.decode fixed input ~off:0 );
      ( "param region",
        (fun () ->
          Result.map ignore (View.check ~env:(slot ()) sized input ~off:0)),
        fun () -> Codec.decode ~env:(slot ()) sized input ~off:0 );
    ]

let sized_inputs =
  let bytes = [ 0; 1; 2; 5; 0xff ] in
  let ( let* ) l f = List.concat_map f l in
  let* a = bytes in
  let* b = bytes in
  let* c = bytes in
  let* d = bytes in
  [ Bytes.of_string (String.init 4 (fun i -> Char.chr [| a; b; c; d |].(i))) ]

(* No entry point returns a record that breaks a check, and with [exact] each
   accepts exactly what its [View.check] accepts. *)
let check_sized ~exact name c =
  let entries = sized_entries name c in
  List.iter
    (fun input ->
      List.iter
        (fun (entry, validate, decode) ->
          let where = Fmt.str "%s, %s, %S" name entry (Bytes.to_string input) in
          match (validate (), decode ()) with
          | _, Ok ((_, _, s) as v) when UInt8.to_int s > sized_limit ->
              Alcotest.failf "%s: decode returned %s" where (sized_show v)
          | Ok (), Error e when exact ->
              Alcotest.failf "%s: validate accepts, decode fails with %a" where
                Error.pp e
          | Error e, Ok v when exact ->
              Alcotest.failf "%s: decode returned %s, validate fails with %a"
                where (sized_show v) Error.pp e
          | _ -> ())
        (entries input))
    sized_inputs

let test_output_sizes_later_field () =
  let env = Codec.env sized_then_sub in
  let v =
    decode_ok
      (Codec.decode ~env sized_then_sub (Bytes.of_string "\x01\xff\x05") ~off:0)
  in
  Alcotest.(check string)
    "read where it was checked" {|1 "\255" 5|} (sized_show v);
  Alcotest.(check int) "output" 1 (UInt8.to_int (Param.get env sized_out));
  check_sized ~exact:true "SizedThenSub" sized_then_sub;
  check_sized ~exact:true "SizedThenOwn" sized_then_own;
  (* 3D holds an output as a pointer, which no size reads. *)
  Alcotest.(check bool)
    "a size reading an output is refused" true
    (raises_invalid (fun () ->
         Codec.make "SizedByOutput"
           (fun n p s -> (n, p, s))
           [
             sized_n;
             Codec.(
               Field.make "pad" (byte_array ~size:(Param.expr sized_out))
               $ fun (_, p, _) -> p);
             sized_last uint8;
           ]))

let test_decode_two_envs_same_field () =
  let out = Param.output "out_two" uint8 in
  let f_ref = Field.make "v" uint8 in
  let cf_v =
    Codec.(
      Field.make "v"
        ~action:(Action.on_success [ Action.assign out (Field.ref f_ref) ])
        uint8
      $ fun v -> v)
  in
  let codec = Codec.make "TwoEnvs" (fun v -> v) [ cf_v ] in
  let env1 = Codec.env codec in
  let env2 = Codec.env codec in
  let get env buf = ignore (decode_ok (Codec.decode ~env codec buf ~off:0)) in
  (* Each decode writes its outputs to its own env. *)
  get env1 (Bytes.of_string "\xAA");
  get env2 (Bytes.of_string "\xBB");
  Alcotest.(check int) "env1" 0xAA (UInt8.to_int (Param.get env1 out));
  Alcotest.(check int) "env2" 0xBB (UInt8.to_int (Param.get env2 out))

let test_encode_shared_bitfield () =
  (* With the default [Msb_first], the first-declared field [a] is the top
     nibble. *)
  let f_a = Field.make "a" (bits ~width:4 U8) in
  let cf_a = Codec.(f_a $ fun a -> a) in
  let codec1 =
    let open Codec in
    make "EncBf1"
      (fun a _b -> a)
      [ cf_a; (Field.make "b" (bits ~width:4 U8) $ fun _ -> 0) ]
  in
  let _codec2 =
    let open Codec in
    make "EncBf2"
      (fun _b a -> a)
      [ (Field.make "b" (bits ~width:4 U8) $ fun _ -> 0); cf_a ]
  in
  let buf = Bytes.make 1 '\x00' in
  Codec.encode codec1 0xA buf ~off:0;
  Alcotest.(check int) "top nibble (MSB-first)" 0xA0 (Bytes.get_uint8 buf 0)

(* same bound field in two codecs *)

let test_same_field_two_codecs () =
  (* One field, at offset 0 in [codec1] and at offset 2 in [codec2], is read
     at its own offset by each. *)
  let f_x = Field.make "x" uint16be in
  let cf_x = Codec.(f_x $ fun x -> x) in
  let codec1 =
    let open Codec in
    make "TwoCodec1"
      (fun x _y -> x)
      [ cf_x; (Field.make "y" uint16be $ fun _ -> UInt16.zero) ]
  in
  let codec2 =
    let open Codec in
    make "TwoCodec2"
      (fun _pad x -> x)
      [ (Field.make "pad" uint16be $ fun _ -> UInt16.zero); cf_x ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0xAAAA;
  Bytes.set_uint16_be buf 2 0xBBBB;
  Alcotest.(check int)
    "codec1 get x" 0xAAAA
    (UInt16.to_int ((reader codec1 cf_x) buf 0));
  Alcotest.(check int)
    "codec2 get x" 0xBBBB
    (UInt16.to_int ((reader codec2 cf_x) buf 0))

let test_samefield_twocodecs_set () =
  let f_v = Field.make "v" uint8 in
  let cf_v = Codec.(f_v $ fun v -> v) in
  let codec1 =
    let open Codec in
    make "SetTwo1"
      (fun v _pad -> v)
      [ cf_v; (Field.make "pad" uint8 $ fun _ -> UInt8.of_int 0) ]
  in
  let codec2 =
    let open Codec in
    make "SetTwo2"
      (fun _pad v -> v)
      [ (Field.make "pad" uint8 $ fun _ -> UInt8.of_int 0); cf_v ]
  in
  let buf = Bytes.make 2 '\x00' in
  let set c buf x = setter c cf_v buf 0 x in
  set codec1 buf (UInt8.of_int 0xAA);
  Alcotest.(check int) "codec1 set -> byte 0" 0xAA (Bytes.get_uint8 buf 0);
  Alcotest.(check int)
    "codec1 set -> byte 1 untouched" 0 (Bytes.get_uint8 buf 1);
  Bytes.fill buf 0 2 '\x00';
  set codec2 buf (UInt8.of_int 0xBB);
  Alcotest.(check int)
    "codec2 set -> byte 0 untouched" 0 (Bytes.get_uint8 buf 0);
  Alcotest.(check int) "codec2 set -> byte 1" 0xBB (Bytes.get_uint8 buf 1)

let test_samefield_twocodecs_decode () =
  (* Building a second codec on the same field leaves the first codec's decode
     at its own offset. *)
  let f_x = Field.make "x" uint16be in
  let cf_x = Codec.(f_x $ fun x -> x) in
  let codec1 =
    let open Codec in
    make "DecTwo1"
      (fun x _y -> x)
      [ cf_x; (Field.make "y" uint16be $ fun _ -> UInt16.zero) ]
  in
  let _codec2 =
    let open Codec in
    make "DecTwo2"
      (fun _pad x -> x)
      [ (Field.make "pad" uint16be $ fun _ -> UInt16.zero); cf_x ]
  in
  let buf = Bytes.create 4 in
  Bytes.set_uint16_be buf 0 0x1234;
  Bytes.set_uint16_be buf 2 0x5678;
  match Codec.decode codec1 buf ~off:0 with
  | Ok v -> Alcotest.(check int) "decoded x" 0x1234 (UInt16.to_int v)
  | Error e -> Alcotest.failf "%a" Error.pp e

let test_samefield_twocodecs_encode () =
  (* Building a second codec on the same field leaves the first codec's encode
     at its own offset. *)
  let f_v = Field.make "v" uint8 in
  let cf_v = Codec.(f_v $ fun v -> v) in
  let codec1 =
    let open Codec in
    make "EncTwo1"
      (fun v _pad -> v)
      [ cf_v; (Field.make "pad" uint8 $ fun _ -> UInt8.of_int 0) ]
  in
  let _codec2 =
    let open Codec in
    make "EncTwo2"
      (fun _pad v -> v)
      [ (Field.make "pad" uint8 $ fun _ -> UInt8.of_int 0); cf_v ]
  in
  let buf = Bytes.make 2 '\x00' in
  Codec.encode codec1 (UInt8.of_int 0xAA) buf ~off:0;
  Alcotest.(check int) "byte 0" 0xAA (Bytes.get_uint8 buf 0);
  Alcotest.(check int) "byte 1" 0x00 (Bytes.get_uint8 buf 1)

let test_same_bitfield_two_codecs () =
  (* With the default [Msb_first], [a] is the top nibble of [codec1] and the
     bottom nibble of [codec2]. *)
  let f_a = Field.make "a" (bits ~width:4 U8) in
  let cf_a = Codec.(f_a $ fun a -> a) in
  let codec1 =
    let open Codec in
    make "BfTwo1"
      (fun a _b -> a)
      [ cf_a; (Field.make "b" (bits ~width:4 U8) $ fun _ -> 0) ]
  in
  let codec2 =
    let open Codec in
    make "BfTwo2"
      (fun _b a -> a)
      [ (Field.make "b" (bits ~width:4 U8) $ fun _ -> 0); cf_a ]
  in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0xA3;
  Alcotest.(check int) "codec1 get a (top)" 0xA ((reader codec1 cf_a) buf 0);
  Alcotest.(check int) "codec2 get a (bottom)" 3 ((reader codec2 cf_a) buf 0)

let test_samefield_reader_before_secondseal () =
  (* A reader built before a second codec takes the same field keeps reading
     at its own codec's offset. *)
  let f_x = Field.make "x" uint8 in
  let cf_x = Codec.(f_x $ fun x -> x) in
  let codec1 =
    let open Codec in
    make "ReadTwo1"
      (fun x _y -> x)
      [ cf_x; (Field.make "y" uint8 $ fun _ -> UInt8.of_int 0) ]
  in
  let get_x_1 = reader codec1 cf_x in
  let _codec2 =
    let open Codec in
    make "ReadTwo2"
      (fun _pad x -> x)
      [ (Field.make "pad" uint8 $ fun _ -> UInt8.of_int 0); cf_x ]
  in
  let buf = Bytes.create 2 in
  Bytes.set_uint8 buf 0 0xAA;
  Bytes.set_uint8 buf 1 0xBB;
  Alcotest.(check int)
    "reader before second seal" 0xAA
    (UInt8.to_int (get_x_1 buf 0))

let suite =
  ( "codec_action",
    [
      Alcotest.test_case "action: fires on decode_env" `Quick
        test_action_fires_decode_env;
      Alcotest.test_case "action: fires on check" `Quick
        test_action_fires_on_check;
      Alcotest.test_case "action: validate does not write back" `Quick
        test_action_validate_does_not_writeback;
      Alcotest.test_case "action: read a field without an action" `Quick
        test_get_noaction;
      Alcotest.test_case "action: abort on check" `Quick
        test_check_action_abort_field;
      Alcotest.test_case "action: no action ignores env" `Quick
        test_get_noaction_ignores_env;
      Alcotest.test_case "action: abort placed at its field" `Quick
        test_abort_placed_at_field;
      Alcotest.test_case "action: with input param" `Quick
        test_check_action_with_inputparam;
      Alcotest.test_case "action: input param needs an env" `Quick
        test_check_action_inputparam_noenv;
      Alcotest.test_case "embed: param-sized sub-codec forwards param" `Quick
        test_embed_param_sized;
      Alcotest.test_case "check: fixed embedded codec preserves param env"
        `Quick test_check_embed_param_fixed;
      Alcotest.test_case "embed: param sub-codec requires env" `Quick
        test_embed_param_requires_env;
      Alcotest.test_case "embed: sub-codec where enforced" `Quick
        test_embed_where_enforced;
      Alcotest.test_case "embed: output parameter forwarded" `Quick
        test_embed_output_param;
      Alcotest.test_case "embed: param forwarded through repeat" `Quick
        test_embed_param_repeat;
      Alcotest.test_case "action: an output holds a 64-bit value" `Quick
        test_output_wide;
      Alcotest.test_case "action: output only" `Quick
        test_decode_action_output_only;
      Alcotest.test_case "action: var then assign" `Quick
        test_decode_action_varthen_assign;
      Alcotest.test_case "action: cross-field ref" `Quick
        test_decode_action_crossfield_ref;
      Alcotest.test_case "validate: constraint only" `Quick
        test_validate_constraint_only;
      Alcotest.test_case "validate: where only" `Quick test_validate_where_only;
      Alcotest.test_case "action: a field sizes a later one and sets an output"
        `Quick test_output_sizes_later_field;
      Alcotest.test_case "action: two envs on one field" `Quick
        test_decode_two_envs_same_field;
      Alcotest.test_case "shared: encode bitfield" `Quick
        test_encode_shared_bitfield;
      Alcotest.test_case "shared: same field two codecs get" `Quick
        test_same_field_two_codecs;
      Alcotest.test_case "shared: same field two codecs set" `Quick
        test_samefield_twocodecs_set;
      Alcotest.test_case "shared: same field two codecs decode" `Quick
        test_samefield_twocodecs_decode;
      Alcotest.test_case "shared: same field two codecs encode" `Quick
        test_samefield_twocodecs_encode;
      Alcotest.test_case "shared: same bitfield two codecs" `Quick
        test_same_bitfield_two_codecs;
      Alcotest.test_case "shared: reader before second seal" `Quick
        test_samefield_reader_before_secondseal;
    ] )
