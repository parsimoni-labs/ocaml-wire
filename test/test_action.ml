open Wire
open Test_helpers

type xy = { x : UInt8.t; y : UInt8.t }
type bits_xy = { bx : int; by : int }

(* Assign *)

let test_assign_propagates () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "AssignProp"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x0A\x14" in
  let r = decode_ok (Codec.decode ~env codec buf ~off:0) in
  Alcotest.(check int) "x" 10 (UInt8.to_int r.x);
  Alcotest.(check int) "out" 10 (UInt8.to_int (Param.get env out))

let test_assign_propagates_fail () =
  (* A constraint cannot read an output param: 3D holds it as a pointer. *)
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         let open Codec in
         make "AssignPropFail"
           (fun x y -> { x; y })
           [
             ( Field.make "x"
                 ~action:
                   (Action.on_success [ Action.assign out (Field.ref f_x) ])
                 uint8
             $ fun r -> r.x );
             ( Field.make "y"
                 ~where:(fun _ ->
                   Expr.(Param.expr out + Field.ref f_y <= int 10))
                 uint8
             $ fun r -> r.y );
           ]))

let test_assign_expr () =
  let out = Param.output "out" uint16be in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "AssignExpr"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [ Action.assign out Expr.(Field.ref f_x + int 1) ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 43 (UInt16.to_int (Param.get env out))

(* Return *)

let test_return_true () =
  let codec =
    let open Codec in
    make "RetTrue" Fun.id
      [
        Field.make "x"
          ~action:(Action.on_success [ Action.return_bool (Expr.bool true) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  ignore (decode_ok (Codec.decode codec buf ~off:0))

let test_return_false () =
  let codec =
    let open Codec in
    make "RetFalse" Fun.id
      [
        Field.make "x"
          ~action:(Action.on_success [ Action.return_bool (Expr.bool false) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

let test_return_bool_expr () =
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "RetExprOk" Fun.id
      [
        Field.make "x"
          ~action:
            (Action.on_success
               [ Action.return_bool Expr.(Field.ref f_x > int 10) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x2A" in
  ignore (decode_ok (Codec.decode codec buf ~off:0))

let test_return_bool_expr_fail () =
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "RetExprFail" Fun.id
      [
        Field.make "x"
          ~action:
            (Action.on_success
               [ Action.return_bool Expr.(Field.ref f_x > int 10) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x05" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

(* Abort *)

let test_abort () =
  let codec =
    let open Codec in
    make "AbortTest" Fun.id
      [
        Field.make "x" ~action:(Action.on_success [ Action.abort ]) uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

(* Var *)

let test_var_local () =
  let out = Param.output "out" uint16be in
  let f_x = Field.make "x" uint8 in
  let f_tmp = Field.make "tmp" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "VarLocal"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [
                   Action.var "tmp" Expr.(Field.ref f_x * int 2);
                   Action.assign out (Field.ref f_tmp);
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 84 (UInt16.to_int (Param.get env out))

(* If *)

let check_if_gate label ~threshold ~input ~expected =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make label
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [
                   Action.assign out (int 0);
                   Action.if_
                     Expr.(Field.ref f_x > int threshold)
                     [ Action.assign out (int 1) ];
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  ignore (decode_ok (Codec.decode ~env codec (Bytes.of_string input) ~off:0));
  Alcotest.(check int) "out" expected (UInt8.to_int (Param.get env out))

let test_if_true_branch () =
  check_if_gate "IfTrue" ~threshold:0 ~input:"\x2A\x00" ~expected:1

let test_if_false_branch () =
  check_if_gate "IfFalse" ~threshold:100 ~input:"\x05\x00" ~expected:0

let test_if_else () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "IfElse"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [
                   Action.if_
                     Expr.(Field.ref f_x = int 0)
                     [ Action.assign out (int 10) ]
                     ~else_:[ Action.assign out (int 20) ];
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x01\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 20 (UInt8.to_int (Param.get env out))

let test_if_abort_in_else () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "IfAbort" Fun.id
      [
        Field.make "x"
          ~action:
            (Action.on_success
               [
                 Action.if_
                   Expr.(Field.ref f_x > int 0)
                   [ Action.assign out (Field.ref f_x) ]
                   ~else_:[ Action.abort ];
               ])
          uint8
        $ Fun.id;
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x00" in
  expect_constraint_fail (Codec.decode ~env codec buf ~off:0)

let test_if_nested () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "IfNested"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [
                   Action.assign out (int 0);
                   Action.if_
                     Expr.(Field.ref f_x > int 0)
                     [
                       Action.if_
                         Expr.(Field.ref f_x < int 100)
                         [ Action.assign out (int 1) ]
                         ~else_:[ Action.assign out (int 2) ];
                     ];
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x32\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 1 (UInt8.to_int (Param.get env out))

(* On_act vs On_success *)

let test_on_act () =
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "OnAct" Fun.id
      [
        Field.make "x"
          ~action:
            (Action.on_act [ Action.return_bool Expr.(Field.ref f_x = int 42) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x2A" in
  ignore (decode_ok (Codec.decode codec buf ~off:0));
  let buf_bad = Bytes.of_string "\x00" in
  expect_constraint_fail (Codec.decode codec buf_bad ~off:0)

(* Multiple statements sequencing *)

let test_stmt_sequencing () =
  let out = Param.output "out" uint16be in
  let f_x = Field.make "x" uint8 in
  let f_a = Field.make "a" uint8 in
  let f_b = Field.make "b" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "Sequence"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success
                 [
                   Action.var "a" (Field.ref f_x);
                   Action.var "b" Expr.(Field.ref f_a + int 1);
                   Action.assign out Expr.(Field.ref f_b * int 2);
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 86 (UInt16.to_int (Param.get env out))

let test_return_short_circuits () =
  let codec =
    let open Codec in
    make "ShortCircuit" Fun.id
      [
        Field.make "x"
          ~action:
            (Action.on_success
               [ Action.return_bool (Expr.bool true); Action.abort ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  ignore (decode_ok (Codec.decode codec buf ~off:0))

let test_abort_short_circuits () =
  let out = Param.output "out" uint8 in
  let f_y = Field.make "y" uint8 in
  let codec =
    let open Codec in
    make "AbortShort"
      (fun x y -> { x; y })
      [
        ( Field.make "x"
            ~action:
              (Action.on_success [ Action.abort; Action.assign out (int 1) ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x42\x00" in
  expect_constraint_fail (Codec.decode ~env codec buf ~off:0)

(* Empty action *)

let test_empty_action () =
  let codec =
    let open Codec in
    make "Empty" Fun.id
      [ Field.make "x" ~action:(Action.on_success []) uint8 $ Fun.id ]
  in
  let buf = Bytes.of_string "\x42" in
  ignore (decode_ok (Codec.decode codec buf ~off:0))

(* Action on bitfield *)

let test_action_on_bitfield () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "BFAction"
      (fun bx by -> { bx; by })
      [
        ( Field.make "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            (bits ~width:4 U8)
        $ fun r -> r.bx );
        (Field.make "y" (bits ~width:4 U8) $ fun r -> r.by);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\xAB" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  let out_val = UInt8.to_int (Param.get env out) in
  Alcotest.(check bool) "out <= 15" true (out_val <= 15)

(* Encode *)

let test_encode_output_no_env () =
  (* Encoding never reads an output param, so it needs no env. *)
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let codec =
    let open Codec in
    make "EncOut"
      (fun x -> x)
      [
        ( Field.make "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun x -> x );
      ]
  in
  let seven = UInt8.of_int 7 in
  let buf = Bytes.create (Codec.size codec seven) in
  Codec.encode codec seven buf ~off:0;
  Alcotest.(check int) "encoded byte" 7 (Bytes.get_uint8 buf 0);
  let env = Codec.env codec in
  Alcotest.(check int)
    "decoded" 7
    (UInt8.to_int (decode_ok (Codec.decode ~env codec buf ~off:0)));
  Alcotest.(check int) "out" 7 (UInt8.to_int (Param.get env out))

let test_encode_embedded_output_no_env () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let inner =
    let open Codec in
    make "EncOutInner"
      (fun x -> x)
      [
        ( Field.make "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun x -> x );
      ]
  in
  let outer =
    let open Codec in
    make "EncOutOuter"
      (fun i -> i)
      [ (Field.make "inner" (codec inner) $ fun i -> i) ]
  in
  let seven = UInt8.of_int 7 in
  let buf = Bytes.create (Codec.size outer seven) in
  Codec.encode outer seven buf ~off:0;
  Alcotest.(check int) "encoded byte" 7 (Bytes.get_uint8 buf 0)

(* The allocating encoders run the field actions over the bytes they wrote;
   [Codec.encode] into a buffer does not. *)
let test_allocating_encode_runs_actions () =
  let codec =
    let open Codec in
    make "AllocAction" Fun.id
      [
        Field.make "x" ~action:(Action.on_success [ Action.abort ]) uint8
        $ Fun.id;
      ]
  in
  let value = UInt8.of_int 7 in
  let buf = Bytes.create 1 in
  Codec.encode codec value buf ~off:0;
  Alcotest.(check int)
    "buffer encode remains action-free" 7 (Bytes.get_uint8 buf 0);
  let rejects name f =
    match f () with
    | _ -> Alcotest.failf "%s: expected Invalid_argument" name
    | exception Invalid_argument _ -> ()
  in
  rejects "Codec.to_bytes" (fun () -> Codec.to_bytes codec value);
  rejects "Codec.to_string" (fun () -> Codec.to_string codec value)

let test_allocating_encode_returns_fresh_storage () =
  let codec =
    Codec.make "AllocBytes" Fun.id Codec.[ Field.make "x" uint8 $ Fun.id ]
  in
  let value = UInt8.of_int 0x42 in
  let bytes = Codec.to_bytes codec value in
  let other_bytes = Codec.to_bytes codec value in
  let string = Codec.to_string codec value in
  Alcotest.(check string) "bytes" "\x42" (Bytes.to_string bytes);
  Alcotest.(check string) "other bytes" "\x42" (Bytes.to_string other_bytes);
  Alcotest.(check string) "string" "\x42" string;
  Bytes.set_uint8 bytes 0 0x24;
  Alcotest.(check string)
    "allocations do not alias" "\x42"
    (Bytes.to_string other_bytes)

(* Suite *)

let suite =
  ( "action",
    [
      (* assign *)
      Alcotest.test_case "assign propagates to later field" `Quick
        test_assign_propagates;
      Alcotest.test_case "a constraint reading an output is refused" `Quick
        test_assign_propagates_fail;
      Alcotest.test_case "assign with expression" `Quick test_assign_expr;
      (* return *)
      Alcotest.test_case "return true" `Quick test_return_true;
      Alcotest.test_case "return false" `Quick test_return_false;
      Alcotest.test_case "return bool expr (pass)" `Quick test_return_bool_expr;
      Alcotest.test_case "return bool expr (fail)" `Quick
        test_return_bool_expr_fail;
      (* abort *)
      Alcotest.test_case "abort" `Quick test_abort;
      (* var *)
      Alcotest.test_case "var local binding" `Quick test_var_local;
      (* if *)
      Alcotest.test_case "if true branch" `Quick test_if_true_branch;
      Alcotest.test_case "if false (no else)" `Quick test_if_false_branch;
      Alcotest.test_case "if/else" `Quick test_if_else;
      Alcotest.test_case "if/else abort" `Quick test_if_abort_in_else;
      Alcotest.test_case "if nested" `Quick test_if_nested;
      (* on_act *)
      Alcotest.test_case "on_act" `Quick test_on_act;
      (* sequencing *)
      Alcotest.test_case "stmt sequencing" `Quick test_stmt_sequencing;
      Alcotest.test_case "return short-circuits" `Quick
        test_return_short_circuits;
      Alcotest.test_case "abort short-circuits" `Quick test_abort_short_circuits;
      (* edge cases *)
      Alcotest.test_case "empty action" `Quick test_empty_action;
      Alcotest.test_case "action on bitfield" `Quick test_action_on_bitfield;
      (* encode *)
      Alcotest.test_case "encode output param without env" `Quick
        test_encode_output_no_env;
      Alcotest.test_case "encode embedded output param without env" `Quick
        test_encode_embedded_output_no_env;
      Alcotest.test_case "allocating encode runs actions" `Quick
        test_allocating_encode_runs_actions;
      Alcotest.test_case "allocating encode returns fresh storage" `Quick
        test_allocating_encode_returns_fresh_storage;
    ] )
