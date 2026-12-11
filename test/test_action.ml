(* Tests for Action module: runtime execution during struct parsing.

   Actions execute after a field is successfully parsed. The semantics follow
   EverParse 3D:
   - Assign: bind a name in the context (visible to later fields/actions)
   - Return true: validation succeeds, parsing continues
   - Return false: validation fails (Constraint_failed)
   - Abort: validation fails (Constraint_failed)
   - Var: local variable binding (same as Assign for OCaml-side execution)
   - If: conditional execution *)

open Wire
open Test_helpers

(* Record type for two-field codecs *)
type xy = { x : UInt8.t; y : UInt8.t }

(* A [bits ~width] slice stays in a plain [int], so the bitfield case gets its
   own record rather than borrowing the whole-byte one. *)
type bits_xy = { bx : int; by : int }

(* -- Assign -- *)

let test_assign_propagates () =
  (* Field "x" is parsed, action assigns x to "out". After decode, out = x. *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "AssignProp"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  (* x=10, y=20 => out=10 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x0A\x14" in
  let r = decode_ok (Codec.decode ~env codec buf ~off:0) in
  Alcotest.(check int) "x" 10 (UInt8.to_int r.x);
  Alcotest.(check int) "out" 10 (UInt8.to_int (Param.get env out))

let test_assign_propagates_fail () =
  (* A later constraint reading the output [x] set: 3D holds an output as a
     pointer, which no constraint reads, so the codec is refused. *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  Alcotest.(check bool)
    "refused" true
    (raises_invalid (fun () ->
         let open Codec in
         v "AssignPropFail"
           (fun x y -> { x; y })
           [
             ( Field.v "x"
                 ~action:
                   (Action.on_success [ Action.assign out (Field.ref f_x) ])
                 uint8
             $ fun r -> r.x );
             ( Field.v "y"
                 ~where:(fun _ ->
                   Expr.(Param.expr out + Field.ref f_y <= int 10))
                 uint8
             $ fun r -> r.y );
           ]))

let test_assign_expr () =
  (* Action assigns computed expression: out = x + 1 *)
  let out = Param.output "out" uint16be in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "AssignExpr"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
            ~action:
              (Action.on_success
                 [ Action.assign out Expr.(Field.ref f_x + int 1) ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  (* x=42 => out=43 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 43 (UInt16.to_int (Param.get env out))

(* -- Return -- *)

let test_return_true () =
  let codec =
    let open Codec in
    v "RetTrue" Fun.id
      [
        Field.v "x"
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
    v "RetFalse" Fun.id
      [
        Field.v "x"
          ~action:(Action.on_success [ Action.return_bool (Expr.bool false) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

let test_return_bool_expr () =
  (* return (x > 10): succeeds when x=42 *)
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "RetExprOk" Fun.id
      [
        Field.v "x"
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
  (* return (x > 10): fails when x=5 *)
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "RetExprFail" Fun.id
      [
        Field.v "x"
          ~action:
            (Action.on_success
               [ Action.return_bool Expr.(Field.ref f_x > int 10) ])
          uint8
        $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x05" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

(* -- Abort -- *)

let test_abort () =
  let codec =
    let open Codec in
    v "AbortTest" Fun.id
      [
        Field.v "x" ~action:(Action.on_success [ Action.abort ]) uint8 $ Fun.id;
      ]
  in
  let buf = Bytes.of_string "\x42" in
  expect_constraint_fail (Codec.decode codec buf ~off:0)

(* -- Var -- *)

let test_var_local () =
  (* var tmp = x * 2; assign out = tmp; check out after decode *)
  let out = Param.output "out" uint16be in
  let f_x = Field.v "x" uint8 in
  let f_tmp = Field.v "tmp" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "VarLocal"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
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
  (* x=42 => tmp=84, out=84 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 84 (UInt16.to_int (Param.get env out))

(* -- If -- *)

(* [if (x > threshold) { out = 1 }], out starting at 0: same codec, the
   branch is taken or not depending on the input byte. *)
let check_if_gate label ~threshold ~input ~expected =
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v label
      (fun x y -> { x; y })
      [
        ( Field.v "x"
            ~action:
              (Action.on_success
                 [
                   Action.assign out (int 0);
                   Action.if_
                     Expr.(Field.ref f_x > int threshold)
                     [ Action.assign out (int 1) ]
                     None;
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
  (* if (x = 0) { out = 10 } else { out = 20 } *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "IfElse"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
            ~action:
              (Action.on_success
                 [
                   Action.if_
                     Expr.(Field.ref f_x = int 0)
                     [ Action.assign out (int 10) ]
                     (Some [ Action.assign out (int 20) ]);
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  (* x=1 => else branch => out=20 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x01\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 20 (UInt8.to_int (Param.get env out))

let test_if_abort_in_else () =
  (* if (x > 0) { out = x } else { abort } *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "IfAbort" Fun.id
      [
        Field.v "x"
          ~action:
            (Action.on_success
               [
                 Action.if_
                   Expr.(Field.ref f_x > int 0)
                   [ Action.assign out (Field.ref f_x) ]
                   (Some [ Action.abort ]);
               ])
          uint8
        $ Fun.id;
      ]
  in
  (* x=0 => else branch => abort *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x00" in
  expect_constraint_fail (Codec.decode ~env codec buf ~off:0)

let test_if_nested () =
  (* if (x > 0) { if (x < 100) { out = 1 } else { out = 2 } } *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "IfNested"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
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
                         (Some [ Action.assign out (int 2) ]);
                     ]
                     None;
                 ])
            uint8
        $ fun r -> r.x );
        (f_y $ fun r -> r.y);
      ]
  in
  (* x=50: 50>0 => true, 50<100 => true, out=1 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x32\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 1 (UInt8.to_int (Param.get env out))

(* -- On_act vs On_success -- *)

let test_on_act () =
  (* on_act should execute identically to on_success *)
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "OnAct" Fun.id
      [
        Field.v "x"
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

(* -- Multiple statements sequencing -- *)

let test_stmt_sequencing () =
  (* var a = x; var b = a + 1; assign out = b * 2 *)
  let out = Param.output "out" uint16be in
  let f_x = Field.v "x" uint8 in
  let f_a = Field.v "a" uint8 in
  let f_b = Field.v "b" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "Sequence"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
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
  (* x=42 => a=42, b=43, out=86 *)
  let env = Codec.env codec in
  let buf = Bytes.of_string "\x2A\x00" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  Alcotest.(check int) "out" 86 (UInt16.to_int (Param.get env out))

let test_return_short_circuits () =
  (* return true; abort => should succeed (abort never reached) *)
  let codec =
    let open Codec in
    v "ShortCircuit" Fun.id
      [
        Field.v "x"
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
  (* abort; assign out = 1 => should fail (assign never reached) *)
  let out = Param.output "out" uint8 in
  let f_y = Field.v "y" uint8 in
  let codec =
    let open Codec in
    v "AbortShort"
      (fun x y -> { x; y })
      [
        ( Field.v "x"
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

(* -- Empty action -- *)

let test_empty_action () =
  let codec =
    let open Codec in
    v "Empty" Fun.id
      [ Field.v "x" ~action:(Action.on_success []) uint8 $ Fun.id ]
  in
  let buf = Bytes.of_string "\x42" in
  ignore (decode_ok (Codec.decode codec buf ~off:0))

(* -- Action on bitfield -- *)

let test_action_on_bitfield () =
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "BFAction"
      (fun bx by -> { bx; by })
      [
        ( Field.v "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            (bits ~width:4 U8)
        $ fun r -> r.bx );
        (Field.v "y" (bits ~width:4 U8) $ fun r -> r.by);
      ]
  in
  let env = Codec.env codec in
  let buf = Bytes.of_string "\xAB" in
  ignore (decode_ok (Codec.decode ~env codec buf ~off:0));
  let out_val = UInt8.to_int (Param.get env out) in
  Alcotest.(check bool) "out <= 15" true (out_val <= 15)

(* -- Encode -- *)

let test_encode_output_no_env () =
  (* A codec whose only param is a decode-side output encodes without an env:
     encode never reads output params, so demanding one was spurious. Before
     the fix [Codec.encode] raised Invalid_argument here. *)
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let codec =
    let open Codec in
    v "EncOut"
      (fun x -> x)
      [
        ( Field.v "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun x -> x );
      ]
  in
  let seven = UInt8.v 7 in
  let buf = Bytes.create (Codec.size codec seven) in
  Codec.encode codec seven buf ~off:0;
  Alcotest.(check int) "encoded byte" 7 (Bytes.get_uint8 buf 0);
  let env = Codec.env codec in
  Alcotest.(check int)
    "decoded" 7
    (UInt8.to_int (decode_ok (Codec.decode ~env codec buf ~off:0)));
  Alcotest.(check int) "out" 7 (UInt8.to_int (Param.get env out))

(* An embedded output-param sub-codec encodes from the parent without an env,
   too: the parent forwards no env and the sub-codec needs none. *)
let test_encode_embedded_output_no_env () =
  let out = Param.output "out" uint8 in
  let f_x = Field.v "x" uint8 in
  let inner =
    let open Codec in
    v "EncOutInner"
      (fun x -> x)
      [
        ( Field.v "x"
            ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
            uint8
        $ fun x -> x );
      ]
  in
  let outer =
    let open Codec in
    v "EncOutOuter"
      (fun i -> i)
      [ (Field.v "inner" (codec inner) $ fun i -> i) ]
  in
  let seven = UInt8.v 7 in
  let buf = Bytes.create (Codec.size outer seven) in
  Codec.encode outer seven buf ~off:0;
  Alcotest.(check int) "encoded byte" 7 (Bytes.get_uint8 buf 0)

(* The allocating encoders are the safe whole-record boundary: unlike the
   buffer-level [encode], they run field actions over the bytes they produced.
   This is the distinction that lets a caller replace an easy-to-forget
   [encode; validate] pair with one operation. *)
let test_allocating_encode_runs_actions () =
  let codec =
    let open Codec in
    v "AllocAction" Fun.id
      [
        Field.v "x" ~action:(Action.on_success [ Action.abort ]) uint8 $ Fun.id;
      ]
  in
  let value = UInt8.v 7 in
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
    Codec.v "AllocBytes" Fun.id Codec.[ Field.v "x" uint8 $ Fun.id ]
  in
  let value = UInt8.v 0x42 in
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

(* -- Suite -- *)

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
