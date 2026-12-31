open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

(* Param.input / Param.output / Param.decl *)

let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s
let err_parse fmt = Fmt.kstr (fun message -> Error message) fmt

let string_error = function
  | Ok value -> Ok value
  | Error error -> err_parse "%a" Error.pp error

let render_param_3d p =
  to_3d
    (module_
       [ typedef (param_struct "T" [ Param.decl p ] [ field "x" uint8 ]) ])

let test_input_spec () =
  let output = render_param_3d (Param.input "limit" uint8) in
  Alcotest.(check bool)
    "contains UINT8 limit" true
    (contains ~sub:"UINT8 limit" output);
  Alcotest.(check bool) "not mutable" false (contains ~sub:"mutable" output)

let test_output_spec () =
  let output = render_param_3d (Param.output "out" uint16be) in
  Alcotest.(check bool) "contains mutable" true (contains ~sub:"mutable" output);
  Alcotest.(check bool) "contains out" true (contains ~sub:"out" output)

(* Param.bind / Param.get / Param.env *)

let test_input_binding () =
  let p = Param.input "limit" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x" ~where:(fun _ -> Expr.(Field.ref f_x <= Param.expr p)) uint8
  in
  let c =
    Codec.make "InputBinding" (fun x -> x) Codec.[ (cf_x $ fun r -> r) ]
  in
  let env = Codec.env c |> Param.bind p (UInt8.of_int 42) in
  Alcotest.(check int) "value" 42 (UInt8.to_int (Param.get env p))

let test_foreign_binding () =
  let p = Param.input "limit" uint8 in
  let stray = Param.input "stray" uint8 in
  let f_x =
    Field.make "x" uint8 ~where:(fun x -> Expr.(Field.ref x <= Param.expr p))
  in
  let c =
    Codec.make "ForeignBinding" (fun x -> x) Codec.[ (f_x $ fun r -> r) ]
  in
  let env = Codec.env c in
  Alcotest.check_raises "bind"
    (Invalid_argument
       "Param.bind: parameter \"stray\" does not belong to this environment")
    (fun () -> ignore (Param.bind stray (UInt8.of_int 1) env));
  Alcotest.check_raises "get"
    (Invalid_argument
       "Param.get: parameter \"stray\" does not belong to this environment")
    (fun () -> ignore (Param.get env stray))

let test_pp_unbound () =
  let p = Param.input "len" uint8 in
  let f = Field.make "data" (byte_array ~size:(Param.expr p)) in
  let c = Codec.make "Sized" (fun d -> d) Codec.[ (f $ fun d -> d) ] in
  let printed = Fmt.str "%a" (Codec.pp c) "ab" in
  if not (contains ~sub:"Sized {" printed && contains ~sub:"<" printed) then
    Alcotest.failf "Codec.pp printed %S" printed

let test_wide_input_binding_error () =
  let p = Param.input "wide_limit" uint32 in
  let f_x =
    Field.make "x" uint8 ~where:(fun x -> Expr.(Field.ref x <= Param.expr p))
  in
  let c = Codec.make "WideInputBinding" (fun x -> x) Codec.[ f_x $ Fun.id ] in
  let high = Wire.Private.UInt32.be (Bytes.of_string "\x80\x00\x00\x00") 0 in
  if Sys.int_size > 32 then begin
    let env = Codec.env c |> Param.bind p high in
    Alcotest.(check int32)
      "wide value" Int32.min_int
      (Wire.Private.UInt32.to_int32 (Param.get env p))
  end
  else
    match Param.bind p high (Codec.env c) with
    | _ -> Alcotest.fail "expected an unfittable parameter error"
    | exception Invalid_argument msg ->
        Alcotest.(check bool)
          "names the parameter" true
          (contains ~sub:"wide_limit" msg)

let test_int64_input_binding_range () =
  let check typ values =
    let p = Param.input "wide_limit" typ in
    let field =
      Field.make "value" uint8 ~where:(fun _ -> Expr.(Param.expr p >= int 0))
    in
    let codec = Codec.make "WideLimit" Fun.id Codec.[ field $ Fun.id ] in
    List.iter
      (fun (value, expected) ->
        match expected with
        | true ->
            let env = Codec.env codec |> Param.bind p value in
            Alcotest.(check bool)
              "parameter roundtrip" true
              (Param.get env p = value)
        | false -> (
            match Param.bind p value (Codec.env codec) with
            | _ -> Alcotest.fail "accepted an unfittable parameter"
            | exception Invalid_argument message ->
                Alcotest.(check bool)
                  "names the parameter" true
                  (contains ~sub:"wide_limit" message)))
      values
  in
  let too_large = Int64.succ (Int64.of_int max_int) in
  check uint64be
    (List.map
       (fun (value, expected) -> (UInt64.of_int64 value, expected))
       [
         (0L, true);
         (Int64.of_int max_int, true);
         (too_large, false);
         (-1L, false);
         (Int64.min_int, false);
       ]);
  (* 3D reads an [int64] parameter as a [UINT64], so a negative one is over
     [max_int]. *)
  check int64be
    [
      (0L, true);
      (Int64.of_int max_int, true);
      (too_large, false);
      (-1L, false);
      (Int64.of_int min_int, false);
      (Int64.min_int, false);
    ]

(* A constraint compares a negative [int64] as 3D reads it, its unsigned bit
   pattern, which no native int holds, so no parameter can be bound to it. *)
let test_negative_int64 () =
  let x =
    Field.make "x" int64be ~where:(fun x -> Expr.(Field.int64 x = int64 (-1L)))
  in
  let c = Codec.make "Neg" Fun.id Codec.[ x $ Fun.id ] in
  let ones = Bytes.make 8 '\xff' in
  Alcotest.(check (result int64 string))
    "constraint on -1" (Ok (-1L))
    (string_error (Codec.decode c ones ~off:0));
  let projected =
    to_3d
      (Wire.Private.Everparse.module_ (Everparse.project ~mode:`Standalone c))
  in
  Alcotest.(check bool)
    "3D compares the bit pattern" true
    (contains ~sub:"(x == 18446744073709551615uL)" projected);
  Alcotest.(check (option int))
    "no native int view" None
    (Wire.Private.(Eval.int_of (typ int64be)) (-1L));
  let p = Param.input "neg" int64be in
  let field =
    Field.make "value" uint8 ~where:(fun _ -> Expr.(Param.expr p >= int 0))
  in
  let codec = Codec.make "NegParam" Fun.id Codec.[ field $ Fun.id ] in
  Alcotest.(check bool)
    "3D reads the parameter unsigned" true
    (contains ~sub:"(UINT64BE neg)"
       (to_3d
          (Wire.Private.Everparse.module_
             (Everparse.project ~mode:`Standalone codec))));
  match Param.bind p (-1L) (Codec.env codec) with
  | _ -> Alcotest.fail "bound a parameter no native int holds"
  | exception Invalid_argument message ->
      Alcotest.(check bool)
        "names the parameter" true
        (contains ~sub:"neg" message)

let test_signed32_input_binding_range () =
  let p = Param.input "signed_limit" int32be in
  let field =
    Field.make "value" uint8 ~where:(fun _ -> Expr.(Param.expr p >= int 0))
  in
  let codec = Codec.make "SignedLimit" Fun.id Codec.[ field $ Fun.id ] in
  List.iter
    (fun value ->
      if Sys.int_size >= 32 || SInt32.equal value SInt32.zero then begin
        let env = Codec.env codec |> Param.bind p value in
        Alcotest.(check bool)
          "parameter roundtrip" true
          (SInt32.equal (Param.get env p) value)
      end
      else
        match Param.bind p value (Codec.env codec) with
        | _ -> Alcotest.fail "accepted an unfittable signed parameter"
        | exception Invalid_argument message ->
            Alcotest.(check bool)
              "names the parameter" true
              (contains ~sub:"signed_limit" message))
    SInt32.[ min_int; max_int; zero ]

(* A bitfield parameter's carrier is an [int], which holds values its 3D type
   would read truncated: [bind] refuses them. *)
let test_bits_input_binding_range () =
  let p = Param.input "nibble" (bits ~width:4 U8) in
  let field =
    Field.make "value" uint8 ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr p))
  in
  let codec = Codec.make "Nibble" Fun.id Codec.[ field $ Fun.id ] in
  let env = Codec.env codec |> Param.bind p 15 in
  Alcotest.(check int) "15 binds" 15 (Param.get env p);
  List.iter
    (fun value ->
      match Param.bind p value (Codec.env codec) with
      | _ -> Alcotest.failf "bound %d to a 4-bit parameter" value
      | exception Invalid_argument message ->
          Alcotest.(check bool)
            "names the parameter" true
            (contains ~sub:"nibble" message))
    [ 16; 300; -1 ]

let test_output_binding () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
      uint8
  in
  let c =
    Codec.make "OutputBinding" (fun x -> x) Codec.[ (cf_x $ fun r -> r) ]
  in
  let env = Codec.env c in
  Alcotest.(check int) "initial value" 0 (UInt8.to_int (Param.get env out));
  let buf = Bytes.of_string "\x07" in
  ignore (decode_ok (Codec.decode ~env c buf ~off:0));
  Alcotest.(check int) "after decode" 7 (UInt8.to_int (Param.get env out))

(* Input param visible to constraints (via Codec) *)

type bounded_record = { x : UInt8.t }

let test_input_param_constraint () =
  let limit = Param.input "limit" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~where:(fun _ -> Expr.(Field.ref f_x <= Param.expr limit))
      uint8
  in
  let c =
    Codec.make "Bounded" (fun x -> { x }) Codec.[ (cf_x $ fun r -> r.x) ]
  in
  let buf = Bytes.of_string "\x05" in
  let env = Codec.env c |> Param.bind limit (UInt8.of_int 10) in
  let r = decode_ok (Codec.decode ~env c buf ~off:0) in
  Alcotest.(check int) "x" 5 (UInt8.to_int r.x);
  let env = Codec.env c |> Param.bind limit (UInt8.of_int 3) in
  expect_constraint_fail (Codec.decode ~env c buf ~off:0)

(* Output param written by action (via Codec) *)

let test_output_param_action () =
  let out = Param.output "out" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
      uint8
  in
  let c =
    Codec.make "Writer" (fun x -> { x }) Codec.[ (cf_x $ fun r -> r.x) ]
  in
  let buf = Bytes.of_string "\x2A" in
  let env = Codec.env c in
  ignore (decode_ok (Codec.decode ~env c buf ~off:0));
  Alcotest.(check int) "out" 42 (UInt8.to_int (Param.get env out))

let test_output_param_computed () =
  let out = Param.output "out" uint16be in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~action:
        (Action.on_success [ Action.assign out Expr.(Field.ref f_x * int 2) ])
      uint8
  in
  let c =
    Codec.make "Computed" (fun x -> { x }) Codec.[ (cf_x $ fun r -> r.x) ]
  in
  let buf = Bytes.of_string "\x15" in
  let env = Codec.env c in
  ignore (decode_ok (Codec.decode ~env c buf ~off:0));
  Alcotest.(check int) "out" 42 (UInt16.to_int (Param.get env out))

(* A field constraint over a parameter (via Codec) *)

type bounded_value = { bv_value : UInt16.t }

let test_where_clause_pass () =
  let max_val = Param.input "max_val" uint16be in
  let cf_value =
    Field.make "value" uint16be ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr max_val))
  in
  let c =
    Codec.make "Bounded"
      (fun value -> { bv_value = value })
      Codec.[ (cf_value $ fun r -> r.bv_value) ]
  in
  let buf = Bytes.of_string "\x00\x32" in
  let env = Codec.env c |> Param.bind max_val (UInt16.of_int 100) in
  let r = decode_ok (Codec.decode ~env c buf ~off:0) in
  Alcotest.(check int) "value" 50 (UInt16.to_int r.bv_value)

let test_where_clause_fail () =
  let max_val = Param.input "max_val" uint16be in
  let cf_value =
    Field.make "value" uint16be ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr max_val))
  in
  let c =
    Codec.make "Bounded"
      (fun value -> { bv_value = value })
      Codec.[ (cf_value $ fun r -> r.bv_value) ]
  in
  let buf = Bytes.of_string "\x00\x32" in
  let env = Codec.env c |> Param.bind max_val (UInt16.of_int 10) in
  match Codec.decode ~env c buf ~off:0 with
  | Ok _ -> Alcotest.fail "expected where failure"
  | Error { Error.kind = Constraint_failed { which = Field; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e

let test_bind_by_name () =
  (* [bind_by_name] drives a constraint as the typed [bind] does, for a caller
     that has the codec but not the param handles. *)
  let max_val = Param.input "max_val" uint16be in
  let cf_value =
    Field.make "value" uint16be ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr max_val))
  in
  let c =
    Codec.make "Bounded"
      (fun value -> { bv_value = value })
      Codec.[ (cf_value $ fun r -> r.bv_value) ]
  in
  let buf = Bytes.of_string "\x00\x32" in
  let env = Codec.env c |> Wire.Private.Param.bind_by_name "max_val" 100 in
  Alcotest.(check int)
    "value" 50
    (UInt16.to_int (decode_ok (Codec.decode ~env c buf ~off:0)).bv_value);
  let env = Codec.env c |> Wire.Private.Param.bind_by_name "max_val" 10 in
  (match Codec.decode ~env c buf ~off:0 with
  | Ok _ -> Alcotest.fail "expected where failure"
  | Error { Error.kind = Constraint_failed { which = Field; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e);
  (* A name the codec does not declare is ignored. *)
  let env =
    Codec.env c
    |> Wire.Private.Param.bind_by_name "nope" 7
    |> Param.bind max_val (UInt16.of_int 100)
  in
  Alcotest.(check int)
    "ignores unknown name" 50
    (UInt16.to_int (decode_ok (Codec.decode ~env c buf ~off:0)).bv_value)

(* Mixed input + output params (via Codec) *)

type mixed_record = { a : UInt8.t; b : UInt8.t }

let test_mixed_params () =
  let max_val = Param.input "max_val" uint8 in
  let out_sum = Param.output "out_sum" uint16be in
  let f_a = Field.make "a" uint8 in
  let f_b = Field.make "b" uint8 in
  let cf_a =
    Field.make "a"
      ~action:(Action.on_success [ Action.assign out_sum (Field.ref f_a) ])
      uint8
  in
  let cf_b =
    Field.make "b"
      ~where:(fun b -> Expr.(Field.ref f_a + Field.ref b <= Param.expr max_val))
      ~action:
        (Action.on_success
           [ Action.assign out_sum Expr.(Field.ref f_a + Field.ref f_b) ])
      uint8
  in
  let c =
    Codec.make "Mixed"
      (fun a b -> { a; b })
      Codec.[ (cf_a $ fun r -> r.a); (cf_b $ fun r -> r.b) ]
  in
  let buf = Bytes.of_string "\x0A\x14" in
  let env = Codec.env c |> Param.bind max_val (UInt8.of_int 50) in
  ignore (decode_ok (Codec.decode ~env c buf ~off:0));
  Alcotest.(check int) "out_sum" 30 (UInt16.to_int (Param.get env out_sum));
  let env = Codec.env c |> Param.bind max_val (UInt8.of_int 20) in
  expect_constraint_fail (Codec.decode ~env c buf ~off:0)

(* Codec.decode ~env *)

type record_with_param = { x : UInt8.t }

let test_codec_param_decode () =
  let limit = Param.input "limit" uint8 in
  let outx = Param.output "outx" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~where:(fun x -> Expr.(Field.ref x <= Param.expr limit))
      ~action:(Action.on_success [ Action.assign outx (Field.ref f_x) ])
      uint8
  in
  let c =
    Codec.make "ParamCodec" (fun x -> { x }) Codec.[ (cf_x $ fun r -> r.x) ]
  in
  let buf = Bytes.of_string "\x05" in
  let env = Codec.env c |> Param.bind limit (UInt8.of_int 10) in
  let v = decode_ok (Codec.decode ~env c buf ~off:0) in
  Alcotest.(check int) "x" 5 (UInt8.to_int v.x)

let test_codec_param_where_fail () =
  let limit = Param.input "limit" uint8 in
  let outx = Param.output "outx" uint8 in
  let f_x = Field.make "x" uint8 in
  let cf_x =
    Field.make "x"
      ~where:(fun x -> Expr.(Field.ref x <= Param.expr limit))
      ~action:(Action.on_success [ Action.assign outx (Field.ref f_x) ])
      uint8
  in
  let c =
    Codec.make "ParamCodecFail" (fun x -> { x }) Codec.[ (cf_x $ fun r -> r.x) ]
  in
  let buf = Bytes.of_string "\x05" in
  let env = Codec.env c |> Param.bind limit (UInt8.of_int 3) in
  match Codec.decode ~env c buf ~off:0 with
  | Error { Error.kind = Constraint_failed { which = Field; _ }; _ } -> ()
  | Error e -> Alcotest.failf "wrong error: %a" Error.pp e
  | Ok _ -> Alcotest.fail "expected decode failure"

(* 3D rendering *)

let test_3d_rendering () =
  let limit = Param.input "limit" uint16be in
  let out = Param.output "out" uint32be in
  let f_x = Field.make "x" uint16be in
  let f_limit = Field.make "limit" uint16be in
  let s =
    param_struct "Rendered"
      [ Param.decl limit; Param.decl out ]
      ~where:Expr.(Field.ref f_x <= Field.ref f_limit)
      [
        field "x"
          ~action:(Action.on_success [ Action.assign out (Field.ref f_x) ])
          uint16be;
      ]
  in
  let m = module_ [ typedef ~entrypoint:true s ] in
  let output = to_3d m in
  Alcotest.(check bool)
    "contains UINT16BE limit" true
    (Re.execp (Re.compile (Re.str "UINT16BE limit")) output);
  Alcotest.(check bool)
    "contains mutable UINT32BE *out" true
    (Re.execp (Re.compile (Re.str "mutable")) output);
  (* A struct [where] over fields becomes a field constraint, as 3D's struct
     [where] reads only parameters. *)
  Alcotest.(check bool)
    "contains lowered where expression" true
    (Re.execp (Re.compile (Re.str "x <= limit")) output);
  Alcotest.(check bool)
    "contains on-success" true
    (Re.execp (Re.compile (Re.str ":on-success")) output);
  Alcotest.(check bool)
    "contains entrypoint" true
    (Re.execp (Re.compile (Re.str "entrypoint")) output)

(* No params (default behavior) *)

let test_no_params () =
  let s = struct_ "Simple" [ field "x" uint8 ] in
  decode_ok
    (Wire.Private.(validate_struct (validator_of_struct s))
       (Bytes.of_string "\x42") 0)

(* Param-driven size *)

type param_size_record = { data : string; tag : UInt8.t }

let ps_size_param = Param.input "data_size" uint8

let param_size_codec =
  Codec.make "ParamSize"
    (fun data tag -> { data; tag })
    Codec.
      [
        ( Field.make "Data" (byte_array ~size:(Param.expr ps_size_param))
        $ fun r -> r.data );
        (Field.make "Tag" uint8 $ fun r -> r.tag);
      ]

let test_param_size_decode () =
  let env =
    Codec.env param_size_codec |> Param.bind ps_size_param (UInt8.of_int 4)
  in
  let buf = Bytes.create 5 in
  Bytes.blit_string "ABCD" 0 buf 0 4;
  Bytes.set_uint8 buf 4 0xFF;
  let r = decode_ok (Codec.decode ~env param_size_codec buf ~off:0) in
  Alcotest.(check string) "data" "ABCD" r.data;
  Alcotest.(check int) "tag" 0xFF (UInt8.to_int r.tag)

let test_param_size_different_sizes () =
  let env2 =
    Codec.env param_size_codec |> Param.bind ps_size_param (UInt8.of_int 2)
  in
  let buf2 = Bytes.create 3 in
  Bytes.blit_string "XY" 0 buf2 0 2;
  Bytes.set_uint8 buf2 2 0xAA;
  let r2 = decode_ok (Codec.decode ~env:env2 param_size_codec buf2 ~off:0) in
  Alcotest.(check string) "data 2" "XY" r2.data;
  Alcotest.(check int) "tag 2" 0xAA (UInt8.to_int r2.tag);
  let env8 =
    Codec.env param_size_codec |> Param.bind ps_size_param (UInt8.of_int 8)
  in
  let buf8 = Bytes.create 9 in
  Bytes.blit_string "12345678" 0 buf8 0 8;
  Bytes.set_uint8 buf8 8 0xBB;
  let r8 = decode_ok (Codec.decode ~env:env8 param_size_codec buf8 ~off:0) in
  Alcotest.(check string) "data 8" "12345678" r8.data;
  Alcotest.(check int) "tag 8" 0xBB (UInt8.to_int r8.tag)

let test_param_size_bind_by_name () =
  (* [bind_by_name] also drives a size, which the field reader reads, not the
     constraint path. *)
  let env =
    Codec.env param_size_codec |> Wire.Private.Param.bind_by_name "data_size" 4
  in
  let buf = Bytes.create 5 in
  Bytes.blit_string "ABCD" 0 buf 0 4;
  Bytes.set_uint8 buf 4 0xFF;
  let r = decode_ok (Codec.decode ~env param_size_codec buf ~off:0) in
  Alcotest.(check string) "data" "ABCD" r.data;
  Alcotest.(check int) "tag" 0xFF (UInt8.to_int r.tag);
  let env2 =
    Codec.env param_size_codec |> Wire.Private.Param.bind_by_name "data_size" 2
  in
  let buf2 = Bytes.create 3 in
  Bytes.blit_string "XY" 0 buf2 0 2;
  Bytes.set_uint8 buf2 2 0xAA;
  let r2 = decode_ok (Codec.decode ~env:env2 param_size_codec buf2 ~off:0) in
  Alcotest.(check string) "data 2" "XY" r2.data;
  Alcotest.(check int) "tag 2" 0xAA (UInt8.to_int r2.tag)

let test_decode_rejects_unbound_param () =
  (* Decode, as encode, refuses an env that leaves a size param unbound,
     rather than read the size as 0. *)
  let buf = Bytes.create 5 in
  Bytes.blit_string "ABCD" 0 buf 0 4;
  Bytes.set_uint8 buf 4 0xFF;
  Alcotest.check_raises "decode without env"
    (Invalid_argument
       "Codec.decode: codec ParamSize has input params; pass ?env (e.g. \
        [Codec.env c |> Param.bind p N]).") (fun () ->
      match Codec.decode param_size_codec buf ~off:0 with Ok _ | Error _ -> ());
  let env = Codec.env param_size_codec in
  Alcotest.check_raises "decode with unbound param"
    (Invalid_argument
       "Codec.decode: codec ParamSize has unbound input params [data_size]; \
        bind every one before use.") (fun () ->
      match Codec.decode ~env param_size_codec buf ~off:0 with
      | Ok _ | Error _ -> ())

let test_param_size_zero () =
  let env =
    Codec.env param_size_codec |> Param.bind ps_size_param (UInt8.of_int 0)
  in
  let buf = Bytes.create 1 in
  Bytes.set_uint8 buf 0 0xFF;
  let r = decode_ok (Codec.decode ~env param_size_codec buf ~off:0) in
  Alcotest.(check string) "data" "" r.data;
  Alcotest.(check int) "tag" 0xFF (UInt8.to_int r.tag)

let test_param_size_reentrant_codec () =
  let size_p = Param.input "reentrant_size" uint8 in
  let codec_ref = ref None in
  let inner_env_ref = ref None in
  let inside = ref false in
  let reenter f =
    if not !inside then begin
      inside := true;
      Fun.protect
        ~finally:(fun () -> inside := false)
        (fun () -> f (Option.get !codec_ref) (Option.get !inner_env_ref))
    end
  in
  let trigger =
    map uint8
      ~encode:(fun v ->
        reenter (fun codec env ->
            let buf = Bytes.create 2 in
            Codec.encode ~env codec (UInt8.of_int 7, "Z") buf ~off:0);
        v)
      ~decode:(fun v ->
        reenter (fun codec env ->
            ignore
              (decode_ok
                 (Codec.decode ~env codec (Bytes.of_string "\x07Z") ~off:0)));
        v)
  in
  let codec =
    Codec.make "ReentrantParam"
      (fun tag data -> (tag, data))
      Codec.
        [
          Field.make "Tag" trigger $ fst;
          Field.make "Data" (byte_array ~size:(Param.expr size_p)) $ snd;
        ]
  in
  codec_ref := Some codec;
  let inner_env = Codec.env codec |> Param.bind size_p (UInt8.of_int 1) in
  inner_env_ref := Some inner_env;
  let outer_env = Codec.env codec |> Param.bind size_p (UInt8.of_int 2) in
  let buf = Bytes.create 3 in
  Codec.encode ~env:outer_env codec (UInt8.of_int 9, "AB") buf ~off:0;
  Alcotest.(check bytes)
    "outer encode keeps its size" (Bytes.of_string "\x09AB") buf;
  let tag, data = decode_ok (Codec.decode ~env:outer_env codec buf ~off:0) in
  Alcotest.(check (pair int string))
    "outer decode keeps its size" (9, "AB")
    (UInt8.to_int tag, data)

let test_param_size_in_casetype () =
  (* A casetype passes the env on to the embedded codec its case selects. *)
  let size_p = Param.input "case_size" uint8 in
  let inner =
    Codec.make "ParamCaseBody" Fun.id
      Codec.
        [ Field.make "data" (byte_array ~size:(Param.expr size_p)) $ Fun.id ]
  in
  let typ =
    casetype "ParamCase" uint8
      [
        case ~index:(UInt8.of_int 1) (codec inner)
          ~inject:(fun value -> `Body value)
          ~project:(function `Body value -> Some value);
      ]
  in
  let outer =
    Codec.make "ParamCaseOuter" Fun.id Codec.[ Field.make "case" typ $ Fun.id ]
  in
  let env = Codec.env outer |> Param.bind size_p (UInt8.of_int 2) in
  let buf = Bytes.create 3 in
  Codec.encode ~env outer (`Body "AB") buf ~off:0;
  Alcotest.(check bytes) "encoded casetype" (Bytes.of_string "\x01AB") buf;
  Alcotest.(check (result string string))
    "decoded casetype" (Ok "AB")
    (match Codec.decode ~env outer buf ~off:0 with
    | Ok (`Body value) -> Ok value
    | Error error -> err_parse "%a" Error.pp error)

let test_param_through_typ_wrappers () =
  (* A [map] and an [optional] around an embedded codec pass the env on to its
     constraint. *)
  let limit = Param.input "wrapped_limit" uint8 in
  let value =
    Field.make "value" uint8 ~where:(fun v ->
        Expr.(Field.ref v <= Param.expr limit))
  in
  let inner = Codec.make "ParamWrappedBody" Fun.id Codec.[ value $ Fun.id ] in
  let wrapped = map ~decode:Fun.id ~encode:Fun.id (codec inner) in
  let field = Field.optional "body" ~present:(Expr.bool true) wrapped in
  let outer = Codec.make "ParamWrappedOuter" Fun.id Codec.[ field $ Fun.id ] in
  let env = Codec.env outer |> Param.bind limit (UInt8.of_int 100) in
  let buf = Bytes.of_string "\x2d" in
  Alcotest.(check (result (option int) string))
    "decoded wrapped codec" (Ok (Some 45))
    (Result.map (Option.map UInt8.to_int)
       (string_error (Codec.decode ~env outer buf ~off:0)));
  Codec.encode ~env outer (Some (UInt8.of_int 45)) buf ~off:0;
  Alcotest.(check bytes) "encoded wrapped codec" (Bytes.of_string "\x2d") buf

(* Concurrent decode *)

type barrier = {
  parties : int;
  arrived : int Atomic.t;
  generation : int Atomic.t;
}

let barrier parties =
  { parties; arrived = Atomic.make 0; generation = Atomic.make 0 }

let await barrier =
  let generation = Atomic.get barrier.generation in
  if Atomic.fetch_and_add barrier.arrived 1 = barrier.parties - 1 then begin
    Atomic.set barrier.arrived 0;
    Atomic.incr barrier.generation
  end
  else
    while Atomic.get barrier.generation = generation do
      Domain.cpu_relax ()
    done

let test_multi_domain_decode () =
  (* Two domains decode the same codec and meet at a barrier between reading
     the fields and storing them, so a scratch state shared between the
     decodes would fail [b = a] or mix their output params. *)
  let validation_barrier = barrier 2 in
  let synchronized_uint8 =
    map uint8 ~decode:Fun.id ~encode:(fun value ->
        await validation_barrier;
        value)
  in
  let limit = Param.input "domain_limit" uint8 in
  let observed = Param.output "domain_observed" uint8 in
  let f_a = Field.make "a" synchronized_uint8 in
  let f_b = Field.make "b" synchronized_uint8 in
  let checked_b =
    Field.make "b" synchronized_uint8
      ~where:(fun b ->
        Expr.(Field.ref b = Field.ref f_a && Field.ref b <= Param.expr limit))
      ~action:(Action.on_success [ Action.assign observed (Field.ref f_b) ])
  in
  let codec =
    Codec.make "ConcurrentParams"
      (fun a b -> (a, b))
      Codec.[ f_a $ fst; checked_b $ snd ]
  in
  let worker value =
    let env = Codec.env codec |> Param.bind limit (UInt8.of_int value) in
    let buf = Bytes.make 2 (Char.chr value) in
    let ok = ref true in
    let expected = UInt8.of_int value in
    for _ = 1 to 1_000 do
      match Codec.decode ~env codec buf ~off:0 with
      | Ok (a, b) ->
          if
            not
              (UInt8.equal a expected && UInt8.equal b expected
              && UInt8.equal (Param.get env observed) expected)
          then ok := false
      | Error _ -> ok := false
    done;
    !ok
  in
  let first = Domain.spawn (fun () -> worker 0x11) in
  let second = Domain.spawn (fun () -> worker 0x22) in
  Alcotest.(check bool) "first domain" true (Domain.join first);
  Alcotest.(check bool) "second domain" true (Domain.join second)

let test_slice_navigation_requires_parameters () =
  let size_p = Param.input "size" uint8 in
  let field =
    Codec.(Field.make "body" (byte_slice ~size:(Param.expr size_p)) $ Fun.id)
  in
  let codec = Codec.make "ParamSlice" Fun.id [ field ] in
  match View.check codec (Bytes.of_string "abc") ~off:0 with
  | _ -> Alcotest.fail "a check without its input parameter"
  | exception Invalid_argument _ -> ()

(* A slice an input parameter places and sizes is read by [decode] and by a
   view checked with its env, and a check refuses an env that does not bind
   the parameter or belongs to another codec. *)
let test_slice_navigation_with_parameters () =
  let size_p = Param.input "size" uint8 in
  let prefix = Field.make "prefix" (byte_array ~size:(Param.expr size_p)) in
  let body =
    Codec.(Field.make "body" (byte_slice ~size:(Param.expr size_p)) $ snd)
  in
  let codec =
    Codec.make "ParamSliceBody"
      (fun prefix body -> (prefix, body))
      Codec.[ prefix $ fst; body ]
  in
  let buf = Bytes.of_string "_abcDEF" in
  let env = Codec.env codec |> Param.bind size_p (UInt8.of_int 3) in
  let _, slice = decode_ok (Codec.decode ~env codec buf ~off:1) in
  Alcotest.(check int) "absolute offset" 4 (Bytesrw.Bytes.Slice.first slice);
  Alcotest.(check int) "length" 3 (Bytesrw.Bytes.Slice.length slice);
  Alcotest.(check bool) "check with env" true (accepts ~env codec buf 1);
  let v = decode_ok (View.check ~env codec buf ~off:1) in
  let slice = View.get v body in
  Alcotest.(check int) "view offset" 4 (Bytesrw.Bytes.Slice.first slice);
  Alcotest.(check int) "view length" 3 (Bytesrw.Bytes.Slice.length slice);
  List.iter
    (fun env ->
      match accepts ~env codec buf 1 with
      | _ -> Alcotest.fail "accepted an invalid slice environment"
      | exception Invalid_argument _ -> ())
    [ Codec.env codec; Codec.env (Codec.make "Other" () []) ]

(* Suite *)

let suite =
  ( "param",
    [
      Alcotest.test_case "slice navigation requires parameters" `Quick
        test_slice_navigation_requires_parameters;
      Alcotest.test_case "slice navigation with parameters" `Quick
        test_slice_navigation_with_parameters;
      (* construction *)
      Alcotest.test_case "input spec" `Quick test_input_spec;
      Alcotest.test_case "output spec" `Quick test_output_spec;
      (* bindings *)
      Alcotest.test_case "input binding" `Quick test_input_binding;
      Alcotest.test_case "a parameter its codec lacks" `Quick
        test_foreign_binding;
      Alcotest.test_case "pp of a record its parameters size" `Quick
        test_pp_unbound;
      Alcotest.test_case "wide input binding error" `Quick
        test_wide_input_binding_error;
      Alcotest.test_case "int64 input binding range" `Quick
        test_int64_input_binding_range;
      Alcotest.test_case "negative int64" `Quick test_negative_int64;
      Alcotest.test_case "signed32 input binding range" `Quick
        test_signed32_input_binding_range;
      Alcotest.test_case "bits input binding range" `Quick
        test_bits_input_binding_range;
      Alcotest.test_case "output binding" `Quick test_output_binding;
      (* runtime: input params *)
      Alcotest.test_case "input param constraint" `Quick
        test_input_param_constraint;
      (* runtime: output params *)
      Alcotest.test_case "output param action" `Quick test_output_param_action;
      Alcotest.test_case "output param computed" `Quick
        test_output_param_computed;
      (* where clause *)
      Alcotest.test_case "where clause pass" `Quick test_where_clause_pass;
      Alcotest.test_case "where clause fail" `Quick test_where_clause_fail;
      Alcotest.test_case "bind_by_name" `Quick test_bind_by_name;
      (* mixed *)
      Alcotest.test_case "mixed input + output" `Quick test_mixed_params;
      (* codec *)
      Alcotest.test_case "codec decode with params" `Quick
        test_codec_param_decode;
      Alcotest.test_case "codec where fail" `Quick test_codec_param_where_fail;
      (* 3D rendering *)
      Alcotest.test_case "3D rendering" `Quick test_3d_rendering;
      (* default *)
      Alcotest.test_case "no params" `Quick test_no_params;
      (* param-driven size *)
      Alcotest.test_case "param: size decode" `Quick test_param_size_decode;
      Alcotest.test_case "param: size bind_by_name" `Quick
        test_param_size_bind_by_name;
      Alcotest.test_case "param: decode rejects unbound" `Quick
        test_decode_rejects_unbound_param;
      Alcotest.test_case "param: different sizes" `Quick
        test_param_size_different_sizes;
      Alcotest.test_case "param: size zero" `Quick test_param_size_zero;
      Alcotest.test_case "param: re-entrant codec" `Quick
        test_param_size_reentrant_codec;
      Alcotest.test_case "param: size inside casetype" `Quick
        test_param_size_in_casetype;
      Alcotest.test_case "param: context through typ wrappers" `Quick
        test_param_through_typ_wrappers;
      Alcotest.test_case "param: multi-domain decode" `Quick
        test_multi_domain_decode;
    ] )
