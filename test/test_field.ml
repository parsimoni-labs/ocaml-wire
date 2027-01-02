module Field = Wire.Field
module Types = Wire.Private.Types

let repr = Wire.Private.expr

let test_v_creates_named_field () =
  let f = Field.make "Version" Wire.uint8 in
  Alcotest.(check string) "name" "Version" (Field.name f)

let test_name_returns_name () =
  let f = Field.make "Length" Wire.uint16be in
  Alcotest.(check string) "name" "Length" (Field.name f)

let test_anon () =
  let _a = Field.anon Wire.uint8 in
  ()

let test_ref_returns_ref_expr () =
  let f = Field.make "Tag" Wire.uint8 in
  match repr (Field.ref f) with
  | Types.Ref (Types.I, name) -> Alcotest.(check string) "ref name" "Tag" name
  | _ -> Alcotest.fail "expected Ref expression"

let test_pp_prints_name () =
  let f = Field.make "MyField" Wire.uint8 in
  let s = Fmt.str "%a" Field.pp f in
  Alcotest.(check string) "pp" "MyField" s

let test_to_decl_named () =
  let f = Field.make "Flags" Wire.uint8 in
  let field = Wire.Private.Named f in
  match Wire.Private.decl_of_field field with
  | Types.Field { field_name = Some name; _ } ->
      Alcotest.(check string) "decl name" "Flags" name
  | _ -> Alcotest.fail "expected named field declaration"

let test_to_decl_anon () =
  let a = Field.anon Wire.uint8 in
  let field = Wire.Private.Anon a in
  match Wire.Private.decl_of_field field with
  | Types.Field { field_name = None; _ } -> ()
  | _ -> Alcotest.fail "expected anonymous field declaration"

let test_typ () =
  let f = Field.make "X" Wire.uint8 in
  let _t = Field.typ f in
  ()

let test_constraint () =
  let f = Field.make "Y" ~where:(fun _ -> Wire.Expr.bool true) Wire.uint8 in
  match Field.where f with
  | Some _ -> ()
  | None -> Alcotest.fail "expected constraint"

let test_no_constraint () =
  let f = Field.make "Z" Wire.uint8 in
  match Field.where f with
  | None -> ()
  | Some _ -> Alcotest.fail "expected no constraint"

(* [Field.ref] is [Ref (I, name)] whatever the OCaml type of the field. *)

let test_ref_bool_field () =
  let f = Field.make "Flag" (Wire.bit Wire.uint8) in
  match repr (Field.ref f) with
  | Types.Ref (Types.I, name) -> Alcotest.(check string) "ref name" "Flag" name
  | _ -> Alcotest.fail "expected Ref"

let test_ref_mapped_field () =
  let f =
    Field.make "Code"
      (Wire.map
         ~decode:(fun n -> string_of_int (Wire.UInt8.to_int n))
         ~encode:(fun s -> Wire.UInt8.of_int (int_of_string s))
         Wire.uint8)
  in
  match repr (Field.ref f) with
  | Types.Ref (Types.I, name) -> Alcotest.(check string) "ref name" "Code" name
  | _ -> Alcotest.fail "expected Ref"

let test_ref_uint64_field () =
  let f = Field.make "Timestamp" Wire.uint64be in
  match repr (Field.ref f) with
  | Types.Ref (Types.I, name) ->
      Alcotest.(check string) "ref name" "Timestamp" name
  | _ -> Alcotest.fail "expected Ref"

let test_int64_uint64_field () =
  let f = Field.make "Timestamp" Wire.uint64be in
  match repr (Field.int64 f) with
  | Types.Ref (Types.I64, name) ->
      Alcotest.(check string) "ref name" "Timestamp" name
  | _ -> Alcotest.fail "expected int64 Ref"

let test_int64_rejects_field_without_int64_slot () =
  let check_invalid label f =
    match f () with
    | () -> Alcotest.failf "%s: expected Invalid_argument" label
    | exception Invalid_argument _ -> ()
  in
  let mapped =
    Field.make "Mapped"
      (Wire.map
         ~decode:(fun n -> Int64.of_int (Wire.UInt8.to_int n))
         ~encode:(fun n -> Wire.UInt8.of_int (Int64.to_int n))
         Wire.uint8)
  in
  check_invalid "mapped field" (fun () ->
      ignore (Field.int64 mapped : int64 Wire.expr));
  check_invalid "Field.int64 on uint8" (fun () ->
      ignore
        (Field.make "Tiny" Wire.uint8 ~where:(fun self ->
             Wire.Expr.(Field.int64 self = int64 0L))
          : Wire.UInt8.t Field.t))

let test_int64_accepts_map_over_uint64 () =
  (* A map over [uint64] keeps the int64 slot of its wire value, so an int64
     constraint on itself is accepted, as it is not over [uint8]. *)
  let mapped =
    Wire.map
      ~decode:(fun v -> Int64.neg (Wire.UInt64.to_int64 v))
      ~encode:(fun v -> Wire.UInt64.of_int64 (Int64.neg v))
      Wire.uint64be
  in
  ignore
    (Field.make "Seek" mapped ~where:(fun self ->
         Wire.Expr.(Field.int64 self <= int64 0L))
      : int64 Field.t);
  ignore (Field.int64 (Field.make "Seek2" mapped) : int64 Wire.expr)

let suite =
  ( "field",
    [
      Alcotest.test_case "v creates named field" `Quick
        test_v_creates_named_field;
      Alcotest.test_case "name returns name" `Quick test_name_returns_name;
      Alcotest.test_case "anon" `Quick test_anon;
      Alcotest.test_case "ref returns Ref expr" `Quick test_ref_returns_ref_expr;
      Alcotest.test_case "ref on bool field" `Quick test_ref_bool_field;
      Alcotest.test_case "ref on mapped field" `Quick test_ref_mapped_field;
      Alcotest.test_case "ref on uint64 field" `Quick test_ref_uint64_field;
      Alcotest.test_case "int64 on uint64 field" `Quick test_int64_uint64_field;
      Alcotest.test_case "int64 rejects missing slot" `Quick
        test_int64_rejects_field_without_int64_slot;
      Alcotest.test_case "int64 accepts map over uint64" `Quick
        test_int64_accepts_map_over_uint64;
      Alcotest.test_case "pp prints name" `Quick test_pp_prints_name;
      Alcotest.test_case "to_decl named" `Quick test_to_decl_named;
      Alcotest.test_case "to_decl anon" `Quick test_to_decl_anon;
      Alcotest.test_case "typ" `Quick test_typ;
      Alcotest.test_case "constraint present" `Quick test_constraint;
      Alcotest.test_case "no constraint" `Quick test_no_constraint;
    ] )
