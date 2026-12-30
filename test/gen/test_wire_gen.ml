module Target = Wire_gen.Target

let test_targets () =
  Alcotest.(check bool) "OCaml copies" true Target.ocaml.copies;
  Alcotest.(check bool) "OCaml refs" false Target.ocaml.mutable_locals;
  Alcotest.(check bool) "OxCaml unboxed" true (Target.oxcaml.pos = U64);
  Alcotest.(check bool) "Rust slices" true Target.rust.slices;
  Alcotest.(check bool) "Rust joins" false Target.rust.copies;
  Alcotest.(check bool) "Rust positional" false Target.rust.labels

(* Whether a term of [e] satisfies [p]. *)
let rec has p (e : Wire_gen.Ir.t) =
  p e
  ||
  let found = ref false in
  ignore
    (Wire_gen.Ir.map
       (fun c ->
         if has p c then found := true;
         c)
       e);
  !found

(* Whether a function of the module of [m] for [t] applies a closure named
   [f]. *)
let applies_f t m =
  let f = function
    | Wire_gen.Ir.Apply (Var v, _) -> v.name = "f"
    | _ -> false
  in
  List.exists
    (function Wire_gen.Ir.Fn fn -> has f fn.body | _ -> false)
    (Wire_gen.ir t m).items

(* Stock OCaml calls a closure passed to a walk through [caml_applyN] at each
   record, so a reduction's walks run its step in place there; flambda2
   inlines the closure. *)
let test_reduce_in_place () =
  let a = Wire.Field.make "a" Wire.uint8 in
  let c = Wire.Codec.make "Byte" Fun.id Wire.Codec.[ a $ Fun.id ] in
  let total = Wire.Reduce.sum (Wire.Field.ref a) in
  let m = Wire_gen.make ~reduces:[ Wire_gen.reduce ~name:"total" total ] c in
  Alcotest.(check bool) "OCaml applies no f" false (applies_f Target.ocaml m);
  Alcotest.(check bool) "OxCaml applies f" true (applies_f Target.oxcaml m)

let suite =
  ( "wire_gen",
    [
      Alcotest.test_case "targets" `Quick test_targets;
      Alcotest.test_case "reductions in place" `Quick test_reduce_in_place;
    ] )
