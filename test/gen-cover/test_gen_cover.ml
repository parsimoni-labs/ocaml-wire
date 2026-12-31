(* Every shape of {!Fuzz_gen.registry}, one codec per combinator family,
   projects to 3D, so every code generator writes a module for it unless the
   shape is in [refused]. *)
let refused : string list = []

(* [None] for a module, the refusal otherwise. *)
let generators c =
  let refusal f =
    match f () with () -> None | exception Invalid_argument why -> Some why
  in
  [
    ( "Wire_ocaml.make ~target:`OCaml",
      refusal (fun () -> ignore (Wire_ocaml.make ~target:`OCaml c)) );
    ( "Wire_ocaml.make ~target:`OxCaml",
      refusal (fun () -> ignore (Wire_ocaml.make ~target:`OxCaml c)) );
    ("Wire_rust.make", refusal (fun () -> ignore (Wire_rust.make c)));
  ]

(* A shape outside [refused] has a module from every generator; a shape in it
   is still refused by one, so that an entry cannot outlive its refusal. *)
let test_shape label (Fuzz_gen.Pack g) () =
  let c = Fuzz_gen.codec g in
  (match Wire.Everparse.project ~mode:`Standalone c with
  | _ -> ()
  | exception Invalid_argument why ->
      Alcotest.failf "%s does not project to 3D: %s" label why);
  let answers = generators c in
  if not (List.mem label refused) then
    List.iter
      (fun (generator, refusal) ->
        Option.iter
          (fun why ->
            Alcotest.failf "%s refuses %s, which Wire.Codec accepts: %s"
              generator label why)
          refusal)
      answers
  else if List.for_all (fun (_, refusal) -> Option.is_none refusal) answers then
    Alcotest.failf "every generator accepts %s: remove it from the refused"
      label

let test_refused_are_shapes () =
  List.iter
    (fun label ->
      if not (List.mem_assoc label Fuzz_gen.registry) then
        Alcotest.failf "%s is refused but is not a shape of the registry" label)
    refused

let suite =
  ( "gen_cover",
    Alcotest.test_case "the refused shapes are shapes" `Quick
      test_refused_are_shapes
    :: List.map
         (fun (label, p) ->
           Alcotest.test_case label `Quick (test_shape label p))
         Fuzz_gen.registry )
