(* The next form, OCaml and Rust, driven through the differential machine
   ({!Diff_backend.Make}) on every codec of {!Diff_backend.codecs}: each
   operation whose members Wire_gen.ir writes is compared with the codec, on
   random inputs and on every input of {!Diff_backend.regressions}, and fails
   the test where it disagrees; each other is refused, and the refusals the
   report prints, per form and per operation, are the coverage of the next
   form. A FATAL line of any fails the test. The Rust form runs its crate,
   which links only with BUILD_RUST=1; the F* forms, of the OCaml and the
   OxCaml tree, run what F* proved, which it proves only with
   BUILD_EVERPARSE=1. The modules of the generators' lists are compiled, and
   evaluated. *)

module Ocaml = Diff_backend.Make (Next_backend.Ocaml (Next_index))
module Rust = Diff_backend.Make (Next_backend.Rust (Next_index))

module Fstar =
  Diff_backend.Make
    (Next_backend.Fstar
       (Next_index)
       (struct
         let ox = false
       end))

module Fstar_ox =
  Diff_backend.Make
    (Next_backend.Fstar
       (Next_index)
       (struct
         let ox = true
       end))

(* Random inputs of up to 96 bytes, biased to 0 and 0xff, from a fixed seed. *)
let inputs =
  let st = Random.State.make [| 42 |] in
  let byte () =
    match Random.State.int st 6 with
    | 0 | 1 -> '\000'
    | 2 -> '\xff'
    | _ -> Char.chr (Random.State.int st 256)
  in
  List.init 256 (fun _ ->
      Bytes.init (Random.State.int st 97) (fun _ -> byte ()))

(* How many codecs' OCaml trees hold each function. *)
let present () =
  let counts = Hashtbl.create 16 in
  let count (m : Next_backend.members) =
    List.iter
      (fun n ->
        Hashtbl.replace counts n
          (1 + Option.value ~default:0 (Hashtbl.find_opt counts n)))
      m.present
  in
  List.iter (fun (_, make) -> count (make ())) Next_index.structured;
  List.iter
    (fun (label, make) ->
      count (make (List.assoc label Diff_ocaml.scan_codecs)))
    Next_index.sampled;
  List.sort compare (List.of_seq (Hashtbl.to_seq counts))

let () =
  List.iter (fun f -> f ()) Next_index.listed;
  let ocaml = Ocaml.report () in
  let rust = Rust.report () in
  (* Without F* the F* forms drive nothing, as fuzz/diff/ocaml-ox does
     nothing on a compiler that is not OxCaml. *)
  let fstar = if Next_backend.proved then Some (Fstar.report ()) else None in
  let fstar_ox =
    if Next_backend.proved then Some (Fstar_ox.report ()) else None
  in
  (* Each case of the form [name] on every input of the regressions, then on
     the random inputs. *)
  let drive name cases =
    let run label check input =
      try check input
      with e ->
        Fmt.epr "%s: %s fails on %S@." name label (Bytes.to_string input);
        raise e
    in
    List.iter
      (fun (r : Diff_backend.regression) ->
        Option.iter
          (fun check -> run r.codec check (Bytes.of_string r.input))
          (List.assoc_opt r.codec cases))
      Diff_backend.regressions;
    List.iter (fun (label, check) -> List.iter (run label check) inputs) cases
  in
  drive "next-ocaml" (Ocaml.cases ());
  drive "next-rust" (Rust.cases ());
  if Next_backend.proved then (
    drive "next-fstar" (Fstar.cases ());
    drive "next-fstar-ox" (Fstar_ox.cases ()));
  Fmt.pr "next-ocaml: %d codecs lowered, %d refused; functions held: %a@."
    (List.length Next_index.sampled + List.length Next_index.structured)
    (List.length Next_index.refused)
    Fmt.(list ~sep:comma (pair ~sep:(any " ") string int))
    (present ());
  let verdict = function
    | Diff_backend.Covered -> "every operation driven"
    | Skipped -> "operations refused, as above"
    | Fatal -> "FATAL, as above"
  in
  let proved = function
    | Some v -> verdict v
    | None -> "skipped, F* runs only with BUILD_EVERPARSE=1"
  in
  Fmt.pr "next-ocaml: %s@.next-rust: %s@.next-fstar: %s@.next-fstar-ox: %s@."
    (verdict ocaml) (verdict rust) (proved fstar) (proved fstar_ox);
  (* A FATAL line fails the test. Without the crate the Rust form drives
     nothing, and its scans are all refused for that. *)
  if
    ocaml = Diff_backend.Fatal
    || (Next_backend.linked && rust = Fatal)
    || fstar = Some Fatal || fstar_ox = Some Fatal
  then exit 1
