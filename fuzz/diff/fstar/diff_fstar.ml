open Fstar_case

let proved = Fstar_proofs.run
let not_indexed = "not in the index"

(* A module of the OxCaml tree is named Ox after its codec's prefix:
   C12.OxStepProof.fst. *)
let ox_module m =
  match String.split_on_char '.' m with
  | _ :: name :: _ -> String.starts_with ~prefix:"Ox" name
  | _ -> false

let unproved ~ox =
  List.filter (fun (m, _) -> ox_module m = ox) Fstar_proofs.failures

let require_proved ~ox =
  match unproved ~ox with
  | [] -> ()
  | failures ->
      List.iter (fun (m, e) -> Fmt.epr "%s: %s@." m e) failures;
      Fmt.epr "F* fails to verify %d of the modules it was handed@."
        (List.length failures);
      exit 1

(* Why the F* form refuses an operation it would prove. *)
let no_prover = "the F* proofs run only with BUILD_EVERPARSE=1"

module Make
    (O : Diff_backend.OCAML_INDEX)
    (I : INDEX)
    (X : sig
      val ox : bool
    end) =
struct
  module O = Diff_backend.Ocaml (O)

  type t = { o : O.t; label : string; case : case option }

  let name = if X.ox then "fstar-ox" else "fstar"
  let offsets = `Signed
  let ops c = if X.ox then c.oxcaml else c.ocaml
  let refused = O.refused @ I.refused

  (* A scan the printer refuses is documented with its reason, as the index
     gives it; refused.expected holds the list, so that it never grows
     unseen. *)
  let scan_refused =
    O.scan_refused @ I.refused
    @ List.filter_map
        (fun (label, c) ->
          match List.assoc_opt "scans" (ops c) with
          | Some (Refuse why) -> Some (label, why)
          | _ -> None)
        I.cases

  (* The printer documents each operation it refuses, with the node F* has
     no model of, as the generator documents what it leaves out. *)
  let scope =
    O.scope
    @ List.sort_uniq compare
        (List.concat_map
           (fun (_, c) ->
             List.filter_map
               (function op, Refuse why -> Some (op, why) | _ -> None)
               (ops c))
           I.cases)

  (* The codecs whose proofs another shard's job checks, named once. *)
  let () =
    let theirs (_, c) =
      List.exists
        (function
          | _, Prove ms ->
              List.exists
                (fun m -> Fstar_proofs.elsewhere (c.prefix ^ "." ^ m))
                ms
          | _, Refuse _ -> false)
        (ops c)
    in
    match List.length (List.filter theirs I.cases) with
    | 0 -> ()
    | n ->
        Fmt.epr
          "%s: the F* proofs of %d of the %d codecs are another shard's \
           (WIRE_PROVE_SHARD)@."
          name n (List.length I.cases)

  let find label p =
    { o = O.find label p; label; case = List.assoc_opt label I.cases }

  (* [op] of the OCaml form where F* proved it, [failing why] of it where
     a proof fails, or the refusal. A module another shard's job checks
     (WIRE_PROVE_SHARD) counts as proved here: that job reports its proof. *)
  let gate what failing op t =
    match t.case with
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))
    | Some c -> (
        match List.assoc_opt what (ops c) with
        | None -> Error not_indexed
        | Some (Refuse why) -> Error why
        | Some (Prove _) when not Fstar_proofs.run -> Error no_prover
        | Some (Prove ms) -> (
            let failed m =
              let m = c.prefix ^ "." ^ m in
              if Fstar_proofs.elsewhere m then None
              else
                Option.map
                  (fun e -> Fmt.str "%s: %s" m e)
                  (Fstar_proofs.failed m)
            in
            match List.filter_map failed ms with
            | [] -> op t.o
            | errs ->
                let why =
                  Fmt.str "%s: F* fails to prove %s: %s" name what
                    (String.concat "; " errs)
                in
                Result.map (failing why) (op t.o)))

  let validate = gate "validate" (fun why _ _ _ -> failwith why) O.validate
  let decode = gate "decode" (fun why _ _ _ -> failwith why) O.decode
  let encode = gate "encode" (fun why _ _ _ _ -> failwith why) O.encode
  let check = gate "check" (fun why _ _ _ -> failwith why) O.check
  let view = gate "view" (fun why _ _ _ -> failwith why) O.view

  let set =
    gate "set" (fun why (names, _) -> (names, fun _ _ _ -> failwith why)) O.set

  let raw t = O.raw t.o
  let scans = gate "scans" (fun why _ -> failwith why) O.scans
end
