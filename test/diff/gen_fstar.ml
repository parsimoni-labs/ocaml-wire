(* Writes the index {!Fstar_case.INDEX} of the F* forms (fuzz/diff/fstar and
   fuzz/diff/fstar-ox): for every codec of
   [Diff_backend.codecs], what the F* proof {!Wire_fstar} prints of the tree
   of each target says of each operation. With [--fstar DIR], in [DIR]
   instead: the F* modules of every codec and the 3D 3d.exe reads them with,
   which the F* lane of make (proofs/fstar-gen) verifies. With [--refused
   TARGET] ([ocaml] or [oxcaml]), the scans the printer refuses in the trees
   of TARGET, which fuzz/diff/fstar and fuzz/diff/fstar-ox check against
   their refused.expected.

   Every tree, OCaml, OxCaml and Rust, of every codec and of every module the
   generators of test/ocaml, bench/apps, bench/rust and examples/generated
   declare, is checked by [Ir.wf]: the generator fails, naming the module, on
   one that is not well formed, or on a raise of [Wire_gen.ir] other than its
   refusal. *)

module Ir = Wire_gen.Ir
open Diff_glue

let lists =
  [
    ("test/ocaml", Ocaml_modules.all);
    ("bench/apps", Apps_modules.all);
    ("bench/rust", Flow_modules.all);
    ("examples/generated", Example_modules.all);
  ]

let fail ~what fmt =
  Fmt.kstr
    (fun why ->
      Fmt.epr "%s: %s: %s@." Sys.argv.(0) what why;
      exit 1)
    fmt

(* The tree of [m] for [target], which [Ir.wf] accepts, or why
   [Wire_gen.ir] refuses it. *)
let tree ~what target m =
  match Wire_gen.ir target m with
  | exception Invalid_argument why -> Error why
  | exception ((Not_found | Failure _) as e) ->
      fail ~what "Wire_gen.ir raised %s" (Printexc.to_string e)
  | tree -> (
      match Ir.wf tree with
      | Ok () -> Ok tree
      | Error why -> fail ~what "the tree is not well formed: %s" why)

(* The trees of [m] for every target, each checked: a refusal is the
   generator's to document, a tree that is not well formed fails. *)
let checked ~what m =
  List.iter
    (fun t -> match tree ~what t m with Ok _ | Error _ -> ())
    Wire_gen.Target.[ ocaml; oxcaml; rust ]

let names (m : Ir.modl) =
  List.concat_map
    (function
      | Ir.Fn f -> [ f.name ]
      | Rec fs -> List.map (fun (f : Ir.fn) -> f.name) fs
      | _ -> [])
    m.items

type codec = Codec : 'r Wire.Codec.t -> codec

(* Every codec of [Diff_backend.codecs], in the order of the prefixes of
   their F* modules. *)
let codecs =
  List.map
    (fun (label, Fuzz_gen.Pack g) -> (label, Codec (Fuzz_gen.codec g)))
    Diff_ocaml.scan_codecs
  @ List.map
      (fun (Diff_codecs.Scan c) -> (c.label, Codec c.codec))
      Diff_codecs.scan_cases
  @ List.map (fun (label, Any c, _) -> (label, Codec c)) schemas

(* The declaration of [c] whose fold hands out every field the references
   name that [Wire_gen.v] takes in a fold. Raises [Invalid_argument] where
   [Wire_gen.v] refuses [c]. *)
let declared c =
  let declare paths =
    Wire_gen.v ~name:"m" ~folds:[ Wire_gen.fold_paths paths ] c
  in
  let leaves = Fold_paths.accepted declare (Fold_paths.leaves c) in
  declare (List.map (fun (l : Fold_paths.leaf) -> l.path) leaves)

(* {1 Proofs}

   What the F* proof says of each operation of a codec's tree for one target:
   refused, for the node F* has no model of or a member the tree lacks, or
   stated by the proof modules of the members its glue calls, by the step
   module F* types them in, which keeps every read in bounds, and by the
   reading they are stated against: F* checks a module whose dependency
   failed against that dependency's text, so each must verify. *)

type case = {
  prefix : string;
  ocaml : (string * Fstar_case.proof) list;
  oxcaml : (string * Fstar_case.proof) list;
  files : (string * string) list;
  schema : Wire.Everparse.t option;  (** 3d.exe's input. *)
}

let ops = [ "validate"; "decode"; "encode"; "check"; "view"; "set"; "scans" ]
let no_record = { Record.fields = []; setters = [] }

(* The members of [Next] the glue of [op] calls, or why it names none. *)
let calls r op =
  match op with
  | "validate" -> Ok (Record.calls no_record Validate)
  | "decode" -> Ok (Record.calls no_record Decode)
  | "encode" -> Ok (Record.calls no_record Encode)
  | "scans" -> Ok [ Wire_gen.Parts.step_of "fold" ]
  | op -> (
      let op : Record.op =
        match op with "check" -> Check | "view" -> View | _ -> Set
      in
      match r with Ok r -> Ok (Record.calls r op) | Error why -> Error why)

let proof ~ox ~held ~coverage r op : Fstar_case.proof =
  let base =
    [ "Flat.fsti"; "Flat.fst"; "Visitor.fsti" ]
    @ if ox then [ "OxStep.fst" ] else [ "Step.fst" ]
  in
  match calls r op with
  | Error why -> Refuse why
  | Ok calls -> (
      (* The module leaves out a fold no member calls, its loops calling
         the walk of a window itself, which the scans then call. *)
      let calls =
        List.map
          (fun n ->
            let within = n ^ "_within" in
            if op = "scans" && (not (List.mem n held)) && List.mem within held
            then within
            else n)
          calls
      in
      match
        List.filter
          (fun n -> not (List.mem n held))
          (List.sort_uniq compare calls)
      with
      | _ :: _ as ms -> Refuse ("the module has no " ^ String.concat ", " ms)
      | [] -> (
          let status m = List.assoc_opt m coverage in
          match
            List.find_map
              (fun m ->
                match status m with
                | Some (Wire_fstar.Private.Refused why) -> Some why
                | _ -> None)
              calls
          with
          | Some why -> Refuse why
          | None ->
              Prove
                (List.sort_uniq compare
                   (base
                   @ List.concat_map
                       (fun m ->
                         match status m with
                         | Some (Proved ts) -> List.map (fun t -> t ^ ".fst") ts
                         | _ -> [])
                       calls))))

(* The fields of [c]'s records, or why the glue cannot name its accessors. *)
let record c =
  match Record.v c with
  | r -> Ok r
  | exception Invalid_argument why ->
      Error ("the glue names no accessor of the codec: " ^ why)

(* The F* modules of the codec [c] of [label], declared as [m], for the
   OCaml and OxCaml targets, with 3d.exe's input, and what they prove of each
   operation; every operation refused where no 3D projection or no tree
   prints. *)
let fstar_case ~id ~label c m =
  let prefix = Fmt.str "C%d" id in
  let r = record c in
  let trees =
    List.map
      (fun t -> (t, tree ~what:label t m))
      Wire_gen.Target.[ ocaml; oxcaml ]
  in
  let lowered =
    List.filter_map
      (fun (t, x) -> Result.to_option x |> Option.map (fun x -> (t, x)))
      trees
  in
  let files =
    match Wire.Everparse.project ~mode:`Standalone c with
    | exception (Invalid_argument why | Failure why) -> Error ("3D: " ^ why)
    | s -> (
        match
          Wire_fstar.Private.files ~codec:prefix
            (Wire.Private.Gen.to_struct c)
            lowered
        with
        | Error why -> Error why
        | Ok files -> Ok (s, files))
  in
  let ops_of ~ox (t, x) =
    let all why = List.map (fun op -> (op, Fstar_case.Refuse why)) ops in
    match (x, files) with
    | Error why, _ | _, Error why -> all why
    | Ok tree, Ok _ ->
        let coverage =
          List.concat_map snd
            (Wire_fstar.Private.coverage
               (Wire.Private.Gen.to_struct c)
               [ (t, tree) ])
        in
        List.map
          (fun op -> (op, proof ~ox ~held:(names tree) ~coverage r op))
          ops
  in
  match trees with
  | [ o; x ] ->
      {
        prefix;
        ocaml = ops_of ~ox:false o;
        oxcaml = ops_of ~ox:true x;
        files = (match files with Ok (_, f) -> f | Error _ -> []);
        schema = (match files with Ok (s, _) -> Some s | Error _ -> None);
      }
  | _ -> assert false

(* The case of every codec [Wire_gen.v] declares, its trees all checked, and
   the refusal of every other. *)
let cases () =
  List.partition_map
    (fun (id, (label, Codec c)) ->
      match declared c with
      | exception Invalid_argument why -> Right (label, why)
      | m ->
          checked ~what:label m;
          Left (label, fstar_case ~id ~label c m))
    (List.mapi (fun i c -> (i, c)) codecs)

(* Each module of the generators' lists, its trees checked. *)
let listed () =
  List.iter
    (fun (source, ms) ->
      List.iter
        (fun t ->
          checked ~what:(source ^ " " ^ Wire_ocaml.name t) (Wire_ocaml.gen t))
        ms)
    lists

let pp_proof ppf = function
  | Fstar_case.Refuse why -> Fmt.pf ppf "Fstar_case.Refuse %S" why
  | Prove ms ->
      Fmt.pf ppf "Fstar_case.Prove [ %s ]"
        (String.concat "; " (List.map (Fmt.str "%S") ms))

let pp_case ppf c =
  let ops =
    Fmt.(
      list ~sep:(any "; ") (fun ppf (o, p) -> pf ppf "(%S, %a)" o pp_proof p))
  in
  Fmt.pf ppf "{ Fstar_case.prefix = %S; ocaml = [ %a ]; oxcaml = [ %a ] }"
    c.prefix ops c.ocaml ops c.oxcaml

let index file =
  listed ();
  let cases, refused = cases () in
  Out_channel.with_open_text file (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      Fmt.pf ppf
        "(* Generated by test/diff/gen_fstar.exe: what the F* proof of each \
         codec's trees says of each operation. *)@\n\
         @\n";
      pp_entries ~qualify:(Fmt.str "%a" pp_case) ~typ:"Fstar_case.case" ppf
        ("cases", cases);
      pp_entries ~qualify:(Fmt.str "%S") ~typ:"string" ppf ("refused", refused);
      Format.pp_print_flush ppf ())

(* In [dir], the F* modules of every codec with a 3D projection, the 3D
   3d.exe reads them with, and <prefix>.modules, the order F* checks them in,
   for make's F* lane. *)
let fstar dir =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let cases, _ = cases () in
  List.iter
    (fun (_, f) ->
      match f.schema with
      | None -> ()
      | Some s ->
          Wire.Everparse.write ~mode:`Standalone ~outdir:dir ~name:f.prefix
            [ s ];
          let write (file, text) =
            Out_channel.with_open_text (Filename.concat dir file) (fun oc ->
                output_string oc text)
          in
          List.iter write f.files;
          write
            ( f.prefix ^ ".modules",
              String.concat "\n" (List.map fst f.files) ^ "\n" ))
    cases

(* One line per scan the printer refuses in the trees of [target], the
   codec's label then the reason, sorted. *)
let refused target =
  let ops c =
    match target with
    | "ocaml" -> c.ocaml
    | "oxcaml" -> c.oxcaml
    | _ -> fail ~what:target "not a target: ocaml or oxcaml"
  in
  let cases, _ = cases () in
  List.filter_map
    (fun (label, c) ->
      match List.assoc_opt "scans" (ops c) with
      | Some (Fstar_case.Refuse why) -> Some (label ^ ": " ^ why)
      | _ -> None)
    cases
  |> List.sort_uniq String.compare
  |> List.iter print_endline

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [ "--fstar"; dir ] -> fstar dir
  | [ "--refused"; target ] -> refused target
  | [ file ] -> index file
  | _ ->
      Fmt.epr "usage: %s INDEX.ml | --fstar DIR | --refused (ocaml | oxcaml)@."
        Sys.argv.(0);
      exit 2
