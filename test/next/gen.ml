(* Writes the index {!Next_backend.INDEX} of the next form: for every codec of
   [Diff_backend.codecs], the module [Wire_ocaml_next] prints from
   [Wire_gen.ir], wrapped in the glue that hands its members to
   [Next_backend], with the operations its Rust tree refuses; for every module
   the generators of test/ocaml, bench/apps, bench/rust and examples/generated
   declare, its module compiled under its interface. Every tree, OCaml and
   Rust, is checked by [Ir.wf]: the generator fails, naming the module, on one
   that is not well formed, or on a raise of [Wire_gen.ir].

   The first file named on the command line is the index, the others the
   shards. With [--rust DIR], in [DIR] instead: the Rust of every module, and
   the [lib.rs] that compiles them as one [no_std] crate. *)

module Ir = Wire_gen.Ir
open Diff_glue

let lists =
  [
    ("test/ocaml", Ocaml_modules.all);
    ("bench/apps", Apps_modules.all);
    ("bench/rust", Flow_modules.all);
    ("examples/generated", Example_modules.all);
  ]

(* {1 Trees} *)

(* The tree of [m] for [target], which [Ir.wf] accepts: {!Wire_gen.closed}
   of it is the module the printers print. *)
let tree ~what target m =
  let fail fmt =
    Fmt.kstr
      (fun why ->
        Fmt.epr "%s: %s: %s@." Sys.argv.(0) what why;
        exit 1)
      fmt
  in
  match Wire_gen.ir target m with
  | exception ((Not_found | Invalid_argument _ | Failure _) as e) ->
      fail "Wire_gen.ir raised %s" (Printexc.to_string e)
  | tree -> (
      match Ir.wf tree with
      | Ok () -> tree
      | Error why -> fail "the tree is not well formed: %s" why)

let fns (m : Ir.modl) =
  List.concat_map (function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> []) m.items

let names tree = List.map (fun (f : Ir.fn) -> f.name) (fns tree)

(* {1 Calls}

   A member is called by its parameters' names: the buffer, its length, the
   window's offset and length, and a fold's consumer. *)

let arg ((l : Ir.label), (v : Ir.var)) =
  match (l, v.name) with
  | Pos, "buf" -> Some "b"
  | Pos, "length" -> Some "(Bytes.length b)"
  | Pos, "off" -> Some "o"
  | Pos, "len" -> Some "n"
  | Lab "off", _ -> Some "~off:o"
  | (Lab "len" | Opt "len"), _ -> Some "~len:n"
  | Lab "length", _ -> Some "~length:(Bytes.length b)"
  | Lab "init", _ -> Some "~init:[]"
  | Lab "f", _ -> Some "~f"
  | Lab "invalid", _ -> Some "~invalid"
  | _ -> None

let call (f : Ir.fn) =
  let args = List.map arg f.params in
  if List.exists Option.is_none args then None
  else
    Fmt.kstr Option.some "(Next.%s %s)" f.name
      (String.concat " " (List.filter_map Fun.id args))

let takes_len (f : Ir.fn) =
  List.exists
    (fun ((l : Ir.label), (v : Ir.var)) ->
      match l with
      | Lab "len" | Opt "len" -> true
      | Pos -> v.name = "len"
      | Lab _ | Opt _ -> false)
    f.params

let find tree name = List.find_opt (fun (f : Ir.fn) -> f.name = name) (fns tree)

(* {1 The glue} *)

(* The scanner of [check'] over the frames [Diff_ocaml] gives it: a record of
   constant size checked in a copy of its frame. *)
let check_scanner f c =
  let frame =
    if takes_len f then ""
    else
      "if o < 0 || n < 0 || n > Bytes.length b - o then None else let b = \
       Bytes.sub b o n and o = 0 in "
  in
  Fmt.str
    "{ Diff_ocaml.scan_name = \"next check'\"; scan_fields = []; scan = (fun b \
     o n -> %sif %s >= 0 then Some [] else None); scan_batch = None; \
     scan_index = None; scan_back = None; scan_reduce = None };@\n"
    frame c

(* {1 Why members are left out} *)

(* How many codecs each target leaves each member out of, by its reason. *)
let left = Hashtbl.create 64

(* [why] without the names of a codec, an accessor and a field, nor the
   type of a field, so that a reason counts once whatever codec gives it. *)
let normalise why =
  let words = String.split_on_char ' ' why in
  let rec go = function
    | "Lower_records:" :: _codec :: rest -> go rest
    | ("accessor" as a) :: _name :: rest -> a :: "X," :: go rest
    | ("field" as f) :: name :: rest when String.ends_with ~suffix:":" name ->
        f :: "X:" :: go rest
    | "type," :: _ -> [ "type" ]
    | w :: rest -> w :: go rest
    | [] -> []
  in
  String.concat " " (go words)

let note name left_out =
  List.iter
    (fun (member, why) ->
      let k = (name, member, normalise why) in
      Hashtbl.replace left k
        (1 + Option.value ~default:0 (Hashtbl.find_opt left k)))
    left_out

let pp_left () =
  List.iter
    (fun ((target, member, why), n) ->
      Fmt.epr "next-%s: %d codecs leave out %s: %s@." target n member why)
    (List.sort compare (List.of_seq (Hashtbl.to_seq left)))

(* A module of one target: the members its closed tree holds, and those
   {!Wire_gen.left_out} gives with the reason. *)
type held = { held : string list; left_out : (string * string) list }

let held target m lowered =
  {
    held = names (Wire_gen.closed lowered);
    left_out = Wire_gen.left_out target m;
  }

(* Why the module [h] lacks the members [ms]: the reason
   {!Wire_gen.left_out} gives for each. *)
let why h ms =
  let reasons m =
    match List.assoc_opt m h.left_out with
    | Some w -> [ m ^ ": " ^ normalise w ]
    | None -> []
  in
  match List.sort_uniq compare (List.concat_map reasons ms) with
  | [] -> "Wire_gen.left_out gives no reason for " ^ String.concat ", " ms
  | rs -> String.concat "; " rs

(* The source of why [h] refuses an operation that calls [calls], or [None]
   where it holds them all. *)
let lacks h calls =
  match
    List.filter
      (fun n -> not (List.mem n h.held))
      (List.sort_uniq compare calls)
  with
  | [] -> None
  | ms -> Fmt.kstr Option.some "%S" (why h ms)

let pp_strings ppf = function
  | [] -> Fmt.string ppf "[]"
  | l -> Fmt.pf ppf "[ %s ]" (String.concat "; " (List.map (Fmt.str "%S") l))

let needs_record = function
  | Record.Check | View | Set -> true
  | Validate | Decode | Encode -> false

let no_record = { Record.fields = []; setters = [] }

(* {1 OCaml} *)

(* Why the OCaml module [h] refuses [op] of the record [r], or [None] where
   it holds every member the glue of [op] calls. *)
let refusal h r op =
  match (r, op) with
  | Ok (r : Record.t), Record.Set when r.setters = [] ->
      Some "Diff_backend.no_setter"
  | Error why, op when needs_record op -> Fmt.kstr Option.some "%S" why
  | _ -> lacks h (Record.calls (Result.value ~default:no_record r) op)

(* The members of the module [Next] of the tree [lowered], [h] what it holds,
   whose records have the fields [r] and whose fold hands out [leaves]: each
   operation of [r] through the glue of today's form where the closed tree
   holds the members it calls, or the reason it refuses it. *)
let pp_members ppf (lowered, h, leaves, r) =
  let tree = Wire_gen.closed lowered in
  let step = Wire_gen.Parts.step_of "fold" in
  let walk =
    match find tree step with
    | Some f when Option.is_some (call f) ->
        Fmt.str "%a" (fun ppf ls -> pp_backend ~step ppf ~m:"Next" ls) leaves
    | _ -> ""
  in
  let check =
    match find tree "check'" with
    | Some f -> Option.fold ~none:"" ~some:(check_scanner f) (call f)
    | None -> ""
  in
  let scans =
    if walk ^ check = "" then
      Fmt.str "Error %s"
        (Option.value ~default:"\"the glue calls no walk of the module\""
           (lacks h [ step; "check'" ]))
    else Fmt.str "Ok [ %s%s ]" walk check
  in
  let op ppf o =
    match refusal h r o with
    | Some why -> Fmt.pf ppf "Error %s" why
    | None ->
        Fmt.pf ppf "Ok %a" (Record.pp_op (Result.value ~default:no_record r)) o
  in
  Fmt.pf ppf
    "let module M = Next in@\n\
     { Next_backend.present = %a;@\n\
     validate = %a;@\n\
     decode = %a;@\n\
     encode = %a;@\n\
     check = %a;@\n\
     view = %a;@\n\
     set = %a;@\n\
     scans = %s }"
    pp_strings (names tree) op Validate op Decode op Encode op Check op View op
    Set scans

(* {1 Rust} *)

(* What the Rust glue of a codec reads and writes: each scalar field of its
   root, by its accessor and its name in the codec, and each field a setter
   writes, by its accessor and its name. *)
type fields = {
  scalars : (string * string) list;
  settable : (string * string) list;
}

let fields c =
  let module V = Wire_gen.Records in
  match V.v c with
  | exception Invalid_argument why ->
      Error ("the glue names no accessor of the codec: " ^ why)
  | all ->
      Ok
        {
          scalars =
            List.filter_map
              (function
                | V.Scalar { name; field } -> Some (name, field.name)
                | _ -> None)
              all.root.members;
          settable =
            List.map
              (fun (acc, (f : Wire_gen.Plan.field)) -> (acc, f.name))
              (V.settable all.root);
        }

(* Each operation the Rust module [h] of the fields [r] refuses, with the
   source of why: those whose members it lacks, and the setters of a record
   with none. *)
let rust_refusals h r =
  let calls = function
    | "validate" -> Ok [ "validate" ]
    | "decode" -> Ok [ "decode"; "encode"; "size" ]
    | "encode" -> Ok [ "decode"; "encode" ]
    | "check" -> Result.map (fun r -> "check" :: List.map fst r.scalars) r
    | "set" ->
        Result.map
          (fun r ->
            "check"
            :: List.concat_map
                 (fun (acc, _) -> [ "set_" ^ acc; acc ])
                 r.settable)
          r
    | _ -> Ok [ "fold"; Wire_gen.Parts.for_each_of "fold" ]
  in
  List.filter_map
    (fun op ->
      let why =
        match (op, r) with
        | "set", Ok { settable = []; _ } -> Some "Diff_backend.no_setter"
        | _ -> (
            match calls op with
            | Error why -> Fmt.kstr Option.some "%S" why
            | Ok calls -> lacks h calls)
      in
      Option.map (fun why -> (op, why)) why)
    [ "validate"; "decode"; "encode"; "check"; "set"; "scans" ]

(* The Rust glue of a codec: its case in the crate, the fields it reads, and
   the operations it refuses. *)
type rust_case = {
  id : int;
  fields : fields option;
  leaves : Fold_paths.leaf list;  (** The fields its fold hands out. *)
  refusals : (string * string) list;
}

let pp_rust_case ppf c =
  let scalars, settable =
    match c.fields with Some f -> (f.scalars, f.settable) | None -> ([], [])
  in
  Fmt.pf ppf
    "{ Next_backend.id = %d; outputs = %a; names = [ %a ]; setters = %a; fold \
     = %a; refusals = [ %a ] }"
    c.id pp_strings (List.map fst scalars)
    Fmt.(list ~sep:(any "; ") (fun ppf (a, n) -> pf ppf "(%S, %S)" a n))
    scalars pp_strings (List.map snd settable) pp_strings
    (Fold_paths.outputs c.leaves)
    Fmt.(list ~sep:(any "; ") (fun ppf (o, w) -> pf ppf "(%S, %s)" o w))
    c.refusals

(* The name Wire_rust_next prints for the member [n]. *)
let rust_ident = Wire.Private.Names.rust_ident

(* The module [g<id>] of the crate: [call] runs the operations of
   {!Diff_rust} the case does not refuse on the module [c<id>]. *)
let pp_rust_call ppf c =
  let does op = not (List.mem_assoc op c.refusals) in
  Fmt.pf ppf
    "mod g%d {@\n\
    \    use super::c%d as m;@\n\
    \    use super::Out;@\n\
     @\n\
    \    errors!(m);@\n\
     @\n\
    \    pub fn call(a: &[i64], buf: &[u8], out: &mut [u8], res: &mut [i64], \
     txt: &mut [u8]) -> i32 {@\n\
    \        let off = a[3];@\n\
    \        match a[0] {@\n"
    c.id c.id;
  if does "validate" then
    Fmt.pf ppf
      "            0 => match m::validate(buf, off) { Ok(()) => 0, Err(e) => \
       err(e, res, txt) },@\n";
  if does "decode" then
    Fmt.pf ppf
      "            1 => match m::decode(buf, off) {@\n\
      \                Ok(r) => match m::size(r.clone()) {@\n\
      \                    Ok(n) if n >= 0 && n as usize <= out.len() => match \
       m::encode(r, &mut out[..n as usize], 0) {@\n\
      \                        Ok(()) => { res[0] = n; 0 }@\n\
      \                        Err(e) => 100 + err(e, res, txt),@\n\
      \                    },@\n\
      \                    Ok(_) => -2,@\n\
      \                    Err(e) => 100 + err(e, res, txt),@\n\
      \                },@\n\
      \                Err(e) => err(e, res, txt),@\n\
      \            },@\n";
  if does "encode" then
    Fmt.pf ppf
      "            2 => match m::decode(buf, 0) {@\n\
      \                Ok(r) => match m::encode(r, out, off) { Ok(()) => 0, \
       Err(e) => err(e, res, txt) },@\n\
      \                Err(e) => 200 + err(e, res, txt),@\n\
      \            },@\n";
  (match c.fields with
  | Some f when does "set" ->
      Fmt.pf ppf
        "            3 => match m::check(buf, 0) {@\n\
        \                Ok(v) => {@\n";
      List.iter
        (fun (acc, _) ->
          Fmt.pf ppf
            "                    if let Err(e) = m::%s(out, off, v.%s()) { \
             return err(e, res, txt); }@\n"
            (rust_ident ("set_" ^ acc))
            (rust_ident acc))
        f.settable;
      Fmt.pf ppf
        "                    0@\n\
        \                }@\n\
        \                Err(e) => 200 + err(e, res, txt),@\n\
        \            },@\n"
  | _ -> ());
  (match c.fields with
  | Some f when does "check" ->
      Fmt.pf ppf
        "            4 => match m::check(buf, off) {@\n\
        \                Ok(v) => {@\n";
      List.iteri
        (fun i (acc, _) ->
          Fmt.pf ppf "                    res[%d] = Out::out(v.%s());@\n" i
            (rust_ident acc))
        f.scalars;
      Fmt.pf ppf
        "                    1@\n\
        \                }@\n\
        \                Err(_) => 0,@\n\
        \            },@\n"
  | _ -> ());
  if does "scans" then (
    Fmt.pf ppf
      "            op => {@\n\
      \                let sel = a[2];@\n\
      \                let neg = a[3] < 0 || a[4] < 0;@\n\
      \                let off = a[3] as usize;@\n\
      \                let len = a[4] as usize;@\n\
      \                match sel {@\n";
    Diff_glue.pp_rust_fold ppf 0 (Fmt.str "c%d" c.id, c.leaves);
    Fmt.pf ppf "                _ => -1,@\n            }@\n            }@\n");
  Fmt.pf ppf "            _ => -1,@\n        }@\n    }@\n}@\n@\n"

(* The module [Next] of [m] under its interface. *)
let pp_module ppf m =
  Fmt.pf ppf
    "let module Next = struct@\n\
     %s@\n\
     end in@\n\
     let module _ : sig@\n\
     %s@\n\
     end = Next in@\n"
    (Wire_ocaml_next.to_ml ~target:`OCaml m)
    (Wire_ocaml_next.to_mli ~target:`OCaml m)

(* The declaration of [c] for every language whose fold hands out every
   field the references name that [Wire_gen.v] takes in a fold, and those
   fields. Raises [Invalid_argument] where [Wire_gen.v] refuses [c]. *)
let declared c =
  let declare paths =
    Wire_gen.v ~name:"m" ~folds:[ Wire_gen.fold_paths paths ] c
  in
  let leaves = Fold_paths.accepted declare (Fold_paths.leaves c) in
  (declare (List.map (fun (l : Fold_paths.leaf) -> l.path) leaves), leaves)

(* The fields of [c]'s records, or why the glue cannot name its accessors. *)
let record c =
  match Record.v c with
  | r -> Ok r
  | exception Invalid_argument why ->
      Error ("the glue names no accessor of the codec: " ^ why)

type codec = Codec : 'r Wire.Codec.t -> codec

(* Every codec of [Diff_backend.codecs] with a module, in the order of the
   case numbers of the Rust crate. *)
let codecs =
  List.map
    (fun (label, Fuzz_gen.Pack g) -> (label, Codec (Fuzz_gen.codec g)))
    Diff_ocaml.scan_codecs
  @ List.map
      (fun (Diff_codecs.Scan c) -> (c.label, Codec c.codec))
      Diff_codecs.scan_cases
  @ List.map (fun (label, Any c, _) -> (label, Codec c)) schemas

let case_id label =
  let rec go i = function
    | [] -> Fmt.failwith "%s: no codec %s" Sys.argv.(0) label
    | (l, _) :: _ when l = label -> i
    | _ :: rest -> go (i + 1) rest
  in
  go 0 codecs

(* The Rust glue of the codec [c] of [label], declared as [m] with a fold
   of [leaves]. *)
let rust_case ~label c (m, leaves) =
  let rust = tree ~what:label Wire_gen.Target.rust m in
  let h = held Wire_gen.Target.rust m rust in
  let f = fields c in
  {
    id = case_id label;
    fields = Result.to_option f;
    leaves;
    refusals = rust_refusals h f;
  }

(* {1 F*} *)

(* What the F* proof says of each operation of a codec's tree for one target:
   refused, for the node F* has no model of or a member the tree lacks, or
   stated by the proof modules of the members its glue calls, by the step
   module F* types them in, which keeps every read in bounds, and by the
   reading they are stated against: F* checks a module whose dependency
   failed against that dependency's text, so each must verify. *)
type proof = Refuse of string | Prove of string list

type fstar_case = {
  prefix : string;
  ocaml : (string * proof) list;
  oxcaml : (string * proof) list;
  files : (string * string) list;
  schema : Wire.Everparse.t option;  (** 3d.exe's input. *)
}

let fstar_ops ~ox h r coverage =
  let base =
    [ "Flat.fsti"; "Flat.fst"; "Visitor.fsti" ]
    @ if ox then [ "OxStep.fst" ] else [ "Step.fst" ]
  in
  let calls = function
    | "validate" -> Ok (Record.calls no_record Validate)
    | "decode" -> Ok (Record.calls no_record Decode)
    | "encode" -> Ok (Record.calls no_record Encode)
    | "scans" -> Ok [ Wire_gen.Parts.step_of "fold" ]
    | op -> (
        let op : Record.op =
          match op with "check" -> Check | "view" -> View | _ -> Set
        in
        match r with Ok r -> Ok (Record.calls r op) | Error why -> Error why)
  in
  let proof op : proof =
    match calls op with
    | Error why -> Refuse why
    | Ok calls -> (
        match lacks h calls with
        | Some why -> Refuse (Scanf.sscanf why "%S" Fun.id)
        | None -> (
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
                           | Some (Proved ts) ->
                               List.map (fun t -> t ^ ".fst") ts
                           | _ -> [])
                         calls))))
  in
  List.map
    (fun op -> (op, proof op))
    [ "validate"; "decode"; "encode"; "check"; "view"; "set"; "scans" ]

(* The F* modules of the codec [c] of [label], declared as [m], for the
   OCaml and OxCaml targets, with 3d.exe's input, and what they prove of each
   operation; every operation refused where no 3D projection or no fold
   reading prints. *)
let fstar_case ~label c m =
  let prefix = Fmt.str "C%d" (case_id label) in
  let r = record c in
  let targets = Wire_gen.Target.[ (false, ocaml); (true, oxcaml) ] in
  let trees = List.map (fun (ox, t) -> (ox, t, tree ~what:label t m)) targets in
  let all why = List.map (fun op -> (op, Refuse why)) in
  let files =
    match Wire.Everparse.project ~mode:`Standalone c with
    | exception (Invalid_argument why | Failure why) -> Error ("3D: " ^ why)
    | s -> (
        match
          Wire_fstar.Private.files ~codec:prefix
            (Wire.Private.Gen.to_struct c)
            (List.map (fun (_, t, tree) -> (t, tree)) trees)
        with
        | Error why -> Error why
        | Ok files -> Ok (s, files))
  in
  let ops (ox, t, tree) =
    match files with
    | Error why ->
        all why
          [ "validate"; "decode"; "encode"; "check"; "view"; "set"; "scans" ]
    | Ok _ ->
        let coverage =
          List.concat_map snd (Wire_fstar.Private.coverage [ (t, tree) ])
        in
        fstar_ops ~ox (held t m tree) r coverage
  in
  match trees with
  | [ o; x ] ->
      {
        prefix;
        ocaml = ops o;
        oxcaml = ops x;
        files = (match files with Ok (_, f) -> f | Error _ -> []);
        schema = (match files with Ok (s, _) -> Some s | Error _ -> None);
      }
  | _ -> assert false

let pp_proof ppf = function
  | Refuse why -> Fmt.pf ppf "Next_backend.Refuse %S" why
  | Prove ms -> Fmt.pf ppf "Next_backend.Prove %a" pp_strings ms

let pp_fstar_case ppf c =
  let ops =
    Fmt.(
      list ~sep:(any "; ") (fun ppf (o, p) -> pf ppf "(%S, %a)" o pp_proof p))
  in
  Fmt.pf ppf "{ Next_backend.prefix = %S; ocaml = [ %a ]; oxcaml = [ %a ] }"
    c.prefix ops c.ocaml ops c.oxcaml

(* The next form of the codec [c] of [label], the source of its members
   under [head] and its Rust glue; or the refusal of [Wire_gen.v]. *)
let codec_def ~label ~name ~head c =
  match declared c with
  | exception Invalid_argument why -> Error (label, why)
  | m, leaves ->
      let ocaml = tree ~what:label Wire_gen.Target.ocaml m in
      let h = held Wire_gen.Target.ocaml m ocaml in
      note "ocaml" h.left_out;
      let rust = rust_case ~label c (m, leaves) in
      note "rust" (Wire_gen.left_out Wire_gen.Target.rust m);
      let fstar = fstar_case ~label c m in
      let src =
        Fmt.str "%s%a%a@\n@\n" head pp_module m pp_members
          (ocaml, h, leaves, record c)
      in
      Ok ((label, { name; src }), (label, rust), (label, fstar))

let sampled () =
  List.mapi
    (fun i (label, Fuzz_gen.Pack g) ->
      codec_def ~label ~name:(Fmt.str "sampled_%d" i)
        ~head:(Fmt.str "let sampled_%d (_ : Fuzz_gen.packed) =@\n" i)
        (Fuzz_gen.codec g))
    Diff_ocaml.scan_codecs

let structured () =
  List.mapi
    (fun i (Diff_codecs.Scan c) ->
      codec_def ~label:c.label ~name:(Fmt.str "case_%d" i)
        ~head:(Fmt.str "let case_%d () =@\n" i)
        c.codec)
    Diff_codecs.scan_cases
  @ List.mapi
      (fun i (label, Any c, _) ->
        codec_def ~label ~name:(Fmt.str "schema_%d" i)
          ~head:(Fmt.str "let schema_%d () =@\n" i)
          c)
      schemas

(* Each module of the generators' lists, compiled under its interface. *)
let listed () =
  List.concat_map
    (fun (source, ms) ->
      List.mapi
        (fun i today ->
          let m = Wire_ocaml.gen today in
          let what = source ^ " " ^ Wire_ocaml.name today in
          ignore (tree ~what Wire_gen.Target.ocaml m);
          ignore (tree ~what Wire_gen.Target.rust m);
          note "ocaml" (Wire_gen.left_out Wire_gen.Target.ocaml m);
          note "rust" (Wire_gen.left_out Wire_gen.Target.rust m);
          let name =
            Fmt.str "listed_%s_%d"
              (String.map (function '/' -> '_' | c -> c) source)
              i
          in
          { name; src = Fmt.str "let %s () =@\n%a()@\n@\n" name pp_module m })
        ms)
    lists

let header =
  "(* Generated by test/next/gen.exe: the modules of the next form and the \
   glue that hands them to Next_backend. *)\n\n"

let write_index file ~qualify ~sampled ~structured ~refused ~rust ~fstar ~listed
    =
  Out_channel.with_open_text file (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      Fmt.pf ppf "%s" header;
      pp_entries ~qualify ~typ:"(Fuzz_gen.packed -> Next_backend.members)" ppf
        ("sampled", sampled);
      pp_entries ~qualify ~typ:"(unit -> Next_backend.members)" ppf
        ("structured", structured);
      pp_entries ~qualify:(Fmt.str "%S") ~typ:"string" ppf ("refused", refused);
      pp_entries
        ~qualify:(Fmt.str "%a" pp_rust_case)
        ~typ:"Next_backend.rust" ppf ("rust", rust);
      pp_entries
        ~qualify:(Fmt.str "%a" pp_fstar_case)
        ~typ:"Next_backend.fstar" ppf ("fstar", fstar);
      Fmt.pf ppf "let listed : (unit -> unit) list =@\n  [@\n";
      List.iter (fun d -> Fmt.pf ppf "    %s;@\n" (qualify d)) listed;
      Fmt.pf ppf "  ]@.")

(* {1 The crate} *)

let slug s =
  String.map
    (function ('a' .. 'z' | '0' .. '9') as c -> c | _ -> '_')
    (String.lowercase_ascii s)

(* The crate of every module in [dir]: the module [c<id>] of each codec and
   the glue [g<id>] that runs its operations through [wire_rs_call], and
   each module of the generators' lists, compiled. *)
let rust dir =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let write name m =
    Out_channel.with_open_text
      (Filename.concat dir (name ^ ".rs"))
      (fun oc -> output_string oc (Wire_rust_next.to_rs m))
  in
  let cases =
    List.filter_map
      (fun (label, Codec c) ->
        match declared c with
        | exception Invalid_argument _ -> None
        | d ->
            let case = rust_case ~label c d in
            let m = fst d in
            write (Fmt.str "c%d" case.id) m;
            Some case)
      codecs
  in
  let listed =
    List.concat_map
      (fun (source, ms) ->
        List.map
          (fun t -> (source ^ " " ^ Wire_ocaml.name t, Wire_ocaml.gen t))
          ms)
      lists
    |> List.mapi (fun i (what, m) ->
        ignore (tree ~what Wire_gen.Target.rust m);
        let name = Fmt.str "l%d_%s" i (slug (Wire_gen.name m)) in
        write name m;
        name)
  in
  Out_channel.with_open_text (Filename.concat dir "lib.rs") (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      Fmt.pf ppf "%s@\n" rust_prelude;
      List.iter (fun c -> Fmt.pf ppf "mod c%d;@\n" c.id) cases;
      List.iter (Fmt.pf ppf "mod %s;@\n") listed;
      Fmt.pf ppf "@\n";
      List.iter (pp_rust_call ppf) cases;
      pp_rust_dispatch ppf
        (List.map (fun c -> (c.id, fst (List.nth codecs c.id))) cases);
      Fmt.pf ppf "@.")

(* {1 The F* modules} *)

(* In [dir], the F* modules of every codec with a 3D projection and a fold
   reading, and the 3D 3d.exe reads them with, for make's F* lane. *)
let fstar dir =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  List.iter
    (fun (label, Codec c) ->
      match declared c with
      | exception Invalid_argument _ -> ()
      | m, _ -> (
          let f = fstar_case ~label c m in
          match f.schema with
          | None -> ()
          | Some s ->
              Wire.Everparse.write ~mode:`Standalone ~outdir:dir ~name:f.prefix
                [ s ];
              List.iter
                (fun (file, text) ->
                  Out_channel.with_open_text (Filename.concat dir file)
                    (fun oc -> output_string oc text))
                f.files))
    codecs

let usage () =
  Fmt.epr "usage: %s INDEX.ml SHARD.ml... | --rust DIR | --fstar DIR@."
    Sys.argv.(0);
  exit 2

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [ "--rust"; dir ] -> rust dir
  | [ "--fstar"; dir ] -> fstar dir
  | [] | [ _ ] -> usage ()
  | index :: shards ->
      let split l =
        List.partition_map (function Ok x -> Left x | Error r -> Right r) l
      in
      let sampled, sampled_refused = split (sampled ()) in
      let structured, structured_refused = split (structured ()) in
      let listed = listed () in
      let defs l = List.map (fun ((_, d), _, _) -> d) l in
      let all = defs sampled @ defs structured @ listed in
      let shards = Array.of_list shards in
      let owner = assign (Array.length shards) all in
      Array.iteri
        (fun k file ->
          write_shard ~header ~warnings:"-26-27-32-33-35-37-60-69" file
            (List.filter (fun d -> owner d.name = k) all))
        shards;
      let qualify d = module_name shards.(owner d.name) ^ "." ^ d.name in
      let fst3 (a, _, _) = a and snd3 (_, b, _) = b and thd3 (_, _, c) = c in
      write_index index ~qualify ~sampled:(List.map fst3 sampled)
        ~structured:(List.map fst3 structured)
        ~refused:(sampled_refused @ structured_refused)
        ~rust:(List.map snd3 (sampled @ structured))
        ~fstar:(List.map thd3 (sampled @ structured))
        ~listed;
      pp_left ()
