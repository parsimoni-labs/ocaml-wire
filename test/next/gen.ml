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

(* The members of [calls] the closed tree of [lowered] does not hold: those
   [lowered] lacks, and those it holds that {!Wire_gen.closed} drops. *)
let missing ~lowered calls =
  let held = names (Wire_gen.closed lowered) and all = names lowered in
  let absent =
    List.filter (fun n -> not (List.mem n held)) (List.sort_uniq compare calls)
  in
  let dropped, lacks = List.partition (fun n -> List.mem n all) absent in
  if absent = [] then None else Some (lacks, dropped)

let pp_strings ppf = function
  | [] -> Fmt.string ppf "[]"
  | l -> Fmt.pf ppf "[ %s ]" (String.concat "; " (List.map (Fmt.str "%S") l))

(* The source of the reason for the members {!missing} answers. *)
let lacks (lacks, dropped) =
  Fmt.str "(Next_backend.lacks ~dropped:%a %a)" pp_strings dropped pp_strings
    lacks

let needs_record = function
  | Record.Check | View | Set -> true
  | Validate | Decode | Encode -> false

let no_record = { Record.fields = []; setters = [] }

(* Why the module of [lowered] refuses [op] of the record [r], or [None]
   where it holds every member the glue of [op] calls. *)
let refusal ~lowered r op =
  match (r, op) with
  | Ok (r : Record.t), Record.Set when r.setters = [] ->
      Some "Diff_backend.no_setter"
  | Error why, op when needs_record op -> Fmt.kstr Option.some "%S" why
  | _ ->
      let r = Result.value ~default:no_record r in
      Option.map lacks (missing ~lowered (Record.calls r op))

(* The members of the module [Next] of the tree [lowered], whose records
   have the fields [r] and whose fold hands out [leaves]: each operation of
   [r] through the glue of today's form where the closed tree holds the
   members it calls, or the reason it refuses it. *)
let pp_members ppf (lowered, leaves, r) =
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
  let op ppf o =
    match refusal ~lowered r o with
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
     scans = [ %s%s ] }"
    pp_strings (names tree) op Validate op Decode op Encode op Check op View op
    Set walk check

(* Each operation the Rust tree [lowered] of the record [r] refuses, with
   why. *)
let rust_refusals ~lowered r =
  List.filter_map
    (fun o ->
      Option.map (fun why -> (Record.op_name o, why)) (refusal ~lowered r o))
    Record.ops
  @ Option.fold ~none:[]
      ~some:(fun l -> [ ("scans", lacks l) ])
      (missing ~lowered [ Wire_gen.Parts.step_of "fold" ])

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

(* The next form of the codec [c] of [label], the source of its members
   under [head] and the operations its Rust tree refuses; or the refusal of
   [Wire_gen.v]. *)
(* {1 Why members are left out} *)

(* How many codecs each target leaves each member out of, by its reason. *)
let left = Hashtbl.create 64

(* [why] without the names of a codec and of an accessor, so that a reason
   counts once whatever codec gives it. *)
let normalise why =
  let words = String.split_on_char ' ' why in
  let rec go = function
    | "Lower_records:" :: _codec :: rest -> go rest
    | ("accessor" as a) :: _name :: rest -> a :: "X," :: go rest
    | w :: rest -> w :: go rest
    | [] -> []
  in
  String.concat " " (go words)

let note target name m =
  List.iter
    (fun (member, why) ->
      let k = (name, member, normalise why) in
      Hashtbl.replace left k
        (1 + Option.value ~default:0 (Hashtbl.find_opt left k)))
    (Wire_gen.left_out target m)

let pp_left () =
  List.iter
    (fun ((target, member, why), n) ->
      Fmt.epr "next-%s: %d codecs leave out %s: %s@." target n member why)
    (List.sort compare (List.of_seq (Hashtbl.to_seq left)))

let codec_def ~label ~name ~head c =
  match declared c with
  | exception Invalid_argument why -> Error (label, why)
  | m, leaves ->
      let ocaml = tree ~what:label Wire_gen.Target.ocaml m in
      let rust = tree ~what:label Wire_gen.Target.rust m in
      note Wire_gen.Target.ocaml "ocaml" m;
      note Wire_gen.Target.rust "rust" m;
      let r = record c in
      let src =
        Fmt.str "%s%a%a@\n@\n" head pp_module m pp_members (ocaml, leaves, r)
      in
      Ok ((label, { name; src }), (label, rust_refusals ~lowered:rust r))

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
          note Wire_gen.Target.ocaml "ocaml" m;
          note Wire_gen.Target.rust "rust" m;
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

let write_index file ~qualify ~sampled ~structured ~refused ~rust ~listed =
  Out_channel.with_open_text file (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      Fmt.pf ppf "%s" header;
      pp_entries ~qualify ~typ:"(Fuzz_gen.packed -> Next_backend.members)" ppf
        ("sampled", sampled);
      pp_entries ~qualify ~typ:"(unit -> Next_backend.members)" ppf
        ("structured", structured);
      pp_entries ~qualify:(Fmt.str "%S") ~typ:"string" ppf ("refused", refused);
      pp_entries
        ~qualify:(fun l ->
          Fmt.str "[ %a ]"
            Fmt.(list ~sep:(any "; ") (fun ppf (o, w) -> pf ppf "(%S, %s)" o w))
            l)
        ~typ:"(string * string) list" ppf ("rust", rust);
      Fmt.pf ppf "let listed : (unit -> unit) list =@\n  [@\n";
      List.iter (fun d -> Fmt.pf ppf "    %s;@\n" (qualify d)) listed;
      Fmt.pf ppf "  ]@.")

(* {1 Rust} *)

let slug s =
  String.map
    (function ('a' .. 'z' | '0' .. '9') as c -> c | _ -> '_')
    (String.lowercase_ascii s)

type codec = Codec : 'r Wire.Codec.t -> codec

let rust dir =
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let codecs =
    List.filter_map
      (fun (label, Fuzz_gen.Pack g) -> Some (label, Codec (Fuzz_gen.codec g)))
      Diff_ocaml.scan_codecs
    @ List.map
        (fun (Diff_codecs.Scan c) -> (c.label, Codec c.codec))
        Diff_codecs.scan_cases
    @ List.map (fun (label, Any c, _) -> (label, Codec c)) schemas
  in
  let modules =
    List.filter_map
      (fun (label, Codec c) ->
        match declared c with
        | m, _ -> Some (label, m)
        | exception Invalid_argument _ -> None)
      codecs
    @ List.concat_map
        (fun (source, ms) ->
          List.map
            (fun t -> (source ^ " " ^ Wire_ocaml.name t, Wire_ocaml.gen t))
            ms)
        lists
  in
  let names =
    List.mapi
      (fun i (what, m) ->
        ignore (tree ~what Wire_gen.Target.rust m);
        let name = Fmt.str "m%d_%s" i (slug (Wire_gen.name m)) in
        Out_channel.with_open_text
          (Filename.concat dir (name ^ ".rs"))
          (fun oc -> output_string oc (Wire_rust_next.to_rs m));
        name)
      modules
  in
  Out_channel.with_open_text (Filename.concat dir "lib.rs") (fun oc ->
      output_string oc "#![no_std]\n";
      List.iter (fun n -> output_string oc ("pub mod " ^ n ^ ";\n")) names)

let usage () =
  Fmt.epr "usage: %s INDEX.ml SHARD.ml... | --rust DIR@." Sys.argv.(0);
  exit 2

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [ "--rust"; dir ] -> rust dir
  | [] | [ _ ] -> usage ()
  | index :: shards ->
      let split l =
        List.partition_map (function Ok x -> Left x | Error r -> Right r) l
      in
      let sampled, sampled_refused = split (sampled ()) in
      let structured, structured_refused = split (structured ()) in
      let listed = listed () in
      let defs l = List.map (fun ((_, d), _) -> d) l in
      let all = defs sampled @ defs structured @ listed in
      let shards = Array.of_list shards in
      let owner = assign (Array.length shards) all in
      Array.iteri
        (fun k file ->
          write_shard ~header ~warnings:"-26-27-32-33-35-37-60-69" file
            (List.filter (fun d -> owner d.name = k) all))
        shards;
      let qualify d = module_name shards.(owner d.name) ^ "." ^ d.name in
      write_index index ~qualify ~sampled:(List.map fst sampled)
        ~structured:(List.map fst structured)
        ~refused:(sampled_refused @ structured_refused)
        ~rust:(List.map snd (sampled @ structured))
        ~listed;
      pp_left ()
