(* Translation validation of the code Wire_ocaml generates.

   main.exe [OPTION]... SPECS FILE:KIND:PARSER:BOUND...

   For each entry of the generated module FILE (KIND says which: record, or
   step/N and step-ox/N for the fold [fold_step] on OCaml and on OxCaml, N
   the shortest stride fold_step_frames walks without frame checks), proves
   with Z3
   that every unchecked read is inside the buffer and inside the window the
   entry is given, that every shift amount is in range, that no input
   raises, and, when the entry answers accept or reject, that on each path
   it accepts exactly the windows the EverParse parser PARSER accepts, as
   [3d.exe --emit_smt_encoding] states it, for windows of up to BOUND bytes
   (any size with --any-size). SPECS is the directory of the .3d files.

   --bounds-only skips the specification, --only ENTRY keeps one entry,
   --expect-refuted P succeeds when a property holding P is refuted, --jobs
   and --timeout set the Z3 processes and their seconds, --keep keeps the
   scripts.

   --classify-checks takes each check of each entry with an answer out in
   turn (--check LINE:COL or its text keeps one) and says whether it is
   needed for safety, for semantics, or redundant: an entry with a
   specification answers accept or reject, and the frame loop with any
   arguments answers whether it raises, for its argument checks only.
   --expect C1,C2 fails unless some check is classified and every one is of
   those classes.

   FILE:der:DER:BOUND walks the DER validator instead: FILE calls lib/der.ml,
   given as DER, as Der, and its entries answer accept or reject, a call of
   one of [der_rejects] being the answer reject. The answer has no SMT
   specification: the F* proofs of proofs/asn1 state it the one of
   EverParse's ASN.1 specification. So the walk proves the reads in bounds
   and classifies the checks, comparing the code without a check with the
   code with it, on windows of up to BOUND bytes. *)

let read file = In_channel.with_open_bin file In_channel.input_all

(* The SMT encoding EverParse gives of the parsers of [file]. *)
let spec_prelude ~threed file =
  let outdir = Filename.temp_dir "wire-verify" "" in
  let out = Filename.concat outdir "smt.out" in
  let fd = Unix.openfile out [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
  let pid =
    Unix.create_process threed
      [| threed; "--emit_smt_encoding"; "--odir"; outdir; file |]
      Unix.stdin fd Unix.stderr
  in
  Unix.close fd;
  (match Unix.waitpid [] pid with
  | _, Unix.WEXITED 0 -> ()
  | _ -> Fmt.failwith "%s --emit_smt_encoding %s failed" threed file);
  let text = read out in
  Sys.remove out;
  (try Sys.rmdir outdir with Sys_error _ -> ());
  (* 3d.exe prints its progress on the same channel as the encoding. *)
  String.split_on_char '\n' text
  |> List.filter (fun l ->
      not
        (String.starts_with ~prefix:"Processing files:" l
        || String.starts_with ~prefix:"Not emitting" l))
  |> String.concat "\n"

open Symex

let buf = Buffer_input "buf"
let b = Buffer_input "b"

let entry ?(pre = "true") ?spec ?(misuse = false) ?(contracts = [])
    ?(answers = false) ?checks_in ~bound ~inputs ~window name expr =
  {
    Check.name;
    inputs;
    pre;
    expr;
    window;
    spec;
    bound;
    misuse;
    contracts;
    answers;
    checks_in;
  }

(* The parameters of the top-level function [name]; none when the module
   has no such function, whose entry then fails as it is walked. *)
let function_params ctx name =
  match Hashtbl.find_opt ctx.globals name with
  | Some (Unevaluated ({ pexp_desc = Pexp_function (params, _, _); _ }, _)) ->
      params
  | _ -> []

(* The name a parameter binds, under its type constraint. *)
let param_var (p : Parsetree.function_param) =
  match p.pparam_desc with
  | Pparam_val (Nolabel, None, pat) -> (
      match pat.ppat_desc with
      | Ppat_var { txt; _ }
      | Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, _) ->
          Some txt
      | _ -> None)
  | _ -> None

(* The accessors of the views of a record module: its top-level functions of
   a buffer [b] and a view [v], but its setters. *)
let accessors ctx =
  Hashtbl.fold
    (fun k _ acc ->
      if String.contains k '.' || String.starts_with ~prefix:"set_" k then acc
      else
        match List.map param_var (function_params ctx k) with
        | [ Some "b"; Some "v" ] -> k :: acc
        | _ -> acc)
    ctx.globals []
  |> List.sort_uniq String.compare

(* A record module: [is_valid buf off], [check b len off] and every
   accessor behind a check. *)
let record ~spec ~bound ctx =
  let viewed = [ b; Int_input "len"; Int_input "off" ] in
  let pre = "len = Bytes.length b" and window = ("off", "len - off") in
  let checked = "check b len off" in
  entry ~spec ~bound ~inputs:[ buf; Int_input "off" ]
    ~window:("off", "Bytes.length buf - off")
    "is_valid" "is_valid buf off"
  :: entry ~pre ~spec ~bound ~inputs:viewed ~window "check"
       (Fmt.str "ok (%s)" checked)
  :: List.map
       (fun v ->
         entry ~pre ~bound ~inputs:viewed ~window (v ^ " after check")
           (Fmt.str "let c = %s in if ok c then %s b (get c) else 0" checked v))
       (accessors ctx)

(* What fold_frames must establish of each frame it hands frames_record,
   which is proved as an entry of its own from it. *)
let frame_pre min_stride =
  Fmt.str "stop >= %d && base >= 0 && base <= Bytes.length buf - stop"
    min_stride

(* The same, on OxCaml, where frames_record takes positions as int64_u. *)
let frame_pre_ox min_stride =
  Fmt.str
    "stop >= %dL && base >= 0L && base <= Int64.sub (Int64.of_int \
     (Bytes.length buf)) stop"
    min_stride

(* The arguments the frame loop loads ahead of [record]'s walk, each with
   the expression of the frame start [base] that the loop binds it to for a
   frame it walks alone (the unrolled loop binds the same load at each of
   its frame starts, then renames it): frames_record is proved for frames
   whose arguments hold what those expressions read, and each call of the
   loop is checked to pass that. *)
let loaded_ahead ctx ~record ~frames =
  let standard = [ "buf"; "base"; "stop"; "current" ] in
  let ahead =
    List.filter_map
      (fun (p : Parsetree.function_param) ->
        match p.pparam_desc with
        | Pparam_val (Labelled l, _, _) when not (List.mem l standard) -> Some l
        | _ -> None)
      (function_params ctx record)
  in
  let body () =
    match Hashtbl.find_opt ctx.globals frames with
    | Some (Unevaluated (e, _)) -> e
    | _ -> Fmt.failwith "%s is not a top-level function" frames
  in
  List.map
    (fun x ->
      let found = ref [] in
      let expr it (e : Parsetree.expression) =
        (match e.pexp_desc with
        | Pexp_let (_, vbs, _) ->
            List.iter
              (fun (vb : Parsetree.value_binding) ->
                match (vb.pvb_pat.ppat_desc, vb.pvb_expr.pexp_desc) with
                | Ppat_var _, Pexp_ident _ ->
                    (* the unrolled loop renames what it loaded *) ()
                | Ppat_var { txt; _ }, _ when String.equal txt x ->
                    found :=
                      Pprintast.string_of_expression vb.pvb_expr :: !found
                | _ -> ())
              vbs
        | _ -> ());
        Ast_iterator.default_iterator.expr it e
      in
      let it = { Ast_iterator.default_iterator with expr } in
      it.expr it (body ());
      match List.sort_uniq String.compare !found with
      | [ e ] -> (x, e)
      | _ ->
          Fmt.failwith "%s binds %s, which %s takes, %d times instead of once"
            frames x record (List.length !found))
    ahead

(* The precondition of the frame loop's body, as its calls state it (on
   OxCaml over int64_u positions) and as its entry states it over int
   positions: the frame and the fields loaded ahead of it, which the entry
   takes as inputs of their own type. *)
let frame_contract ~ox ~min_stride ahead =
  let holds = List.map (fun (x, e) -> Fmt.str " && %s = (%s)" x e) ahead in
  if not ox then
    let pre = String.concat "" (frame_pre min_stride :: holds) in
    (pre, pre)
  else
    let record_pre =
      String.concat ""
        (frame_pre min_stride
        :: List.map
             (fun (x, e) ->
               Fmt.str " && %s = (let base = Int64.of_int base in %s)" x e)
             ahead)
    in
    (String.concat "" (frame_pre_ox min_stride :: holds), record_pre)

let valid_arguments =
  "stride > 0 && off >= 0 && len >= 0 && off <= Bytes.length buf && len <= \
   Bytes.length buf - off"

(* The fold [fold_step], which answers through [Step.valid] and
   [Step.invalid]: its one-frame entry, the body of its frame loop for a
   stride the loop walks without frame checks, from what the loop
   establishes (with the fields the loop loads ahead of the body, each an
   input of 64 bits, any of which the load can give), and the frame loop
   itself with valid and with any arguments, its calls to the body checked
   against that. *)
let scanner ~ox ~spec ~bound ~min_stride ctx =
  let at x = if ox then Fmt.str "~%s:(Int64.of_int %s)" x x else "~" ^ x in
  let fold = "fold_step"
  and fold_expr = "fold_step buf off len ~init:0"
  and record = "step_frames_record"
  and record_args = "~current"
  and frames = "fold_step_frames"
  and frames_expr = "fold_step_frames buf off len ~stride ~init:0" in
  let ahead = loaded_ahead ctx ~record ~frames in
  let contract, record_pre = frame_contract ~ox ~min_stride ahead in
  let record_args =
    String.concat " " (record_args :: List.map (fun (x, _) -> "~" ^ x) ahead)
  in
  let contracts = [ (record, contract) ] in
  let framed = [ buf; Int_input "off"; Int_input "len"; Int_input "stride" ] in
  let loops =
    [
      entry ~pre:valid_arguments ~contracts ~bound ~inputs:framed
        ~window:("off", "len") frames frames_expr;
      entry ~misuse:true ~contracts ~bound ~inputs:framed ~window:("off", "len")
        (frames ^ ", any arguments")
        frames_expr;
    ]
  in
  loops
  @ [
      entry ~spec ~bound
        ~inputs:[ buf; Int_input "off"; Int_input "len" ]
        ~window:("off", "len") fold fold_expr;
      entry ~pre:record_pre ~spec ~bound
        ~inputs:
          ([ buf; Int_input "base"; Int_input "stop"; Int_input "current" ]
          @ List.map (fun (x, _) -> I64_input x) ahead)
        ~window:("base", "stop") record
        (Fmt.str "%s ~buf %s %s %s" record (at "base") (at "stop") record_args);
    ]

(* The functions whose call is the DER validator's answer reject: the parse
   errors of lib/der.ml and of Types. *)
let der_rejects =
  [
    "rule_broken";
    "eof";
    "trailing";
    "Der.rule_broken";
    "Der.eof";
    "Der.trailing";
    "Types.raise_error";
    "Types.raise_eof";
    "Types.raise_invalid_tag";
  ]

(* The entries of a DER module: [Der.header], whose answer is the
   identifier and the bounds of the contents it finds, and the module's
   [check], whose answer is where the value ends. A window holds at most
   [bound] bytes, so that a [let rec] goes at most [bound + 1] calls deep;
   the checks of [check] that are classified are those of [file], those of
   Der being classified with [Der.header]. *)
let der ~file ~bound _ctx =
  let pre =
    Fmt.str
      "0 <= pos && pos <= lim && lim <= Bytes.length buf && lim - pos <= %d"
      bound
  and window = ("pos", "lim - pos")
  and inputs extra = [ buf; Int_input "pos"; Int_input "lim" ] @ extra in
  [
    entry ~answers:true ~pre ~bound ~window
      ~inputs:
        (inputs
           [
             Int_input "id0";
             I64_input "number";
             Int_input "next";
             Int_input "cstart";
             Int_input "cend";
           ])
      "Der.header"
      "let h = Der.header buf pos lim in h.hid.id0 = id0 && Int64.equal \
       h.hid.number number && h.hid.next = next && h.cstart = cstart && h.cend \
       = cend";
    entry ~answers:true ~checks_in:file ~pre ~bound ~window
      ~inputs:(inputs [ Int_input "stop" ])
      "check" "check buf pos lim = stop";
  ]

type target = {
  file : string;
  three_d : string option;
  entries : ctx -> Check.entry list;
  setup : ctx -> unit; (* the modules and settings the walk needs *)
}

let ctx_of t src =
  let ctx = Symex.v ~file:t.file src in
  t.setup ctx;
  ctx

let pp_verdict ppf = function
  | Check.Proved -> Fmt.string ppf "proved"
  | Check.Refuted cex -> Fmt.pf ppf "REFUTED: %s" cex
  | Check.Unknown why -> Fmt.pf ppf "UNKNOWN: %s" why

let contains p s =
  let n = String.length p in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = p || go (i + 1))
  in
  go 0

type options = {
  keep : bool;
  only : string option;
  jobs : int;
  timeout : int;
  bounds_only : bool;
  any_size : bool;
  classify : bool;
  check : string option;
  expect : string option;
  against : string option;
  expect_refuted : string option;
}

(* The results of the entries of [t]; an entry outside the subset is a
   result that is not proved. *)
let check_target ~z3 ~threed ~specs o t =
  let encodings =
    match t.three_d with
    | None -> []
    | Some three_d -> (
        let raw =
          spec_prelude ~threed:(threed ()) (Filename.concat specs three_d)
        in
        (* Both encodings by default; WIRE_VERIFY_ENCODING=bv or int keeps
           one. *)
        match Sys.getenv_opt "WIRE_VERIFY_ENCODING" with
        | Some "bv" -> [ Spec.bitvectors raw ]
        | Some "int" -> [ Spec.integers raw ]
        | _ -> [ Spec.bitvectors raw; Spec.integers raw ])
  in
  let entries =
    List.filter
      (fun (e : Check.entry) ->
        match o.only with None -> true | Some n -> String.equal n e.name)
      (t.entries (ctx_of t (read t.file)))
  in
  List.concat_map
    (fun (e : Check.entry) ->
      Fmt.pr "%s: %s@." (Filename.basename t.file) e.name;
      let ctx = ctx_of t (read t.file) in
      let stop =
        Option.map (fun p property _ -> contains p property) o.expect_refuted
      in
      match
        Check.run ?stop ~z3 ~timeout:o.timeout ~jobs:o.jobs ~keep:o.keep
          ~bounds_only:o.bounds_only ~any_size:o.any_size ~encodings ctx e
      with
      | results, paths ->
          Fmt.pr "  %d paths@." paths;
          List.iter
            (fun (r : Check.result) ->
              Fmt.pr "  %-72s %a (%.2fs)@." r.property pp_verdict r.verdict
                r.seconds)
            results;
          results
      | exception Symex.Unsupported (loc, what) ->
          let why =
            Fmt.str "%s:%d: outside the subset: %s" t.file
              loc.loc_start.pos_lnum what
          in
          Fmt.pr "  %s@." why;
          [ { Check.property = e.name; verdict = Unknown why; seconds = 0. } ])
    entries

let pp_class ppf = function
  | Check.Safety (p, cex) -> Fmt.pf ppf "needed for safety: %s fails: %s" p cex
  | Check.Semantics (p, cex) ->
      Fmt.pf ppf "needed for semantics: %s fails: %s" p cex
  | Check.Redundant -> Fmt.string ppf "REDUNDANT"
  | Check.Redundant_for_safety ->
      Fmt.string ppf "redundant for safety (no answer to compare)"
  | Check.Undecided why -> Fmt.pf ppf "undecided: %s" why

(* Each check of each entry of [t], disabled in turn and classified. *)
let class_name = function
  | Check.Safety _ -> "safety"
  | Check.Semantics _ -> "semantics"
  | Check.Redundant | Check.Redundant_for_safety -> "redundant"
  | Check.Undecided _ -> "undecided"

let selected o (e : Check.entry) =
  match o.only with None -> true | Some n -> String.equal n e.name

(* Each check of each entry of [t], disabled in turn and classified; the
   names of the classes. *)
let classify_target ~z3 o t =
  let src = read t.file in
  let classify (e : Check.entry) =
    let ctx = ctx_of t src in
    ignore (Check.walk ctx e);
    (* An entry that takes any arguments answers its argument checks only:
       the others are those of the entries it calls, classified there. So
       does an entry whose checks are those of one file. *)
    let all =
      List.filter
        (fun (c : Symex.check) ->
          ((not e.misuse) || c.check_kind = Argument)
          &&
          match e.checks_in with
          | Some f -> String.equal f c.check_file
          | None -> true)
        (Symex.checks ctx)
    in
    Fmt.pr "%s: %s, %d checks: %s@." (Filename.basename t.file) e.name
      (List.length all)
      (String.concat ", " (List.map (fun (c : Symex.check) -> c.id) all));
    List.filter_map
      (fun (c : Symex.check) ->
        match o.check with
        | Some id when not (String.equal id c.id || String.equal id c.text) ->
            None
        | _ ->
            let walk () = ctx_of t src in
            let t0 = Unix.gettimeofday () in
            let cl =
              Check.classify ~z3 ~timeout:o.timeout ~jobs:o.jobs ~walk e c
            in
            Fmt.pr "  %-6s %-40s %a (%.0fs)@." c.id c.text pp_class cl
              (Unix.gettimeofday () -. t0);
            Some (class_name cl))
      all
  in
  (* An entry with neither a specification nor any arguments has no answer
     to compare: its argument checks are dead under its precondition, and
     its other checks are those of the entries it calls. *)
  let answers (e : Check.entry) =
    Option.is_some e.spec || e.misuse || e.answers
  in
  List.concat_map
    (fun e -> if selected o e && answers e then classify e else [])
    (t.entries (ctx_of t src))

(* The entry's expression on the reference module: its first function
   [Ref.]-qualified. *)
let reference_expr (e : Check.entry) = "Ref." ^ e.expr
let no_setup _ = ()

let target_of_arg arg =
  (* FILE:KIND:SPEC:BOUND, KIND being record, or step/MIN_STRIDE or
     step-ox/MIN_STRIDE for the OxCaml target; FILE:der:DER:BOUND. *)
  match String.split_on_char ':' arg with
  | [ file; "record"; spec; bound ] ->
      let three_d = List.hd (String.split_on_char '.' spec) ^ ".3d" in
      let bound = int_of_string bound in
      {
        file;
        three_d = Some three_d;
        entries = record ~spec ~bound;
        setup = no_setup;
      }
  | [ file; "der"; der_ml; bound ] ->
      let bound = int_of_string bound in
      let setup ctx =
        Symex.load_module ctx ~name:"Der" ~file:der_ml (read der_ml);
        Symex.set_rejects ctx der_rejects;
        Symex.set_fuel ctx (bound + 1)
      in
      { file; three_d = None; entries = der ~file ~bound; setup }
  | [ file; kind; spec; bound ] -> (
      match String.split_on_char '/' kind with
      | [ (("step" | "step-ox") as k); stride ] ->
          let ox = String.ends_with ~suffix:"-ox" k in
          let min_stride = int_of_string stride in
          let three_d = List.hd (String.split_on_char '.' spec) ^ ".3d" in
          let bound = int_of_string bound in
          let entries = scanner ~ox ~spec ~bound ~min_stride in
          { file; three_d = Some three_d; entries; setup = no_setup }
      | _ -> Fmt.invalid_arg "bad target %S" arg)
  | _ -> Fmt.invalid_arg "bad target %S" arg

(* The first executable [name] in [PATH]. *)
let locate name =
  let path =
    match Sys.getenv_opt "PATH" with
    | Some p -> String.split_on_char ':' p
    | None -> []
  in
  List.find_map
    (fun dir ->
      let f = Filename.concat dir name in
      if Sys.file_exists f then Some f else None)
    path

let usage () =
  prerr_endline
    "usage: main.exe [--keep] [--only ENTRY] [--jobs N] [--timeout SECONDS] \
     [--bounds-only] [--any-size] [--classify-checks [--check LINE:COL] \
     [--expect CLASS[,CLASS]...]] [--expect-refuted PROPERTY] SPECS \
     FILE:(record|step/N|step-ox/N):SPEC:BOUND... | FILE:der:DER:BOUND...";
  exit 2

(* With [--expect-refuted P], the run succeeds when a property whose name
   holds [P] is refuted: it checks that the checker finds a planted defect. *)
let () =
  let rec opts o = function
    | "--keep" :: rest -> opts { o with keep = true } rest
    | "--only" :: n :: rest -> opts { o with only = Some n } rest
    | "--jobs" :: n :: rest -> opts { o with jobs = int_of_string n } rest
    | "--timeout" :: n :: rest -> opts { o with timeout = int_of_string n } rest
    | "--bounds-only" :: rest -> opts { o with bounds_only = true } rest
    | "--any-size" :: rest -> opts { o with any_size = true } rest
    | "--classify-checks" :: rest -> opts { o with classify = true } rest
    | "--check" :: id :: rest -> opts { o with check = Some id } rest
    | "--expect" :: c :: rest -> opts { o with expect = Some c } rest
    | "--against" :: f :: rest -> opts { o with against = Some f } rest
    | "--expect-refuted" :: p :: rest ->
        opts { o with expect_refuted = Some p } rest
    | rest -> (o, rest)
  in
  let o, args =
    opts
      {
        keep = false;
        only = None;
        jobs = 4;
        timeout = 600;
        bounds_only = false;
        any_size = false;
        classify = false;
        check = None;
        expect = None;
        against = None;
        expect_refuted = None;
      }
      (List.tl (Array.to_list Sys.argv))
  in
  let z3 =
    match locate "z3" with Some z -> z | None -> failwith "z3 is not in PATH"
  (* Only a target with a 3D specification needs the 3D compiler. *)
  and threed () =
    match Wire_3d.locate_3d_exe () with
    | Some t -> t
    | None ->
        failwith
          "EverParse's 3D compiler is neither in PATH nor in \
           ~/.local/everparse/bin"
  in
  match args with
  | _ :: (_ :: _ as targets) when Option.is_some o.against ->
      let reference = Option.get o.against in
      let targets = List.map target_of_arg targets in
      let ok =
        List.for_all
          (fun t ->
            List.for_all
              (fun (e : Check.entry) ->
                (not (selected o e))
                || Option.is_none e.spec
                ||
                let ctx = ctx_of t (read t.file) in
                Symex.load_reference ctx ~file:reference (read reference);
                let rexpr = reference_expr e in
                Fmt.pr "%s: %s against %s@." (Filename.basename t.file) e.name
                  reference;
                let results =
                  Check.same_as ~z3 ~timeout:o.timeout ~jobs:o.jobs ctx e rexpr
                in
                List.iter
                  (fun (r : Check.result) ->
                    Fmt.pr "  %-72s %a (%.2fs)@." r.property pp_verdict
                      r.verdict r.seconds)
                  results;
                List.for_all
                  (fun (r : Check.result) -> r.verdict = Check.Proved)
                  results)
              (t.entries (ctx_of t (read t.file))))
          targets
      in
      if not ok then exit 1
  | _ :: (_ :: _ as targets) when o.classify ->
      (* Every target is read before any runs: a misplaced option fails at
         once. *)
      let targets = List.map target_of_arg targets in
      let classes = List.concat_map (classify_target ~z3 o) targets in
      (* With [--expect C1,C2], at least one check is classified and each
         is of one of those classes. *)
      Option.iter
        (fun c ->
          let expected = String.split_on_char ',' c in
          if classes = [] then (
            Fmt.epr "no check is classified@.";
            exit 1);
          match List.filter (fun c' -> not (List.mem c' expected)) classes with
          | [] -> ()
          | others ->
              Fmt.epr "%d of %d checks are not %s: %s@." (List.length others)
                (List.length classes) c
                (String.concat ", " others);
              exit 1)
        o.expect
  | specs :: (_ :: _ as targets) -> (
      let targets = List.map target_of_arg targets in
      let results =
        List.concat_map (fun t -> check_target ~z3 ~threed ~specs o t) targets
      in
      match o.expect_refuted with
      | None ->
          if List.exists (fun (r : Check.result) -> r.verdict <> Proved) results
          then exit 1
      | Some p ->
          if
            not
              (List.exists
                 (fun (r : Check.result) ->
                   contains p r.property
                   && match r.verdict with Refuted _ -> true | _ -> false)
                 results)
          then (
            Fmt.epr "no property holding %S is refuted@." p;
            exit 1))
  | _ -> usage ()
