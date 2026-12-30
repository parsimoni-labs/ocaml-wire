(* Translation validation of the code Wire_ocaml generates.

   main.exe [OPTION]... SPECS FILE:KIND:PARSER:BOUND...

   For each entry of the generated module FILE (KIND says which: record, or
   step/N and step-ox/N for the walks of a fold on OCaml and on OxCaml, N
   the shortest stride its frame loop walks without frame checks), proves
   with Z3
   that every unchecked read is inside the buffer and inside the window the
   entry is given, that every shift amount is in range, that no input
   raises, and, when the entry answers accept or reject, that on each path
   it accepts exactly the windows the EverParse parser PARSER accepts, as
   [3d.exe --emit_smt_encoding] states it, for windows of up to BOUND bytes
   (any size with --any-size). SPECS is the directory of the .3d files.

   --bounds-only skips the specification, --only ENTRY keeps one entry, by
   its name or, for a fold, its role (frame, frames, walk),
   --expect-refuted P succeeds when a property holding P is refuted, --jobs
   and --timeout set the Z3 processes and their seconds, --keep keeps the
   scripts.

   --classify-checks takes each check of each entry with an answer out in
   turn (--check LINE:COL or its text keeps one) and says whether it is
   needed for safety, for semantics, or redundant: an entry with a
   specification answers accept or reject, and the frame loop with any
   arguments answers whether it raises, for its argument checks only.
   --expect C1,C2 fails unless some check is classified and every one is of
   those classes. *)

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

let entry ?(pre = "true") ?spec ?(misuse = false) ?(contracts = []) ~bound
    ~inputs ~window name expr =
  { Check.name; inputs; pre; expr; window; spec; bound; misuse; contracts }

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
   a view [v], but its setters. *)
let accessors ctx =
  Hashtbl.fold
    (fun k _ acc ->
      if String.contains k '.' || String.starts_with ~prefix:"set_" k then acc
      else
        match List.map param_var (function_params ctx k) with
        | [ Some ("v" | "_v") ] -> k :: acc
        | _ -> acc)
    ctx.globals []
  |> List.sort_uniq String.compare

(* A record module: [check b ~off] and every accessor of the view it
   answers. *)
let record ~spec ~bound ctx =
  let window = ("off", "Bytes.length b - off") in
  let inputs = [ b; Int_input "off" ] in
  entry ~spec ~bound ~inputs ~window "check"
    "match check b ~off with Ok _ -> true | Error _ -> false"
  :: List.map
       (fun v ->
         entry ~bound ~inputs ~window (v ^ " after check")
           (Fmt.str "match check b ~off with Ok v -> %s v | Error _ -> 0" v))
       (accessors ctx)

(* The parameters of the top-level function [name], each its label ([""] in
   position) and the name it binds; a locally abstract type is left out. *)
let signature ctx name =
  List.filter_map
    (fun (p : Parsetree.function_param) ->
      match p.pparam_desc with
      | Pparam_val (l, _, pat) ->
          let label =
            match l with Nolabel -> "" | Labelled l | Optional l -> l
          in
          let rec var (pat : Parsetree.pattern) =
            match pat.ppat_desc with
            | Ppat_var { txt; _ } -> txt
            | Ppat_constraint (p, _) -> var p
            | _ -> label
          in
          Some (label, var pat)
      | Pparam_newtype _ -> None)
    (function_params ctx name)

let labels ctx name = List.map fst (signature ctx name)

let body ctx name =
  match Hashtbl.find_opt ctx.globals name with
  | Some (Unevaluated (e, _)) -> e
  | _ -> Fmt.failwith "%s is not a top-level function" name

(* The one top-level function whose parameters have the labels [shape], in
   order: the walks are found by what they take, not by their names. *)
let by_shape ctx ~what shape =
  let found =
    Hashtbl.fold
      (fun k _ acc ->
        if (not (String.contains k '.')) && labels ctx k = shape then k :: acc
        else acc)
      ctx.globals []
  in
  match List.sort_uniq String.compare found with
  | [ f ] -> f
  | fs ->
      Fmt.failwith "%d top-level functions (%s) are %s, taking (%s), not one"
        (List.length fs) (String.concat ", " fs) what
        (String.concat ", " (List.map (fun l -> "~" ^ l) shape))

(* The top-level functions [caller]'s body applies, each with the arguments
   of every application. *)
let calls ctx caller =
  let found = Hashtbl.create 7 in
  let expr it (e : Parsetree.expression) =
    (match e.pexp_desc with
    | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident g; _ }; _ }, args)
      when Hashtbl.mem ctx.globals g ->
        Hashtbl.replace found g
          (args :: Option.value ~default:[] (Hashtbl.find_opt found g))
    | _ -> ());
    Ast_iterator.default_iterator.expr it e
  in
  let it = { Ast_iterator.default_iterator with expr } in
  it.expr it (body ctx caller);
  found

(* The one function [frames] calls that takes a frame by its start and its
   size, [~base] and [~stop]: the walk of a frame whose header the loop
   has bounded. *)
let frame_walk ctx ~frames =
  let found =
    Hashtbl.fold
      (fun g _ acc ->
        let ls = labels ctx g in
        if List.mem "base" ls && List.mem "stop" ls then g :: acc else acc)
      (calls ctx frames) []
  in
  match found with
  | [ g ] -> g
  | gs ->
      Fmt.failwith "%s calls %d functions taking ~base and ~stop (%s), not one"
        frames (List.length gs) (String.concat ", " gs)

(* The labels of the walk the loop gives a frame, all but the fields it
   loads ahead of it. *)
let framing =
  [ ""; "length"; "known"; "base"; "stop"; "current"; "f"; "invalid" ]

let ident (e : Parsetree.expression) =
  match e.pexp_desc with
  | Pexp_ident { txt = Lident x; _ } -> Some x
  | _ -> None

(* The names [caller] binds, its parameters included, and the expression
   each [let] of its body binds a name to. *)
let bindings ctx caller =
  let exprs = Hashtbl.create 17 in
  let bound = ref (List.map snd (signature ctx caller)) in
  let expr it (e : Parsetree.expression) =
    (match e.pexp_desc with
    | Pexp_let (_, vbs, _) ->
        List.iter
          (fun (vb : Parsetree.value_binding) ->
            match vb.pvb_pat.ppat_desc with
            | Ppat_var { txt; _ } ->
                Hashtbl.add exprs txt vb.pvb_expr;
                bound := txt :: !bound
            | _ -> ())
          vbs
    | _ -> ());
    Ast_iterator.default_iterator.expr it e
  in
  let it = { Ast_iterator.default_iterator with expr } in
  it.expr it (body ctx caller);
  (!bound, exprs)

(* The name an application passes as its argument [~l]. *)
let labelled l args =
  List.find_map
    (fun (l', e) ->
      match l' with
      | Asttypes.Labelled l' when String.equal l l' -> ident e
      | _ -> None)
    args

(* [e] with the name [base] renamed [base]. *)
let rename ~base e =
  let expr m (e : Parsetree.expression) =
    match e.pexp_desc with
    | Pexp_ident ({ txt = Lident x; _ } as id) when String.equal x base ->
        { e with pexp_desc = Pexp_ident { id with txt = Lident "base" } }
    | _ -> Ast_mapper.default_mapper.expr m e
  in
  let m = { Ast_mapper.default_mapper with expr } in
  m.expr m e

(* Whether [e] reads none of the names [bound] but [buf] and [base]. *)
let closed ~bound e =
  let ok = ref true in
  let expr it (e : Parsetree.expression) =
    (match ident e with
    | Some x when (not (List.mem x [ "buf"; "base" ])) && List.mem x bound ->
        ok := false
    | _ -> ());
    Ast_iterator.default_iterator.expr it e
  in
  let it = { Ast_iterator.default_iterator with expr } in
  it.expr it e;
  !ok

(* The fields [frames] loads ahead of [walk], each with the expression of
   the frame start [base] it is loaded by. At each call of [walk], the
   argument is a name the loop binds, and its binding, with the call's
   [~base] renamed [base], is that expression where it reads nothing else
   the loop binds: the expressions must be one. The call whose binding
   reads another of the loop's names is still checked against it, through
   the contract. *)
let loaded_ahead ctx ~walk ~frames =
  let ahead =
    List.filter (fun l -> not (List.mem l framing)) (labels ctx walk)
  in
  let bound, exprs = bindings ctx frames in
  let calls =
    Option.value ~default:[] (Hashtbl.find_opt (calls ctx frames) walk)
  in
  let at_call x args =
    match (labelled "base" args, labelled x args) with
    | Some base, Some v -> (
        match Hashtbl.find_all exprs v with
        | [ e ] ->
            let e = rename ~base e in
            if closed ~bound e then Some (Pprintast.string_of_expression e)
            else None
        | _ -> None)
    | _ -> None
  in
  List.map
    (fun x ->
      match
        List.sort_uniq String.compare (List.filter_map (at_call x) calls)
      with
      | [ e ] -> (x, e)
      | es ->
          Fmt.failwith
            "%s loads %s, which %s takes, by %d expressions of its frame start \
             instead of one"
            frames x walk (List.length es))
    ahead

(* What the frame loop must establish of each frame it hands the walk,
   which is proved as an entry of its own from it. *)
let frame_pre min_stride =
  Fmt.str "stop >= %d && base >= 0 && base <= Bytes.length buf - stop"
    min_stride

(* The same, on OxCaml, where the walk takes positions as int64_u. *)
let frame_pre_ox min_stride =
  Fmt.str
    "stop >= %dL && base >= 0L && base <= Int64.sub (Int64.of_int \
     (Bytes.length buf)) stop"
    min_stride

(* The precondition of the walk, as the loop's calls must meet it, stated
   in the walk's own parameters (on OxCaml over int64_u positions): the
   buffer's length it is given, the header known to be in bounds, the
   frame, and the fields loaded ahead of it; and as its entry states it
   over int positions, which takes the fields as inputs of their own type
   and passes the length and [known] itself. *)
let frame_contract ~ox ~min_stride ~signature ahead =
  let holds = List.map (fun (x, e) -> Fmt.str " && %s = (%s)" x e) ahead in
  let has l = List.mem_assoc l signature in
  let given =
    (if has "length" then [ "length = Bytes.length buf && " ] else [])
    @ if has "known" then [ "known && " ] else []
  in
  (* The contract reads the callee's parameters by their labels. *)
  let names =
    List.filter_map
      (fun (l, v) ->
        if l = "" || String.equal l v then None
        else Fmt.kstr Option.some "let %s = %s in " l v)
      signature
  in
  let walk_pre =
    if not ox then String.concat "" (frame_pre min_stride :: holds)
    else
      String.concat ""
        (frame_pre min_stride
        :: List.map
             (fun (x, e) ->
               Fmt.str " && %s = (let base = Int64.of_int base in %s)" x e)
             ahead)
  in
  let pre = if ox then frame_pre_ox min_stride else frame_pre min_stride in
  (String.concat "" (names @ given @ (pre :: holds)), walk_pre)

let valid_arguments =
  "stride > 0 && off >= 0 && len >= 0 && off <= Bytes.length buf && len <= \
   Bytes.length buf - off"

(* The walks of the fold, found by what they take: [frame], the one-frame
   entry that takes any window; [frames], the frame loop, with valid and
   with any arguments, its calls to [walk] checked against the walk's
   contract; and [walk], the walk of one frame the loop gives with its
   header known in bounds, for a stride the loop walks without frame checks,
   from what the loop establishes (with the fields the loop loads ahead of
   it, each an input of 64 bits, any of which the load can give). Each
   entry is named by its role, the function after it. *)
let scanner ~ox ~spec ~bound ~min_stride ctx =
  let at x = if ox then Fmt.str "~%s:(Int64.of_int %s)" x x else "~" ^ x in
  let fold =
    by_shape ctx ~what:"the one-frame fold"
      [ ""; ""; ""; "init"; "f"; "invalid" ]
  and frames =
    by_shape ctx ~what:"the frame loop"
      [ ""; ""; ""; "stride"; "init"; "f"; "invalid" ]
  in
  let walk = frame_walk ctx ~frames in
  let signature = signature ctx walk in
  let ahead = loaded_ahead ctx ~walk ~frames in
  let contract, walk_pre = frame_contract ~ox ~min_stride ~signature ahead in
  let walk_args =
    List.map
      (fun (l, v) ->
        match l with
        | "" -> v
        | "length" -> "~length:(Bytes.length buf)"
        | "known" -> "~known:true"
        | "base" | "stop" -> at l
        | l -> "~" ^ l)
      signature
  in
  let named role f = Fmt.str "%s (%s)" role f in
  let contracts = [ (walk, contract) ] in
  let framed = [ buf; Int_input "off"; Int_input "len"; Int_input "stride" ] in
  let frames_expr = frames ^ " buf off len ~stride ~init:0 ~f ~invalid" in
  [
    entry ~pre:valid_arguments ~contracts ~bound ~inputs:framed
      ~window:("off", "len") (named "frames" frames) frames_expr;
    entry ~misuse:true ~contracts ~bound ~inputs:framed ~window:("off", "len")
      (named "frames, any arguments" frames)
      frames_expr;
    entry ~spec ~bound
      ~inputs:[ buf; Int_input "off"; Int_input "len" ]
      ~window:("off", "len") (named "frame" fold)
      (fold ^ " buf off len ~init:0 ~f ~invalid");
    entry ~pre:walk_pre ~spec ~bound
      ~inputs:
        ([ buf; Int_input "base"; Int_input "stop"; Int_input "current" ]
        @ List.map (fun (x, _) -> I64_input x) ahead)
      ~window:("base", "stop") (named "walk" walk)
      (String.concat " " (walk :: walk_args));
  ]

type target = {
  file : string;
  three_d : string;
  entries : ctx -> Check.entry list;
}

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

(* Whether [--only] keeps [e]: its name, or its role, the name of an entry
   of the fold before its function. *)
let selected o (e : Check.entry) =
  match o.only with
  | None -> true
  | Some n ->
      String.equal n e.name || String.starts_with ~prefix:(n ^ " (") e.name

(* The results of the entries of [t]; an entry outside the subset is a
   result that is not proved. *)
let check_target ~z3 ~threed ~specs o t =
  let raw = spec_prelude ~threed (Filename.concat specs t.three_d) in
  (* Both encodings by default; WIRE_VERIFY_ENCODING=bv or int keeps one. *)
  let encodings =
    match Sys.getenv_opt "WIRE_VERIFY_ENCODING" with
    | Some "bv" -> [ Spec.bitvectors raw ]
    | Some "int" -> [ Spec.integers raw ]
    | _ -> [ Spec.bitvectors raw; Spec.integers raw ]
  in
  let entries =
    List.filter (selected o) (t.entries (Symex.make ~file:t.file (read t.file)))
  in
  List.concat_map
    (fun (e : Check.entry) ->
      Fmt.pr "%s: %s@." (Filename.basename t.file) e.name;
      let ctx = Symex.make ~file:t.file (read t.file) in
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

(* Each check of each entry of [t], disabled in turn and classified; the
   names of the classes. *)
let classify_target ~z3 o t =
  let src = read t.file in
  let classify (e : Check.entry) =
    let ctx = Symex.make ~file:t.file src in
    ignore (Check.walk ctx e);
    (* An entry that takes any arguments answers its argument checks only:
       the others are those of the entries it calls, classified there. *)
    let all =
      List.filter
        (fun (c : Symex.check) -> (not e.misuse) || c.check_kind = Argument)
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
            let walk () = Symex.make ~file:t.file src in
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
  let answers (e : Check.entry) = Option.is_some e.spec || e.misuse in
  List.concat_map
    (fun e -> if selected o e && answers e then classify e else [])
    (t.entries (Symex.make ~file:t.file src))

(* The entry's expression on the reference module: its first function
   [Ref.]-qualified. *)
let reference_expr (e : Check.entry) = "Ref." ^ e.expr

let target_of_arg arg =
  (* FILE:KIND:SPEC:BOUND, KIND being record, or step/MIN_STRIDE or
     step-ox/MIN_STRIDE for the OxCaml target. *)
  match String.split_on_char ':' arg with
  | [ file; "record"; spec; bound ] ->
      let three_d = List.hd (String.split_on_char '.' spec) ^ ".3d" in
      let bound = int_of_string bound in
      { file; three_d; entries = record ~spec ~bound }
  | [ file; kind; spec; bound ] -> (
      match String.split_on_char '/' kind with
      | [ (("step" | "step-ox") as k); stride ] ->
          let ox = String.ends_with ~suffix:"-ox" k in
          let min_stride = int_of_string stride in
          let three_d = List.hd (String.split_on_char '.' spec) ^ ".3d" in
          let bound = int_of_string bound in
          let entries = scanner ~ox ~spec ~bound ~min_stride in
          { file; three_d; entries }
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
     FILE:(record|step/N|step-ox/N):SPEC:BOUND...";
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
  and threed =
    match Wire_3d.tool () with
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
                let ctx = Symex.make ~file:t.file (read t.file) in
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
              (t.entries (Symex.make ~file:t.file (read t.file))))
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
