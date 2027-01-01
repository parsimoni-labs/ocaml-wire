module Ir = Wire_gen.Ir
open Code
open Facts
open Walks

(* {1 The walk of a frame}

   The loops over slots and over an index walk each frame with one function,
   [<step>_index_frame buf ~length ~known ~base ~stop ~current], given the
   fields the loop read ahead for it: where [known], the frame lies in the
   buffer and holds the bytes it knows, which the walk reads without a test;
   otherwise it calls [<step>_within]. Its theorem is that, given each field
   read ahead as the loop's [<step>_index_ahead] loads it, it answers what
   that call answers, which [<step>_within]'s theorem states is 3d.exe's
   answer on the frame's bytes. *)

type frame = {
  fcodec : string;
  fkind : kind;
  binders : string;
  call : string;  (** The walk applied to its parameters. *)
  args : string;  (** Its parameters. *)
  premises : string list;
      (** Each field read ahead is what the loop loads of it. *)
  within : string;  (** The call of [<step>_within] where not [known]. *)
  lemma : string;  (** The theorem of that call, at its arguments. *)
  known : string;
  slice : string;  (** The frame's bytes. *)
  current : string;
  unfold : string list;
      (** The functions its proof unfolds: the walk, the functions the walk of a
          known frame calls, each after those it calls, and the loads ahead. *)
  facts : fact list;
  fruntime : bool;  (** The facts call [WireGen.Runtime]. *)
}

(* The fields [f] is given, read ahead by its loop: its parameters after the
   accumulator, but the visitor's. *)
let ahead_params (f : Ir.fn) =
  let rec after = function
    | [] -> []
    | (_, ({ ty = Poly _; _ } : Ir.var)) :: rest -> rest
    | _ :: rest -> after rest
  in
  List.filter_map
    (fun (_, (v : Ir.var)) -> if is_fun v then None else Some v)
    (after f.params)

let all l =
  if List.for_all Option.is_some l then Some (List.filter_map Fun.id l)
  else None

(* The loads of the fields [f] is given, read ahead by its loop: each the
   fields one function of the loop loads, [<idx>_ahead] all of them (a
   tuple where they are several) or [<idx>_ahead_<k>] the [k]th, and its
   call on [f]'s parameters of the same names. *)
let ahead_loads sc (f : Ir.fn) =
  let idx = Filename.chop_suffix f.name "_frame" in
  let fn n = Hashtbl.find_opt sc.sfns n in
  let load xs (g : Ir.fn) =
    let arg (l, (p : Ir.var)) =
      List.find_map
        (fun (_, (v : Ir.var)) ->
          if v.name = p.name then Some (l, Ir.Var v) else None)
        f.params
    in
    Option.map
      (fun args -> (xs, g, Ir.Call (g.name, args)))
      (all (List.map arg g.params))
  in
  match (ahead_params f, fn (idx ^ "_ahead")) with
  | [], _ -> Some []
  | xs, Some g -> all [ load xs g ]
  | xs, None ->
      all
        (List.mapi
           (fun k x ->
             Option.bind (Fmt.kstr fn "%s_ahead_%d" idx k) (load [ x ]))
           xs)

(* [g], a load ahead, its value bound as a walk binds a field, so that
   {!Facts.fn_facts} states what it holds. *)
let bound_ahead (g : Ir.fn) =
  let rec go (t : Ir.ty) (e : Ir.t) : Ir.t =
    match (e, t) with
    | If (k, a, b), _ -> If (k, go t a, b)
    | Within w, _ -> Within { w with in_ = go t w.in_ }
    | Tuple xs, Tuple ts when List.length xs = List.length ts ->
        Tuple (List.map2 go ts xs)
    | x, t ->
        let v = Ir.var "ahead" t in
        Let (v, x, Var v)
  in
  { g with body = go g.ret g.body }

(* The facts of [walk] and of the loads ahead, and whether they call
   [WireGen.Runtime]: the proof names it only then. *)
let frame_facts ~ox sc walk aheads =
  let before = !(sc.sruntime) in
  sc.sruntime := false;
  let facts =
    List.sort_uniq compare
      (fn_facts ~ox sc walk
      @ List.concat_map
          (fun (_, g, _) -> fn_facts ~ox sc (bound_ahead g))
          aheads)
  in
  let runtime = !(sc.sruntime) in
  sc.sruntime := before || runtime;
  (facts, runtime)

(* The theorem of [f], the walk of a frame of [m], where it has the shape
   the loops call: a test of [known], the walk of the frame it knows at
   [base], [stop] bytes long, and [within] otherwise. *)
let frame_of ~codec ~kind sc (within : Ir.fn) (f : Ir.fn) =
  let ( let* ) = Option.bind in
  let* known, walk, base, wargs =
    match f.body with
    | If (Var known, (Within { at = Var base; _ } as walk), Call (w, wargs))
      when w = within.name ->
        Some (known, { f with body = walk }, base, wargs)
    | _ -> None
  in
  let* stop =
    List.find_map (function Ir.Spans (_, s) -> Some s | _ -> None) f.requires
  in
  let* aheads = ahead_loads sc f in
  let facts, fruntime = frame_facts ~ox:(kind = Ox) sc walk aheads in
  let env = env ~ox:(kind = Ox) sc in
  let binders = String.concat " " (binders env f) in
  let names = param_names f and nm = name env in
  let text e = term env ~tail:false e in
  let* current =
    List.find_map
      (fun (_, (v : Ir.var)) ->
        match v.ty with Poly _ -> Some (nm v) | _ -> None)
      f.params
  in
  let wargs =
    String.concat " "
      (List.filter_map
         (fun ((p : Ir.var), a) ->
           match p.ty with
           | Fun _ -> None
           | Window -> Some env.buf
           | _ -> Some (text a))
         (call_args within wargs))
  in
  let premise (xs, _, load) =
    Slots.ahead_premise (List.map nm xs) (text load)
  in
  let base = nm base and stop = nm stop and args = String.concat " " names in
  Some
    {
      fcodec = codec;
      fkind = kind;
      binders;
      call = Fmt.str "%s %s" f.name args;
      args;
      premises = List.map premise aheads;
      within = Fmt.str "%s %s" within.name wargs;
      lemma = Fmt.str "%s_is_3d %s" within.name wargs;
      known = nm known;
      slice =
        Fmt.str "(Seq.slice %s %s (%s + %s))" (List.hd names) base base stop;
      current;
      unfold =
        List.map
          (fun (g : Ir.fn) -> g.name)
          (called sc walk @ [ f ] @ List.map (fun (_, g, _) -> g) aheads);
      facts;
      fruntime;
    }

let frame_header ppf fr =
  header ppf ~codec:fr.fcodec
    ~m:(fr.fcodec ^ "." ^ frame_name fr.fkind)
    (Fmt.str
       "that the walk of a frame of the loops of its %s answers what its walk \
        of a window answers"
       (scanner_name fr.fkind))

let frame_opens fr =
  Fmt.str "open %s.%s\n%s" fr.fcodec (step_proof_name fr.fkind)
    (opens ~codec:fr.fcodec ~runtime:fr.fruntime (step_name fr.fkind))

let frame_iface fr =
  let req =
    match fr.premises with
    | [] -> ""
    | ps -> Fmt.str "(requires %s)\n          " (String.concat " /\\ " ps)
  in
  Fmt.str "%a"
    (fun ppf () ->
      frame_header ppf fr;
      Fmt.pf ppf "%s" (frame_opens fr);
      Fmt.pf ppf
        "(* The walk of a frame, given the fields read ahead for it as its \
         loop loads@\n\
        \   them, answers what the walk of its window answers: where the loop \
         knows@\n\
        \   the frame, what 3d.exe's parser answers on its bytes. *)@\n\
         val frame_is_within %s@\n\
        \  : Lemma %s(%s ==@\n\
        \           %s)@\n"
        fr.binders req
        (if req = "" then fr.call else "ensures " ^ fr.call)
        fr.within)
    ()

let frame_impl fr =
  let flat =
    Fmt.str "Flat.flat (fun () -> S.invalid %s) (visit %s)\n             %s"
      fr.current fr.current fr.slice
  in
  Fmt.str "%a"
    (fun ppf () ->
      frame_header ppf fr;
      Fmt.pf ppf "open WireGen.Lib\nopen WireGen.Defs\n%s" (frame_opens fr);
      pp_facts ppf fr.facts;
      Fmt.pf ppf
        "#push-options \"--z3rlimit 200 --fuel 1 --ifuel 1\"@\n\
         let frame_is_flat %s@\n\
        \  : Lemma (requires %s)@\n\
        \          (ensures %s ==@\n\
        \           %s)@\n\
        \  = assert (%s ==@\n\
        \           %s)@\n\
        \      by (WireGen.Tac.unfold_step_known (quote (%s))@\n\
        \            [%s`%%%s.Flat.flat; `%%visit])@\n\
         #pop-options@\n\
         @\n\
         let frame_is_within %s =@\n\
        \  if %s then begin@\n\
        \    %s%s;@\n\
        \    frame_is_flat %s;@\n\
        \    Flat.flat_is_3d (fun () -> S.invalid %s) (visit %s)@\n\
        \      %s@\n\
        \  end@\n"
        fr.binders
        (String.concat " /\\ " (fr.known :: fr.premises))
        fr.call flat fr.call flat fr.known
        (String.concat ""
           (List.map
              (fun n ->
                Fmt.str "`%%%s.%s.%s; " fr.fcodec (step_name fr.fkind) n)
              fr.unfold))
        fr.fcodec fr.args fr.known
        (* The walk's length is an [int], the within's theorem takes the
           [int64] the OxCaml fold holds it as. *)
        (if fr.fkind = Ox then "P.pow2_64 ();\n    " else "")
        fr.lemma fr.args fr.current fr.current fr.slice)
    ()

(* The theorem of the walk of a frame of [m], where it is printed and has
   the shape the theorem states. *)
let theorem ~codec ~kind sc (m : Ir.modl) =
  match (frame_walk m, fold_of m) with
  | Some f, Some (_, within) when Hashtbl.mem sc.sfns f.name ->
      frame_of ~codec ~kind sc within f
  | _ -> None

let files ~codec ~kind sc (m : Ir.modl) =
  match theorem ~codec ~kind sc m with
  | None -> []
  | Some fr ->
      let file ext = Fmt.str "%s.%s.%s" codec (frame_name kind) ext in
      [ (file "fsti", frame_iface fr); (file "fst", frame_impl fr) ]

(* {1 The walk of a record back to back}

   The loop over records of a constant size back to back walks each with one
   function, [<step>_back_record buf base current], of a record its loop
   measured to lie in the buffer, which it reads without a test. Its theorem
   is that it answers what [<step>_within] answers on the record's bytes. *)

let record sc (m : Ir.modl) =
  let back =
    List.find_map
      (fun (f : Ir.fn) ->
        if Hashtbl.mem sc.sfns f.name then Slots.back_shape sc.sfns f else None)
      (fns_of m)
  in
  match (back, fold_of m) with
  | Some (walk, size), Some (_, within) -> Some (walk, size, within)
  | _ -> None

type record = {
  rcodec : string;
  rkind : kind;
  rbinders : string;
  rargs : string;
  rcall : string;  (** The walk of the record, applied. *)
  rlemma : string;  (** The walk of its window, applied. *)
  rcurrent : string;
  rslice : string;
  runfold : string list;
  rfacts : fact list;
  rruntime : bool;
}

let record_of ~codec ~kind sc (m : Ir.modl) =
  let ox = kind = Ox in
  match record sc m with
  | None -> None
  | Some (walk, size, within) -> (
      let g = Hashtbl.find sc.sfns walk in
      let rfacts, rruntime = frame_facts ~ox sc g [] in
      match param_names g with
      | [ buf; base; current ] as names ->
          Some
            {
              rcodec = codec;
              rkind = kind;
              rbinders = String.concat " " (binders (env ~ox sc) g);
              rargs = String.concat " " names;
              rcall = Fmt.str "%s %s" walk (String.concat " " names);
              rlemma =
                Fmt.str "%s %s (P.length %s) %s %d %s" within.name buf buf
                  (if ox then Fmt.str "(P.offset %s)" base else base)
                  size current;
              rcurrent = current;
              rslice = Fmt.str "(Seq.slice %s %s (%s + %d))" buf base base size;
              runfold =
                List.map (fun (f : Ir.fn) -> f.name) (called sc g @ [ g ]);
              rfacts;
              rruntime;
            }
      | _ -> None)

let record_header ppf r =
  header ppf ~codec:r.rcodec
    ~m:(r.rcodec ^ "." ^ back_name r.rkind)
    (Fmt.str
       "that the walk of a record of the loop over records back to back of its \
        %s answers what its walk of a window answers"
       (scanner_name r.rkind))

let record_opens r =
  Fmt.str "open %s.%s\n%s" r.rcodec (step_proof_name r.rkind)
    (opens ~codec:r.rcodec ~runtime:r.rruntime (step_name r.rkind))

let record_iface r =
  Fmt.str "%a"
    (fun ppf () ->
      record_header ppf r;
      Fmt.pf ppf
        "%s(* The walk of a record answers what the walk of its window \
         answers: what@\n\
        \   3d.exe's parser answers on its bytes. *)@\n\
         val record_is_within %s@\n\
        \  : Lemma (%s ==@\n\
        \           %s)@\n"
        (record_opens r) r.rbinders r.rcall r.rlemma)
    ()

let record_impl r =
  let flat =
    Fmt.str "Flat.flat (fun () -> S.invalid %s) (visit %s)\n             %s"
      r.rcurrent r.rcurrent r.rslice
  in
  let lemma =
    match String.index_opt r.rlemma ' ' with
    | Some i ->
        String.sub r.rlemma 0 i ^ "_is_3d"
        ^ String.sub r.rlemma i (String.length r.rlemma - i)
    | None -> r.rlemma
  in
  Fmt.str "%a"
    (fun ppf () ->
      record_header ppf r;
      Fmt.pf ppf "open WireGen.Lib\nopen WireGen.Defs\n%s" (record_opens r);
      pp_facts ppf r.rfacts;
      Fmt.pf ppf
        "#push-options \"--z3rlimit 200 --fuel 1 --ifuel 1\"@\n\
         let record_is_flat %s@\n\
        \  : Lemma (%s ==@\n\
        \           %s)@\n\
        \  = assert (%s ==@\n\
        \           %s)@\n\
        \      by (WireGen.Tac.unfold_step@\n\
        \            [%s`%%%s.Flat.flat; `%%visit])@\n\
         #pop-options@\n\
         @\n\
         let record_is_within %s =@\n\
        \  %s%s;@\n\
        \  record_is_flat %s;@\n\
        \  Flat.flat_is_3d (fun () -> S.invalid %s) (visit %s)@\n\
        \    %s@\n"
        r.rbinders r.rcall flat r.rcall flat
        (String.concat ""
           (List.map
              (fun n -> Fmt.str "`%%%s.%s.%s; " r.rcodec (step_name r.rkind) n)
              r.runfold))
        r.rcodec r.rargs
        (if r.rkind = Ox then "P.pow2_64 ();\n  " else "")
        lemma r.rargs r.rcurrent r.rcurrent r.rslice)
    ()

let record_files ~codec ~kind sc (m : Ir.modl) =
  match record_of ~codec ~kind sc m with
  | None -> []
  | Some r ->
      let name = codec ^ "." ^ back_name kind in
      [ (name ^ ".fsti", record_iface r); (name ^ ".fst", record_impl r) ]
