(* The record as 3D lays it out, read field by field, and the proof that the
   reading is the parser 3d.exe writes for the projection: [<M>.Flat], which
   depends on the schema alone. A 3D type of its own (the entry, a nested
   codec, an optional one, the region it lies in) has a reading of its own,
   [read_T], and a lemma that it answers as T's parser, [node_T], which names
   the parsers of the types T holds and unfolds none of them. *)

open Wire.Private
include Struct_layout

(* {3 The reading} *)

(* The F* text of a position: a variable plus a constant. *)
let pos_text = function
  | None, at -> string_of_int at
  | Some v, 0 -> v
  | Some v, at -> Fmt.str "(%s + %d)" v at

(* The reading of [items] from the position [pos] of [s], in a window that
   ends at [lim], under [path]; [env] reads a field of the struct, [outs]
   holds each output read so far. [k] writes what follows, from where the
   items end. Each optional field writes [k] in both its branches. A size
   is not negative where 3D reads it, as an unsigned word; the reading
   refuses one that is, which its proof shows never happens, so that each
   position is plainly one. *)
type reader = {
  ppf : Format.formatter;
  fresh : string -> string;
  set : (string * string) list;
      (** The outputs a writer sets, each read as the variable that holds the
          value written. *)
  fixed : (string, unit) Hashtbl.t;
      (** The positions no byte decides: a constant offset past items of
          constant sizes. *)
  name : string list -> string -> string;
      (** The name of the output of a label under a path. *)
  nodes : bool;
      (** Whether a nested codec, an optional one or a region is read by the
          reading of its 3D type, its value bound under {!kid}, or field by
          field. *)
}

(* The key of the value of a nested type in the outputs a reading
   collects: no output is named with a quote. *)
let kid key = "'" ^ key

(* Whether no byte decides [pos]. *)
let fixed r = function None, _ -> true | Some v, _ -> Hashtbl.mem r.fixed v

(* The output of the scalar [n] of [e] whose unsigned value is [x]. *)
let signed e n x =
  if List.mem n e.bools then Fmt.str "(%s <> 0)" x
  else
    match (e.float, e.sign) with
    | Some f, _ -> Fmt.str "(P.%s_of_bits %s)" f x
    | None, None -> x
    | None, Some w -> Fmt.str "(P.signed %s %d)" x w

(* The outputs of a word read as [v], each with its name, its unsigned
   value, which a constraint reads, and its output, by its name: each one a
   writer sets is the value it wrote. *)
let scalars r ~path e v =
  List.map
    (fun (n, l, f) ->
      let o = r.name path l in
      match (List.assoc_opt o r.set, e.sign) with
      | Some x, _ when List.mem n e.bools ->
          (n, Fmt.str "(if %s then 1 else 0)" x, o, x)
      | Some x, _ when Option.is_some e.float ->
          (n, Fmt.str "(P.%s_bits %s)" (Option.get e.float) x, o, x)
      | Some x, None -> (n, x, o, x)
      | Some x, Some w -> (n, Fmt.str "(%s %% %d)" x (1 lsl w), o, x)
      | None, _ -> (n, f v, o, signed e n (f v)))
    e.scalars

(* The position after the word [e] at [pos], which the reading tests is in
   the window that ends at [lim]. *)
let bounds r ~lookup ~lim (e : elem) pos =
  match e.size with
  | T.Int n ->
      let var, at = pos in
      let next = (var, at + n) in
      Fmt.pf r.ppf "if %s < %s then invalid () else@\n" lim (pos_text next);
      next
  | size ->
      let p = r.fresh "p" in
      if fixed r pos && refs size = [] then Hashtbl.replace r.fixed p ();
      Fmt.pf r.ppf "let %s = %s + %s in@\n" p (pos_text pos) (fexpr lookup size);
      Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" p
        (pos_text pos) lim p;
      (Some p, 0)

(* The position after the scan [c] at [pos], whose bytes the reading
   tests as 3D does. *)
let scan r ~lim c pos =
  let at = pos_text pos in
  match c with
  | All -> (Some lim, 0)
  | Zeros ->
      Fmt.pf r.ppf "if not (R.zeros_in s %s (%s - %s)) then invalid () else@\n"
        at lim at;
      (Some lim, 0)
  | Nul None ->
      let q = r.fresh "q" and p = r.fresh "p" in
      Fmt.pf r.ppf
        "let %s = R.nul_in s %s (%s - %s) in@\n\
         if %s < 0 then invalid () else@\n\
         let %s = %s + %s in@\n"
        q at lim at q p at q;
      (Some p, 0)
  | Nul (Some n) ->
      let var, k = pos in
      let next = (var, k + n) in
      Fmt.pf r.ppf
        "if %s < %s then invalid () else@\n\
         if R.nul_in s %s %d < 0 then invalid () else@\n"
        lim (pos_text next) at n;
      next

(* The value [env] binds to the name [n]. *)
let bound env n =
  match List.assoc_opt n env with
  | Some v -> v
  | None -> fail_unsupported "the F* reading of %s" n

(* The reading of a nested type, [call] applied to the bytes from [pos] to
   [lim], its value bound under [key] and the walk going on after the bytes
   it reads, which are in the window. *)
let call r ~lim ~key ~call pos outs k =
  let x = r.fresh "x" and c = r.fresh "c" and p = r.fresh "p" in
  Fmt.pf r.ppf
    "match %s (Seq.slice s %s %s) with@\n\
     | None -> invalid ()@\n\
     | Some (%s, %s) ->@\n\
     let %s = %s + %s in@\n\
     if %s < %s then invalid () else@\n"
    call (pos_text pos) lim x c p (pos_text pos) c lim p;
  k (Some p, 0) (outs @ [ (kid key, x) ])

(* The stem of the F* names of the 3D type [id] in [<M>.Flat]: its 3D name,
   lower-cased, without the prefixes the projection and 3d.exe give it. *)
let base id =
  let n = String.length id in
  let rec start i = if i < n && id.[i] = '_' then start (i + 1) else i in
  let i = start 0 in
  let i = if n - i > 4 && String.sub id i 4 = "Wire" then i + 4 else i in
  String.map
    (function
      | ('a' .. 'z' | '0' .. '9') as c -> c
      | 'A' .. 'Z' as c -> Char.lowercase_ascii c
      | _ -> '_')
    (String.sub id i (n - i))

(* The F* name of the reading of the 3D type [id]. *)
let read_name id = "read_" ^ base id

(* The key of the value of the region [g] under [path]. *)
let region_key path g = String.concat "_" (("region" :: path) @ [ base g.codec ])

(* A region at [pos] whose codec is read by the reading of its 3D type, in
   a window that ends where the region does. *)
let read_kid r ~path ~env ~lim g pos outs k =
  let lookup = bound env in
  Option.iter
    (fun w -> Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
    g.where;
  let e = r.fresh "w" and x = r.fresh "x" and c = r.fresh "c" in
  let at = pos_text pos in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" e at (fexpr lookup g.size);
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" e at lim e;
  Fmt.pf r.ppf
    "match %s (Seq.slice s %s %s) with@\n\
     | None -> invalid ()@\n\
     | Some (%s, %s) ->@\n"
    (read_name g.codec) at e x c;
  if not g.at_most then
    Fmt.pf r.ppf "if %s + %s <> %s then invalid () else@\n" at c e;
  k (Some e, 0) (outs @ [ (kid (region_key path g), x) ])

let rec read r ~path ~env ~lim items pos outs k =
  let lookup = bound env in
  match items with
  | [] -> k pos outs
  | Word e :: rest ->
      let next = bounds r ~lookup ~lim e pos in
      let value v text =
        let v = r.fresh v in
        Fmt.pf r.ppf "let %s = %s in@\n" v text;
        let values = scalars r ~path e v in
        ( List.map (fun (n, x, _, _) -> (n, x)) values @ env,
          outs @ List.map (fun (_, _, o, y) -> (o, choose lookup e y)) values )
      in
      let env, outs =
        match (e.var, e.size, e.opt) with
        | Some v, T.Int n, _ ->
            value v (Fmt.str "%s s %s %d" e.load (pos_text pos) n)
        | Some v, _, Some (c, n, _) ->
            value v
              (Fmt.str "(if %s then %s s %s %d else 0)" (fexpr lookup c) e.load
                 (pos_text pos) n)
        | _ -> (env, outs)
      in
      let lookup = bound env in
      if e.conds <> [] then
        Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
          (String.concat " && " (List.map (fexpr lookup) e.conds));
      Option.iter
        (fun (w, _) ->
          Fmt.pf r.ppf "if %s %% %d <> 0 then invalid () else@\n"
            (fexpr lookup e.size) w)
        e.elems;
      read r ~path ~env ~lim rest next outs k
  | Scan c :: rest -> read r ~path ~env ~lim rest (scan r ~lim c pos) outs k
  | Flag { label; cond } :: rest ->
      let outs =
        outs @ [ (r.name (path @ [ label ]) "present", fexpr lookup cond) ]
      in
      read r ~path ~env ~lim rest pos outs k
  | Const { label; value } :: rest ->
      read r ~path ~env ~lim rest pos (outs @ [ (r.name path label, value) ]) k
  | Sub { label; node; _ } :: rest when r.nodes ->
      call r ~lim ~key:(raw_name path label) ~call:(read_name node) pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Region g :: rest when r.nodes ->
      read_kid r ~path ~env ~lim g pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Opt { label; present; node; formals; _ } :: rest when r.nodes ->
      let args =
        List.map (Fmt.str "(%s)")
          (fexpr lookup present
          :: List.map (fun (p : T.param) -> lookup p.param_name) formals)
      in
      call r ~lim ~key:(raw_name path label)
        ~call:(String.concat " " (read_name node :: args))
        pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Sub { label; fields; _ } :: rest ->
      read r ~path:(path @ [ label ]) ~env:[] ~lim (layout None fields) pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Region g :: rest ->
      read_region r ~path ~env ~lim g pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Opt { label; present; body; _ } :: rest ->
      let inner = path @ [ label ] in
      let after pos outs = read r ~path ~env ~lim rest pos outs k in
      Fmt.pf r.ppf "if %s then (@\n" (fexpr lookup present);
      let outs' = outs @ [ (r.name inner "present", "true") ] in
      (match body with
      | Codec_body fields ->
          read r ~path:inner ~env:[] ~lim (layout None fields) pos outs' after
      | Region_body g -> read_region r ~path:inner ~env ~lim g pos outs' after);
      Fmt.pf r.ppf ") else (@\n";
      after pos (outs @ absent ~name:r.name path [ List.hd items ]);
      Fmt.pf r.ppf ")@\n"
  | Cases { label; tag; arms } :: rest ->
      read_cases r ~path ~env ~lim ~label ~tag arms pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Elems { name; size; stride; fields } :: rest ->
      let next = read_elems r ~lookup ~lim ~name ~size ~stride fields pos in
      read r ~path ~env ~lim rest next outs k

(* A list of [size] bytes at [pos] of elements of [stride] bytes, each
   read in its own bytes as [fields]: a whole number of them, each passing
   its checks, as WireGen.Loop.all tests them. *)
and read_elems r ~lookup ~lim ~name ~size ~stride fields pos =
  (* Z3 takes 3D's list for this test where its start or its size is a
     constant, and not where the bytes decide both. *)
  if (not (fixed r pos)) && refs size <> [] then
    fail_unsupported
      "the F* reading of the field %s, a list of elements with checks whose \
       start and size the bytes decide"
      name;
  let p = r.fresh "p" and e = r.fresh "e" in
  if fixed r pos && refs size = [] then Hashtbl.replace r.fixed p ();
  let at = pos_text pos and n = fexpr lookup size in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" p at n;
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" p at lim p;
  Fmt.pf r.ppf "if %s %% %d <> 0 then invalid () else@\n" n stride;
  Fmt.pf r.ppf
    "if not (WireGen.Loop.all %s %s %d () (fun (%s:WireGen.Loop.at %s %s %d) ->@\n\
     let invalid () = false in@\n"
    at p stride e at p stride;
  read r ~path:[] ~env:[] ~lim:(Fmt.str "(%s + %d)" e stride)
    (layout None fields) (Some e, 0) [] (fun _ _ -> Fmt.pf r.ppf "true@\n");
  Fmt.pf r.ppf ") %s) then invalid () else@\n" at;
  (Some p, 0)

(* A casetype at [pos]: its tag, then the body of the case it selects,
   the walk going on with [after] after it. *)
and read_cases r ~path ~env ~lim ~label ~tag arms pos outs after =
  (* A case's body is read field by field: a value of a nested type would
     have none where another case is taken. *)
  let r = { r with nodes = false } in
  let lookup = bound env in
  let inner = path @ [ label ] in
  let n = match tag.size with T.Int n -> n | _ -> assert false in
  let var, at = pos in
  let next = (var, at + n) in
  Fmt.pf r.ppf "if %s < %s then invalid () else@\n" lim (pos_text next);
  let v = r.fresh (Option.get tag.var) in
  Fmt.pf r.ppf "let %s = %s s %s %d in@\n" v tag.load (pos_text pos) n;
  let t = List.map (fun (n, _, f) -> (n, f v)) tag.scalars in
  if tag.conds <> [] then
    Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
      (String.concat " && "
         (List.map (fexpr (fun n -> List.assoc n t)) tag.conds));
  let tv = snd (List.hd t) in
  let others a =
    List.concat_map
      (absent_arm ~name:r.name inner)
      (List.filter (( != ) a) arms)
  in
  let body a =
    let outs =
      outs @ [ (r.name (inner @ [ a.label ]) "present", "true") ] @ others a
    in
    Option.iter
      (fun w ->
        Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
      a.guard;
    read r ~path:inner ~env ~lim (layout None a.fields) next outs after
  in
  let rec go = function
    | [] -> Fmt.pf r.ppf "invalid ()@\n"
    | ({ k = None; _ } as a) :: _ -> body a
    | ({ k = Some c; _ } as a) :: rest ->
        Fmt.pf r.ppf "if %s = %d then (@\n" tv c;
        body a;
        Fmt.pf r.ppf ") else (@\n";
        go rest;
        Fmt.pf r.ppf ")@\n"
  in
  go arms

(* A region of [g.size] bytes at [pos], its codec read in a window that
   ends where the region does, the walk going on after it. *)
and read_region r ~path ~env ~lim g pos outs k =
  let lookup = bound env in
  Option.iter
    (fun w -> Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
    g.where;
  let e = r.fresh "w" in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" e (pos_text pos) (fexpr lookup g.size);
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" e (pos_text pos)
    lim e;
  read r ~path ~env:[] ~lim:e (layout None g.fields) pos outs (fun cp outs ->
      if not g.at_most then
        Fmt.pf r.ppf "if %s <> %s then invalid () else@\n" (pos_text cp) e;
      k (Some e, 0) outs)

(* {3 The answer}

   Each output read from the value 3d.exe's parser builds: a struct is a
   pair for each item but the last, dependent where the item is refined, not
   by its type, or a later one reads it; a casetype is [t_ite], an optional field present
   in its second case; a region's codec is the first of a pair. *)

let rec names_read items =
  List.concat_map
    (function
      | Word e -> refs e.size @ List.concat_map refs e.conds
      | Flag { cond; _ } -> refs cond
      | Scan _ -> []
      | Opt { present; body = Region_body g; _ } ->
          refs present @ refs g.size @ Option.fold ~none:[] ~some:refs g.where
      | Opt { present; _ } -> refs present
      | Region g -> refs g.size @ Option.fold ~none:[] ~some:refs g.where
      | Cases { arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              Option.fold ~none:[] ~some:refs a.guard
              @ names_read (layout None a.fields))
            arms
      | Elems { size; _ } -> refs size
      | Sub _ | Const _ -> [])
    items

(* The items with a component in the value: a presence has none. *)
let components = List.filter (function Flag _ -> false | _ -> true)

(* The pattern of a struct of [items], binding each component to a fresh
   variable, with the variables. *)
let pattern fresh items =
  let items = components items in
  let vars = List.map (fun _ -> fresh "c") items in
  let rec go = function
    | [] -> "()"
    | [ (_, x) ] -> x
    | (i, x) :: rest ->
        let later = names_read (List.map fst rest) in
        let read =
          match i with
          | Word e ->
              (e.conds <> [] && not e.typed)
              || List.exists (fun (n, _, _) -> List.mem n later) e.scalars
          | _ -> false
        in
        if read then Fmt.str "(| %s, %s |)" x (go rest)
        else Fmt.str "(%s, %s)" x (go rest)
  in
  (go (List.combine items vars), List.combine items vars)

(* The F* text of [xs] as nested pairs, [sep] between two. *)
let rec nest sep = function
  | [] -> "()"
  | [ x ] -> x
  | x :: rest -> Fmt.str "(%s%s%s)" x sep (nest sep rest)

(* The scalars of the word [e] whose component is [c], each with its name,
   its label and its value: the list of an optional scalar holds none or
   one. *)
let word_values fresh e c =
  let value f =
    match e.opt with
    | None -> Fmt.kstr f "(%s %s)" e.carrier c
    | Some _ ->
        let x = fresh "x" in
        Fmt.kstr f "(match %s with | [%s] -> %s %s | _ -> 0)" c x e.carrier x
  in
  List.map (fun (n, l, f) -> (n, l, value f)) e.scalars

(* The outputs of [items], read from the struct value [x]: the bindings that
   destructure [x], each [let ... in], and each output as an expression of
   the variables they bind, [name] naming it. [types] gives the F* type of
   an output by its name. *)
let rec answers fresh ~types ~name ~path x items =
  let pat, comps = pattern fresh items in
  let binds, outs = read_outputs fresh ~types ~name ~path comps items in
  (Fmt.str "let %s = %s in" pat x :: binds, outs)

(* The bindings and outputs of [items], whose components [comps] bind. [kid]
   gives the value of an item that is a value of a nested type, under its
   key, or [None] for one read field by field. *)
and read_outputs ?(kid = fun ~path:_ _ _ -> None) fresh ~types ~name ~path comps
    items =
  let env = ref [] in
  let lookup n =
    match List.assoc_opt n !env with
    | Some v -> v
    | None -> fail_unsupported "the F* reading of %s" n
  in
  let comp i = List.assq i comps in
  let parts =
    List.map
      (fun i ->
        match i with
        | (Sub _ | Opt _ | Region _) when Option.is_some (kid ~path i (comp i))
          ->
            ([], [ Option.get (kid ~path i (comp i)) ])
        | Word { var = None; _ } | Scan _ -> ([], [])
        | Word e ->
            let values = word_values fresh e (comp i) in
            env := List.map (fun (n, _, v) -> (n, v)) values @ !env;
            ( [],
              List.map
                (fun (n, l, v) -> (name path l, choose lookup e (signed e n v)))
                values )
        | Flag { label; cond } ->
            ([], [ (name (path @ [ label ]) "present", fexpr lookup cond) ])
        | Const { label; value } -> ([], [ (name path label, value) ])
        | Sub { label; fields; _ } ->
            answers fresh ~types ~name ~path:(path @ [ label ]) (comp i)
              (layout None fields)
        | Region g ->
            let v = fresh "v" in
            let binds, outs =
              answers fresh ~types ~name ~path v (layout None g.fields)
            in
            (Fmt.str "let (%s, _) = %s in" v (comp i) :: binds, outs)
        | Opt { label; body; _ } ->
            optional fresh ~types ~name ~path ~label ~body
              ~absent:(absent ~name path [ i ]) (comp i)
        | Cases { label; arms; _ } ->
            ( [],
              switch fresh ~types ~name ~path:(path @ [ label ]) arms (comp i)
            )
        | Elems _ -> ([], []))
      items
  in
  (List.concat_map fst parts, List.concat_map snd parts)

(* The outputs of a casetype whose value is [c]: its tag and the value of
   its cases, a [t_ite] on the test of each case in turn, the default's
   value the last. *)
and switch fresh ~types ~name ~path arms c =
  let t = fresh "t" and b = fresh "b" in
  let under e = Fmt.str "(let (| %s, %s |) = %s in %s)" t b c e in
  (* The value of the case [a] in [x], the value of the cases from [arms]
     on: [hit] of its value where it holds, [miss] elsewhere. *)
  let rec select a ~hit ~miss x = function
    | [] -> miss
    | [ ({ k = None; _ } as d) ] -> if d == a then hit x else miss
    | arm :: rest ->
        let y = fresh "y" in
        let here = if arm == a then hit y else miss in
        let next = if arm == a then miss else select a ~hit ~miss y rest in
        Fmt.str "(WireGen.Lib3d.ite_split %s (fun _ %s -> %s) (fun _ %s -> %s))"
          x y here y next
  in
  List.concat_map
    (fun a ->
      let inner = path @ [ a.label ] in
      let absent = absent ~name path (layout None a.fields) in
      let present = select a ~hit:(fun _ -> "true") ~miss:"false" b arms in
      (name inner "present", under present)
      :: List.map
           (fun (n, _) ->
             let hit x =
               let v = fresh "v" in
               let binds, outs =
                 answers fresh ~types ~name ~path v (layout None a.fields)
               in
               let e = String.concat " " (binds @ [ List.assoc n outs ]) in
               match a.guard with
               | None -> Fmt.str "(let %s = %s in %s)" v x e
               | Some _ -> Fmt.str "(let (| _, %s |) = %s in %s)" v x e
             in
             (n, under (select a ~hit ~miss:(List.assoc n absent) b arms)))
           absent)
    arms

(* The outputs of an optional field whose casetype value is [c]: present
   in its second case, whose value holds the codec or its region. One
   binding reads them all, a tuple of the presence and each output used, so
   that the case's value is destructured once, not once per output. *)
and optional fresh ~types ~name ~path ~label ~body ~absent c =
  let inner = path @ [ label ] in
  let b = fresh "b" in
  let v, fields, region =
    match body with
    | Codec_body fields -> (b, fields, [])
    | Region_body g ->
        let v = fresh "v" in
        let pat =
          if Option.is_some g.where then Fmt.str "(| _, (%s, _) |)" v
          else Fmt.str "(%s, _)" v
        in
        (v, g.fields, [ Fmt.str "let %s = %s in" pat b ])
  in
  let binds, outs =
    answers fresh ~types ~name ~path:inner v (layout None fields)
  in
  let present = name inner "present" in
  let used =
    (present, "bool", "false", "true")
    :: List.filter_map
         (fun (n, e) ->
           Option.map (fun t -> (n, t, List.assoc n absent, e)) (types n))
         outs
  in
  let vars = List.map (fun (n, _, _, _) -> (n, fresh "o")) used in
  let field f = List.map f used in
  let bind =
    Fmt.str
      "let %s = WireGen.Lib3d.ite_case #_ #_ #_ #%s %s (fun _ -> %s) (fun _ %s \
       -> %s) in"
      (nest ", " (List.map snd vars))
      (nest " & " (field (fun (_, t, _, _) -> t)))
      c
      (nest ", " (field (fun (_, _, d, _) -> d)))
      b
      (String.concat " "
         (region @ binds @ [ nest ", " (field (fun (_, _, _, e) -> e)) ]))
  in
  ([ bind ], vars)

(* {3 The modules' text} *)

(* The valid arguments: each output, by its name. *)
(* An optional output [p_x] is [Some] of [x] read where the optional
   field [p] is present, [None] where it is absent; the output of a case
   of a casetype, [Some] where its own presence holds. *)
let optional name values =
  let rec prefixes i =
    match String.rindex_from_opt name i '_' with
    | None -> []
    | Some j -> String.sub name 0 j :: (if j = 0 then [] else prefixes (j - 1))
  in
  let present =
    List.find_map
      (fun p -> List.assoc_opt (p ^ "_present") values)
      (name :: prefixes (String.length name - 1))
  in
  match (present, List.assoc_opt name values) with
  | Some p, Some v -> Fmt.str "(if %s then Some (%s) else None)" p v
  | _ -> fail_unsupported "the F* reading of the optional output %s" name

let arguments outputs values =
  List.map
    (fun (o : output) ->
      match o.kind with
      | Option -> optional o.name values
      | Int | Int64 | Bool | Float32 | Float64 -> (
          match List.assoc_opt o.name values with
          | Some v -> v
          | None -> fail_unsupported "the F* reading of the output %s" o.name))
    outputs

(* The type of [valid]: an [int] for each output, a [bool] for a
   presence. *)
let valid_type outputs =
  match outputs with
  | [] -> "unit -> r"
  | outputs -> String.concat " -> " (List.map type_of outputs @ [ "r" ])

let fresh () =
  let n = ref 0 in
  fun s ->
    incr n;
    Fmt.str "%s%d" s !n

let set_name names =
  "flat_set_"
  ^ String.concat "_"
      (List.map
         (String.map (function
           | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c
           | _ -> '_'))
         names)

(* Whether a word is a 64-bit one. *)
let is_wide e = e.carrier = "P.of_u64"

(* Whether a word is an integer 3D reads as an array of its bytes. *)
let is_bytes e = String.starts_with ~prefix:"P.of_bytes_" e.carrier

(* The outputs of [items] under [path] read as a 64-bit pattern. *)
let rec wide_outputs path items =
  List.concat_map
    (function
      | Word e when is_wide e && Option.is_none e.float ->
          List.map (fun (_, l, _) -> output_name path l) e.scalars
      | Word _ | Flag _ | Const _ | Scan _ | Elems _ -> []
      | Sub { label; fields; _ } ->
          wide_outputs (path @ [ label ]) (layout None fields)
      | Region r -> wide_outputs path (layout None r.fields)
      | Opt { label; body; _ } ->
          wide_outputs (path @ [ label ]) (layout None (body_fields body))
      | Cases { label; arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              wide_outputs (path @ [ label ]) (layout None a.fields))
            arms)
    items

let wide (st : T.struct_) = wide_outputs [] (layout None st.fields)

let pp_flat ?(set = []) ppf ~outputs items =
  let xs = List.mapi (fun i n -> (n, Fmt.str "x%d" i)) set in
  Fmt.pf ppf
    "let %s (#r:Type) %s(invalid:unit -> r) (valid:%s) (s:bytes) : r =@\n\
    \  let len = Seq.length s in@\n"
    (if set = [] then "flat" else set_name set)
    (String.concat ""
       (List.map
          (fun (n, x) ->
            let kind =
              List.find_map
                (fun (o : output) -> if o.name = n then Some o.kind else None)
                outputs
            in
            Fmt.str "(%s:%s) " x
              (match kind with
              | Some ((Int64 | Bool | Float32 | Float64) as kind) ->
                  type_of { name = n; kind }
              | _ -> "P.int"))
          xs))
    (valid_type outputs);
  let b = Buffer.create 4096 in
  let r =
    {
      ppf = Format.formatter_of_buffer b;
      fresh = fresh ();
      set = xs;
      fixed = Hashtbl.create 8;
      name = output_name;
      nodes = false;
    }
  in
  read r ~path:[] ~env:[] ~lim:"len" items (None, 0) [] (fun _ outs ->
      Fmt.pf r.ppf "valid %s@\n"
        (match arguments outputs outs with
        | [] -> "()"
        | args -> String.concat " " args));
  Format.pp_print_flush r.ppf ();
  List.iter
    (fun line -> if line <> "" then Fmt.pf ppf "  %s@\n" line)
    (String.split_on_char '\n' (Buffer.contents b))

let header ppf ~codec ~m what =
  Fmt.pf ppf
    "module %s@\n\
     @\n\
     (* Generated by Wire_fstar from %s: %s. Do not edit: generate it again \
     when the codec changes. *)@\n\
     @\n"
    m codec what

(* Whether [items] read a word [p] holds of. *)
let rec reads p items =
  List.exists
    (function
      | Word e -> p e
      | Flag _ | Const _ | Scan _ -> false
      | Sub { fields; _ } | Region { fields; _ } | Elems { fields; _ } ->
          reads p (layout None fields)
      | Opt { body; _ } -> reads p (layout None (body_fields body))
      | Cases { tag; arms; _ } ->
          p tag
          || List.exists (fun (a : arm) -> reads p (layout None a.fields)) arms)
    items

(* Whether [items] read a little-endian, a 64-bit or a byte array word,
   whose rules are in WireGen.Ints: a reading loads that module only where
   it needs it. *)
let ints = reads (fun e -> e.load = "le" || is_wide e || is_bytes e)

(* Whether [items] read the scan [p] holds of. *)
let rec scans p items =
  List.exists
    (function
      | Scan c -> p c
      | Word _ | Flag _ | Const _ | Elems _ -> false
      | Sub { fields; _ } | Region { fields; _ } -> scans p (layout None fields)
      | Opt { body; _ } -> scans p (layout None (body_fields body))
      | Cases { arms; _ } ->
          List.exists (fun (a : arm) -> scans p (layout None a.fields)) arms)
    items

(* Whether [items] read a scan that tests its bytes, which the reading
   states with WireGen.Runtime's [nul_in] or [zeros_in]. *)
let tests items = scans (function Nul _ | Zeros -> true | All -> false) items

(* Whether [items] hold an optional field inside another, [inside] one
   already. *)
let rec nested_optional ~inside items =
  List.exists
    (function
      | Opt { body; _ } ->
          inside
          || nested_optional ~inside:true (layout None (body_fields body))
      | Word _ | Flag _ | Const _ | Scan _ | Elems _ -> false
      | Sub { fields; _ } | Region { fields; _ } ->
          nested_optional ~inside (layout None fields)
      | Cases { arms; _ } ->
          List.exists
            (fun (a : arm) -> nested_optional ~inside (layout None a.fields))
            arms)
    items

(* Whether the check the generated code walks tests the sign of the
   record's offset before the scans of [items] that test their bytes: it
   does where a scan starts the record, or where it loads the field that
   does, but not where it only scans, so a scan past the start of a record
   none of whose fields it loads reads at an offset F* cannot take to be in
   the buffer. *)
let scans_first items =
  let read = names_read items in
  let rec go = function
    | Scan _ :: rest -> not (tests rest)
    | Word e :: _ when List.exists (fun (n, _, _) -> List.mem n read) e.scalars
      ->
        true
    | Sub { fields; _ } :: rest -> go (layout None fields) && not (tests rest)
    | items -> not (tests items)
  in
  go items

let open_ints ppf items = if ints items then Fmt.pf ppf "open WireGen.Ints@\n"

let open_runtime ppf items =
  if tests items then Fmt.pf ppf "module R = WireGen.Runtime@\n"

(* The masks of 64 bits the expressions of [items] apply, those of their
   structs included. *)
let rec masks items =
  let of_leaves l =
    List.filter_map (function Mask64 m -> Some m | Name _ -> None) l
  in
  let of_opt = Option.fold ~none:[] ~some:leaves in
  let word (e : elem) =
    of_leaves (leaves e.size @ List.concat_map leaves e.conds)
  in
  let region (g : region) =
    of_leaves (leaves g.size @ of_opt g.where) @ masks (layout None g.fields)
  in
  List.concat_map
    (function
      | Word e -> word e
      | Flag { cond; _ } -> of_leaves (leaves cond)
      | Const _ | Scan _ -> []
      | Sub { fields; _ } -> masks (layout None fields)
      | Region g -> region g
      | Opt { present; body = Codec_body fields; _ } ->
          of_leaves (leaves present) @ masks (layout None fields)
      | Opt { present; body = Region_body g; _ } ->
          of_leaves (leaves present) @ region g
      | Cases { tag; arms; _ } ->
          word tag
          @ List.concat_map
              (fun (a : arm) ->
                of_leaves (of_opt a.guard) @ masks (layout None a.fields))
              arms
      | Elems { size; fields; _ } ->
          of_leaves (leaves size) @ masks (layout None fields))
    items

(* A mask [m] of the low bits of a 64-bit word is the remainder by
   [m + 1], as both 3D's [&] and OCaml's [Int64.logand] apply it. *)
let pp_mask ppf m =
  let rec bits n m =
    if Int64.equal m 0L then n else bits (n + 1) (Int64.shift_right_logical m 1)
  in
  let p = Option.get (mask64 m) in
  Fmt.pf ppf
    "@\n\
     let logand_%Lu (a:FStar.UInt.uint_t 64)@\n\
    \  : Lemma (FStar.UInt.logand #64 a %Lu == a %% %s)@\n\
    \          [SMTPat (FStar.UInt.logand #64 a %Lu)]@\n\
    \  = assert_norm (pow2 %d == %s);@\n\
    \    FStar.UInt.logand_mask #64 a %d@\n"
    m m p m (bits 0 m) p (bits 0 m)

(* The lists of [items] of elements wider than a byte, by their width and
   3D type, [None] for a struct. *)
let rec lists items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Word e -> Option.to_list e.elems
         | Flag _ | Const _ | Scan _ | Elems _ -> []
         | Sub { fields; _ } | Region { fields; _ } ->
             lists (layout None fields)
         | Opt { body; _ } -> lists (layout None (body_fields body))
         | Cases { arms; _ } ->
             List.concat_map
               (fun (a : arm) -> lists (layout None a.fields))
               arms)
       items)

(* The strides of the lists of [items] of elements with checks. *)
let rec checked_lists items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Elems { stride; _ } -> [ stride ]
         | Word _ | Flag _ | Const _ | Scan _ -> []
         | Sub { fields; _ } | Region { fields; _ } ->
             checked_lists (layout None fields)
         | Opt { body; _ } -> checked_lists (layout None (body_fields body))
         | Cases { arms; _ } ->
             List.concat_map
               (fun (a : arm) -> checked_lists (layout None a.fields))
               arms)
       items)

(* A list of [n] bytes of elements of the 3D type [base], [w] bytes each,
   at the two forms a reading meets, as [nlist_u8] states that of bytes. *)
let list_base w base =
  let lowparse, value =
    match base with
    | "UINT16BE" -> ("LowParse.Spec.Int.parse_u16", "FStar.UInt16.t")
    | "UINT32BE" -> ("LowParse.Spec.Int.parse_u32", "FStar.UInt32.t")
    | "UINT64BE" -> ("LowParse.Spec.Int.parse_u64", "FStar.UInt64.t")
    | "UINT16" -> ("LowParse.Spec.BoundedInt.parse_u16_le", "FStar.UInt16.t")
    | "UINT32" -> ("LowParse.Spec.BoundedInt.parse_u32_le", "FStar.UInt32.t")
    | "UINT64" -> ("LowParse.Spec.Int.parse_u64_le", "FStar.UInt64.t")
    | b -> fail_unsupported "the F* reading of a list of %s" b
  in
  let nlist p = Fmt.str "EP.parse_nlist n c #_ #EP.kind____%s %s" base p in
  Fmt.str
    "\n\
     let nlist_%s (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
     (s:LP.bytes)\n\
    \  : Lemma (let r = LP.parse (%s) s in\n\
    \           (Some? r <==> Seq.length s >= U32.v n /\\ U32.v n %% %d == 0) \
     /\\\n\
    \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat ((%s <: LP.bare_parser (EP.nlist n %s)) s)]]]\n\
    \  = fldata_list_total EP.parse____%s (U32.v n) s\n"
    (String.lowercase_ascii base)
    (nlist ("EP.parse____" ^ base))
    w
    (nlist ("EP.parse____" ^ base))
    (nlist lowparse) (nlist lowparse) value base

(* The optional scalars of [items], by their 3D type and width. *)
let rec opts items =
  List.sort_uniq compare
    (List.concat_map
       (function
         | Word { opt = Some (_, k, base); _ } -> [ (base, k) ]
         | Word _ | Flag _ | Const _ | Scan _ -> []
         | Sub { fields; _ } | Region { fields; _ } | Elems { fields; _ } ->
             opts (layout None fields)
         | Opt { body; _ } -> opts (layout None (body_fields body))
         | Cases { arms; _ } ->
             List.concat_map (fun (a : arm) -> opts (layout None a.fields)) arms)
       items)

(* 3D's list of the optional scalar of the 3D type [base], of [k] bytes,
   at the forms a reading meets: none in no byte, else the value of its
   [k] bytes. *)
let opt_values (base, k) =
  let lowparse, value, load =
    match base with
    | "UINT8" -> ("LowParse.Spec.Int.parse_u8", "FStar.UInt8", "be")
    | "UINT16BE" -> ("LowParse.Spec.Int.parse_u16", "FStar.UInt16", "be")
    | "UINT32BE" -> ("LowParse.Spec.Int.parse_u32", "FStar.UInt32", "be")
    | "UINT16" -> ("LowParse.Spec.BoundedInt.parse_u16_le", "FStar.UInt16", "le")
    | "UINT32" -> ("LowParse.Spec.BoundedInt.parse_u32_le", "FStar.UInt32", "le")
    | b -> fail_unsupported "the F* reading of an optional %s" b
  in
  let nlist p = Fmt.str "EP.parse_nlist n c #_ #EP.kind____%s %s" base p in
  let own = nlist ("EP.parse____" ^ base) in
  Fmt.str
    "\n\
     let nlist_one_%s (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
     (s:LP.bytes)\n\
    \  : Lemma (let r = LP.parse (%s) s in\n\
    \           (U32.v n == 0 ==> r == Some ([], 0)) /\\\n\
    \           (U32.v n == %d ==>\n\
    \              r == (if Seq.length s >= %d then Some ([%s.uint_to_t (%s s \
     0 %d)], %d) else None)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat (LP.parse (%s) s)];\n\
    \                     [SMTPat ((%s <: LP.bare_parser (EP.nlist n %s.t)) \
     s)]]]\n\
    \  = if U32.v n = 0 then fldata_list_none EP.parse____%s s\n\
    \    else if U32.v n = %d then fldata_list_one EP.parse____%s %d s\n"
    (String.lowercase_ascii base)
    own k k value load k k own (nlist lowparse) (nlist lowparse) value base k
    base k

(* The lemma of a list of the reading: of elements of a 3D type, or of a
   struct, any list of a total parser of a constant size. *)
let list_values = function
  | w, None -> Lemmas.nlist_total w
  | w, Some base -> list_base w base

(* {3 The 3D types}

   The 3D types a reading reads one at a time: the entry, each nested codec,
   each optional codec, the struct of the region an optional field lies in,
   and the codec of a region. A case's body is read field by field, as part
   of the type that holds the casetype. *)

type node = {
  id : string;  (** The 3D type, as 3d.exe's F* names it. *)
  params : (string * string) list;
      (** Its parameters, each with its F* type: [FStar.UInt8.t] or
          [FStar.UInt32.t]. *)
  ranges : (string * int) list;
      (** The width in bits of the field each parameter takes its value from,
          where the type that applies this one says it. *)
  shape : shape;
}

and shape =
  | Struct of item list
  | Optional of node  (** A casetype on its presence, holding [node]. *)
  | Wrapper of region * node
      (** A struct of one region, holding a value of [node]. *)

let param_type (p : T.param) =
  match p.param_typ with
  | T.Pack_typ T.Uint8 -> (p.param_name, "FStar.UInt8.t")
  | T.Pack_typ (T.Uint16 _) -> (p.param_name, "FStar.UInt16.t")
  | T.Pack_typ (T.Uint32 _) -> (p.param_name, "FStar.UInt32.t")
  | _ -> fail_unsupported "the F* reading of the parameter %s" p.param_name

(* The width in bits of the field [n] of [items]. *)
let width items n =
  List.find_map
    (function
      | Word e -> List.assoc_opt n e.widths
      | Cases { tag; _ } -> List.assoc_opt n tag.widths
      | Sub _ | Opt _ | Region _ | Flag _ | Const _ | Scan _ | Elems _ -> None)
    items

let struct_node id items =
  { id; params = []; ranges = []; shape = Struct items }

(* The type of the optional field [o] of a struct of [items]. *)
let optional_node items = function
  | Opt { node; formals; child; child_formals; body; _ } ->
      let ranges =
        List.filter_map
          (fun (p : T.param) ->
            Option.map (fun w -> (p.param_name, w)) (width items p.param_name))
          formals
      in
      let inner =
        match body with
        | Codec_body fields -> struct_node child (layout None fields)
        | Region_body g ->
            {
              id = child;
              params = List.map param_type child_formals;
              ranges;
              shape = Wrapper (g, struct_node g.codec (layout None g.fields));
            }
      in
      {
        id = node;
        params = ("present", "FStar.UInt8.t") :: List.map param_type formals;
        ranges;
        shape = Optional inner;
      }
  | _ -> invalid_arg "optional_node"

(* The type of the item [i] of a struct of [items], where it is one. *)
let kid_node items = function
  | Sub { node; fields; _ } -> Some (struct_node node (layout None fields))
  | Region g -> Some (struct_node g.codec (layout None g.fields))
  | Opt _ as i -> Some (optional_node items i)
  | Word _ | Flag _ | Const _ | Scan _ | Cases _ | Elems _ -> None

let children n =
  match n.shape with
  | Struct items -> List.filter_map (kid_node items) items
  | Optional c | Wrapper (_, c) -> [ c ]

(* The struct whose record a value of [n] holds. *)
let rec leaf n =
  match n.shape with Struct _ -> n | Optional c | Wrapper (_, c) -> leaf c

(* The types under [root], each after those it holds. *)
let nodes root =
  let rec go acc n =
    if List.exists (fun m -> m.id = n.id) acc then acc
    else List.fold_left go acc (children n) @ [ n ]
  in
  let all = go [] root in
  let stems = List.map (fun n -> base n.id) all in
  List.iter
    (fun s ->
      if List.length (List.filter (( = ) s) stems) > 1 then
        fail_unsupported "the F* reading of two 3D types named %s" s)
    stems;
  all

(* A field of the record of a struct: a value it reads, named by its label
   under a path, or the value of a nested type, under its key. *)
type slot =
  | Value of { rel : string list; label : string; typ : string }
  | Kid of { rel : string list; key : string; node : node }

(* The F* type of the scalar [n] of [e]. *)
let scalar_type e n =
  if List.mem n e.bools then "bool"
  else
    match e.float with
    | Some f -> "P." ^ f
    | None -> if is_wide e then "P.int64" else "P.int"

let slots items =
  let rec go ~nodes path items =
    List.concat_map
      (fun i ->
        match (i, if nodes then kid_node items i else None) with
        | Region g, Some node ->
            [ Kid { rel = path; key = region_key path g; node } ]
        | (Sub { label; _ } | Opt { label; _ }), Some node ->
            [ Kid { rel = path @ [ label ]; key = raw_name path label; node } ]
        | Word e, _ ->
            List.map
              (fun (n, label, _) ->
                Value { rel = path; label; typ = scalar_type e n })
              e.scalars
        | (Scan _ | Elems _ | Const _), _ -> []
        | Flag { label; _ }, _ ->
            [
              Value { rel = path @ [ label ]; label = "present"; typ = "bool" };
            ]
        | Sub { label; fields; _ }, _ ->
            go ~nodes (path @ [ label ]) (layout None fields)
        | Region g, _ -> go ~nodes path (layout None g.fields)
        | Opt { label; body; _ }, _ ->
            Value { rel = path @ [ label ]; label = "present"; typ = "bool" }
            :: go ~nodes (path @ [ label ]) (layout None (body_fields body))
        | Cases { label; arms; _ }, _ ->
            List.concat_map
              (fun (a : arm) ->
                Value
                  {
                    rel = path @ [ label; a.label ];
                    label = "present";
                    typ = "bool";
                  }
                :: go ~nodes:false (path @ [ label ]) (layout None a.fields))
              arms)
      items
  in
  (* Two cases may each have a field of one name, which the reading binds
     once, as it does the output. *)
  let key = function
    | Value { rel; label; _ } -> raw_name rel label
    | Kid { key; _ } -> kid key
  in
  List.fold_left
    (fun acc s ->
      if List.exists (fun t -> key t = key s) acc then acc else acc @ [ s ])
    [] (go ~nodes:true [] items)

let slot_key = function
  | Value { rel; label; _ } -> raw_name rel label
  | Kid { key; _ } -> kid key

(* The field of the record of [n] that holds the slot [s]. *)
let field n s =
  match s with
  | Value { rel; label; _ } -> base n.id ^ "_" ^ raw_name rel label
  | Kid { key; _ } -> base n.id ^ "'" ^ key

let record n = base (leaf n).id ^ "_o"

let struct_items n =
  match n.shape with Struct items -> items | _ -> invalid_arg "struct_items"

(* The type of a record of [n]'s fields: [unit] where it has none. *)
let slot_type s =
  match s with
  | Value { typ; _ } -> typ
  | Kid { node; _ } -> (
      match node.shape with
      | Optional _ -> Fmt.str "option %s" (record node)
      | _ -> record node)

let pp_record ppf n =
  match slots (struct_items n) with
  | [] -> Fmt.pf ppf "@\ntype %s = unit@\n" (record n)
  | ss ->
      Fmt.pf ppf "@\ntype %s = {@\n" (record n);
      List.iter
        (fun s -> Fmt.pf ppf "  %s : %s;@\n" (field n s) (slot_type s))
        ss;
      Fmt.pf ppf "}@\n"

(* The record of [n] whose fields are [value] of each key. *)
let record_value n value =
  match slots (struct_items n) with
  | [] -> "()"
  | ss ->
      Fmt.str "{ %s }"
        (String.concat "; "
           (List.map (fun s -> Fmt.str "%s = %s" (field n s) (value s)) ss))

(* The variable that holds a parameter, and its ghost key. *)
let q p = "q_" ^ p
let k p = "k_" ^ p

(* The type of what [read_T] answers. *)
let answer_type n =
  match n.shape with
  | Optional _ -> Fmt.str "option (option %s & nat)" (record n)
  | _ -> Fmt.str "option (%s & nat)" (record n)

(* The parameters of [read_T]: a presence as a [bool], an integer as a
   [nat]. *)
let read_params n =
  String.concat ""
    (List.map
       (fun (p, _) ->
         if
           p = "present" && match n.shape with Optional _ -> true | _ -> false
         then Fmt.str "(%s:bool) " (q p)
         else Fmt.str "(%s:nat) " (q p))
       n.params)

let pp_lines ppf b =
  List.iter
    (fun line -> if line <> "" then Fmt.pf ppf "  %s@\n" line)
    (String.split_on_char '\n' (Buffer.contents b))

let pp_read ppf n =
  Fmt.pf ppf "@\nlet %s %s(s:bytes) : %s =@\n" (read_name n.id) (read_params n)
    (answer_type n);
  match n.shape with
  | Optional c ->
      Fmt.pf ppf "  WireGen.Compose.opt_read %s (%s)@\n" (q "present")
        (String.concat " "
           ((read_name c.id :: List.map (fun (p, _) -> q p) c.params) @ [ "s" ]))
  | Wrapper (g, c) ->
      let lookup p = if List.mem_assoc p n.params then q p else bound [] p in
      Fmt.pf ppf "  let len = Seq.length s in@\n";
      Option.iter
        (fun w -> Fmt.pf ppf "  if not %s then None else@\n" (fexpr lookup w))
        g.where;
      Fmt.pf ppf
        "  let n = %s in@\n\
        \  if n < 0 || len < n then None else@\n\
        \  match %s (Seq.slice s 0 n) with@\n\
        \  | None -> None@\n\
        \  | Some (x, c) -> %sSome (x, n)@\n"
        (fexpr lookup g.size) (read_name c.id)
        (if g.at_most then "" else "if c <> n then None else ")
  | Struct items ->
      let b = Buffer.create 4096 in
      let r =
        {
          ppf = Format.formatter_of_buffer b;
          fresh = fresh ();
          set = [];
          fixed = Hashtbl.create 8;
          name = raw_name;
          nodes = true;
        }
      in
      Fmt.pf r.ppf "let len = Seq.length s in@\n";
      Fmt.pf r.ppf "let invalid () : %s = None in@\n" (answer_type n);
      read r ~path:[] ~env:[] ~lim:"len" items (None, 0) [] (fun pos outs ->
          Fmt.pf r.ppf "Some (%s, %s)@\n"
            (record_value n (fun s -> List.assoc (slot_key s) outs))
            (pos_text pos));
      Format.pp_print_flush r.ppf ();
      pp_lines ppf b

(* The constants of [items] under [path], those of the nested types they
   hold excluded where [nodes]: a field never on the wire has its value
   whether the optional field or the case it lies under is there or not. *)
let rec consts ~nodes path items =
  List.concat_map
    (function
      | Const { label; value } -> [ (output_name path label, value) ]
      | (Sub _ | Opt _ | Region _) when nodes -> []
      | Sub { label; fields; _ } ->
          consts ~nodes (path @ [ label ]) (layout None fields)
      | Region g -> consts ~nodes path (layout None g.fields)
      | Opt { label; body; _ } ->
          consts ~nodes (path @ [ label ]) (layout None (body_fields body))
      | Cases { label; arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              consts ~nodes:false (path @ [ label ]) (layout None a.fields))
            arms
      | Word _ | Flag _ | Scan _ | Elems _ -> [])
    items

(* The outputs of a value of the struct [n] under [path] that [x] holds,
   each by its name, constants included, with the bindings that destructure
   [x] and the values of the types it holds but where they are optional,
   whose outputs each destructure their value where it is there. *)
let rec node_values fresh ~path n x =
  let items = struct_items n in
  let ss = slots items in
  let vars = List.map (fun s -> (s, fresh "y")) ss in
  let bind =
    match ss with
    | [] -> []
    | _ ->
        [
          Fmt.str "let { %s } = %s in"
            (String.concat "; "
               (List.map (fun (s, y) -> Fmt.str "%s = %s" (field n s) y) vars))
            x;
        ]
  in
  let parts =
    List.map
      (fun (s, y) ->
        match s with
        | Value { rel; label; _ } ->
            ([], [ (output_name (path @ rel) label, y) ])
        | Kid { rel; node; _ } -> (
            let path = path @ rel in
            match node.shape with
            | Optional _ ->
                let z = fresh "z" in
                let child = leaf node in
                let absent = absent path (struct_items child) in
                let binds, values = node_values fresh ~path child z in
                let under e =
                  Fmt.str "(match %s with Some %s -> (%s) | None -> %s)" y z
                    (String.concat " " (binds @ [ e ]))
                in
                ( [],
                  ( output_name path "present",
                    Fmt.str "(match %s with Some _ -> true | None -> false)" y
                  )
                  :: List.map
                       (fun (o, e) ->
                         ( o,
                           under e
                             (match List.assoc_opt o absent with
                             | Some d -> d
                             | None -> fail_unsupported "the F* reading of %s" o)
                         ))
                       values )
            | _ -> node_values fresh ~path (leaf node) y))
      vars
  in
  ( bind @ List.concat_map fst parts,
    List.concat_map snd parts @ consts ~nodes:true path items )

let pp_visit ppf ~outputs root =
  let fresh = fresh () in
  let binds, values = node_values fresh ~path:[] root "o" in
  Fmt.pf ppf
    "@\n\
     (* The outputs of a record of the entry, in the order [valid] takes them. \
     *)@\n\
     let visit (#r:Type) (valid:%s) (o:%s) : r =@\n\
     %a  valid %s@\n"
    (valid_type outputs) (record root)
    Fmt.(list ~sep:nop (fun ppf b -> pf ppf "  %s@\n" b))
    binds
    (match arguments outputs values with
    | [] -> "()"
    | args -> String.concat "\n    " args)

(* {3 The lemmas of the 3D types} *)

let keys n = List.map (fun (p, _) -> k p) n.params
let vals n = List.map (fun (p, _) -> q p) n.params

(* [what] of the 3D type [n] of [m], applied to its keys and parameters. *)
let applied ~m what n =
  String.concat " "
    ((Fmt.str "%s.%s_%s" m what n.id :: keys n) @ vals n @ [ "()" ])

let binders ?(implicit = false) n =
  let h = if implicit then "#" else "" in
  match n.params with
  | [] -> ""
  | ps ->
      Fmt.str "(%s:FStar.Ghost.erased string) "
        (String.concat " " (List.map (fun (p, _) -> h ^ k p) ps))
      ^ String.concat ""
          (List.map (fun (p, t) -> Fmt.str "(%s%s:%s) " h (q p) t) ps)

let implicits n =
  String.concat " " (List.map (fun x -> "#" ^ x) (keys n @ vals n))

(* The value of a parameter [read_T] takes. *)
let read_arg n (p, t) =
  match (n.shape, p, t) with
  | Optional _, "present", _ -> Fmt.str "(%s <> 0uy)" (q p)
  | _, _, "FStar.UInt8.t" -> Fmt.str "(FStar.UInt8.v %s)" (q p)
  | _, _, "FStar.UInt16.t" -> Fmt.str "(FStar.UInt16.v %s)" (q p)
  | _ -> Fmt.str "(FStar.UInt32.v %s)" (q p)

let ty ~m n =
  Fmt.str "EverParse3d.Interpreter.as_type (%s)" (applied ~m "def'" n)

(* The names the lemma of [n] keeps folded: the parsers and the types of
   the types it holds. *)
let folded ~m n =
  Fmt.str "[%s]"
    (String.concat "; "
       (List.concat_map
          (fun c ->
            [ Fmt.str "`%%%s.parser_%s" m c.id; Fmt.str "`%%%s.type_%s" m c.id ])
          (children n)))

(* The steps that write out the type of a value a parser of [m] reads:
   the interpreter's types and the definitions 3d.exe wrote. *)
let steps m =
  Fmt.str
    "[delta_only [`%%EverParse3d.Interpreter.as_type;@\n\
    \         `%%EverParse3d.Interpreter.dtyp_as_type;@\n\
    \         `%%EverParse3d.Interpreter.itype_as_type;@\n\
    \         `%%EverParse3d.Interpreter.type_of_binding;@\n\
    \         `%%EverParse3d.Interpreter.mk_dtyp_app;@\n\
    \         `%%EverParse3d.Interpreter.coerce];@\n\
    \        delta_namespace [\"%s\"]; zeta; iota; primops]"
    m

let args n = String.concat "" (List.map (fun x -> " " ^ x) (keys n @ vals n))

(* The type of a value of [n] written out, [value_T] as [norm] writes it
   and [value_nf_T] the term it writes, which [outs_T] destructures; and
   [to_T], a value of the parser at that type. A value is brought to the
   written-out type through [value_T], as F* proves [norm_spec] of it
   without unfolding the parser's type, whose terms hold the operations
   3D proved in bounds (a size [n >> 16 * n >> 16]) that a match at the
   parser's type proves again. *)
let pp_value ppf ~m n =
  let b = base n.id in
  Fmt.pf ppf
    "@\n\
     let value_%s %s: Type0 =@\n\
    \  norm %s@\n\
    \    (%s)@\n\
     @\n\
     [@@@@FStar.Tactics.Effect.postprocess_with (WireGen.Compose.value_nf \
     [`%%value_%s])]@\n\
     let value_nf_%s %s: Type0 = value_%s%s@\n\
     @\n\
     let to_%s %s(v:%s) : value_nf_%s%s =@\n\
    \  norm_spec %s@\n\
    \    (%s);@\n\
    \  let v : value_%s%s = coerce_eq () v in@\n\
    \  coerce_eq () v@\n"
    b (binders n) (steps m) (ty ~m n) b b (binders n) b (args n) b
    (binders ~implicit:true n) (ty ~m n) b (args n) (steps m) (ty ~m n) b
    (args n)

(* Whether [n] holds no other type: its value is brought to its
   written-out type through [norm] ([pp_value]); a type that holds others
   keeps them folded in it, which only a tactic writes ([pp_folded]). *)
let leaf n = match n.shape with Optional _ -> false | _ -> children n = []

(* The written-out type of the value of a type that holds others, but
   for them. *)
let pp_folded ppf ~m n =
  Fmt.pf ppf
    "@\n\
     [@@@@FStar.Tactics.Effect.postprocess_with (WireGen.Compose.node_type \
     \"%s\" %s)]@\n\
     let value_%s %s: Type0 =@\n\
    \  %s@\n"
    m (folded ~m n) (base n.id) (binders n) (ty ~m n)

let value_of n = String.concat " " ((("value_" ^ base n.id) :: keys n) @ vals n)

(* That the type of the value of [n] is [value_T], once for the outputs of
   each of its values. *)
let pp_value_eq ppf ~m n =
  Fmt.pf ppf
    "@\n\
     let value_eq_%s %s()@\n\
    \  : Lemma (%s == %s)@\n\
    \  = assert (%s == %s)@\n\
    \      by (WireGen.Compose.same_type \"%s\" %s [`%%value_%s])@\n"
    (base n.id) (binders n) (applied ~m "type" n) (value_of n)
    (applied ~m "type" n) (value_of n) m (folded ~m n) (base n.id)

(* The bindings of [outs_T] that type [v] at [value_T]. *)
let pp_coerce ppf n =
  if not (leaf n) then
    Fmt.pf ppf "  value_eq_%s %s();@\n  let v : %s = coerce_eq () v in@\n"
      (base n.id)
      (String.concat "" (List.map (fun x -> x ^ " ") (keys n @ vals n)))
      (value_of n)

let outs_name n = "outs_" ^ base n.id

(* The outputs of the value [x] of [n], where its parent holds it. *)
let outs_of ?(implicits = "") n x =
  if leaf n then
    Fmt.str "%s %s(to_%s %s%s)" (outs_name n) implicits (base n.id) implicits x
  else Fmt.str "%s %s%s" (outs_name n) implicits x

(* The outputs of a struct: its value taken apart, each field's output,
   then the record, ascribed its type: unascribed under the pattern, F*
   writes out the types the pattern binds, a child's type among them. *)
let pp_struct_outs ppf n items =
  let fresh = fresh () in
  let ss = slots items in
  let types o =
    List.find_map
      (function
        | Value { rel; label; typ } when raw_name rel label = o -> Some typ
        | _ -> None)
      ss
  in
  let kid_value ~path i c =
    match (i, kid_node items i) with
    | Region g, Some node ->
        let x = fresh "x" in
        Some
          ( kid (region_key path g),
            if g.at_most then
              Fmt.str "(let (%s, _) = %s in %s)" x c (outs_of node x)
            else Fmt.str "(%s)" (outs_of node c) )
    | (Sub { label; _ } | Opt { label; _ }), Some node ->
        Some (kid (raw_name path label), Fmt.str "(%s)" (outs_of node c))
    | _ -> None
  in
  pp_coerce ppf n;
  let pat, comps = pattern fresh items in
  let binds, outs =
    read_outputs ~kid:kid_value fresh ~types ~name:raw_name ~path:[] comps items
  in
  Fmt.pf ppf "  let %s = v in@\n" pat;
  List.iter (fun b -> Fmt.pf ppf "  %s@\n" b) binds;
  Fmt.pf ppf "  (%s <: %s)@\n"
    (record_value n (fun s ->
         match List.assoc_opt (slot_key s) outs with
         | Some e -> e
         | None -> fail_unsupported "the F* value of %s" (slot_key s)))
    (record n)

(* [outs_T]: the outputs of a value of [n], a leaf's at its written-out
   type, another's at the name 3d.exe gives its type, the one its parent's
   value holds: a call from the parent unifies with no type unfolded. *)
let pp_outs ppf ~m n =
  Fmt.pf ppf "@\nlet %s %s(v:%s) : %s =@\n" (outs_name n)
    (binders ~implicit:true n)
    (if leaf n then Fmt.str "value_nf_%s%s" (base n.id) (args n)
     else applied ~m "type" n)
    (match n.shape with
    | Optional _ -> Fmt.str "option %s" (record n)
    | _ -> record n);
  match n.shape with
  | Optional c ->
      let implicits = match c.params with [] -> "" | _ -> implicits c ^ " " in
      let tc =
        String.concat " "
          ((Fmt.str "%s.type_%s" m c.id :: keys c) @ vals c @ [ "()" ])
      in
      Fmt.pf ppf
        "  if %s = 0uy then None@\n\
        \  else begin@\n\
        \    assert (%s == %s)@\n\
        \      by (WireGen.Compose.same_type \"%s\" %s \
         [`%%EverParse3d.Prelude.t_ite]);@\n\
        \    Some (%s)@\n\
        \  end@\n"
        (q "present") (applied ~m "type" n) tc m (folded ~m n)
        (outs_of ~implicits c (Fmt.str "(coerce_eq #_ #(%s) () v)" tc))
  | Wrapper (g, c) ->
      pp_coerce ppf n;
      Fmt.pf ppf "  let %s = v in@\n  %s@\n"
        (match (Option.is_some g.where, g.at_most) with
        | true, true -> "(| _, (x, _) |)"
        | false, true -> "(x, _)"
        | true, false -> "(| _, x |)"
        | false, false -> "x")
        (outs_of c "x")
  | Struct items -> pp_struct_outs ppf n items

(* Whether [items] read a scan that tests its bytes, whose value Z3 takes
   apart with one more inversion. *)
let scans_tests n =
  match n.shape with Struct items -> tests items | _ -> false

(* The ranges of the parameters of [n] its lemma requires: those of the
   fields their values come from, narrower than their 3D type. *)
let ranges n =
  let range (p, w) =
    let t = List.assoc p n.params in
    let bits, m =
      match t with
      | "FStar.UInt8.t" -> (8, "FStar.UInt8")
      | "FStar.UInt16.t" -> (16, "FStar.UInt16")
      | _ -> (32, "FStar.UInt32")
    in
    if w >= bits then None
    else Fmt.kstr Option.some "%s.v %s < pow2 %d" m (q p) w
  in
  match List.filter_map range n.ranges with
  | [] -> None
  | rs -> Some (String.concat " /\\ " rs)

(* The tactic that proves the lemma of [n]: the parser and the reading
   unfolded, then Z3. *)
let node_tactic ~m n =
  let names =
    Fmt.str "`%%%s" (outs_name n)
    :: Fmt.str "`%%%s" (read_name n.id)
    ::
    (match n.shape with
    | Optional _ -> [ "`%WireGen.Compose.opt_read" ]
    | _ when leaf n -> [ Fmt.str "`%%to_%s" (base n.id) ]
    | _ -> [ Fmt.str "`%%value_%s" (base n.id) ])
  in
  Fmt.str "by (WireGen.Compose.unfold_node \"%s\" %s@\n          [%s])" m
    (folded ~m n) (String.concat "; " names)

(* The bytes of the fixed fields a record of [items] starts with. *)
let rec fixed_prefix = function
  | Word { size = T.Int n; _ } :: rest -> n + fixed_prefix rest
  | Const _ :: rest -> fixed_prefix rest
  | _ -> 0

let pp_node ppf ~m n =
  let read =
    String.concat " "
      ((read_name n.id :: List.map (read_arg n) n.params) @ [ "s" ])
  in
  let parser =
    Fmt.str "(%s <: LP.bare_parser (%s))" (applied ~m "parser" n) (ty ~m n)
  in
  let ensures =
    Fmt.str
      "%s ==@\n\
      \            (match %s s with@\n\
      \             | None -> None@\n\
      \             | Some (v, c) -> Some (%s, (c <: nat)))"
      read parser (outs_of n "v")
  in
  let requires = ranges n in
  let goal =
    match requires with
    | None -> ensures
    | Some h -> Fmt.str "%s ==>@\n           %s" h ensures
  in
  Fmt.pf ppf
    "@\n\
     #push-options \"--z3rlimit 400 --fuel 1 --ifuel %d\"@\n\
     let node_%s %s(s:bytes)@\n\
    \  : Lemma (requires %s)@\n\
    \          (ensures %s)@\n\
    \          [SMTPatOr [[SMTPat (%s s)];@\n\
    \                     [SMTPat (LP.parse (%s) s)]]]@\n"
    (if scans_tests n then 2 else 1)
    (base n.id) (binders n)
    (Option.value ~default:"True" requires)
    ensures parser (applied ~m "parser" n);
  (* A record is one query each side of the length of its fixed prefix, so
     that Z3 need not tell a short buffer from a long one in one query. *)
  let by = node_tactic ~m n in
  match n.shape with
  | Struct items when fixed_prefix items > 0 ->
      let k = fixed_prefix items in
      Fmt.pf ppf
        "  = if Seq.length s < %d then@\n\
        \      assert (Seq.length s < %d ==> %s)@\n\
        \        %s@\n\
        \    else@\n\
        \      assert (Seq.length s >= %d ==> %s)@\n\
        \        %s@\n\
         #pop-options@\n"
        k k goal by k goal by
  | _ -> Fmt.pf ppf "  = assert (%s)@\n      %s@\n#pop-options@\n" goal by

let interface ~codec ~m ~outputs ~sets root items =
  (* An output [valid] cannot take is refused before the bytes the reading
     cannot read. *)
  let visit = Fmt.str "%a" (fun ppf () -> pp_visit ppf ~outputs root) () in
  let flat = Fmt.str "%a" (fun ppf () -> pp_flat ppf ~outputs items) () in
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(m ^ ".Flat")
        "the parser 3d.exe writes for its 3D projection, read field by field";
      Fmt.pf ppf "open WireGen.Lib@\n%a%a" open_ints items open_runtime items;
      Fmt.pf ppf "module P = WireGen.OCaml@\n";
      List.iter (pp_mask ppf) (List.sort_uniq Int64.compare (masks items));
      Fmt.pf ppf
        "@\n\
         (* The value 3d.exe's parser builds. *)@\n\
         let value : Type0 = EverParse3d.Interpreter.as_type (%s.def'_%s ())@\n\
         @\n\
         (* The reading of each 3D type: its outputs, and the bytes it reads, \
         where its parser accepts the bytes. *)@\n"
        m root.id;
      List.iter
        (fun n ->
          (match n.shape with Struct _ -> pp_record ppf n | _ -> ());
          pp_read ppf n)
        (nodes root);
      Fmt.pf ppf "%s@\n%s" visit flat;
      List.iter
        (fun set ->
          Fmt.pf ppf
            "@\n\
             (* The reading of a record whose %s a writer set: what it wrote \
             in place of what it read. *)@\n"
            (String.concat ", " set);
          pp_flat ~set ppf ~outputs items)
        sets;
      Fmt.pf ppf
        "@\n\
         val spec (s:bytes) : GTot (option value)@\n\
         @\n\
         val answer (#r:Type) (invalid:unit -> r) (valid:%s) (o:option value) \
         : r@\n\
         @\n\
         val flat_is_3d (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
        \  : Lemma (answer invalid valid (spec s) == flat invalid valid s)@\n"
        (valid_type outputs) (valid_type outputs))
    ()

(* [flat_is_3d]: the parser of the entry is its reading, which [flat]
   reads alike, each path of the two split down to its answers. The
   lemma states its type again: F* inferring it from the interface's
   runs past any time on a reading of no output (C195). *)
let pp_flat_is_3d ppf ~outputs root =
  let goal =
    Fmt.str
      "(match %s s with None -> invalid () | Some (o, _) -> visit valid o) ==@\n\
      \          flat invalid valid s"
      (read_name root.id)
  in
  let names =
    List.map (fun n -> "`%" ^ read_name n.id) (nodes root)
    @ [ "`%visit"; "`%flat"; "`%WireGen.Compose.opt_read" ]
  in
  Fmt.pf ppf
    "@\n\
     #push-options \"--z3rlimit 400 --fuel 1 --ifuel 1\"@\n\
     let flat_is_read (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
    \  : Lemma (%s)@\n\
    \  = assert (%s)@\n\
    \      by (WireGen.Compose.joins [%s])@\n\
     #pop-options@\n\
     @\n\
     let flat_is_3d (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
    \  : Lemma (answer invalid valid (spec s) == flat invalid valid s) =@\n\
    \  node_%s s;@\n\
    \  flat_is_read invalid valid s@\n"
    (valid_type outputs) goal goal (String.concat "; " names)
    (valid_type outputs) (base root.id)

(* The value, the outputs and the lemma of the 3D type [n]. *)
let pp_type ppf ~m n =
  (match n.shape with
  | Optional _ -> ()
  | _ when leaf n -> pp_value ppf ~m n
  | _ ->
      pp_folded ppf ~m n;
      pp_value_eq ppf ~m n);
  pp_outs ppf ~m n;
  pp_node ppf ~m n

let implementation ~codec ~m ~outputs root items =
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(m ^ ".Flat")
        "the parser 3d.exe writes for its 3D projection, read field by field";
      Fmt.pf ppf
        "friend EverParse3d.Prelude@\n\
         friend %s@\n\
         @\n\
         open WireGen.Lib@\n\
         %a%amodule P = WireGen.OCaml@\n\
         module LP = LowParse.Spec.Base@\n\
         module EP = EverParse3d.Prelude@\n\
         module U32 = FStar.UInt32@\n\
         @\n\
         %s"
        m open_ints items open_runtime items
        (Lemmas.combinators
        ^ (if reads is_bytes items then Lemmas.byte_values else "")
        ^ (if scans (( = ) All) items then Lemmas.all_bytes else "")
        ^ (if scans (( = ) Zeros) items then Lemmas.all_zeros else "")
        ^ (if scans (function Nul _ -> true | _ -> false) items then
             Lemmas.nul_terminated
           else "")
        ^ String.concat "" (List.map list_values (lists items))
        ^ String.concat "" (List.map Lemmas.nlist_all (checked_lists items))
        ^ String.concat "" (List.map opt_values (opts items)));
      List.iter (pp_type ppf ~m) (nodes root);
      Fmt.pf ppf
        "@\n\
         let spec (s:bytes) : GTot (option value) =@\n\
        \  match LP.parse (%s.parser_%s ()) s with@\n\
        \  | None -> None@\n\
        \  | Some (v, _) -> Some v@\n\
         @\n\
         let answer (#r:Type) (invalid:unit -> r) (valid:%s) (o:option value) \
         : r =@\n\
        \  match o with@\n\
        \  | None -> invalid ()@\n\
        \  | Some v -> visit valid (%s)@\n"
        m root.id (valid_type outputs) (outs_of root "v");
      pp_flat_is_3d ppf ~outputs root)
    ()

let files ~codec ~outputs ?(sets = []) (st : T.struct_) =
  if st.params <> [] || Option.is_some st.where then
    fail_unsupported "the F* reading of a parameterised struct";
  if not (Names.is_identifier st.name) then
    fail_unsupported "the F* reading of the struct %S" st.name;
  let items = layout None st.fields in
  if not (scans_first items) then
    fail_unsupported
      "the F* reading of a scan past the start of its record, which the check \
       reads at an offset whose sign it leaves to its caller";
  if nested_optional ~inside:false items then
    fail_unsupported
      "the F* reading of an optional field inside another: F* ran past an hour \
       on the parser 3d.exe writes for one (an Ethernet frame of an IPv4 \
       packet of TCP or UDP)";
  let root = struct_node (fstar_name (Types.struct_tag_name st.name)) items in
  [
    (codec ^ ".Flat.fsti", interface ~codec ~m:codec ~outputs ~sets root items);
    (codec ^ ".Flat.fst", implementation ~codec ~m:codec ~outputs root items);
  ]
