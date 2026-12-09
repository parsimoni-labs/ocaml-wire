open Wire.Private
module T = Types

(* The record as 3D lays it out, read field by field, and the proof that the
   reading is the parser 3d.exe writes for the projection: [<M>.Flat], which
   depends on the schema alone. Moved from [Fstar_module], which goes with
   [Wire_ocaml.fstar]. *)

include Items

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
  compose : compose option;
      (** Where each optional field is read by a function of its own. *)
}

(* A reading composed of one function per optional field, each proved the
   parser of its own 3D struct, [node], on its own: the outputs [kept] it
   hands out, by name and F* type, and the structs of the optional fields
   directly inside it, [children], whose parsers its proof leaves folded. *)
and outs_node = {
  id : int;
  node : node;
  kept : (string * string) list;
  children : string list;
}

(* [outs] holds the node of each optional field by the path of its
   outputs; [readers] the function that reads one from a position of a
   given shape, a variable or a constant and an offset, with where it ends:
   at a constant, or that far past the position it returns. *)
and compose = {
  m : string;
  outs : (string, outs_node) Hashtbl.t;
  readers : (string * int * int, string * (int, int * bool) Either.t) Hashtbl.t;
  mutable count : int;
  mutable inside : string list;
      (** The structs of the optional fields met so far in the node being built.
      *)
  mutable texts : string list;  (** The F* of each node, the last first. *)
  mutable defs : string list;
      (** The function of each node, the last first, which the interface holds
          and Z3 sees only through the node's lemma. *)
}

(* The bytes of the words before the first item of a size the bytes
   decide: every reading shorter than them is invalid. *)
let rec fixed_prefix = function
  | Word { size = T.Int n; _ } :: rest -> n + fixed_prefix rest
  | Const _ :: rest -> fixed_prefix rest
  | _ -> 0

(* The F* text of [xs] as nested pairs, [sep] between two. *)
let rec nest sep = function
  | [] -> "()"
  | [ x ] -> x
  | x :: rest -> Fmt.str "(%s%s%s)" x sep (nest sep rest)

(* The F* module of the unsigned integers a parameter of a 3D struct is one
   of. *)
let uint (p : T.param) =
  match p.param_typ with
  | T.Pack_typ T.Uint8 when not p.mutable_ -> "FStar.UInt8"
  | T.Pack_typ (T.Uint16 _) when not p.mutable_ -> "FStar.UInt16"
  | T.Pack_typ (T.Uint32 _) when not p.mutable_ -> "FStar.UInt32"
  | T.Pack_typ (T.Uint64 _) when not p.mutable_ -> "FStar.UInt64"
  | _ ->
      fail_unsupported
        "the F* reading of an optional region over the parameter %s"
        p.param_name

(* The bits of the unsigned integers a parameter of a 3D struct is one of. *)
let width (p : T.param) =
  match uint p with
  | "FStar.UInt8" -> 8
  | "FStar.UInt16" -> 16
  | "FStar.UInt32" -> 32
  | _ -> 64

(* The shifts [a << k] of [e]. *)
let rec shifts : type a. a T.expr -> (int T.expr * int) list = function
  | T.Lsl (a, T.Int k) -> (a, k) :: shifts a
  | T.Add (a, b) | T.Sub (a, b) | T.Mul (a, b) -> shifts a @ shifts b
  | T.Div (a, b) | T.Mod (a, b) -> shifts a @ shifts b
  | T.Land (a, b) | T.Lsl (a, b) | T.Lsr (a, b) -> shifts a @ shifts b
  | T.If_then_else (c, a, b) -> shifts c @ shifts a @ shifts b
  | T.Eq (a, b) -> shifts a @ shifts b
  | T.Ne (a, b) -> shifts a @ shifts b
  | T.Lt (a, b) -> shifts a @ shifts b
  | T.Le (a, b) -> shifts a @ shifts b
  | T.Gt (a, b) -> shifts a @ shifts b
  | T.Ge (a, b) -> shifts a @ shifts b
  | T.And (a, b) | T.Or (a, b) -> shifts a @ shifts b
  | T.Not a -> shifts a
  | _ -> []

(* What a region's struct over [formals] takes of the values [vals] it is
   applied to, for each of its [shifts] [a << k]: 3D shifts a word of the
   widest parameter [a] reads, which keeps [a * 2^k] modulo the word, and
   the reading takes the product. *)
let shift_bounds formals vals shifts =
  let env =
    List.map2 (fun (f : T.param) v -> (f.param_name, (f, v))) formals vals
  in
  let bits a =
    List.fold_left
      (fun w n ->
        match List.assoc_opt n env with
        | Some (f, _) -> max w (width f)
        | None -> w)
      0 (refs a)
  in
  let lookup n = snd (List.assoc n env) in
  List.filter_map
    (fun (a, k) ->
      let word =
        match bits a with
        | 0 -> None
        | 8 -> Some "256"
        | 16 -> Some "65536"
        | 32 -> Some "4294967296"
        | _ -> Some "18446744073709551616"
      in
      Option.map (Fmt.str "%s < %s" (fexpr lookup (T.Lsl (a, T.Int k)))) word)
    shifts
  |> List.sort_uniq String.compare

(* The parameters of the 3D struct of [nd]: 3d.exe gives it a name for
   each, then each, and [applied] is the struct's definition [d] at them. *)
let keys nd = List.mapi (fun i _ -> Fmt.str "k%d" (i + 1)) nd.node.formals
let values nd = List.mapi (fun i _ -> Fmt.str "u%d" (i + 1)) nd.node.formals

let binders ?(implicit = false) nd =
  let h = if implicit then "#" else "" in
  String.concat ""
    (List.map (Fmt.str "(%s%s:FStar.Ghost.erased string) " h) (keys nd)
    @ List.map2
        (fun u f -> Fmt.str "(%s%s:%s.t) " h u (uint f))
        (values nd) nd.node.formals)

let applied cx nd d =
  Fmt.str "%s.%s____%s%s ()" cx.m d nd.node.struct_
    (String.concat "" (List.map (( ^ ) " ") (keys nd @ values nd)))

(* The name of the node of the optional field whose outputs lie under
   [inner], or of the codec of its region. *)
let node_key ~codec inner = String.concat "/" inner ^ if codec then "/" else ""

(* The definitions of the structs [children] a proof leaves folded. *)
let folded cx children =
  String.concat "; "
    (List.concat_map
       (fun c ->
         List.map
           (fun d -> Fmt.str "`%%%s.%s____%s" cx.m d c)
           [ "parser"; "type"; "def'"; "def" ])
       children)

(* The type of the outputs [kept] of a node, nested pairs. *)
let tuple_type = function
  | [] -> "unit"
  | kept -> nest " & " (List.map snd kept)

(* [xs], each after a space. *)
let spaced xs = String.concat "" (List.map (( ^ ) " ") xs)

(* The integer a reader takes for each value of the enclosing struct, by
   name, and each as the 3D value it is read from. *)
let formal_names nd =
  List.mapi (fun i _ -> Fmt.str "a%d" (i + 1)) nd.node.formals

let of_values nd =
  List.map2
    (fun u f -> Fmt.str "(%s.v %s)" (uint f) u)
    (values nd) nd.node.formals

(* The parser of a node's struct, and the outputs of the value [v] it
   builds. *)
let node_parser cx nd =
  Fmt.str "(%s <: LP.bare_parser (%s))" (applied cx nd "parser")
    (applied cx nd "type")

let node_outs nd =
  Fmt.str "outs_%d %s v" nd.id
    (String.concat " " (List.map (( ^ ) "#") (keys nd @ values nd)))

(* The lemma that the function [name] of the node [nd] reads, on the bytes
   of [s] from [start] to [lim], what the parser of its struct reads there,
   where it ends [off] past where the parser stops: [WireGen.Compose.at] of
   the parser, proved a combinator at a time ([WireGen.Compose.peel]), the
   parsers of the structs of the optional fields inside it folded, so that
   no query holds the parser and each holds one test of the reading. *)
let peel_text cx nd ~name ~window ~start ~off ~call =
  Fmt.str
    "assert (%s ==>\n\
    \        WireGen.Compose.at %s s %s lim (%s == None)\n\
    \          (fun v q -> %s == Some (%s, q - %d)))\n\
    \      by (WireGen.Compose.peel \"%s\" [%s] [`%%%s; `%%outs_%d; \
     `%%value_%d])"
    window (node_parser cx nd) start call call (node_outs nd) off cx.m
    (folded cx nd.children) name nd.id nd.id

let window_text nd ~start ~region =
  String.concat " /\\ "
    (Fmt.str "0 <= %s /\\ %s <= lim /\\ lim <= Seq.length s" start start
    ::
    (match region with
    | Some (g : region) ->
        shift_bounds nd.node.formals (of_values nd)
          (shifts g.size @ Option.fold ~none:[] ~some:shifts g.where)
    | None -> []))

(* The function that reads a node, and the lemma that it is the parser of
   the node's struct on the bytes from [start] to [lim]: [body] is its text,
   [pos] the variable its position is read from, if any, and [off] how far
   past the position it returns the node ends. Two patterns state the lemma
   for Z3, the parser on its bytes and the reading at its position. A
   region's lemma holds where each shift of its size or its condition is
   the product the reading takes, as its record's fields make it. *)
let reader_text cx nd ~name ~body ~pos ~start ~off ~region =
  let formals = formal_names nd in
  let ints = String.concat "" (List.map (Fmt.str "(%s:int) ") formals) in
  let posb = match pos with None -> "" | Some v -> Fmt.str "(%s:nat) " v in
  let posa = match pos with None -> "" | Some v -> " " ^ v in
  let ret = Fmt.str "option (%s & int)" (tuple_type nd.kept) in
  let call args = Fmt.str "%s%s s%s lim" name (spaced args) posa in
  let window = window_text nd ~start ~region in
  let ensures bytes args =
    Fmt.str
      "(match %s %s with\n\
      \                    | None -> %s == None\n\
      \                    | Some (v, c) -> %s == Some (%s, %s + c - %d))"
      (node_parser cx nd) bytes (call args) (call args) (node_outs nd) start off
  in
  let slice = Fmt.str "(Seq.slice s %s lim)" start in
  ( Fmt.str
      "[@@@@\"opaque_to_smt\"]\nlet %s %s(s:bytes) %s(lim:int) : %s =\n%s\n"
      name ints posb ret
      (Fmt.str "  let invalid (_:unit) : %s = None in\n%s" ret body),
    Fmt.str
      "#push-options \"--z3rlimit 400 --fuel 1 --ifuel 1\"\n\
       let %s_at %s(s:bytes) %s(lim:int)\n\
      \  : Lemma (requires %s)\n\
      \          (ensures %s)\n\
      \  = %s\n\
       #pop-options\n\n\
       let %s_is_3d %s%s(s:bytes) %s(lim:int) (s':bytes)\n\
      \  : Lemma (requires %s /\\ s' == %s%s)\n\
      \          (ensures %s)\n\
      \          [SMTPat (%s s'); SMTPat (%s)]\n\
      \  = %s_at%s s%s lim\n"
      name (binders nd) posb window
      (ensures slice (of_values nd))
      (peel_text cx nd ~name ~window ~start ~off ~call:(call (of_values nd)))
      name (binders nd) ints posb window slice
      (String.concat ""
         (List.map2 (Fmt.str " /\\ %s == %s") formals (of_values nd)))
      (ensures "s'" formals) (node_parser cx nd) (call formals) name
      (spaced (keys nd @ values nd))
      posa )

(* The type of the value of a node's struct, the structs of the optional
   fields inside it folded, and the node's outputs read from a value [b] of
   it: [lines] bind what [result] reads. *)
let outs_text cx nd ~b ~lines ~result =
  let typ = applied cx nd "type" in
  let params = spaced (keys nd @ values nd) in
  Fmt.str
    "let value_%d %s: Type0 =\n\
    \  _ by (WireGen.Compose.node_type \"%s\" [%s] [] (quote (%s)))\n\n\
     #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
     let outs_%d %s(%s:%s) : %s =\n\
    \  assert (%s == value_%d%s)\n\
    \    by (WireGen.Compose.same_type \"%s\" [%s] [`%%value_%d]);\n\
    \  let %s : value_%d%s = coerce_eq () %s in\n\
     %s  %s\n\
     #pop-options\n"
    nd.id (binders nd) cx.m (folded cx nd.children) typ nd.id
    (binders ~implicit:true nd)
    b typ (tuple_type nd.kept) typ nd.id params cx.m (folded cx nd.children)
    nd.id b nd.id params b
    (String.concat "" (List.map (fun l -> "  " ^ l ^ "\n") lines))
    result

(* Whether no byte decides [pos]. *)
let fixed r = function None, _ -> true | Some v, _ -> Hashtbl.mem r.fixed v

(* Where the node of the optional field [key] ends, from where each of its
   paths does: at a constant, or at one offset past a position, which no
   byte decides where the flag holds. *)
let node_ends r ~key = function
  | (None, c) :: rest when List.for_all (( = ) (None, c)) rest -> Either.Left c
  | (Some _, off) :: _ as all
    when List.for_all (function Some _, o -> o = off | None, _ -> false) all ->
      Either.Right (off, List.for_all (fixed r) all)
  | _ ->
      fail_unsupported
        "the F* reading of the optional field %s, which ends at offsets of \
         more than one shape"
        key

(* The lines of [text] but the empty ones, each two columns in. *)
let indented text =
  String.concat "\n"
    (List.filter_map
       (fun l -> if l = "" then None else Some ("  " ^ l))
       (String.split_on_char '\n' text))

(* The output of the scalar [n] of [e] whose unsigned value is [x]. *)
let signed e n x =
  if List.mem n e.bools then Fmt.str "(%s <> 0)" x
  else
    match (e.float, e.sign) with
    | Some f, _ -> Fmt.str "(P.%s_of_bits %s)" f x
    | None, None -> x
    | None, Some w -> Fmt.str "(P.signed %s %d)" x w

(* The outputs of a word read as [v], each with its unsigned value, which
   a constraint reads, and its output: each one a writer sets is the value
   it wrote. *)
let scalars r ~path e v =
  List.map
    (fun (n, f) ->
      match (List.assoc_opt (output_name path n) r.set, e.sign) with
      | Some x, _ when List.mem n e.bools ->
          (n, Fmt.str "(if %s then 1 else 0)" x, x)
      | Some x, _ when Option.is_some e.float ->
          (n, Fmt.str "(P.%s_bits %s)" (Option.get e.float) x, x)
      | Some x, None -> (n, x, x)
      | Some x, Some w -> (n, Fmt.str "(%s %% %d)" x (1 lsl w), x)
      | None, _ -> (n, f v, signed e n (f v)))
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

let rec read r ~path ~env ~lim items pos outs k =
  let lookup = bound env in
  match items with
  | [] -> k pos outs
  | Word e :: rest ->
      let next = bounds r ~lookup ~lim e pos in
      let env, outs =
        match (e.var, e.size) with
        | Some v, T.Int n ->
            let v = r.fresh v in
            Fmt.pf r.ppf "let %s = %s s %s %d in@\n" v e.load (pos_text pos) n;
            let values = scalars r ~path e v in
            ( List.map (fun (n, x, _) -> (n, x)) values @ env,
              outs
              @ List.map
                  (fun (n, _, y) -> (output_name path n, choose lookup e y))
                  values )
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
  | Flag { name; cond } :: rest ->
      let outs =
        outs
        @ [ (output_name (path @ [ label name ]) "present", fexpr lookup cond) ]
      in
      read r ~path ~env ~lim rest pos outs k
  | Const { name; value } :: rest ->
      read r ~path ~env ~lim rest pos
        (outs @ [ (output_name path name, value) ])
        k
  | Sub { name; fields; _ } :: rest ->
      read r
        ~path:(path @ [ label name ])
        ~env:[] ~lim (layout None fields) pos outs
        (fun pos outs -> read r ~path ~env ~lim rest pos outs k)
  | Region g :: rest ->
      read_region r ~path ~env ~lim g pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | (Opt { name; present; body; _ } as opt) :: rest ->
      let inner = path @ [ label name ] in
      let after pos outs = read r ~path ~env ~lim rest pos outs k in
      Fmt.pf r.ppf "if %s then (@\n" (fexpr lookup present);
      let outs' = outs @ [ (output_name inner "present", "true") ] in
      (match (r.compose, body) with
      | Some cx, _ -> read_node cx r ~inner ~env ~lim body pos outs' after
      | None, Codec_body fields ->
          read r ~path:inner ~env:[] ~lim (layout None fields) pos outs' after
      | None, Region_body g ->
          read_region r ~path:inner ~env ~lim g pos outs' after);
      Fmt.pf r.ppf ") else (@\n";
      after pos (outs @ absent path [ opt ]);
      Fmt.pf r.ppf ")@\n"
  | Cases { name; tag; arms } :: rest ->
      read_cases r ~path ~env ~lim ~name ~tag arms pos outs (fun pos outs ->
          read r ~path ~env ~lim rest pos outs k)
  | Elems { name; size; stride; fields } :: rest ->
      let next = read_elems r ~lookup ~lim ~name ~size ~stride fields pos in
      read r ~path ~env ~lim rest next outs k

(* The codec or the region of an optional field at [pos], read by the
   function of its node, the walk going on with [after] from where it
   ends. *)
and read_node ?(codec = false) cx r ~inner ~env ~lim body pos outs after =
  let lookup = bound env in
  let key = node_key ~codec inner in
  let nd =
    match Hashtbl.find_opt cx.outs key with
    | Some nd -> nd
    | None -> fail_unsupported "the F* reading of the optional field %s" key
  in
  let name, ends = node_reader cx r ~inner ~key nd body pos in
  let vars = List.map (fun (n, _) -> (n, r.fresh "o")) nd.kept in
  let p = r.fresh "p" in
  let args =
    List.map
      (fun (f : T.param) -> Fmt.str " (%s)" (lookup f.param_name))
      nd.node.formals
  in
  Fmt.pf r.ppf
    "match %s%s s%s %s with@\n| None -> invalid ()@\n| Some (%s, %s) ->@\n" name
    (String.concat "" args)
    (match pos with None, _ -> "" | Some v, _ -> " " ^ v)
    lim
    (nest ", " (List.map snd vars))
    p;
  let next =
    match ends with
    | Either.Left c -> (None, c)
    | Either.Right (off, known) ->
        if known then Hashtbl.replace r.fixed p ();
        (Some p, off)
  in
  after next (outs @ vars)

(* The function that reads the node [nd] of the optional field [key] from a
   position of the shape of [pos], written once per shape, and where the
   node ends: at a constant, or at an offset past the position the function
   returns, which no byte decides where the flag holds. The walk inside is
   the one the reading in a single function writes there, so that each
   unfolds to the other. *)
and node_reader cx r ~inner ~key nd body (base, at) =
  let base_shape =
    match base with
    | None -> 0
    | Some v -> if Hashtbl.mem r.fixed v then 1 else 2
  in
  let shape = (key, base_shape, at) in
  match Hashtbl.find_opt cx.readers shape with
  | Some found -> found
  | None ->
      let b = Buffer.create 1024 in
      let r' = { r with ppf = Format.formatter_of_buffer b } in
      let pos =
        Option.map
          (fun v ->
            let pv = r.fresh "pos" in
            if Hashtbl.mem r.fixed v then Hashtbl.replace r.fixed pv ();
            pv)
          base
      in
      let formals =
        List.mapi
          (fun i (f : T.param) -> (f.param_name, Fmt.str "a%d" (i + 1)))
          nd.node.formals
      in
      let ends = ref [] in
      let k cp outs =
        ends := cp :: !ends;
        let value (n, t) =
          match List.assoc_opt n outs with
          | Some v -> Fmt.str "(%s <: %s)" v t
          | None -> fail_unsupported "the F* reading of the output %s" n
        in
        Fmt.pf r'.ppf "Some (%s, %s)@\n"
          (nest ", " (List.map value nd.kept))
          (match cp with None, c -> string_of_int c | Some v, _ -> v)
      in
      (match body with
      | Codec_body fields ->
          read r' ~path:inner ~env:[] ~lim:"lim" (layout None fields) (pos, at)
            [] k
      | Region_body g ->
          read_region ~node:cx r' ~path:inner ~env:formals ~lim:"lim" g
            (pos, at) [] k);
      Format.pp_print_flush r'.ppf ();
      let ends = node_ends r ~key !ends in
      cx.count <- cx.count + 1;
      let name = Fmt.str "read_%d" cx.count in
      let text = indented (Buffer.contents b) in
      let off =
        match ends with Either.Left _ -> 0 | Either.Right (o, _) -> o
      in
      let def, lemmas =
        reader_text cx nd ~name ~body:text ~pos
          ~start:(pos_text (pos, at))
          ~off
          ~region:
            (match body with Region_body g -> Some g | Codec_body _ -> None)
      in
      cx.defs <- def :: cx.defs;
      cx.texts <- lemmas :: cx.texts;
      Hashtbl.replace cx.readers shape (name, ends);
      (name, ends)

(* A list of [size] bytes at [pos] of elements of [stride] bytes, each
   read in its own bytes as [fields]: a whole number of them, each passing
   its checks, as WireGen.Loop.all tests them. *)
and read_elems r ~lookup ~lim ~name ~size ~stride fields pos =
  (* Z3 takes 3D's list for this test where its start or its size is a
     constant, and not where the bytes decide both (scan_elems's points). *)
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
and read_cases r ~path ~env ~lim ~name ~tag arms pos outs after =
  let lookup = bound env in
  let inner = path @ [ label name ] in
  let n = match tag.size with T.Int n -> n | _ -> assert false in
  let var, at = pos in
  let next = (var, at + n) in
  Fmt.pf r.ppf "if %s < %s then invalid () else@\n" lim (pos_text next);
  let v = r.fresh (Option.get tag.var) in
  Fmt.pf r.ppf "let %s = %s s %s %d in@\n" v tag.load (pos_text pos) n;
  let t = List.map (fun (n, f) -> (n, f v)) tag.scalars in
  if tag.conds <> [] then
    Fmt.pf r.ppf "if not (%s) then invalid () else@\n"
      (String.concat " && "
         (List.map (fexpr (fun n -> List.assoc n t)) tag.conds));
  let tv = snd (List.hd t) in
  let others a =
    List.concat_map (absent_arm inner) (List.filter (( != ) a) arms)
  in
  let body a =
    let outs =
      outs
      @ [ (output_name (inner @ [ a.label ]) "present", "true") ]
      @ others a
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
and read_region ?node r ~path ~env ~lim g pos outs k =
  let lookup = bound env in
  Option.iter
    (fun w -> Fmt.pf r.ppf "if not %s then invalid () else@\n" (fexpr lookup w))
    g.where;
  let e = r.fresh "w" in
  Fmt.pf r.ppf "let %s = %s + %s in@\n" e (pos_text pos) (fexpr lookup g.size);
  Fmt.pf r.ppf "if %s < %s || %s < %s then invalid () else@\n" e (pos_text pos)
    lim e;
  let after cp outs =
    if not g.at_most then
      Fmt.pf r.ppf "if %s <> %s then invalid () else@\n" (pos_text cp) e;
    k (Some e, 0) outs
  in
  match node with
  | Some cx ->
      read_node ~codec:true cx r ~inner:path ~env:[] ~lim:e
        (Codec_body g.fields) pos outs after
  | None -> read r ~path ~env:[] ~lim:e (layout None g.fields) pos outs after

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

(* The structs of the codecs [items] read in place: those of the nested
   codecs and of the regions, not those of the optional fields. *)
let rec own_structs items =
  List.concat_map
    (function
      | Sub { tag; fields; _ } -> tag :: own_structs (layout None fields)
      | Region g -> g.tag :: own_structs (layout None g.fields)
      | Cases { arms; _ } ->
          List.concat_map
            (fun (a : arm) -> own_structs (layout None a.fields))
            arms
      | Word _ | Scan _ | Flag _ | Const _ | Elems _ | Opt _ -> [])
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
              || List.exists (fun (n, _) -> List.mem n later) e.scalars
          | _ -> false
        in
        if read then Fmt.str "(| %s, %s |)" x (go rest)
        else Fmt.str "(%s, %s)" x (go rest)
  in
  (go (List.combine items vars), List.combine items vars)

(* The outputs of [items], read from the struct value [x]: the bindings that
   destructure [x], each [let ... in], and each output as an expression of
   the variables they bind. [types] gives the F* type of an output by its
   name. *)
let rec answers ?compose fresh ~types ~path x items =
  let pat, comps = pattern fresh items in
  let binds, outs = read_outputs ?compose fresh ~types ~path comps items in
  (Fmt.str "let %s = %s in" pat x :: binds, outs)

(* The bindings and outputs of [items], whose components [comps] bind. *)
and read_outputs ?compose fresh ~types ~path comps items =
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
        | Word { var = None; _ } | Scan _ -> ([], [])
        | Word e ->
            let read (n, f) = (n, Fmt.kstr f "(%s %s)" e.carrier (comp i)) in
            let values = List.map read e.scalars in
            env := values @ !env;
            ( [],
              List.map
                (fun (n, v) ->
                  (output_name path n, choose lookup e (signed e n v)))
                values )
        | Flag { name; cond } ->
            let present = output_name (path @ [ label name ]) "present" in
            ([], [ (present, fexpr lookup cond) ])
        | Const { name; value } -> ([], [ (output_name path name, value) ])
        | Sub { name; fields; _ } ->
            answers ?compose fresh ~types
              ~path:(path @ [ label name ])
              (comp i) (layout None fields)
        | Region g ->
            let v = fresh "v" in
            let binds, outs =
              answers ?compose fresh ~types ~path v (layout None g.fields)
            in
            (Fmt.str "let (%s, _) = %s in" v (comp i) :: binds, outs)
        | Opt { name; body; node; _ } ->
            optional ?compose fresh ~types ~path ~name ~body ~node
              ~absent:(absent path [ i ]) (comp i)
        | Cases { name; arms; _ } ->
            ( [],
              switch ?compose fresh ~types
                ~path:(path @ [ label name ])
                arms (comp i) )
        | Elems _ -> ([], []))
      items
  in
  (List.concat_map fst parts, List.concat_map snd parts)

(* The outputs of a casetype whose value is [c]: its tag and the value of
   its cases, a [t_ite] on the test of each case in turn, the default's
   value the last. *)
and switch ?compose fresh ~types ~path arms c =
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
      let absent = absent path (layout None a.fields) in
      let present = select a ~hit:(fun _ -> "true") ~miss:"false" b arms in
      (output_name inner "present", under present)
      :: List.map
           (fun (n, _) ->
             let hit x =
               let v = fresh "v" in
               let binds, outs =
                 answers ?compose fresh ~types ~path v (layout None a.fields)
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
and optional ?compose fresh ~types ~path ~name ~body ~node ~absent c =
  match compose with
  | None -> optional_inline fresh ~types ~path ~name ~body ~absent c
  | Some cx -> optional_node cx fresh ~types ~path ~name ~body ~node ~absent c

and optional_inline fresh ~types ~path ~name ~body ~absent c =
  let inner = path @ [ label name ] in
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
  let binds, outs = answers fresh ~types ~path:inner v (layout None fields) in
  let present = output_name inner "present" in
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

(* The outputs of an optional field whose casetype value is [c], read by
   the function of its node from the value of the second case. *)
and optional_node cx fresh ~types ~path ~name ~body ~node ~absent c =
  let inner = path @ [ label name ] in
  let nd = outs_node cx fresh ~types ~inner ~body ~node in
  let o = fresh "o" in
  let vars = List.map (fun (n, _) -> (n, fresh "o")) nd.kept in
  let bind =
    Fmt.str
      "let (%s, %s) = WireGen.Lib3d.ite_case #_ #_ #_ #(bool & %s) %s (fun _ \
       -> (false, %s)) (fun _ b -> (true, outs_%d b)) in"
      o
      (nest ", " (List.map snd vars))
      (tuple_type nd.kept) c
      (nest ", " (List.map (fun (n, _) -> List.assoc n absent) nd.kept))
      nd.id
  in
  ([ bind ], (output_name inner "present", o) :: vars)

(* The node of the optional field whose outputs lie under [inner], written
   once: the type of the value of its struct, the structs of the optional
   fields inside left folded, and the outputs read from that value. A struct
   it would both read and leave folded has no node. *)
and outs_node ?(codec = false) cx fresh ~types ~inner ~body ~node =
  let key = node_key ~codec inner in
  let nd =
    match Hashtbl.find_opt cx.outs key with
    | Some nd -> nd
    | None ->
        let outer = cx.inside in
        cx.inside <- [];
        let b = fresh "b" in
        let lines, kept, result, own =
          match body with
          | Codec_body fields ->
              let items = layout None fields in
              let binds, outs =
                answers ~compose:cx fresh ~types ~path:inner b items
              in
              let kept =
                List.filter_map
                  (fun (n, e) -> Option.map (fun t -> (n, t, e)) (types n))
                  outs
              in
              ( binds,
                List.map (fun (n, t, _) -> (n, t)) kept,
                nest ", " (List.map (fun (_, _, e) -> e) kept),
                node.struct_ :: own_structs items )
          | Region_body g ->
              (* The region's codec is a node of its own: the region's
                 proof is then its bounds alone. *)
              let v = fresh "v" in
              let pat =
                if Option.is_some g.where then Fmt.str "(| _, (%s, _) |)" v
                else Fmt.str "(%s, _)" v
              in
              let child =
                outs_node ~codec:true cx fresh ~types ~inner
                  ~body:(Codec_body g.fields)
                  ~node:{ struct_ = g.tag; formals = [] }
              in
              ( [ Fmt.str "let %s = %s in" pat b ],
                child.kept,
                Fmt.str "outs_%d %s" child.id v,
                [] )
        in
        let children = List.sort_uniq compare cx.inside in
        cx.inside <- outer;
        if List.exists (fun c -> List.mem c own) children then
          fail_unsupported
            "the F* reading of an optional field whose struct the struct \
             around it also holds";
        cx.count <- cx.count + 1;
        let nd = { id = cx.count; node; kept; children } in
        cx.texts <- outs_text cx nd ~b ~lines ~result :: cx.texts;
        Hashtbl.replace cx.outs key nd;
        nd
  in
  cx.inside <- node.struct_ :: cx.inside;
  nd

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

(* The name of the reading of a record a writer set [names] of. *)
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
          List.map (fun (n, _) -> output_name path n) e.scalars
      | Word _ | Flag _ | Const _ | Scan _ | Elems _ -> []
      | Sub { name; fields; _ } ->
          wide_outputs (path @ [ label name ]) (layout None fields)
      | Region r -> wide_outputs path (layout None r.fields)
      | Opt { name; body; _ } ->
          wide_outputs (path @ [ label name ]) (layout None (body_fields body))
      | Cases { name; arms; _ } ->
          List.concat_map
            (fun (a : arm) ->
              wide_outputs (path @ [ label name ]) (layout None a.fields))
            arms)
    items

let wide (st : T.struct_) = wide_outputs [] (layout None st.fields)

let pp_flat ?(set = []) ?compose ppf ~outputs items =
  let xs = List.mapi (fun i n -> (n, Fmt.str "x%d" i)) set in
  Fmt.pf ppf
    "let %s (#r:Type) %s(invalid:unit -> r) (valid:%s) (s:bytes) : r =@\n\
    \  let len = Seq.length s in@\n"
    (match set with [] -> "flat" | set -> set_name set)
    (String.concat ""
       (List.map
          (fun (n, x) ->
            let kind =
              List.find_map
                (fun o -> if o.name = n then Some o.kind else None)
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
      compose;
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

(* [answer], the value read at [value_nf] and destructured once at the top:
   each pattern typed at [value] normalises the whole of [value] again,
   which is most of the cost of a record of many fields. *)
let pp_answer ppf ~outputs items =
  let fresh = fresh () in
  let types n =
    match List.find_opt (fun (o : output) -> o.name = n) outputs with
    | Some { kind = Option; _ } -> Some "P.int"
    | Some o -> Some (type_of o)
    | None -> if String.ends_with ~suffix:"present" n then Some "bool" else None
  in
  let pat, comps = pattern fresh items in
  let binds, outs = read_outputs fresh ~types ~path:[] comps items in
  Fmt.pf ppf
    "let answer #r invalid valid o =@\n\
    \  match o with@\n\
    \  | None -> invalid ()@\n\
    \  | Some v ->@\n\
    \    let v : value_nf = coerce_eq () v in@\n\
    \    let %s = v in@\n\
     %a    valid %s@\n"
    pat
    Fmt.(list ~sep:nop (fun ppf b -> pf ppf "    %s@\n" b))
    binds
    (match arguments outputs outs with
    | [] -> "()"
    | args -> String.concat "\n      " args)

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
    | Word e :: _ when List.exists (fun (n, _) -> List.mem n read) e.scalars ->
        true
    | Sub { fields; _ } :: rest -> go (layout None fields) && not (tests rest)
    | items -> not (tests items)
  in
  go items

let open_ints ppf items = if ints items then Fmt.pf ppf "open WireGen.Ints@\n"

let open_runtime ppf items =
  if tests items then Fmt.pf ppf "module R = WireGen.Runtime@\n"

(* The steps that write out the type of the value 3d.exe's parser builds,
   but for the types of [EverParse3d.Prelude]. *)
let value_steps ~m =
  Fmt.str
    "[delta_only [`%%EverParse3d.Interpreter.as_type;\n\
    \         `%%EverParse3d.Interpreter.dtyp_as_type;\n\
    \         `%%EverParse3d.Interpreter.itype_as_type;\n\
    \         `%%EverParse3d.Interpreter.type_of_binding;\n\
    \         `%%EverParse3d.Interpreter.mk_dtyp_app;\n\
    \         `%%EverParse3d.Interpreter.coerce];\n\
    \        delta_namespace [\"%s\"]; zeta; iota; primops]"
    m

let interface ~codec ~m ~tag ~outputs ~sets ~composed items =
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(m ^ ".Flat")
        "the parser 3d.exe writes for its 3D projection, read field by field";
      Fmt.pf ppf "open WireGen.Lib@\n%a%a" open_ints items open_runtime items;
      Fmt.pf ppf
        "module P = WireGen.OCaml@\n\
         @\n\
         %s@\n\
         @\n\
         val spec (s:bytes) : GTot (option value)@\n\
         @\n\
         val answer (#r:Type) (invalid:unit -> r) (valid:%s) (o:option value) \
         : r@\n\
         @\n"
        (match composed with
        | Some reading ->
            Fmt.str
              "(* The value 3d.exe's parser builds. *)\n\
               let value : Type0 =\n\
              \  EverParse3d.Interpreter.as_type (%s.def'____%s ())\n\n\
               %s"
              m tag (String.trim reading)
        | None ->
            Fmt.str
              "(* The value 3d.exe's parser builds, its type written out but \
               for Prelude's types. *)\n\
               let value : Type0 =\n\
              \  norm %s\n\
              \    (EverParse3d.Interpreter.as_type (%s.def'____%s ()))"
              (value_steps ~m) m tag)
        (valid_type outputs);
      if Option.is_none composed then pp_flat ppf ~outputs items;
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
         val flat_is_3d (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
        \  : Lemma (answer invalid valid (spec s) == flat invalid valid s)@\n"
        (valid_type outputs))
    ()

(* The combinators of 3D a reading needs and WireGen.Lib does not state,
   which name the 3D parsers at their own kind: only a friend of
   [EverParse3d.Prelude] may, so each reading states them. A byte array of
   [n] bytes is [parse_nlist] of UINT8, which holds exactly when there are
   [n] bytes, and takes them; a region of at most [n] bytes parses its
   contents on its first [n] bytes, and takes them; a struct's precondition
   is a unit, which takes no byte. [Tac.unfold_flat] unfolds
   [parse____UINT8] to [parse_u8], and a pair hands its second parser the
   rest of the bytes as a bare parser, so a byte array is stated at each. *)
let combinators =
  "let nlist_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPat (LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s)]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let nlist_parse_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let at_most_eq (n:U32.t) #nz #wk (#k:EP.parser_kind nz wk) #t (p:EP.parser \
   k t) (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) s ==\n\
  \           (if Seq.length s < U32.v n then None\n\
  \            else match (p <: LP.bare_parser t) (Seq.slice s 0 (U32.v n)) with\n\
  \              | None -> None\n\
  \              | Some (v, c) ->\n\
  \                Some ((v, Seq.slice (Seq.slice s 0 (U32.v n)) c (U32.v n)), \
   U32.v n)))\n\
  \          [SMTPat ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most \
   n t)) s)]\n\
  \  = if Seq.length s >= U32.v n then\n\
  \      LowParse.Spec.Combinators.nondep_then_eq p EP.parse_all_bytes \
   (Seq.slice s 0 (U32.v n))\n\n\
   let unit_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_unit <: LP.bare_parser unit) s == Some ((), 0))\n\
  \          [SMTPat ((EP.parse_unit <: LP.bare_parser unit) s)]\n\
  \  = ()\n"

(* The lemmas of [WireGen.Compose.peel] on the combinators of 3D only a
   friend of [EverParse3d.Prelude] states: a unit, a casetype, whose value in either
   case is that of the case's parser as [WireGen.Lib3d] hands it out, a
   kind weakened, and a region, its codec read in the window of its size
   and the rest of the window skipped. *)
let steps =
  "let unit_step (s:bytes) (pos lim:int) (none:prop) (some:unit -> int -> prop)\n\
  \  : Lemma (requires some () pos)\n\
  \          (ensures WireGen.Compose.at (EP.parse_unit <: LP.bare_parser \
   unit) s pos lim none some)\n\
  \  = ()\n\n\
   let ite_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (e:bool)\n\
  \    (#a:squash e -> Type) (#b:squash (not e) -> Type)\n\
  \    (p1:squash e -> EP.parser k (a ())) (p2:squash (not e) -> EP.parser k \
   (b ()))\n\
  \    (s:bytes) (pos lim:int) (none:prop) (some:EP.t_ite e a b -> int -> prop)\n\
  \  : Lemma\n\
  \    (requires\n\
  \       (e ==> WireGen.Compose.at (p1 () <: LP.bare_parser (a ())) s pos lim \
   none (fun v q ->\n\
  \          forall (w:EP.t_ite e a b).{:pattern (WireGen.Lib3d.get_a w ())}\n\
  \            WireGen.Lib3d.get_a w () == v ==> some w q)) /\\\n\
  \       (~e ==> WireGen.Compose.at (p2 () <: LP.bare_parser (b ())) s pos \
   lim none (fun v q ->\n\
  \          forall (w:EP.t_ite e a b).{:pattern (WireGen.Lib3d.get_b w ())}\n\
  \            WireGen.Lib3d.get_b w () == v ==> some w q)))\n\
  \    (ensures WireGen.Compose.at (EP.parse_ite e p1 p2 <: LP.bare_parser \
   (EP.t_ite e a b))\n\
  \               s pos lim none some)\n\
  \  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin\n\
  \      let bs = Seq.slice s pos lim in\n\
  \      match (EP.parse_ite e p1 p2 <: LP.bare_parser (EP.t_ite e a b)) bs with\n\
  \      | None -> ()\n\
  \      | Some (w, _) ->\n\
  \        if e then\n\
  \          assert (WireGen.Lib3d.get_a w () ==\n\
  \                  fst (Some?.v ((p1 () <: LP.bare_parser (a ())) bs)))\n\
  \        else\n\
  \          assert (WireGen.Lib3d.get_b w () ==\n\
  \                  fst (Some?.v ((p2 () <: LP.bare_parser (b ())) bs)))\n\
  \    end\n\n\
   let weaken_left_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type)\n\
  \    (p:EP.parser k t) (#nz':bool) (#wk':_) (k':EP.parser_kind nz' wk')\n\
  \    (s:bytes) (pos lim:int) (none:prop) (some:t -> int -> prop)\n\
  \  : Lemma (requires WireGen.Compose.at (p <: LP.bare_parser t) s pos lim \
   none some)\n\
  \          (ensures WireGen.Compose.at (EP.parse_weaken_left p k' <: \
   LP.bare_parser t)\n\
  \                     s pos lim none some)\n\
  \  = ()\n\n\
   let weaken_right_step (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) (#t:Type)\n\
  \    (p:EP.parser k t) (#nz':bool) (#wk':_) (k':EP.parser_kind nz' wk')\n\
  \    (s:bytes) (pos lim:int) (none:prop) (some:t -> int -> prop)\n\
  \  : Lemma (requires WireGen.Compose.at (p <: LP.bare_parser t) s pos lim \
   none some)\n\
  \          (ensures WireGen.Compose.at (EP.parse_weaken_right p k' <: \
   LP.bare_parser t)\n\
  \                     s pos lim none some)\n\
  \  = ()\n\n\
   let at_most_step (n:U32.t) (#nz:bool) (#wk:_) (#k:EP.parser_kind nz wk) \
   (#t:Type)\n\
  \    (p:EP.parser k t) (s:bytes) (pos lim:int) (none:prop)\n\
  \    (some:EP.t_at_most n t -> int -> prop)\n\
  \  : Lemma\n\
  \    (requires 0 <= pos /\\ pos <= lim /\\ lim <= Seq.length s ==>\n\
  \       (lim - pos < U32.v n ==> none) /\\\n\
  \       (lim - pos >= U32.v n ==>\n\
  \          WireGen.Compose.at (p <: LP.bare_parser t) s pos (pos + U32.v n) \
   none (fun v q ->\n\
  \            some (v, WireGen.Compose.rest s q (pos + U32.v n)) (pos + U32.v \
   n))))\n\
  \    (ensures WireGen.Compose.at (EP.parse_t_at_most n p <: LP.bare_parser \
   (EP.t_at_most n t))\n\
  \               s pos lim none some)\n\
  \  = if 0 <= pos && pos <= lim && lim <= Seq.length s then begin\n\
  \      let b = Seq.slice s pos lim in\n\
  \      at_most_eq n p b;\n\
  \      if Seq.length b >= U32.v n then\n\
  \        Seq.slice_slice s pos lim 0 (U32.v n)\n\
  \    end\n"

(* [all_bytes], which takes every byte left, for a reading that reads it. *)
let all_bytes =
  "\n\
   let all_bytes_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s == Some \
   (s, Seq.length s))\n\
  \          [SMTPat ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s)]\n\
  \  = ()\n"

(* [all_zeros], every byte left where each is zero, for a reading that
   reads it: by induction on the bytes, as LowParse's list of bytes each
   filtered. *)
let all_zeros =
  "\n\
   let zero_u8 = LowParse.Spec.Combinators.parse_filter \
   LowParse.Spec.Int.parse_u8 EP.is_zero\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec zeros_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (LowParse.Spec.List.parse_list zero_u8) \
   s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          (decreases (Seq.length s))\n\
  \  = LowParse.Spec.List.parse_list_eq zero_u8 s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Combinators.parse_filter_eq LowParse.Spec.Int.parse_u8 \
   EP.is_zero s;\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      zeros_parse (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let zeros_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse EP.parse_all_zeros s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          [SMTPatOr [[SMTPat (LP.parse EP.parse_all_zeros s)];\n\
  \                     [SMTPat ((EP.parse_all_zeros <: LP.bare_parser \
   EP.all_zeros) s)]]]\n\
  \  = zeros_parse s\n"

(* [zeroterm], the bytes up to the first zero, that one included, for a
   reading that reads it: by induction on the bytes, as LowParse's list up
   to a terminator, which [string_prf] names once for Z3. *)
let nul_terminated =
  "\n\
   let string_prf\n\
  \  : LowParse.Spec.ListUpTo.consumes_if_not_cond (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8\n\
  \  = fun _ _ _ -> ()\n\n\
   let string_up_to (s:LP.bytes)\n\
  \  : Lemma (LP.parse (EP.parse_string #EverParse3d.Kinds.kind____UINT8 \
   #EP.___UINT8 LowParse.Spec.Int.parse_u8 0uy) s ==\n\
  \           LP.parse (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \             LowParse.Spec.Int.parse_u8 string_prf) s)\n\
  \  = assert (EP.parse_string #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 \
   LowParse.Spec.Int.parse_u8 0uy ==\n\
  \            LP.weaken EverParse3d.Kinds.parse_string_kind\n\
  \              (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \                 LowParse.Spec.Int.parse_u8 string_prf))\n\
  \      by (FStar.Tactics.norm [delta_only [`%EP.parse_string; `%string_prf]];\n\
  \          FStar.Tactics.trefl ())\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec string_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          (decreases (Seq.length s))\n\
  \  = string_up_to s;\n\
  \    LowParse.Spec.ListUpTo.parse_list_up_to_eq (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8 string_prf s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      string_parse (Seq.slice s 1 (Seq.length s));\n\
  \      string_up_to (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let string_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s)];\n\
  \                     [SMTPat ((EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy <: LP.bare_parser (EP.cstring EP.___UINT8 0uy)) s)]]]\n\
  \  = string_parse s\n"

(* The value of a byte array, which a reading of an integer of a computed
   width reads. *)
let byte_values =
  "\n\
   let nlist_u8_value (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (match LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s with\n\
  \           | Some (l, _) -> be (Seq.seq_of_list l) 0 (U32.v n) == be s 0 \
   (U32.v n) /\\\n\
  \                            le (Seq.seq_of_list l) 0 (U32.v n) == le s 0 \
   (U32.v n)\n\
  \           | None -> True)\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = WireGen.Ints.fldata_u8_value (U32.v n) s\n"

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

(* A list of [n] bytes of the elements of any parser that any [w] bytes
   fill, a struct of words 3D reads with no condition. The lemma names [w],
   which the reading's test of [n] names: Z3 takes [n % w] for the same
   remainder by the parser's size only where that size is [w] itself. *)
let nlist_total w =
  Fmt.str
    "\n\
     let nlist_total_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires LowParse.Spec.List.serialize_list_precond k /\\\n\
    \                    k.LP.parser_kind_low == %d /\\\n\
    \                    k.LP.parser_kind_high == Some k.LP.parser_kind_low /\\\n\
    \                    k.LP.parser_kind_metadata == Some \
     LP.ParserKindMetadataTotal)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==> Seq.length s >= U32.v n /\\ U32.v n %% \
     %d == 0) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = fldata_list_total p (U32.v n) s\n"
    w w w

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

(* A list of [n] bytes of the elements of [w] bytes of any parser of a
   constant size, which holds where each element does, named by [w] as
   [nlist_total] is. *)
let nlist_all w =
  Fmt.str
    "\n\
     let nlist_all_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires WireGen.Loop.const_size k /\\ k.LP.parser_kind_low == \
     %d)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==>\n\
    \                     (U32.v n <= Seq.length s && U32.v n %% %d = 0 &&\n\
    \                      WireGen.Loop.holds 0 (U32.v n) %d ()\n\
    \                        (WireGen.Loop.parsed p s 0 (U32.v n) %d) 0)) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = WireGen.Loop.fldata_all p (U32.v n) s\n"
    w w w w w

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

(* The lemma of a list of the reading: of elements of a 3D type, or of a
   struct, any list of a total parser of a constant size. *)
let list_values = function
  | w, None -> nlist_total w
  | w, Some base -> list_base w base

(* [value] normalised once, here where [friend] shows 3d.exe's definitions:
   [value] itself is the normalisation of the 3D type, done again at each
   use. Its rlimit is for the arithmetic of 3D's types, checked again in
   their normal form. *)
let value_nf =
  "#push-options \"--z3rlimit 50 --fuel 0 --ifuel 0\"\n\
   let value_nf : Type0 =\n\
  \  FStar.Tactics.synth_by_tactic (fun () ->\n\
  \    FStar.Tactics.exact\n\
  \      (FStar.Tactics.norm_term [delta_only [`%value]] (`value)))\n\
   #pop-options\n"

(* [flat_is_3d], one query per side of the length of the fixed prefix: Z3
   then needs not tell each short buffer from a long one in one query,
   which costs IPv4 460 s of CPU in one query and 134 s in two. *)
let pp_flat_is_3d ppf ~m items =
  let goal = "answer invalid valid (spec s) == flat invalid valid s" in
  let by = Fmt.str "by (WireGen.Tac.unfold_flat [\"%s\"])" m in
  (* A scan's value is a list of bytes, which Z3 takes apart with one more
     inversion. *)
  Fmt.pf ppf "@\n#push-options \"--z3rlimit 400 --fuel 1 --ifuel %d\"@\n"
    (if tests items then 2 else 1);
  Fmt.pf ppf "let flat_is_3d #r invalid valid s =@\n";
  (match fixed_prefix items with
  | 0 -> Fmt.pf ppf "  assert (%s)@\n    %s@\n" goal by
  | n ->
      Fmt.pf ppf
        "  if Seq.length s < %d then@\n\
        \    assert (Seq.length s < %d ==> %s)@\n\
        \      %s@\n\
        \  else@\n\
        \    assert (Seq.length s >= %d ==> %s)@\n\
        \      %s@\n"
        n n goal by n goal by);
  Fmt.pf ppf "#pop-options@\n"

(* The start of [<M>.Flat]'s implementation: its friends and the
   combinators the reading of [items] needs. *)
let pp_prelude ppf ~codec ~m items =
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
     %s@\n"
    m open_ints items open_runtime items
    (combinators
    ^ (if reads is_bytes items then byte_values else "")
    ^ (if scans (( = ) All) items then all_bytes else "")
    ^ (if scans (( = ) Zeros) items then all_zeros else "")
    ^ (if scans (function Nul _ -> true | _ -> false) items then nul_terminated
       else "")
    ^ String.concat "" (List.map list_values (lists items))
    ^ String.concat "" (List.map nlist_all (checked_lists items)))

let implementation ~codec ~m ~tag ~outputs items =
  Fmt.str "%a"
    (fun ppf () ->
      pp_prelude ppf ~codec ~m items;
      Fmt.pf ppf
        "let spec (s:bytes) : GTot (option value) =@\n\
        \  match LP.parse (%s.parser____%s ()) s with@\n\
        \  | None -> None@\n\
        \  | Some (v, _) ->@\n\
        \    norm_spec %s@\n\
        \      (EverParse3d.Interpreter.as_type (%s.def'____%s ()));@\n\
        \    Some (coerce_eq () v)@\n\
         @\n\
         %s@\n"
        m tag (value_steps ~m) m tag value_nf;
      pp_answer ppf ~outputs items;
      pp_flat_is_3d ppf ~m items)
    ()

(* The record's own node of a composed reading: the type of its value, the
   structs of its optional fields folded, and [answer] reading it. *)
let pp_root ppf cx ~m ~tag ~children ~pat ~binds ~args =
  Fmt.pf ppf
    "let value_root : Type0 =@\n\
    \  _ by (WireGen.Compose.node_type \"%s\" [%s] [`%%value] (quote value))@\n\
     @\n\
     let spec (s:bytes) : GTot (option value) =@\n\
    \  match LP.parse (%s.parser____%s ()) s with@\n\
    \  | None -> None@\n\
    \  | Some (v, _) -> Some v@\n\
     @\n\
     let answer #r invalid valid o =@\n\
    \  match o with@\n\
    \  | None -> invalid ()@\n\
    \  | Some v ->@\n\
    \    assert (value == value_root)@\n\
    \      by (WireGen.Compose.same_type \"%s\" [%s] [`%%value; \
     `%%value_root]);@\n\
    \    let v : value_root = coerce_eq () v in@\n\
    \    let %s = v in@\n\
     %a    valid %s@\n\
     @\n"
    m (folded cx children) m tag m (folded cx children) pat
    Fmt.(list ~sep:nop (fun ppf b -> pf ppf "    %s@\n" b))
    binds args

(* That the record read through its nodes is 3d.exe's parser, and that the
   reading in one function is that one: each node unfolded where the record
   calls it. *)
let pp_nodes_are_3d ppf cx ~m ~children ~outputs items =
  let goal = "answer invalid valid (spec s) == flat invalid valid s" in
  let by =
    Fmt.str
      "by (WireGen.Compose.unfold_node \"%s\" [%s] [`%%answer; `%%spec; \
       `%%flat; `%%value; `%%value_root])"
      m (folded cx children)
  in
  Fmt.pf ppf
    "@\n\
     #push-options \"--z3rlimit 400 --fuel 1 --ifuel %d\"@\n\
     let nodes_are_3d (#r:Type) (invalid:unit -> r) (valid:%s) (s:bytes)@\n\
    \  : Lemma (%s)@\n\
    \  =@\n"
    (if tests items then 2 else 1)
    (valid_type outputs) goal;
  (match fixed_prefix items with
  | 0 -> Fmt.pf ppf "  assert (%s)@\n    %s@\n" goal by
  | n ->
      Fmt.pf ppf
        "  if Seq.length s < %d then@\n\
        \    assert (Seq.length s < %d ==> %s)@\n\
        \      %s@\n\
        \  else@\n\
        \    assert (Seq.length s >= %d ==> %s)@\n\
        \      %s@\n"
        n n goal by n goal by);
  Fmt.pf ppf
    "#pop-options@\n\
     @\n\
     let flat_is_3d #r invalid valid s = nodes_are_3d invalid valid s@\n"

(* The implementation of a reading with optional fields, a 3D struct at a
   time: each optional field's codec or region is a node, a function that
   reads it and a lemma that the function is the parser of its struct, the
   structs of the optional fields inside it left folded and read by their
   own lemmas; the record's own struct is the last node, [flat]. The
   functions and [flat] go in the interface, the functions opaque to Z3, and
   the lemmas in the implementation, the pair returned. No proof then
   unfolds more than one optional field's struct, where the parser of the
   whole record, unfolded at once, ran F* past an hour on an optional field
   inside another. Raises [Refused] for a reading it has no nodes for. *)
let composition ~codec ~m ~tag ~outputs items =
  let cx =
    {
      m;
      outs = Hashtbl.create 8;
      readers = Hashtbl.create 8;
      count = 0;
      inside = [];
      texts = [];
      defs = [];
    }
  in
  let fresh = fresh () in
  let types n =
    match List.find_opt (fun (o : output) -> o.name = n) outputs with
    | Some { kind = Option; _ } -> Some "P.int"
    | Some o -> Some (type_of o)
    | None -> if String.ends_with ~suffix:"present" n then Some "bool" else None
  in
  let pat, comps = pattern fresh items in
  let binds, outs =
    read_outputs ~compose:cx fresh ~types ~path:[] comps items
  in
  let children = List.sort_uniq compare cx.inside in
  if List.exists (fun c -> List.mem c (own_structs items)) children then
    fail_unsupported
      "the F* reading of an optional field whose struct the record also holds";
  let args =
    match arguments outputs outs with
    | [] -> "()"
    | args -> String.concat "\n      " args
  in
  let flat =
    Fmt.str "%a" (fun ppf () -> pp_flat ~compose:cx ppf ~outputs items) ()
  in
  ( String.concat "\n" (List.rev cx.defs) ^ "\n" ^ flat,
    Fmt.str "%a"
      (fun ppf () ->
        pp_prelude ppf ~codec ~m items;
        Fmt.pf ppf "%s@\n" steps;
        List.iter (Fmt.pf ppf "%s@\n") (List.rev cx.texts);
        pp_root ppf cx ~m ~tag ~children ~pat ~binds ~args;
        pp_nodes_are_3d ppf cx ~m ~children ~outputs items)
      () )

(* Whether a reading with an optional field inside another is refused. It
   is: composed of a node per optional field, the lemma of a region of a
   size its record computes still runs Z3 past its limit, and the proofs of
   the walks unfold the whole reading. WIRE_FSTAR_NESTED writes the composed
   reading, to work on those. *)
let refuse_nested = Sys.getenv_opt "WIRE_FSTAR_NESTED" = None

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
  let tag = Types.struct_tag_name st.name in
  let nested = nested_optional ~inside:false items in
  if nested && refuse_nested then
    fail_unsupported
      "the F* reading of an optional field inside another: F* ran past an hour \
       on the parser 3d.exe writes for one (an Ethernet frame of an IPv4 \
       packet of TCP or UDP)";
  (* A reading with an optional field inside another is composed; any other
     is proved in one piece, which is as fast or faster there. *)
  let composed =
    if nested then Some (composition ~codec ~m:codec ~tag ~outputs items)
    else None
  in
  [
    ( codec ^ ".Flat.fsti",
      interface ~codec ~m:codec ~tag ~outputs ~sets
        ~composed:(Option.map fst composed) items );
    ( codec ^ ".Flat.fst",
      match composed with
      | Some (_, text) -> text
      | None -> implementation ~codec ~m:codec ~tag ~outputs items );
  ]
