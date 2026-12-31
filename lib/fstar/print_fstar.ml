module Ir = Wire_gen.Ir
module Target = Wire_gen.Target
open Code
open Facts

(* {1 The proof's modules} *)

type kind = Stock | Ox

let step_name = function Stock -> "Step" | Ox -> "OxStep"
let step_proof_name k = step_name k ^ "Proof"
let narrow_name = function Stock -> "NarrowStep" | Ox -> "OxNarrowStep"
let scanner_name = function Stock -> "scanner" | Ox -> "OxCaml scanner"
let frame_name = function Stock -> "FramesProof" | Ox -> "OxFramesProof"
let fold_name = function Stock -> "Fold" | Ox -> "OxFold"
let header = Flat.header

let fns_of (m : Ir.modl) =
  List.filter_map (function Ir.Fn f -> Some f | _ -> None) m.items

let fn_named m name =
  List.find_opt (fun (f : Ir.fn) -> f.name = name) (fns_of m)

(* The fold with a visitor and its walk of a window, [<fold>_within]. The
   module leaves out a fold no member calls, as where the loops call the
   walk itself: the proof is then of the walk alone. *)
let fold_of (m : Ir.modl) =
  let visits (f : Ir.fn) = List.exists (fun (_, v) -> is_fun v) f.params in
  match
    List.find_map
      (fun (f : Ir.fn) ->
        if visits f then
          Option.map (fun w -> (Some f, w)) (fn_named m (f.name ^ "_within"))
        else None)
      (fns_of m)
  with
  | Some _ as fw -> fw
  | None ->
      List.find_map
        (fun (w : Ir.fn) ->
          match String.ends_with ~suffix:"_within" w.name with
          | true when visits w ->
              let fold = String.sub w.name 0 (String.length w.name - 7) in
              if Option.is_none (fn_named m fold) then Some (None, w) else None
          | _ -> None)
        (fns_of m)

(* The fold of [fw] applied to the buffer [b], and its lemma: its walk at
   the buffer's length where the module leaves the fold out. *)
let fold_app ~ox fw b =
  match fw with
  | Some (f : Ir.fn), _ -> Fmt.str "%s %s" f.name b
  | None, (w : Ir.fn) ->
      Fmt.str "%s %s %s" w.name b
        (if ox then Fmt.str "(P.int64_of_int (P.length %s))" b
         else Fmt.str "(P.length %s)" b)

let fold_lemma ~ox fw b =
  match fw with
  | Some (f : Ir.fn), _ -> Fmt.str "%s_is_3d %s" f.name b
  | None, (w : Ir.fn) ->
      Fmt.str "%s_is_3d %s %s" w.name b
        (if ox then Fmt.str "(P.int64_of_int (P.length %s))" b
         else Fmt.str "(P.length %s)" b)

let ends_with ~suffix s = String.ends_with ~suffix s

let frame_walk m =
  List.find_opt
    (fun (f : Ir.fn) -> ends_with ~suffix:"_index_frame" f.name)
    (fns_of m)

(* The outputs the visitor's [valid] takes, after the accumulator. *)
let outputs (fold : Ir.fn) =
  let labels =
    List.find_map
      (fun (l, v) ->
        match visitor_of (l, v) with
        | Valid labels -> Some labels
        | Invalid -> None)
      (List.filter (fun (_, v) -> is_fun v) fold.params)
  in
  match labels with
  | None -> fail_unsupported "the fold %s has no visitor" fold.name
  | Some ((Pos, Poly _) :: outs) ->
      List.map
        (fun ((l : Ir.label), (t : Ir.ty)) ->
          let name =
            match l with
            | Lab n | Opt n -> n
            | Pos ->
                fail_unsupported "an output of %s without a label" fold.name
          in
          let rep =
            match t with
            | Bool -> `Bool
            | Rep Int | Carrier (U8 | U16 | U32 | U63 | S8 | S16 | S32) -> `Int
            | Rep (I64 | U64) | Carrier U64 -> `Int64
            | Carrier F32 -> `F32
            | Carrier F64 -> `F64
            | Option (Rep Int | Carrier (U8 | U16 | U32 | U63 | S8 | S16 | S32))
              ->
                `Opt
            | _ ->
                fail_unsupported
                  "the output %s of %s: not an integer, a float or a bool" name
                  fold.name
          in
          (name, rep))
        outs
  | Some _ ->
      fail_unsupported "the visitor of %s takes no accumulator first" fold.name

(* An output as the reading hands it. *)
let flat_output (name, r) =
  {
    Flat.name;
    kind =
      (match r with
      | `Bool -> Flat.Bool
      | `Opt -> Option
      | `Wide -> Int64
      | `F32 -> Float32
      | `F64 -> Float64
      | `Int | `Int64 -> Int);
  }

let visitor_module ~codec outs =
  let ty = function
    | `Bool -> "bool"
    | `Int -> "P.int"
    | `Int64 | `Wide -> "P.int64"
    | `Opt -> "option P.int"
    | `F32 -> "P.float32"
    | `F64 -> "P.float64"
  in
  let valid =
    match outs with
    | [] -> "t -> t"
    | outs ->
        String.concat " -> "
          (("t" :: List.map (fun (_, r) -> ty r) outs) @ [ "t" ])
  in
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec ~m:(codec ^ ".Visitor")
        "the module its step functions call by name, any one";
      Fmt.pf ppf
        "module P = WireGen.OCaml@\n\
         @\n\
         val t : Type0@\n\
         val invalid : t -> t@\n\
         val valid : %s@\n"
        valid)
    ()

(* [S.valid init] on the outputs [Flat.answer] reads, each [int] as the
   value the walk hands out. *)
let pp_visit ppf outs =
  let xs = List.mapi (fun i o -> (Fmt.str "x%d" i, o)) outs in
  let params, args =
    match xs with
    | [] -> ("()", "")
    | xs ->
        ( String.concat " "
            (List.map
               (fun (x, (_, r)) ->
                 Fmt.str "(%s:%s)" x (Flat.type_of (flat_output ("", r))))
               xs),
          String.concat " "
            (List.map
               (fun (x, (_, r)) ->
                 if r = `Int64 then Fmt.str "(P.int64_of_int %s)" x else x)
               xs) )
  in
  Fmt.pf ppf
    "(* [S.valid init] on the outputs, each [int] as the value the walk hands \
     out. *)@\n\
     let visit (init:S.t) %s : S.t = S.valid init%s@\n\
     @\n"
    params
    (if args = "" then "" else " " ^ args)

(* {2 Modules} *)

let module_text ~codec ~m ~what ~visitor ~runtime items =
  Fmt.str "%a%s"
    (fun ppf () ->
      header ppf ~codec ~m what;
      Fmt.pf ppf "module P = WireGen.OCaml@\n";
      if runtime then Fmt.pf ppf "module R = WireGen.Runtime@\n";
      if visitor then Fmt.pf ppf "module S = %s.Visitor@\n" codec;
      (* A query in a Z3 that answered the queries before it searches
         differently, and may time out where a fresh one does not. *)
      Fmt.pf ppf
        "@\n\
         (* Each query to a fresh Z3, whose answer does not depend on the \
         queries before it. *)@\n\
         #set-options \"--z3refresh\"@\n\
         @\n")
    ()
    (String.concat "\n" (List.filter (fun s -> s <> "") items))

(* The printing of the record or type at [path]: one of a submodule means
   its own types first. *)
let item_env ~ox sc path =
  let env = env ~ox sc in
  env.sub <-
    Option.map (fun i -> String.sub path 0 i) (String.index_opt path '.');
  env

(* The submodule of each function of [m] printed from one. *)
let owners sc (m : Ir.modl) =
  List.iter
    (function
      | Ir.Sub (n, items) ->
          List.iter
            (function
              | Ir.Fn (f : Ir.fn) ->
                  Hashtbl.replace sc.sowners (Submodules.sub_fn n f.name) n
              | _ -> ())
            items
      | _ -> ())
    m.items

(* The functions that find the error of a refused window: they call
   [validate] on any bytes, which raises nothing by a theorem of its checks,
   so they are printed in a module of their own after it. *)
let late = [ "window_error"; "slot_error"; "frame_error" ]

(* The text of [f], or the node F* has no model for. A function of {!late}
   is printed after [validate_safe], the theorem that [validate] raises
   nothing. *)
let step_fn ~ox sc (f : Ir.fn) =
  if List.mem f.name late && Hashtbl.mem sc.sfns "validate_pre" then
    Hashtbl.replace sc.sfns "validate_safe" f;
  match print_fn ~ox sc f with
  | text ->
      Hashtbl.replace sc.sfns f.name f;
      Ok text
  | exception Refused why -> Error why

(* Each item of [m] the F* model covers, in order, those of {!late} apart,
   and those it leaves out with the node it has no model for. A function the
   fold or a walk of a frame calls must be covered. *)
let step_items ~ox (m : Ir.modl) =
  let sc = scope () in
  owners sc m;
  let env = item_env ~ox sc in
  let printed = ref [] and refused = ref [] and held = ref [] in
  List.iter
    (fun (item : Ir.item) ->
      match item with
      | Fn f -> (
          let into = if List.mem f.name late then held else printed in
          match step_fn ~ox sc f with
          | Ok text -> into := (f.name, text) :: !into
          | Error why -> refused := (f.name, why) :: !refused)
      | Rec fs ->
          List.iter
            (fun (f : Ir.fn) ->
              refused := (f.name, Refusal.message Rec) :: !refused)
            fs
      | Type { name; def; _ } -> (
          let env = env name in
          match ty env def with
          | t ->
              Hashtbl.replace sc.stypes name [];
              printed :=
                (name, Fmt.str "type %s = %s\n" (type_name name) t) :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Record { name; fields; _ } -> (
          let env = env name in
          match
            List.map
              (fun (f, (t : Ir.ty)) ->
                (* A view holds its buffer. *)
                let t = match t with Window -> "P.buf" | t -> ty env t in
                Fmt.str "%s : %s" (ident f) t)
              fields
          with
          | fs ->
              Hashtbl.replace sc.stypes name fields;
              printed :=
                ( name,
                  Fmt.str "type %s = { %s }\n" (type_name name)
                    (String.concat "; " fs) )
                :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Variant { name; _ } ->
          refused := (name, Refusal.message Variant) :: !refused
      | Sub (name, _) -> refused := (name, Refusal.message Sub) :: !refused)
    m.items;
  (sc, List.rev !printed, List.rev !refused, List.rev !held)

let refusals_comment refused =
  match refused with
  | [] -> ""
  | rs ->
      Fmt.str "(* Not modelled in F*, so not proved:\n%s *)\n"
        (String.concat "\n"
           (List.map (fun (n, why) -> Fmt.str "   - %s: %s" n why) rs))

(* The statement of the fold's walks. *)
let step_statement ~within (buf, off, len, init) =
  Fmt.str
    "(if %s < 0 || %s < 0 || %s + %s > P.length %s then S.invalid %s\n\
    \            else %s (fun () -> S.invalid %s) (visit %s)\n\
    \                   %s)"
    off len off len buf init
    (if within then "Flat.flat" else "Flat.answer")
    init init
    (if within then Fmt.str "(Seq.slice %s %s (%s + %s))" buf off off len
     else Fmt.str "(Flat.spec (Seq.slice %s %s (%s + %s)))" buf off off len)

(* The names of [f]'s parameters the theorem quantifies over: all but the
   visitor's. *)
let param_names (f : Ir.fn) =
  List.filter_map
    (fun (_, (v : Ir.var)) -> if is_fun v then None else Some (ident v.name))
    f.params

(* The length of [buf] as a walk holds it: an [int64_u] on OxCaml. *)
let length_of ~ox buf =
  if ox then Fmt.str "(P.int64_of_int (P.length %s))" buf
  else Fmt.str "(P.length %s)" buf

let opens ~codec ~runtime walk =
  Fmt.str
    "open %s.%s\n\
     module P = WireGen.OCaml\n\
     %smodule S = %s.Visitor\n\
     module Flat = %s.Flat\n\n"
    codec walk
    (if runtime then "module R = WireGen.Runtime\n" else "")
    codec codec

(* The fold and its walk, by the names of their parameters: [buf off len
   init] and [buf length off len init]. *)
type step = {
  codec : string;
  kind : kind;
  sc : scope;
  fold : Ir.fn option;  (** None where the module leaves it out. *)
  within : Ir.fn;
  args : string * string * string * string;
  wlength : string;
  wruntime : bool;
      (** The walks the proof unfolds call [WireGen.Runtime]: the proof names
          it, and only then, as its rules can only slow the others. *)
}

(* Whether [text] names a value of [WireGen.Runtime], [R.x]. *)
let names_runtime text =
  let n = String.length text in
  let rec go i =
    i + 1 < n
    && (text.[i] = 'R'
        && text.[i + 1] = '.'
        && (i = 0
           ||
           match text.[i - 1] with
           | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '\'' -> false
           | _ -> true)
       || go (i + 1))
  in
  go 0

let step_of ~codec ~kind sc (fold : Ir.fn option) (within : Ir.fn) =
  match (Option.map param_names fold, param_names within) with
  | (None | Some [ _; _; _; _ ]), [ buf; length; off; len; init ] ->
      {
        codec;
        kind;
        sc;
        fold;
        within;
        args = (buf, off, len, init);
        wlength = length;
        wruntime = false;
      }
  | _ ->
      fail_unsupported
        "the fold %s and %s: the theorem quantifies over (buf off len init) \
         and (buf length off len init)"
        (match fold with Some f -> f.name | None -> "-")
        within.name

let step_theorem st =
  let ox = st.kind = Ox in
  let buf, off, len, init = st.args in
  let statement = step_statement ~within:false st.args in
  Fmt.str
    "(* The step walk rejects a bad window, and on a good one answers what\n\
    \   3d.exe's parser answers on the window's bytes, each output as the\n\
    \   value the walk hands out. *)\n\
     val %s_is_3d (%s:P.buf) (%s:%s{%s == %s})\n\
    \    (%s %s:P.int) (%s:S.t)\n\
    \  : Lemma (%s %s %s %s %s %s ==\n\
    \           %s)\n\
     %s"
    st.within.name buf st.wlength
    (if ox then "P.int64" else "P.int")
    st.wlength (length_of ~ox buf) off len init st.within.name buf st.wlength
    off len init statement
    (match st.fold with
    | None -> ""
    | Some fold ->
        Fmt.str
          "\n\
           val %s_is_3d (%s:P.buf) (%s %s:P.int) (%s:S.t)\n\
          \  : Lemma (%s %s %s %s %s ==\n\
          \           %s)\n"
          fold.name buf off len init fold.name buf off len init statement)

let members_comment st members =
  let step = step_name st.kind in
  match members with
  | [] -> ""
  | ns ->
      Fmt.str
        "(* Each other function of %s is Tot, loads only bytes of its buffer\n\
        \   and computes no int that wraps: its type in %s.%s, which F* checks,\n\
        \   states it, its window parameters refined by what its callers\n\
        \   establish:\n\
         %s *)\n\n"
        step st.codec step
        (String.concat "\n" (List.map (fun n -> "   - " ^ n) ns))

let step_iface st ~outs members =
  Fmt.str "%a%s%s"
    (fun ppf () ->
      header ppf ~codec:st.codec
        ~m:(st.codec ^ "." ^ step_proof_name st.kind)
        (Fmt.str "that the walks of its %s are the parser 3d.exe writes"
           (scanner_name st.kind));
      Fmt.pf ppf "%s"
        (opens ~codec:st.codec ~runtime:st.wruntime (step_name st.kind));
      pp_visit ppf outs)
    ()
    (members_comment st members)
    (step_theorem st)

(* The definitions the proof of the walk unfolds. *)
let step_unfold st =
  String.concat "; "
    (List.map
       (fun n -> Fmt.str "`%%%s.%s.%s" st.codec (step_name st.kind) n)
       (st.within.name :: callees st.within)
    @ [ Fmt.str "`%%%s.Flat.flat" st.codec; "`%visit" ])

let step_impl st =
  let ox = st.kind = Ox in
  let buf, off, len, init = st.args in
  let step = step_name st.kind in
  let unfold = step_unfold st in
  (* The walk, and its lemma the fold's is, at the buffer's length. *)
  let at_length f =
    Fmt.str "%s %s %s %s %s %s" f buf (length_of ~ox buf) off len init
  in
  let call = at_length st.within.name in
  let lemma = at_length (st.within.name ^ "_is_3d") in
  let flat = step_statement ~within:true st.args in
  Fmt.str "%a"
    (fun ppf () ->
      header ppf ~codec:st.codec
        ~m:(st.codec ^ "." ^ step_proof_name st.kind)
        (Fmt.str "that the walks of its %s are the parser 3d.exe writes"
           (scanner_name st.kind));
      Fmt.pf ppf "open WireGen.Lib\nopen WireGen.Defs\n%s"
        (opens ~codec:st.codec ~runtime:st.wruntime step);
      pp_facts ppf (fn_facts ~ox st.sc st.within);
      Fmt.pf ppf
        "#push-options \"--z3rlimit 200 --fuel 1 --ifuel 1\"@\n\
         let step_is_flat (%s:P.buf) (%s %s:P.int) (%s:S.t)@\n\
        \  : Lemma (%s ==@\n\
        \           %s)@\n\
        \  = assert (%s ==@\n\
        \           %s)@\n\
        \      by (WireGen.Tac.unfold_step [%s])@\n\
         #pop-options@\n\
         @\n\
         let %s_is_3d %s %s %s %s %s =@\n\
        \  step_is_flat %s %s %s %s;@\n\
        \  if %s < 0 || %s < 0 || %s + %s > P.length %s then ()@\n\
        \  else Flat.flat_is_3d (fun () -> S.invalid %s) (visit %s)@\n\
        \         (Seq.slice %s %s (%s + %s))@\n"
        buf off len init call flat call flat unfold st.within.name buf
        st.wlength off len init buf off len init off len off len buf init init
        buf off off len;
      Option.iter
        (fun (fold : Ir.fn) ->
          Fmt.pf ppf "@\nlet %s_is_3d %s %s %s %s =@\n  %s@\n" fold.name buf off
            len init lemma)
        st.fold)
    ()

let step_files ~codec ~kind ~outs (m : Ir.modl) =
  let ox = kind = Ox in
  let fold, within =
    match fold_of m with
    | Some fw -> fw
    | None ->
        fail_unsupported "%s: no fold with a visitor and its _within walk"
          m.name
  in
  let sc, printed, refused, held = step_items ~ox m in
  let st = step_of ~codec ~kind sc fold within in
  let needed =
    (match fold with Some f -> f.name :: callees f | None -> [])
    @ (within.name :: callees within)
  in
  let st =
    {
      st with
      wruntime =
        List.exists
          (fun (n, text) -> List.mem n needed && names_runtime text)
          printed;
    }
  in
  List.iter
    (fun (n, why) -> if List.mem n needed then fail_unsupported "%s: %s" n why)
    refused;
  let step = step_name kind and proof = step_proof_name kind in
  let file name ext = Fmt.str "%s.%s.%s" codec name ext in
  let members =
    List.filter_map
      (fun (n, _) ->
        if List.mem n needed || Hashtbl.mem sc.stypes n then None else Some n)
      printed
  in
  ( sc,
    held,
    [
      ( file step "fst",
        module_text ~codec
          ~m:(codec ^ "." ^ step)
          ~what:
            (Fmt.str "the functions of its %s module, written as F*"
               (scanner_name kind))
          ~visitor:true ~runtime:!(sc.sruntime)
          (refusals_comment refused :: List.map snd printed) );
      (file proof "fsti", step_iface st ~outs members);
      (file proof "fst", step_impl st);
    ] )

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

(* The functions of [sc] that [f] calls, itself or through them, each after
   those it calls. *)
let called sc (f : Ir.fn) =
  let rec go acc name =
    if List.exists (fun (g : Ir.fn) -> g.name = name) acc then acc
    else
      match Hashtbl.find_opt sc.sfns name with
      | None -> acc
      | Some g -> g :: List.fold_left go acc (callees g)
  in
  List.rev (List.fold_left go [] (callees f))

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

(* That the fields [xs] read ahead are what [load] answers, each field a
   component of it: a tuple of the fields, whose types state their ranges, is
   not of the type the load answers. *)
let ahead_premise xs load =
  match xs with
  | [ x ] -> Fmt.str "%s == %s" x load
  | xs ->
      let n = List.length xs in
      String.concat " /\\ "
        (List.mapi
           (fun i x ->
             Fmt.str "%s == FStar.Pervasives.Native.Mktuple%d?._%d %s" x n
               (i + 1) load)
           xs)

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
  let premise (xs, _, load) = ahead_premise (List.map nm xs) (text load) in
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
let frame_theorem ~codec ~kind sc (m : Ir.modl) =
  match (frame_walk m, fold_of m) with
  | Some f, Some (_, within) when Hashtbl.mem sc.sfns f.name ->
      frame_of ~codec ~kind sc within f
  | _ -> None

let frame_files ~codec ~kind sc (m : Ir.modl) =
  match frame_theorem ~codec ~kind sc m with
  | None -> []
  | Some fr ->
      let file ext = Fmt.str "%s.%s.%s" codec (frame_name kind) ext in
      [ (file "fsti", frame_iface fr); (file "fst", frame_impl fr) ]

(* {1 Writers}

   A function that writes its buffer, a setter [set_<o>] of the output [o]
   or a writer whose parameters name outputs, is proved to leave a record
   the fold reads as the one before with those outputs replaced by what it
   wrote: the walk after the write answers the reading of the bytes before
   it in which each output it set is its value ([Flat.flat_set_<o>...]).
   So a check after a write accepts exactly when the record's constraints
   hold of the values written, and hands them back, each other output
   unchanged. *)

(* Whether [e] stores, itself or through a function of [m] it calls. *)
let rec stores_in (m : Ir.modl) (e : Ir.t) =
  match e with
  | Store _ -> true
  | Call (g, args) -> (
      List.exists (fun (_, a) -> stores_in m a) args
      || match fn_named m g with Some f -> stores_in m f.body | None -> false)
  | e -> List.exists (stores_in m) (children e)

(* Where a writer's record lies: in a window of [need] bytes its caller
   establishes, the fold walking [len] bytes of it, or at an offset the
   record reaches to the end of the buffer from. *)
type region = Need of int | To_end

type writer = {
  wfn : Ir.fn;
  sets : (string * string) list;  (** Each output it sets, by its value. *)
  buf : string;
  pos : string;
  region : region;
}

let record_fields (m : Ir.modl) n =
  List.find_map
    (function
      | Ir.Record r when r.name = n -> Some (List.map fst r.fields) | _ -> None)
    m.items

(* The outputs [f] sets, each by the value it writes: a setter [set_<o>]
   by its last parameter, a writer by the parameters that name outputs or
   the fields of a record that do. *)
let sets_of (m : Ir.modl) names (f : Ir.fn) =
  let values =
    List.filter
      (fun (_, (v : Ir.var)) ->
        match v.ty with Window | Fun _ -> false | _ -> true)
      f.params
  in
  let setter =
    if String.starts_with ~prefix:"set_" f.name then
      Some (String.sub f.name 4 (String.length f.name - 4))
    else None
  in
  let of_param (_, (v : Ir.var)) =
    (* A writer's parameter is named after its field, the output after
       the accessor, which an own name of the module escapes. *)
    let out =
      Wire.Private.Names.escape
        (Wire_gen.Parts.own_names @ Wire_gen.Records.root_names)
        v.name
    in
    match v.ty with
    | _ when List.mem out names -> [ (out, ident v.name) ]
    | Named n -> (
        match record_fields m n with
        | Some fs when List.for_all (fun x -> List.mem x names) fs ->
            List.map
              (fun x -> (x, Fmt.str "(%s).%s" (ident v.name) (ident x)))
              fs
        | _ -> [])
    | _ -> []
  in
  match (setter, List.rev values) with
  | Some o, (_, x) :: _ when List.mem o names -> [ (o, ident x.name) ]
  | _ -> List.concat_map of_param values

(* Where [f]'s record lies: a window its caller says holds it, a buffer and
   [off], or a view. *)
let place (m : Ir.modl) (f : Ir.fn) =
  let windows = List.filter (fun (_, (v : Ir.var)) -> v.ty = Window) f.params in
  let view =
    List.find_map
      (fun (_, (v : Ir.var)) ->
        match v.ty with
        | Named n -> (
            match record_fields m n with
            | Some fs when List.mem "buf" fs && List.mem "off" fs ->
                Some (ident v.name)
            | _ -> None)
        | _ -> None)
      f.params
  in
  let offset =
    List.exists
      (fun (_, (v : Ir.var)) -> v.name = "off" && v.ty = Rep Int)
      f.params
  in
  match (windows, view) with
  | [ (_, b); (_, w) ], _ ->
      Option.map
        (fun need -> (ident b.name, ident w.name, Need need))
        (Entry.holds f.requires w)
  | [ (_, b) ], _ when offset -> Some (ident b.name, "off", To_end)
  | [], Some v -> Some (Fmt.str "(%s).buf" v, Fmt.str "(%s).off" v, To_end)
  | _ -> None

(* The writers of [m], with the outputs they set: a setter [set_<o>] of a
   view or of a window, a function of a buffer and an offset whose
   parameters name outputs, or of a record whose fields do. *)
let writers (m : Ir.modl) outs =
  let names = List.map fst outs in
  List.filter_map
    (fun (f : Ir.fn) ->
      let sets = sets_of m names f in
      if sets = [] || not (stores_in m f.body) then None
      else
        Option.map
          (fun (buf, pos, region) -> { wfn = f; sets; buf; pos; region })
          (place m f))
    (fns_of m)

let rec writer_callees (m : Ir.modl) (f : Ir.fn) =
  List.concat_map
    (fun g ->
      match fn_named m g with
      | Some h when stores_in m h.body -> g :: writer_callees m h
      | _ -> [])
    (callees f)

(* What the theorems of a writer [w] are stated with. *)
type stated = {
  w : writer;
  bs : string;  (** Its binders. *)
  args : string;
  call : string;
  pre : string;  (** Its precondition, a conjunct, or nothing. *)
  set : string;  (** The reading of the record it sets. *)
  names : string list;  (** The functions its proof unfolds. *)
  q : string -> string;  (** A function of the module, quoted. *)
  arg : Ir.var * Ir.t -> string;  (** The argument of a parameter. *)
  tm : Ir.t -> string;  (** A term of its body. *)
  env : env;
  ox : bool;
}

let stated ~codec ~kind sc (m : Ir.modl) w =
  let env = env ~ox:(kind = Ox) sc in
  let bs = String.concat " " (binders env w.wfn) in
  let args =
    String.concat " "
      (List.filter_map
         (fun (_, (v : Ir.var)) -> if is_fun v then None else Some (name env v))
         w.wfn.params)
  in
  let pre =
    if Hashtbl.mem sc.sfns (w.wfn.name ^ "_pre") then
      Fmt.str "%s_pre %s /\\ " (ident w.wfn.name) args
    else ""
  in
  let names =
    let ws = w.wfn.name :: writer_callees m w.wfn in
    let pres =
      List.filter_map (fun n -> Hashtbl.find_opt sc.sfns (n ^ "_pre")) ws
    in
    List.sort_uniq compare
      (ws
      @ List.map (fun (f : Ir.fn) -> f.name) pres
      @ List.concat_map callees pres)
  in
  {
    w;
    bs;
    args;
    call = Fmt.str "(%s %s)" (ident w.wfn.name) args;
    pre;
    set = Flat.set_name (List.map fst w.sets);
    names;
    q = (fun n -> Fmt.str "`%%%s.%s.%s" codec (step_name kind) n);
    arg =
      (fun ((p : Ir.var), a) ->
        match (p.ty, a) with
        | Window, Var v -> name env v
        | _ -> term env ~tail:false a);
    tm = term env ~tail:false;
    env;
    ox = kind = Ox;
  }

let unfold st names extra = String.concat "; " (List.map st.q names @ extra)

let with_ w =
  String.concat ", " (List.map (fun (o, x) -> Fmt.str "%s %s" o x) w.sets)

let xs_of w = String.concat " " (List.map snd w.sets)

(* The theorem of a writer into a window of [need] bytes: the fold over
   [len] of its bytes. *)
let need_theorem st fw need =
  let w = st.w in
  let slice b = Fmt.str "(Seq.slice %s %s (%s + len))" b w.pos w.pos in
  let reading b f =
    Fmt.str "Flat.%s%s (fun () -> S.invalid init) (SP.visit init)\n      %s" f
      (if f = "flat" then "" else " " ^ xs_of w)
      (slice b)
  in
  Fmt.str
    "(* %s leaves a record the fold reads as the one before, with %s as its \
     value. *)\n\
     let %s_is_3d %s (len:P.int) (init:S.t)\n\
    \  : Lemma (requires %s%d <= len /\\ %s + len <= P.length %s)\n\
    \          (ensures %s %s len init ==\n\
    \                   %s)\n\
    \  = SP.%s %s len init;\n\
    \    Flat.flat_is_3d (fun () -> S.invalid init) (SP.visit init) %s;\n\
    \    assert (%s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops]; T.smt ())\n"
    w.wfn.name (with_ w) w.wfn.name st.bs st.pre need w.pos w.buf
    (fold_app ~ox:st.ox fw st.call)
    w.pos (reading w.buf st.set)
    (fold_lemma ~ox:st.ox fw st.call)
    w.pos (slice st.call) (reading st.call "flat") (reading w.buf st.set)
    (unfold st st.names [ "`%Flat.flat"; Fmt.str "`%%Flat.%s" st.set ])

let to_end_slice w b = Fmt.str "(Seq.slice %s %s (P.length %s))" b w.pos w.buf

let to_end_req st =
  Fmt.str "%s0 <= %s /\\ %s <= P.length %s" st.pre st.w.pos st.w.pos st.w.buf

(* The writer [w'] the body of [st]'s writer calls, with the arguments of
   the call, where it passes each output [w'] sets the value [st]'s writer
   sets it to: [w']'s theorems at those arguments are then its own. *)
let delegate st ws =
  match st.w.wfn.body with
  | Call (g, args) ->
      List.find_map
        (fun w' ->
          let args = call_args w'.wfn args in
          let passed (o, x) =
            match
              List.find_opt (fun ((p : Ir.var), _) -> ident p.name = x) args
            with
            | Some pa -> List.assoc_opt o st.w.sets = Some (st.arg pa)
            | None -> false
          in
          if
            w'.wfn.name = g && w'.region = To_end && List.for_all passed w'.sets
          then
            Some
              ( w'.wfn.name,
                String.concat " "
                  (List.filter_map
                     (fun ((p : Ir.var), a) ->
                       if is_fun p then None else Some (st.arg (p, a)))
                     args) )
          else None)
        ws
  | _ -> None

(* The proof of [lhs == rhs], a theorem of [st]'s writer, by [lemma], the
   theorem of its callee at the arguments it passes, once the writer is
   unfolded. *)
let by_callee st lemma lhs rhs =
  Fmt.str
    "%s;\n\
    \    assert (%s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops]; T.smt ())\n"
    lemma lhs rhs
    (unfold st
       (st.w.wfn.name
       :: (if st.pre = "" then [] else [ st.w.wfn.name ^ "_pre" ]))
       [])

(* Each value [e] shifts left as an int ([P.lsl x k], whose type asks that
   [x * pow2 k] fits), with the tests of the path to the shift, its lets
   inlined. *)
let shifts (e : Ir.t) =
  let out = ref [] in
  let rec inline s (e : Ir.t) : Ir.t =
    match e with
    | Var v -> Option.value ~default:e (List.assoc_opt v.id s)
    | e -> Ir.map (inline s) e
  in
  let rec go s path (e : Ir.t) =
    match e with
    | Let (v, x, body) ->
        go s path x;
        go ((v.id, inline s x) :: s) path body
    | If (c, a, b) ->
        let c = inline s c in
        go s path c;
        go s ((c, true) :: path) a;
        go s ((c, false) :: path) b
    | Op (Int, Shl, x, Int (_, k)) ->
        go s path x;
        out := (List.rev path, (inline s x, k)) :: !out
    | e ->
        ignore
          (Ir.map
             (fun c ->
               go s path c;
               c)
             e)
  in
  go [] [] e;
  List.rev !out

(* That each value [st]'s writer shifts fits shifted, on the path to the
   shift: a fact of its precondition the split of the paths would ask Z3
   to derive again at the type of each shift, on every path, in the
   context of the whole walk. Each [pow2 k] is stated as its literal, by
   the normaliser, so that the bound is linear. On OxCaml, the [2^64]
   that bounds each [int64] too. *)
let fits st =
  let shifts = shifts st.w.wfn.body in
  let paths = List.sort_uniq compare (List.map fst shifts) in
  let pows =
    List.sort_uniq compare (List.map (fun (_, (_, k)) -> Int64.to_int k) shifts)
  in
  let assert_ path =
    let fits =
      List.filter_map
        (fun (p, (x, k)) ->
          if p = path then
            Fmt.kstr Option.some "P.fits (%s * pow2 %Ld)" (st.tm x) k
          else None)
        shifts
    in
    let tests = List.map (fun (c, b) -> Fmt.str "%s == %b" (st.tm c) b) path in
    Fmt.str "assert (%s%s);\n    "
      (String.concat "" (List.map (fun t -> t ^ " ==>\n            ") tests))
      (String.concat " /\\ " (List.sort_uniq compare fits))
  in
  (if st.ox then "P.pow2_64 ();\n    " else "")
  ^ (if pows = [] then ""
     else
       Fmt.str "assert_norm (%s);\n    "
         (String.concat " /\\ "
            (List.map
               (fun k -> Fmt.str "pow2 %d == %Ld" k (Int64.shift_left 1L k))
               pows)))
  ^ String.concat "" (List.map assert_ paths)

(* That each value [st]'s writer shifts on a path that [path] extends fits
   shifted. *)
let shifted st path =
  let rec prefix a b =
    match (a, b) with
    | [], _ -> true
    | x :: a, y :: b -> x = y && prefix a b
    | _ -> false
  in
  List.sort_uniq compare
    (List.filter_map
       (fun (p, (x, k)) ->
         if prefix p path then
           Fmt.kstr Option.some "P.fits (%s * pow2 %Ld)" (st.tm x) k
         else None)
       (shifts st.w.wfn.body))

(* What [st]'s writer stores, read back ({!Stores}), where it stores in
   its own body. *)
let stores st (m : Ir.modl) callee =
  let w = st.w in
  if callee <> None || writer_callees m w.wfn <> [] then None
  else
    Stores.lemmas
      {
        name = ident w.wfn.name;
        bs = st.bs;
        args = st.args;
        call = st.call;
        req = to_end_req st;
        unfold = st.q w.wfn.name;
        fits = fits st;
        shifted = shifted st;
        buf = w.buf;
        tm = st.tm;
        stored = set_be_value st.env;
        put = store_into st.env;
      }
      w.wfn.body

(* The theorem of a writer at an offset: the fold to the end of the buffer,
   for any visitor, one query per path and output (a record of many
   bitfields is past Z3 as one query), or its callee's theorem where it calls
   another writer ({!delegate}). Where it stores words of several values,
   the bytes it leaves are read back first ({!stores}) and the split keeps
   the writer folded. *)
let to_end_theorem st stored outs callee =
  let w = st.w in
  let vt =
    String.concat " -> "
      (List.map (fun o -> Flat.type_of (flat_output o)) outs @ [ "res" ])
  in
  let lhs =
    Fmt.str "Flat.flat fl_invalid fl_valid %s" (to_end_slice w st.call)
  in
  let rhs =
    Fmt.str "Flat.%s %s fl_invalid fl_valid %s" st.set (xs_of w)
      (to_end_slice w w.buf)
  in
  let names =
    unfold st st.names [ "`%Flat.flat"; Fmt.str "`%%Flat.%s" st.set ]
  in
  let proof =
    match callee with
    | Some (g, args) ->
        by_callee st (Fmt.str "%s_is_3d fl_invalid fl_valid %s" g args) lhs rhs
    | None ->
        (* Where its stores are read back, their path lemma states the
           shifts' bounds. *)
        let stored, names =
          match stored with
          | Some (_, call) ->
              let flat = [ "`%Flat.flat"; Fmt.str "`%%Flat.%s" st.set ] in
              (call, String.concat "; " flat)
          | None -> (fits st, names)
        in
        Fmt.str
          "%sassert (%s ==\n\
          \            %s)\n\
          \      by (T.norm [delta_only [%s]; zeta; iota; primops];\n\
          \          WireGen.Tac.split_writes [%s])\n"
          stored lhs rhs names names
  in
  Fmt.str
    "%s(* %s leaves a record the fold reads as the one before, with %s as its \
     value. *)\n\
     let %s_is_3d (#res:Type) (fl_invalid:unit -> res) (fl_valid:%s) %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s ==\n\
    \                   %s)\n\
    \  = %s"
    (match stored with Some (lemmas, _) -> lemmas | None -> "")
    w.wfn.name (with_ w) w.wfn.name vt st.bs (to_end_req st) lhs rhs proof

(* The functions the reads-back of [st]'s writer unfolds: its
   precondition and the check of the bytes it wrote. *)
let pres st (m : Ir.modl) =
  let w = st.w in
  List.filter
    (fun n -> n <> w.wfn.name && not (List.mem n (writer_callees m w.wfn)))
    st.names

(* Whether [st]'s writer reads back: it sets every output of [outs] and
   raises where the record it wrote fails its check. *)
let reads_all st outs =
  st.pre <> "" && List.for_all (fun (o, _) -> List.mem_assoc o st.w.sets) outs

(* A writer of every output that raises where the record it wrote fails
   its check leaves one the fold reads back. *)
(* The proof that [st]'s writer reads back: its theorem at the values
   [lams] hand out, then the reading [before] of the values it sets, under
   its precondition unfolded. With what it stores read back ([stored]),
   each path of the reading is a query, the precondition (the check of the
   bytes written) its hypothesis. *)
let reads_back_by st (m : Ir.modl) stored lams before values =
  let w = st.w in
  let pres = pres st m in
  let set = Fmt.str "`%%Flat.%s" st.set in
  let split, call =
    match stored with
    | Some (_, call) ->
        ( Fmt.str
            "let _ = T.implies_intro () in\n\
            \          WireGen.Tac.split_writes [%s]"
            set,
          call )
    | None -> ("T.smt ()", "")
  in
  Fmt.str
    "%s_is_3d %s %s;\n\
    \    %sassert (%s_pre %s ==> %s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops];\n\
    \          %s)\n"
    w.wfn.name lams st.args call (ident w.wfn.name) st.args before values
    (unfold st pres [ set ]) split

let reads_back st (m : Ir.modl) stored outs callee =
  let w = st.w in
  let xs = List.mapi (fun i _ -> Fmt.str "x%d" i) outs in
  let ints =
    String.concat " & " (List.map (fun o -> Flat.type_of (flat_output o)) outs)
  in
  let tuple = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")" in
  let lams =
    Fmt.str "(fun () -> None) (fun %s -> Some #(%s) %s)" (String.concat " " xs)
      ints (tuple xs)
  in
  let back = Fmt.str "Flat.flat %s %s" lams (to_end_slice w st.call) in
  let values =
    Fmt.str "Some #(%s) %s" ints
      (tuple (List.map (fun (o, _) -> List.assoc o w.sets) outs))
  in
  let before =
    Fmt.str "Flat.%s %s %s %s" st.set (xs_of w) lams (to_end_slice w w.buf)
  in
  let proof =
    match callee with
    | Some (g, args) ->
        by_callee st (Fmt.str "%s_reads_back %s" g args) back values
    | None -> reads_back_by st m stored lams before values
  in
  Fmt.str
    "\n\
     (* %s leaves a record the fold accepts and reads back the values it \
     wrote. *)\n\
     let %s_reads_back %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s ==\n\
    \                   %s)\n\
    \  = %s"
    w.wfn.name w.wfn.name st.bs (to_end_req st) back values proof

let writer_theorem ~codec ~kind sc (m : Ir.modl) fold outs ws w =
  let st = stated ~codec ~kind sc m w in
  match w.region with
  | Need need -> need_theorem st fold need
  | To_end ->
      let callee = delegate st ws in
      let stored = stores st m callee in
      to_end_theorem st stored outs callee
      ^ if reads_all st outs then reads_back st m stored outs callee else ""

(* The writers of [ws] whose stores are read back ({!stores}). *)
let packed ~codec ~kind sc (m : Ir.modl) ws =
  List.filter
    (fun w ->
      let st = stated ~codec ~kind sc m w in
      w.region = To_end && stores st m (delegate st ws) <> None)
    ws

(* On OxCaml, what each value of the check holds that the reads-back of a
   writer of [ws] unfolds as one query of Z3 ({!reads_back_by}, its stores
   not read back): the check loads a word wider than a field and masks it,
   which Z3 reads as the field's bytes only through these facts. The OCaml
   check loads each field's bytes as they are. *)
let check_facts ~codec ~kind sc (m : Ir.modl) outs ws =
  if kind <> Ox then []
  else
    List.concat_map
      (fun w ->
        let st = stated ~codec ~kind sc m w in
        let callee = delegate st ws in
        if
          w.region = To_end && callee = None && reads_all st outs
          && stores st m callee = None
        then
          List.concat_map
            (fun n ->
              match Hashtbl.find_opt sc.sfns n with
              | Some f -> fn_facts ~ox:true sc f
              | None -> [])
            (pres st m)
        else [])
      ws

let writer_files ~codec ~kind ~outs sc (m : Ir.modl) fold ws =
  let ws = List.filter (fun w -> Hashtbl.mem sc.sfns w.wfn.name) ws in
  match ws with
  | [] -> []
  | ws ->
      (* What each value of a writer whose stores are read back holds:
         its reads-back unfolds the check of the bytes it wrote. *)
      let packed = packed ~codec ~kind sc m ws in
      let facts =
        List.sort_uniq compare
          (List.concat_map
             (fun w ->
               List.concat_map
                 (fn_facts ~ox:(kind = Ox) sc)
                 (w.wfn :: called sc w.wfn))
             packed
          @ check_facts ~codec ~kind sc m outs ws)
      in
      let proof = (match kind with Stock -> "" | Ox -> "Ox") ^ "WriteProof" in
      let mname = codec ^ "." ^ proof in
      [
        ( mname ^ ".fst",
          Fmt.str "%a%s"
            (fun ppf () ->
              header ppf ~codec ~m:mname
                (Fmt.str
                   "that each writer of its %s leaves the record the fold \
                    reads with what it wrote"
                   (scanner_name kind));
              Fmt.pf ppf
                "open WireGen.Lib\n\
                 open WireGen.Defs\n\
                 open %s.%s\n\
                 module P = WireGen.OCaml\n\
                 module R = WireGen.Runtime\n\
                 module S = %s.Visitor\n\
                 module Flat = %s.Flat\n\
                 module SP = %s.%s\n\
                 module T = FStar.Tactics\n\
                 %s\n"
                codec (step_name kind) codec codec codec (step_proof_name kind)
                (if packed = [] then "" else "module Pk = WireGen.Pack\n");
              if facts <> [] then pp_facts ppf facts;
              Fmt.pf ppf "#push-options \"--z3rlimit 100 --fuel 1 --ifuel 1\"\n")
            ()
            (String.concat "\n"
               (List.map (writer_theorem ~codec ~kind sc m fold outs ws) ws)
            ^ "#pop-options\n") );
      ]

(* {1 Checks}

   A function of a buffer and an offset that answers a value or the codec's
   error, a check or a decoder, is proved to accept exactly the records the
   fold accepts, the bytes from the offset to the end of the buffer read as
   3d.exe's parser reads them; a decoder's value holds the outputs the fold
   hands out, each field by its name. *)

(* [len]: the check takes the length of the bytes it reads, the rest of the
   buffer by default, as [check ?len buf ~off]. *)
type check = {
  cfn : Ir.fn;
  len : bool;
  decoded : (string * string list) option;
  window : bool;
      (** [window_ok buf off len]: a [bool], of the [len] bytes at [off]. *)
}

let checks (m : Ir.modl) outs sc =
  List.filter_map
    (fun (f : Ir.fn) ->
      let len =
        match f.params with
        | [ (Pos, { ty = Window; _ }); (_, { ty = Rep Int; _ }) ] -> Some false
        | [
         (Opt _, { ty = Option (Rep Int); _ });
         (Pos, { ty = Window; _ });
         (_, { ty = Rep Int; _ });
        ] ->
            Some true
        | _ -> None
      in
      match (len, f.ret) with
      | Some len, Result (r, Err) when Hashtbl.mem sc.sfns f.name -> (
          match r with
          | Named n -> (
              match Hashtbl.find_opt sc.stypes n with
              | Some fields
                when fields <> []
                     && List.for_all
                          (fun (fld, _) -> List.mem_assoc fld outs)
                          fields ->
                  Some
                    {
                      cfn = f;
                      len;
                      decoded = Some (n, List.map fst fields);
                      window = false;
                    }
              | _ -> Some { cfn = f; len; decoded = None; window = false })
          | _ -> Some { cfn = f; len; decoded = None; window = false })
      | _ -> None)
    (fns_of m)

(* The arguments of a check, and its binders. *)
let check_args c =
  if c.window then "buf off len" else if c.len then "len buf off" else "buf off"

let check_binders c =
  if c.window then "(buf:P.buf) (off:P.int) (len:P.int)"
  else (if c.len then "(len:option P.int) " else "") ^ "(buf:P.buf) (off:P.int)"

(* Whether [e] raises on a negative offset, the misuse a check or a decoder
   rules out. *)
let rec negative_offset (e : Ir.t) =
  match e with
  | Rt ("Errors.negative_offset", _) -> true
  | e -> List.exists negative_offset (children e)

(* What a check states: its answer, the fold's, and in words. *)
let check_statement outs c =
  let tuple = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")" in
  let xs = List.mapi (fun i (o, _) -> (o, Fmt.str "x%d" i)) outs in
  let lam body =
    match xs with
    | [] -> Fmt.str "(fun () -> %s)" body
    | xs -> Fmt.str "(fun %s -> %s)" (String.concat " " (List.map snd xs)) body
  in
  let slice, inside =
    if c.window then
      ( "(Seq.slice buf off (off + len))",
        "0 <= off && 0 <= len && off + len <= P.length buf" )
    else if c.len then
      let n = "(match len with Some l -> l | None -> P.length buf - off)" in
      ( Fmt.str "(Seq.slice buf off (off + %s))" n,
        Fmt.str
          "0 <= off && off <= P.length buf && 0 <= %s && off + %s <= P.length \
           buf"
          n n )
    else
      ("(Seq.slice buf off (P.length buf))", "0 <= off && off <= P.length buf")
  in
  let call = Fmt.str "(%s %s)" (ident c.cfn.name) (check_args c) in
  match c.decoded with
  | None ->
      ( (if c.window then call else Fmt.str "R.is_ok %s" call),
        Fmt.str "(%s && Flat.flat (fun () -> false) %s %s)" inside (lam "true")
          slice,
        "accepts exactly the records the fold accepts" )
  | Some (_, fields) ->
      let make =
        Fmt.str "Some %s"
          (tuple (List.map (fun fld -> List.assoc fld xs) fields))
      in
      let read =
        tuple (List.map (fun fld -> Fmt.str "(r).%s" (ident fld)) fields)
      in
      let ints =
        String.concat " & "
          (List.map
             (fun fld -> Flat.type_of (flat_output (fld, List.assoc fld outs)))
             fields)
      in
      ( Fmt.str "(match %s with R.Ok r -> Some #(%s) %s | R.Error _ -> None)"
          call ints read,
        Fmt.str "(if %s then Flat.flat (fun () -> None) %s %s else None)" inside
          (lam make) slice,
        "decodes exactly the records the fold accepts, with the values it \
         hands out" )

(* That a check raises no Invalid_argument where [req] holds. *)
let safe_lemma c ~req ~unfold =
  let f = c.cfn and args = check_args c in
  Fmt.str
    "(* %s raises no Invalid_argument%s. *)\n\
     let %s_safe %s\n\
    \  : Lemma (requires %s) (ensures %s_pre %s)\n\
    \  = assert (%s_pre %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops]; T.smt ())\n\n"
    f.name
    (if req = "True" then "" else " at an offset that is not negative")
    f.name (check_binders c) req f.name args f.name args unfold

let check_theorem ~codec ~kind sc outs c =
  let f = c.cfn in
  let req = if negative_offset f.body then "0 <= off" else "True" in
  let lhs, rhs, what = check_statement outs c in
  let unfold =
    String.concat "; "
      (List.map
         (fun n -> Fmt.str "`%%%s.%s.%s" codec (step_name kind) n)
         (List.concat_map
            (fun n ->
              n
              ::
              (if Hashtbl.mem sc.sfns (n ^ "_pre") then [ n ^ "_pre" ] else []))
            (f.name
            :: List.sort_uniq compare
                 (callees f @ List.map (fun (g : Ir.fn) -> g.name) (called sc f))
            ))
      @ [ "`%Flat.flat"; "`%R.is_ok"; "`%R.ok_value" ])
  in
  let safe, pre =
    if not (Hashtbl.mem sc.sfns (f.name ^ "_pre")) then ("", req)
    else
      ( safe_lemma c ~req ~unfold,
        Fmt.str "%s /\\ %s_pre %s" req f.name (check_args c) )
  in
  Fmt.str
    "%s(* %s %s. *)\n\
     let %s_is_3d %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s ==\n\
    \           %s)\n\
    \  = assert (%s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops];\n\
    \          %s)\n"
    safe f.name what f.name (check_binders c) pre lhs rhs lhs rhs unfold
    (* A decoder's answer, a query per output (a word of many bitfields is
       past Z3 as one query); on OxCaml, with the rules of the masks
       its int64 fields are read with. *)
    (match c.decoded with
    | None -> "T.smt ()"
    | Some _ ->
        Fmt.str "%sWireGen.Tac.split_paths [%s]"
          (if kind = Ox then
             "ignore (T.pose_lemma (`WireGen.Tables.tables64 ()));\n          "
           else "")
          unfold)

let check_files ~codec ~kind ~outs sc (m : Ir.modl) =
  let window =
    match fn_named m "window_ok" with
    | Some f when Hashtbl.mem sc.sfns f.name ->
        [ { cfn = f; len = false; decoded = None; window = true } ]
    | _ -> []
  in
  match checks m outs sc with
  | [] -> []
  | cs ->
      let cs = cs @ window in
      (* What each value a check reads holds, as the walk's proof states
         it: a check reads its fields through the masks the walk does. *)
      let facts =
        List.sort_uniq compare
          (List.concat_map
             (fun c ->
               List.concat_map
                 (fn_facts ~ox:(kind = Ox) sc)
                 (c.cfn :: called sc c.cfn))
             cs)
      in
      let proof = (match kind with Stock -> "" | Ox -> "Ox") ^ "CheckProof" in
      let mname = codec ^ "." ^ proof in
      [
        ( mname ^ ".fst",
          Fmt.str "%a%s"
            (fun ppf () ->
              header ppf ~codec ~m:mname
                (Fmt.str
                   "that each check of its %s accepts what 3d.exe's parser \
                    accepts"
                   (scanner_name kind));
              Fmt.pf ppf
                "open WireGen.Lib\n\
                 open WireGen.Defs\n\
                 open %s.%s\n\
                 module P = WireGen.OCaml\n\
                 module R = WireGen.Runtime\n\
                 module Flat = %s.Flat\n\
                 module T = FStar.Tactics\n\n"
                codec (step_name kind) codec;
              if facts <> [] then pp_facts ppf facts;
              Fmt.pf ppf "#push-options \"--z3rlimit 100 --fuel 1 --ifuel 1\"\n")
            ()
            (String.concat "\n"
               (List.map (check_theorem ~codec ~kind sc outs) cs)
            ^ "#pop-options\n") );
      ]

(* {1 The error of a refused window}

   [window_error] calls [validate] on the bytes of a window, any bytes:
   that it raises nothing is the theorem [validate_safe] of the checks, so
   the function and those that call it are checked after that theorem. *)

let fold_files ~codec ~kind ~checked sc held =
  match held with
  | [] -> []
  | held ->
      let mname = codec ^ "." ^ fold_name kind in
      [
        ( mname ^ ".fst",
          module_text ~codec ~m:mname
            ~what:
              (Fmt.str
                 "the functions of its %s that find the error of a refused \
                  window, which raise nothing by the theorems of its checks"
                 (scanner_name kind))
            ~visitor:false ~runtime:!(sc.sruntime)
            (Fmt.str "open %s.%s\n%s" codec (step_name kind)
               (if checked then
                  Fmt.str "open %s.%sCheckProof\n" codec
                    (match kind with Stock -> "" | Ox -> "Ox")
                else "")
            :: List.map snd held) );
      ]

(* {1 Round trips}

   A writer of every output, whose read-back is proved, composed with each
   check and decoder: check accepts what it writes, and decode reads back
   the values it wrote. *)

let ints_of outs = String.concat " & " (List.map (fun _ -> "P.int") outs)
let tuple_of = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")"

(* That a record the fold reads back is one it accepts. *)
let accepts_lemma outs =
  let xs = String.concat " " (List.mapi (fun i _ -> Fmt.str "x%d" i) outs) in
  let back =
    Fmt.str "Flat.flat (fun () -> None) (fun %s -> Some #(%s) %s) s == Some v"
      xs (ints_of outs)
      (tuple_of (List.mapi (fun i _ -> Fmt.str "x%d" i) outs))
  in
  let accepts = Fmt.str "Flat.flat (fun () -> false) (fun %s -> true) s" xs in
  Fmt.str
    "(* A record the fold reads back is one it accepts. *)\n\
     let accepts_what_it_reads (s:bytes) (v:(%s))\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s)\n\
    \  = assert (%s ==>\n\
    \            %s)\n\
    \      by (T.norm [delta_only [`%%Flat.flat]; zeta; iota; primops]; T.smt \
     ())\n"
    (ints_of outs) back accepts back accepts

let round_trip sc st outs c =
  let w = st.w in
  let f = c.cfn.name in
  let call = Fmt.str "(%s %s %s)" (ident f) st.call w.pos in
  let pre, safe =
    match Hashtbl.mem sc.sfns (f ^ "_pre") with
    | false -> ("", "")
    | true ->
        ( Fmt.str "%s_pre %s %s /\\ " (ident f) st.call w.pos,
          Fmt.str "    CP.%s_safe %s %s;\n" f st.call w.pos )
  in
  let value fld = List.assoc fld w.sets in
  let ensures, what =
    match c.decoded with
    | None -> (Fmt.str "%sR.is_ok %s" pre call, "accepts")
    | Some (_, fields) ->
        ( Fmt.str "%s(match %s with R.Ok d -> %s | R.Error _ -> False)" pre call
            (String.concat " /\\ "
               (List.map
                  (fun fld -> Fmt.str "(d).%s == %s" (ident fld) (value fld))
                  fields)),
          "reads back" )
  in
  let accepts =
    match c.decoded with
    | Some _ -> ""
    | None ->
        Fmt.str
          "    accepts_what_it_reads (Seq.slice %s %s (P.length %s)) %s;\n"
          st.call w.pos st.call
          (tuple_of (List.map (fun (o, _) -> List.assoc o w.sets) outs))
  in
  Fmt.str
    "(* %s %s what %s writes. *)\n\
     let %s_%s %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s)\n\
    \  = WP.%s_reads_back %s;\n\
     %s%s    CP.%s_is_3d %s %s\n"
    f what w.wfn.name w.wfn.name f st.bs (to_end_req st) ensures w.wfn.name
    st.args accepts safe f st.call w.pos

(* The writers of [m] composed with its checks: a writer of every output,
   each an integer, under a precondition, so its read-back is proved, and a
   check or a decoder of the outputs it writes. *)
let round_trips (m : Ir.modl) outs sc =
  let ints = List.for_all (fun o -> (flat_output o).kind = Flat.Int) outs in
  let back w =
    w.region = To_end
    && Hashtbl.mem sc.sfns w.wfn.name
    && Hashtbl.mem sc.sfns (w.wfn.name ^ "_pre")
    && List.for_all (fun (o, _) -> List.mem_assoc o w.sets) outs
  in
  let reads w c =
    match c.decoded with
    | None -> true
    | Some (_, fields) -> List.for_all (fun f -> List.mem_assoc f w.sets) fields
  in
  if (not ints) || outs = [] then []
  else
    List.concat_map
      (fun w ->
        List.filter_map
          (fun c -> if reads w c then Some (w, c) else None)
          (checks m outs sc))
      (List.filter back (writers m outs))

let round_trip_files ~codec ~kind ~outs sc (m : Ir.modl) =
  let pairs =
    List.map
      (fun (w, c) -> round_trip sc (stated ~codec ~kind sc m w) outs c)
      (round_trips m outs sc)
  in
  if pairs = [] then []
  else
    let pre = match kind with Stock -> "" | Ox -> "Ox" in
    let mname = codec ^ "." ^ pre ^ "RoundTrip" in
    [
      ( mname ^ ".fst",
        Fmt.str "%a%s"
          (fun ppf () ->
            header ppf ~codec ~m:mname
              (Fmt.str
                 "that each check of its %s accepts what its writers write, \
                  and each decoder reads back what they wrote"
                 (scanner_name kind));
            Fmt.pf ppf
              "open WireGen.Lib\n\
               open WireGen.Defs\n\
               open %s.%s\n\
               module P = WireGen.OCaml\n\
               module R = WireGen.Runtime\n\
               module Flat = %s.Flat\n\
               module CP = %s.%sCheckProof\n\
               module WP = %s.%sWriteProof\n\
               module T = FStar.Tactics\n\n\
               #push-options \"--z3rlimit 100 --fuel 1 --ifuel 1\"\n"
              codec (step_name kind) codec codec pre codec pre)
          ()
          (String.concat "\n" (accepts_lemma outs :: pairs) ^ "#pop-options\n")
      );
    ]

let kind_of (t : Target.t) =
  match t.pos with
  | Int when not t.slices -> Stock
  | U64 -> Ox
  | _ -> Refusal.refuse Rust

(* The outputs of [fold], a field of more than 63 bits an [int64]. *)
let fold_outputs ~wide fold =
  List.map
    (fun (n, r) ->
      match (List.mem n wide, r) with
      | false, r -> (n, r)
      | true, `Int64 -> (n, `Wide)
      | true, _ ->
          fail_unsupported
            "the output %s, a 64-bit field the fold hands out as an int" n)
    (outputs fold)

(* [step], the files of a step module and its proof, with the narrow module
   after the step module where [m] loads on every width of [int]: one that
   holds an integer of more than 31 bits refuses to load on an [int] of 32
   bits or fewer, so its [int] is WireGen.OCaml's. *)
let narrowed ~codec ~kind (m : Ir.modl) step =
  match step with
  | (file, text) :: proof when not m.wide ->
      let name n = codec ^ "." ^ n in
      (file, text)
      :: ( name (narrow_name kind) ^ ".fst",
           Narrow.of_step
             ~step:(name (step_name kind))
             ~m:(name (narrow_name kind))
             text )
      :: proof
  | step -> step

let files ~codec (s : Wire.Private.Types.struct_) modules =
  let modules = List.map (fun (t, m) -> (t, Submodules.flatten m)) modules in
  match
    let fold =
      match modules with
      | [] -> fail_unsupported "no module to prove"
      | (_, m) :: _ -> (
          match fold_of m with
          | Some (_, within) -> within
          | None -> fail_unsupported "%s: no fold with a visitor" m.Ir.name)
    in
    let outs = fold_outputs ~wide:(Flat.wide s) fold in
    let flat_outputs = List.map flat_output outs in
    let sets =
      List.sort_uniq compare
        (List.concat_map
           (fun (_, m) ->
             List.map (fun w -> List.map fst w.sets) (writers m outs))
           modules)
    in
    let flat = Flat.files ~codec ~outputs:flat_outputs ~sets s in
    let visitor = (codec ^ ".Visitor.fsti", visitor_module ~codec outs) in
    let per_target (t, (m : Ir.modl)) =
      let kind = kind_of t in
      let sc, held, step = step_files ~codec ~kind ~outs m in
      let fold = Option.get (fold_of m) in
      let checks = check_files ~codec ~kind ~outs sc m in
      narrowed ~codec ~kind m step
      @ frame_files ~codec ~kind sc m
      @ writer_files ~codec ~kind ~outs sc m fold (writers m outs)
      @ checks
      @ fold_files ~codec ~kind ~checked:(checks <> []) sc held
      @ round_trip_files ~codec ~kind ~outs sc m
    in
    let targets = List.concat_map per_target modules in
    flat @ [ visitor ] @ targets
  with
  | files -> Ok files
  | exception Refused why -> Error why

(* {1 Coverage} *)

type status = Proved of string list | Refused of string

(* The modules that state theorems of [f]. *)
let member_theorems ~kind (m : Ir.modl) sc outs (f : Ir.fn) =
  let proof name = (match kind with Stock -> "" | Ox -> "Ox") ^ name in
  let fold =
    match fold_of m with
    | Some (fold, within)
      when f.name = within.name
           || Option.fold ~none:false
                ~some:(fun (g : Ir.fn) -> f.name = g.name)
                fold ->
        [ proof "StepProof" ]
    | _ -> []
  in
  let frame =
    match frame_walk m with
    | Some g
      when g.name = f.name
           && Option.is_some (frame_theorem ~codec:"" ~kind sc m) ->
        [ frame_name kind ]
    | _ -> []
  in
  let writes =
    if List.exists (fun w -> w.wfn.name = f.name) (writers m outs) then
      [ proof "WriteProof" ]
    else []
  in
  let checks =
    if
      f.name = "window_ok"
      || List.exists (fun c -> c.cfn.name = f.name) (checks m outs sc)
    then [ proof "CheckProof" ]
    else []
  in
  let round_trips =
    if
      List.exists
        (fun (w, c) -> w.wfn.name = f.name || c.cfn.name = f.name)
        (round_trips m outs sc)
    then [ proof "RoundTrip" ]
    else []
  in
  let late = if List.mem f.name late then [ fold_name kind ] else [] in
  fold @ frame @ writes @ checks @ round_trips @ late

let coverage (s : Wire.Private.Types.struct_) modules =
  (* The outputs [files] states its theorems of: where the struct has no
     F* reading, [files] refuses the codec whole. *)
  let wide = try Flat.wide s with Refused _ -> [] in
  List.map
    (fun (t, (m : Ir.modl)) ->
      match kind_of t with
      | exception Refused why -> ("Rust", [ (m.name, Refused why) ])
      | kind ->
          let listed = m in
          let m = Submodules.flatten m in
          let sc, _, refused, _ = step_items ~ox:(kind = Ox) m in
          let outs =
            match fold_of m with
            | Some (_, w) -> ( try fold_outputs ~wide w with Refused _ -> [])
            | None -> []
          in
          let theorems = member_theorems ~kind m sc outs in
          ( (match kind with Stock -> "OCaml" | Ox -> "OxCaml"),
            List.filter_map
              (function
                | Ir.Fn f ->
                    Some
                      ( f.name,
                        match List.assoc_opt f.name refused with
                        | Some why -> Refused why
                        | None -> Proved (theorems f) )
                | Rec fs ->
                    Some
                      ( String.concat ","
                          (List.map (fun (f : Ir.fn) -> f.name) fs),
                        Refused (Refusal.message Rec) )
                | _ -> None)
              listed.items ))
    modules
