(* The cuts of a walk. The walk marks each point where the code from there on
   may become a function of its own, where the OCaml emitter would ask
   whether to cut: before a node, before a field of a prefix, before a
   dispatch and in each case a dispatch copies the code after it into. The
   members of a module, once built, are read top down, as the emitter writes
   them: at a mark, where the function written so far holds [budget] nodes,
   the code from there is cut into a function that takes the variables it
   reads, defined before the function that calls it. Each is
   [[@inline always]], so the compiled walk is the function it would be
   without the cuts, until the cuts of one walk hold [inlined] nodes; the
   cuts past it are [[@inline never]], since the register allocator's memory
   grows faster than the function. *)

module Tree = Lower_walk_tree

(* {1 Marks} *)

(* A mark is a join holding the code from the mark on, jumped to at once,
   named [cut <label>]; a label holds no space, so no join a dispatch
   defines is one. The walk's own mark, at its start, has the empty label. *)

let mark_prefix = "cut "

let mark label body =
  let name = mark_prefix ^ label in
  Ir.Join { name; params = []; body; in_ = Jump (name, []) }

let marked : Ir.t -> (string * Ir.t) option = function
  | Join { name; params = []; body; in_ = Jump (n, []) }
    when String.equal n name && String.starts_with ~prefix:mark_prefix name ->
      let k = String.length mark_prefix in
      Some (String.sub name k (String.length name - k), body)
  | _ -> None

let rec strip e =
  match marked e with Some (_, body) -> strip body | None -> Tree.map strip e

(* {1 Budgets}

   [budget] is the size, in {!Lower.size} nodes, past which a function is cut
   at its next mark. Over the 286 codecs of test/ocaml and fuzz/diff, 35
   agrees best with where the emitter cuts by size (the record walks it always
   cuts left out): 254 of its 872 sites matched, 618 missing and 604 extra;
   100 matches 137, and 15 matches 364 but adds 1,285.

   [inlined] is the size of the cuts of one function past which they are
   [[@inline never]]. The largest test/next shard compiles in 1,046 MB
   without cuts, 618 MB at 1,500 and 340 MB at 600 (macOS arm64, OCaml
   5.4.1). *)

let budget = 35
let inlined = 600

(* {1 Names} *)

(* The functions cut out of [name] are named after it, without [fold_], and
   with the characters of an identifier only: [check'] cuts [check_]. *)
let cut_prefix name =
  let drop ~prefix s =
    if String.starts_with ~prefix s then
      String.sub s (String.length prefix)
        (String.length s - String.length prefix)
    else s
  and chop ~suffix s =
    if String.ends_with ~suffix s then
      String.sub s 0 (String.length s - String.length suffix)
    else s
  in
  drop ~prefix:"fold_" name |> chop ~suffix:"_within" |> chop ~suffix:"_frame"
  |> String.split_on_char '\'' |> String.concat ""

(* The name [prefix_label] none of [taken] has, as the emitter's
   [Lines.function_name] makes it: a label whose underscores would make the
   name hold more than four loses them, and a name taken gains a number. *)
let function_name ~prefix ~taken label =
  let underscores s =
    String.fold_left (fun n ch -> if ch = '_' then n + 1 else n) 0 s
  in
  let label =
    if underscores prefix + 1 + underscores label <= 4 then label
    else String.concat "" (String.split_on_char '_' label)
  in
  let base = prefix ^ "_" ^ label in
  let rec go i =
    let name = if i = 1 then base else Fmt.str "%s%d" base i in
    if Hashtbl.mem taken name then go (i + 1)
    else begin
      Hashtbl.replace taken name ();
      name
    end
  in
  go 1

(* {1 Scope}

   What a function knows of each variable it binds, by its id: how a cut
   takes it, where it is bound in the function, and the bytes a window is
   proved to hold. *)

type kind =
  | Value  (** Passed as it is. *)
  | Mutable  (** Passed as its value, where the cut does not assign it. *)
  | Window of { of_ : Ir.t; at : Ir.t }
      (** A window a guard or a [Within] opens: bound again in the cut, at the
          same offset of the same bytes. *)
  | Fixed  (** A window a cut cannot take: of a loop, a closure or a slice. *)

type info = { kind : kind; order : int; known : int }
type scope = (int, info) Hashtbl.t

let window_ty (v : Ir.var) =
  match v.ty with Window | Slice -> true | _ -> false

let declare (sc : scope) ~order ?(known = 0) kind (v : Ir.var) =
  Hashtbl.replace sc v.id { kind; order; known }

(* Every variable [f] binds, in the order it binds them. *)
let scope (f : Ir.fn) =
  let sc = Hashtbl.create 64 and n = ref 0 in
  let next () =
    incr n;
    !n
  in
  let known =
    List.filter_map
      (function Ir.Holds (w, n) -> Some (w.id, n) | _ -> None)
      f.requires
  in
  List.iter
    (fun (_, (v : Ir.var)) ->
      declare sc ~order:(next ()) ?known:(List.assoc_opt v.id known) Value v)
    f.params;
  let value (v : Ir.var) = if window_ty v then Fixed else Value in
  let rec go (e : Ir.t) =
    (match e with
    | Let (x, _, _) -> declare sc ~order:(next ()) (value x) x
    | Mut (x, _, _) ->
        let kind = match x.ty with Ref _ -> Value | _ -> Mutable in
        declare sc ~order:(next ()) kind x
    | Guard { win; of_; at; len; rest; _ } ->
        let known = match len with Int (_, n) -> Int64.to_int n | _ -> 0 in
        declare sc ~order:(next ()) ~known (Window { of_; at }) win;
        Option.iter (declare sc ~order:(next ()) Fixed) rest
    | Within { win; of_; at; known; _ } ->
        declare sc ~order:(next ()) ~known (Window { of_; at }) win
    | e ->
        List.iter
          (fun x -> declare sc ~order:(next ()) (value x) x)
          (Tree.binds e));
    List.iter go (Tree.children e)
  in
  go f.body;
  sc

(* The windows [e] opens, each over the terms [e] opens it at: those of a
   cut, over its parameters. *)
let rec rebind (sc : scope) (e : Ir.t) =
  (match e with
  | Guard { win; of_; at; _ } | Within { win; of_; at; _ } -> (
      match Hashtbl.find_opt sc win.id with
      | Some i -> Hashtbl.replace sc win.id { i with kind = Window { of_; at } }
      | None -> ())
  | _ -> ());
  List.iter (rebind sc) (Tree.children e)

(* {1 What a cut takes} *)

(* The join names [e] jumps to and defines. *)
let joins e =
  let jumps = ref [] and defs = ref [] in
  let rec go (e : Ir.t) =
    (match e with
    | Jump (n, _) -> jumps := n :: !jumps
    | Join { name; _ } -> defs := name :: !defs
    | _ -> ());
    List.iter go (Tree.children e)
  in
  go e;
  (!jumps, !defs)

let assigns (v : Ir.var) =
  Tree.exists (function Ir.Set (x, _) -> x.id = v.id | _ -> false)

(* The variables a cut of [body] takes, each with how it is bound, those a
   window it binds again reads included: [None] where it cannot take one, or
   [body] leaves the function by a [Return], calls a function whose
   requirements its caller would have to establish again, or jumps to a
   join outside it. *)
let takes sc body =
  let jumps, defs = joins body in
  let leaves =
    Tree.exists (function Ir.Return _ | Call _ -> true | _ -> false) body
  in
  if leaves || List.exists (fun j -> not (List.mem j defs)) jumps then None
  else
    let seen = Hashtbl.create 16 in
    let rec add acc (v : Ir.var) =
      if Hashtbl.mem seen v.id then Some acc
      else begin
        Hashtbl.replace seen v.id ();
        match Hashtbl.find_opt sc v.id with
        | None | Some { kind = Fixed; _ } -> None
        | Some ({ kind = Mutable; _ } as i) ->
            if assigns v body then None else Some ((v, i) :: acc)
        | Some ({ kind = Value; _ } as i) -> Some ((v, i) :: acc)
        | Some ({ kind = Window { of_; at }; _ } as i) ->
            (* A window bound again reads its bytes and its offset as they
               were where it was bound: none of them may be mutable. *)
            let reads = Tree.free of_ @ Tree.free at in
            let mutable_read (x : Ir.var) =
              match Hashtbl.find_opt sc x.id with
              | Some { kind = Mutable; _ } -> true
              | _ -> false
            in
            if List.exists mutable_read reads then None
            else all ((v, i) :: acc) reads
      end
    and all acc = function
      | [] -> Some acc
      | v :: rest -> Option.bind (add acc v) (fun acc -> all acc rest)
    in
    Option.map
      (List.sort (fun (_, a) (_, b) -> compare a.order b.order))
      (all [] (Tree.free body))

(* The type of [e], from a term in tail position that says it: [None] where
   none does. *)
let rec type_of (e : Ir.t) : Ir.ty option =
  let first l = List.find_map type_of l in
  match e with
  | Var v -> Some v.ty
  | Int (rep, _) | Op (rep, _, _, _) | Checked (rep, _, _, _, _) ->
      Some (Rep rep)
  | Conv { into; _ } -> Some (Rep into)
  | Bool _ | Cmp _ | Not _ | And _ | Or _ -> Some Bool
  | Wrap (c, _) -> Some (Carrier c)
  | Err _ -> Some Err
  | Apply (Var { ty = Fun (_, r); _ }, _) -> Some r
  | If (_, a, b) -> first [ a; b ]
  | Guard { ok; fail; _ } -> first [ ok; fail ]
  | Within { in_; _ } | Let (_, _, in_) | Mut (_, _, in_) | Let_tuple (_, _, in_)
    ->
      type_of in_
  | Seq l -> ( match List.rev l with x :: _ -> type_of x | [] -> Some Unit)
  | Switch (_, cases, d) -> first (d :: List.map snd cases)
  | Match (_, arms) -> first (List.map (fun (_, _, b) -> b) arms)
  | Join { body; in_; _ } -> first [ in_; body ]
  | Catch { body; handler; _ } -> first [ body; handler ]
  | _ -> None

(* {1 Copies}

   A loop that walks several records an iteration, or a dispatch that copies
   the code after it into its cases, writes one walk several times, over
   variables of their own: a cut whose code is that of one made before, up to
   the names of its variables and joins, is a call of it. *)

(* The text of [e] with each variable and each join of a dispatch named by
   the order it first appears in, a variable without its name, and its
   spaces and line breaks as one space: equal for two copies of one walk,
   whose variables a loop names after the record it walks, and whose
   numbers, of any length, break lines elsewhere. *)
let shape e =
  let s = Fmt.str "%a" Ir.pp e in
  let n = String.length s and b = Buffer.create (String.length s) in
  let ids = Hashtbl.create 64 in
  let digit c = c >= '0' && c <= '9' in
  let ident c =
    digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '\''
  in
  let rec digits i = if i < n && digit s.[i] then digits (i + 1) else i in
  let rec go i =
    if i < n then
      let c = s.[i] in
      let numbered =
        (c = '/' || (c = 'j' && (i = 0 || not (ident s.[i - 1]))))
        && i + 1 < n
        && digit s.[i + 1]
      in
      if numbered then begin
        if c = '/' then begin
          let rec start k =
            if
              k > 0
              && (ident (Buffer.nth b (k - 1)) || Buffer.nth b (k - 1) = '_')
            then start (k - 1)
            else k
          in
          Buffer.truncate b (start (Buffer.length b))
        end;
        let j = digits (i + 1) in
        let k = (c, String.sub s (i + 1) (j - i - 1)) in
        let id =
          match Hashtbl.find_opt ids k with
          | Some id -> id
          | None ->
              let id = Hashtbl.length ids in
              Hashtbl.replace ids k id;
              id
        in
        Buffer.add_char b c;
        Buffer.add_string b (string_of_int id);
        go j
      end
      else if c = ' ' || c = '\n' then begin
        let k = Buffer.length b in
        if k > 0 && Buffer.nth b (k - 1) <> ' ' then Buffer.add_char b ' ';
        go (i + 1)
      end
      else begin
        Buffer.add_char b c;
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents b

(* {1 The pass} *)

type cx = {
  prefix : string;
  taken : (string, unit) Hashtbl.t;
  sc : scope;
  locals : (int, unit) Hashtbl.t;  (** The parameters taken [local]. *)
  out : Ir.fn list ref;  (** The cuts, in the order they are finished. *)
  made : (string * Ir.ty list * Ir.ty * int list, string) Hashtbl.t;
      (** Each cut by its {!key}. *)
}

(* The children of [e] through [f ~tail], in the order the printers write
   them, each in tail position where [e] is and it is in tail position of
   [e]. *)
let map_tail ~tail f (e : Ir.t) : Ir.t =
  let n = f ~tail:false and t = f ~tail in
  match e with
  | If (c, a, b) ->
      let c = n c in
      let a = t a in
      If (c, a, t b)
  | Guard g ->
      let of_ = n g.of_ in
      let at = n g.at in
      let len = n g.len in
      let fails = n g.fails in
      let fail = t g.fail in
      Guard { g with of_; at; len; fails; fail; ok = t g.ok }
  | Within w ->
      let of_ = n w.of_ in
      let at = n w.at in
      Within { w with of_; at; in_ = t w.in_ }
  | Let (x, a, b) ->
      let a = n a in
      Let (x, a, t b)
  | Mut (x, a, b) ->
      let a = n a in
      Mut (x, a, t b)
  | Let_tuple (xs, a, b) ->
      let a = n a in
      Let_tuple (xs, a, t b)
  | Seq l ->
      let rec go = function
        | [] -> []
        | [ x ] -> [ t x ]
        | x :: r ->
            let x = n x in
            x :: go r
      in
      Seq (go l)
  | Switch (a, cases, d) ->
      let a = n a in
      let cases = List.map (fun (k, b) -> (k, t b)) cases in
      Switch (a, cases, t d)
  | Match (a, arms) ->
      let a = n a in
      Match (a, List.map (fun (c, xs, b) -> (c, xs, t b)) arms)
  | Join j ->
      let body = t j.body in
      Join { j with body; in_ = t j.in_ }
  | Catch c ->
      let body = t c.body in
      Catch { c with body; handler = t c.handler }
  | e -> Tree.map n e

(* The variables [vars] a cut takes, each renamed afresh and registered in
   the scope as the cut sees it: a parameter, or a window bound again over
   the parameters. *)
let rename cx vars =
  let fresh = Hashtbl.create 16 in
  let renamed (v : Ir.var) =
    match Hashtbl.find_opt fresh v.id with Some v' -> v' | None -> v
  in
  List.iter
    (fun ((v : Ir.var), _) ->
      let v' = Ir.var v.name v.ty in
      Hashtbl.replace fresh v.id v';
      if Hashtbl.mem cx.locals v.id then Hashtbl.replace cx.locals v'.id ())
    vars;
  let s = Tree.rename renamed in
  List.iter
    (fun ((v : Ir.var), i) ->
      let kind =
        match i.kind with
        | Window { of_; at } -> Window { of_ = s of_; at = s at }
        | Value | Mutable | Fixed -> Value
      in
      Hashtbl.replace cx.sc (renamed v).id { i with kind })
    vars;
  (renamed, s)

(* [body] renamed by [s], in the windows of [vars] it binds again. *)
let reopen renamed s vars body =
  List.fold_right
    (fun ((v : Ir.var), i) body ->
      match i.kind with
      | Window { of_; at } ->
          Ir.Within
            {
              win = renamed v;
              of_ = s of_;
              at = s at;
              known = i.known;
              in_ = body;
            }
      | Value | Mutable | Fixed -> body)
    vars (s body)

(* The parameters of a cut of [vars] and the arguments of its call, what it
   requires and its parameters taken [local]. A function of no variable
   takes [()]: without parameters it would be a value, computed once. *)
let signature cx renamed vars =
  let params =
    List.filter_map
      (fun ((v : Ir.var), i) ->
        match i.kind with
        | Window _ -> None
        | Value | Mutable | Fixed -> Some (v, renamed v, i))
      vars
  in
  let requires =
    List.filter_map
      (fun (_, (v' : Ir.var), i) ->
        if window_ty v' && i.known > 0 then Some (Ir.Holds (v', i.known))
        else None)
      params
  in
  let locals =
    List.filter_map
      (fun (_, (v' : Ir.var), _) ->
        if Hashtbl.mem cx.locals v'.id then Some (Ir.Local v') else None)
      params
  in
  let formals, actuals =
    match params with
    | [] -> ([ (Ir.Pos, Ir.var "unit" Unit) ], [ (Ir.Pos, Ir.Seq []) ])
    | l ->
        ( List.map (fun (_, v', _) -> (Ir.Pos, v')) l,
          List.map (fun (v, _, _) -> (Ir.Pos, Ir.Var v)) l )
  in
  (formals, actuals, requires, locals)

(* What makes two cuts one function: their {!shape}, the types of their
   parameters, their answer and the bytes they require. *)
let key ~formals ~ret ~requires body =
  ( shape
      (List.fold_right
         (fun (_, v) b -> Ir.Lambda ([ (Ir.Pos, v) ], b))
         formals body),
    List.map (fun (_, (v : Ir.var)) -> v.ty) formals,
    ret,
    List.filter_map (function Ir.Holds (_, n) -> Some n | _ -> None) requires )

(* [body], cut at [label] out of a function whose answer is [ret] where the
   cut is in tail position, into a function of the variables [vars] it
   takes: the call of it, or of the cut made before with its {!key}. *)
let rec cut cx ~used ~ret label body vars =
  let renamed, s = rename cx vars in
  rebind cx.sc (s body);
  let body = reopen renamed s vars body in
  let body = go cx ~acc:(ref 0) ~used ~tail:true ~ret body in
  let formals, actuals, requires, locals = signature cx renamed vars in
  let key = key ~formals ~ret ~requires body in
  match Hashtbl.find_opt cx.made key with
  | Some name -> Ir.Call (name, actuals)
  | None ->
      used := !used + Tree.size body;
      let inline = if !used > inlined then Ir.Inline_never else Inline_always in
      let label = if label = "" then "record" else label in
      let name = function_name ~prefix:cx.prefix ~taken:cx.taken label in
      Hashtbl.replace cx.made key name;
      let attrs = inline :: locals in
      cx.out :=
        { Ir.name; params = formals; requires; ret; attrs; body; doc = None }
        :: !(cx.out);
      Ir.Call (name, actuals)

(* [e] with its marks resolved, [acc] the nodes the function it is in holds
   before it, [used] those of the cuts of its walk so far, [ret] the answer
   of that function where [e] is in tail position. *)
and go cx ~acc ~used ~tail ~ret e =
  match marked e with
  | Some (label, body) -> (
      let used = if label = "" then ref 0 else used in
      let ty = if tail then Some ret else type_of body in
      let vars = if !acc > budget then takes cx.sc body else None in
      match (vars, ty) with
      | Some vars, Some ty ->
          let call = cut cx ~used ~ret:ty label body vars in
          acc := !acc + Tree.size call;
          call
      | _ -> go cx ~acc ~used ~tail ~ret body)
  | None ->
      incr acc;
      map_tail ~tail (fun ~tail -> go cx ~acc ~used ~tail ~ret) e

(* The function [f] with its marks resolved, after the functions cut out of
   it. *)
let fn ~taken (f : Ir.fn) =
  let locals = Hashtbl.create 4 in
  List.iter
    (function Ir.Local v -> Hashtbl.replace locals v.id () | _ -> ())
    f.attrs;
  let cx =
    {
      prefix = cut_prefix f.name;
      taken;
      sc = scope f;
      locals;
      out = ref [];
      made = Hashtbl.create 16;
    }
  in
  let body = go cx ~acc:(ref 0) ~used:(ref 0) ~tail:true ~ret:f.ret f.body in
  List.rev !(cx.out) @ [ { f with body } ]

let rec fns acc = function
  | Ir.Fn f -> f.name :: acc
  | Rec fs -> List.map (fun (f : Ir.fn) -> f.name) fs @ acc
  | Sub (_, items) -> List.fold_left fns acc items
  | Type _ | Record _ | Variant _ -> acc

let strip_fn (f : Ir.fn) = { f with body = strip f.body }

let items (t : Target.t) ~cut items =
  let taken = Hashtbl.create 64 in
  List.iter (fun n -> Hashtbl.replace taken n ()) (List.fold_left fns [] items);
  let rec item path = function
    | Ir.Fn f when t.cuts && cut (path ^ f.name) ->
        List.map (fun f -> Ir.Fn f) (fn ~taken f)
    | Fn f -> [ Ir.Fn (strip_fn f) ]
    | Rec fs -> [ Ir.Rec (List.map strip_fn fs) ]
    | Sub (n, l) -> [ Ir.Sub (n, List.concat_map (item (n ^ ".")) l) ]
    | (Type _ | Record _ | Variant _) as i -> [ i ]
  in
  List.concat_map (item "") items
