(* The cuts of a walk. The walk marks each point where the code from there on
   may become a function of its own: before a node, before a field of a
   prefix, before a dispatch and in each case a dispatch copies the code after
   it into. The members of a module are read top down: at a mark, where the
   function written so far holds [budget] nodes, the code from there is cut
   into a function that takes the variables it reads, defined before the
   function that calls it. A fold's walk is also cut where each record it
   enters starts, so that its code is linear in the records. Each cut is
   [[@inline always]], so the walk compiles to the function it would be
   without the cuts, until the cuts of one walk hold [inlined] nodes; the cuts
   past it are [[@inline never]], since the register allocator's memory grows
   faster than the function. *)

module Tree = Lower_walk_tree

(* {1 Marks} *)

(* A mark is a join holding the code from the mark on, jumped to at once,
   named [cut <label>], or [cut* <label>] where a record starts; a label
   holds no space, so no join a dispatch defines is one. The walk's own
   mark, at its start, has the empty label. *)

let mark_prefix = "cut "
let record_prefix = "cut* "

let mark ?(record = false) label body =
  let name = (if record then record_prefix else mark_prefix) ^ label in
  Ir.Join { name; params = []; body; in_ = Jump (name, []) }

(* The label of a mark, whether a record starts there, and the code it
   holds. *)
let marked : Ir.t -> (string * bool * Ir.t) option = function
  | Join { name; params = []; body; in_ = Jump (n, []) }
    when String.equal n name ->
      let after prefix =
        let k = String.length prefix in
        String.sub name k (String.length name - k)
      in
      if String.starts_with ~prefix:mark_prefix name then
        Some (after mark_prefix, false, body)
      else if String.starts_with ~prefix:record_prefix name then
        Some (after record_prefix, true, body)
      else None
  | _ -> None

let rec strip e =
  match marked e with
  | Some (_, _, body) -> strip body
  | None -> Tree.map strip e

(* {1 Budgets}

   [budget] is the size, in {!Lower.size} nodes, past which a function is cut
   at its next mark. [inlined] is the size of the cuts of one function past
   which they are [[@inline never]], which bounds the memory the compiler
   takes on the largest walks. *)

let budget = 35
let inlined = 1000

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

(* The name [prefix_label] none of [taken] has: a label whose underscores would make the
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

(* What a cut requires of its windows: bytes, the extent the parameter at
   that index counts, or that it holds the bytes the parameters at those
   indices count together and a constant more. *)
type required =
  | Bytes of int
  | Extent of int option
  | Reach of int option list * int

(* [span] is the variable that counts the bytes a window holds, where a
   guard or a [Spans] states it; [range] the values an integer is required
   to take, [def] the term it is bound to, [answer] the call whose [Ok] it
   holds. *)
type info = {
  kind : kind;
  order : int;
  known : int;
  span : Ir.var option;
  range : (int * int) option;
  def : Ir.t list;
      (** The term it is bound to, or the arguments a join's jumps pass it. *)
  answer : (Ir.fn * (Ir.label * Ir.t) list) option;
}

type scope = (int, info) Hashtbl.t

let window_ty (v : Ir.var) =
  match v.ty with Window | Slice -> true | _ -> false

let declare (sc : scope) ~order ?(known = 0) ?span ?range ?(def = []) ?answer
    kind (v : Ir.var) =
  Hashtbl.replace sc v.id { kind; order; known; span; range; def; answer }

(* The variable that counts the bytes of a window at [at] of [of_]: that of
   [of_], of a stated extent, at its start. *)
let span_at (sc : scope) (of_ : Ir.t) (at : Ir.t) =
  match (of_, at) with
  | Var w, Int (_, 0L) ->
      Option.bind (Hashtbl.find_opt sc w.id) (fun i -> i.span)
  | _ -> None

(* Every variable [f] binds, in the order it binds them. *)
(* The range [f] requires of its parameter [v]: the one it bounds it to, or
   that of an extent. *)
let required_range (f : Ir.fn) (v : Ir.var) =
  List.find_map
    (function
      | Ir.Bounded (x, lo, hi) when x.id = v.id -> Some (lo, hi)
      | Spans (_, n) when n.id = v.id -> Some (0, Sys.max_string_length)
      | _ -> None)
    f.requires

(* The terms [f] requires its parameter [v] to be. *)
let required_def (f : Ir.fn) (v : Ir.var) =
  List.filter_map
    (function Ir.Is (x, e) when x.id = v.id -> Some e | _ -> None)
    f.requires

(* The terms the jumps to a join pass its parameter [x], of [args]. *)
let passed args x = Option.value ~default:[] (List.assq_opt x args)

(* The windows [f] requires an extent of, each with the variable that
   counts its bytes. *)
let required_spans (f : Ir.fn) =
  List.filter_map
    (function Ir.Spans (w, n) -> Some (w.id, n) | _ -> None)
    f.requires

(* The parameters of [f] in [sc], with what [f] requires of each. *)
let declare_params sc ~next (f : Ir.fn) =
  let known =
    List.filter_map
      (function Ir.Holds (w, n) -> Some (w.id, n) | _ -> None)
      f.requires
  in
  let spans = required_spans f in
  List.iter
    (fun (_, (v : Ir.var)) ->
      declare sc ~order:(next ())
        ?known:(List.assoc_opt v.id known)
        ?span:(List.assoc_opt v.id spans)
        ?range:(required_range f v) ~def:(required_def f v) Value v)
    f.params

(* The variables the [arms] of a match on a call of [callee] with [args]
   bind, the one of its [Ok] that call's answer. *)
let answers sc ~next ~value callee args arms =
  List.iter
    (fun (c, xs, _) ->
      let answer =
        match (c, xs) with
        | "Ok", [ _ ] -> Option.map (fun (g : Ir.fn) -> (g, args)) callee
        | _ -> None
      in
      List.iter (fun x -> declare sc ~order:(next ()) ?answer (value x) x) xs)
    arms

let value (v : Ir.var) = if window_ty v then Fixed else Value

let scope ~fns ~path (f : Ir.fn) =
  let sc = Hashtbl.create 64 and n = ref 0 in
  let next () =
    incr n;
    !n
  in
  declare_params sc ~next f;
  let spans = required_spans f in
  let rec go (e : Ir.t) =
    (match e with
    | Let (x, a, _) -> declare sc ~order:(next ()) ~def:[ a ] (value x) x
    | Join { name; params; body; in_ } ->
        let args = Ir.jumped name params ~body ~in_ in
        List.iter
          (fun x ->
            declare sc ~order:(next ()) ~def:(passed args x) (value x) x)
          params
    | Mut (x, _, _) ->
        let kind = match x.ty with Ref _ -> Value | _ -> Mutable in
        declare sc ~order:(next ()) kind x
    | Match (Call (name, args), arms) ->
        answers sc ~next ~value (Ir.callee fns ~in_:path name) args arms
    | Guard { win; of_; at; len; rest; _ } ->
        let known = match len with Int (_, n) -> Int64.to_int n | _ -> 0 in
        let span = match len with Var n -> Some n | _ -> None in
        declare sc ~order:(next ()) ~known ?span (Window { of_; at }) win;
        Option.iter (declare sc ~order:(next ()) Fixed) rest
    | Within { win; of_; at; known; _ } ->
        let span =
          match List.assoc_opt win.id spans with
          | Some n -> Some n
          | None -> span_at sc of_ at
        in
        declare sc ~order:(next ()) ~known ?span (Window { of_; at }) win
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

(* {1 The window a cut opens}

   A window a cut binds again holds bytes its caller's test proved, which
   the cut requires ({!Ir.wf} refuses a [Within] its requirements do not
   establish), as the F* printer reads it: one window, the cut's entry,
   opened first at a position the cut takes, holding the bytes it
   [Holds]; every other window that holds bytes lies at a constant offset
   inside it. A cut that would bind again two windows of bytes apart is not
   cut. *)

(* The terms of [e], a sum, that are not constants, and the sum of those
   that are. *)
let rec offset (e : Ir.t) =
  match e with
  | Int (_, c) -> ([], Int64.to_int c)
  | Op (_, Add, a, b) ->
      let ta, ca = offset a and tb, cb = offset b in
      (ta @ tb, ca + cb)
  | e -> ([ e ], 0)

(* Where the window [v] lies in [sc]: the window it lies in that the cut
   takes as it is, the terms of its offset that are not constants and the
   sum of those that are. *)
let rec place (sc : scope) (v : Ir.var) =
  match Hashtbl.find_opt sc v.id with
  | Some { kind = Window { of_ = Var x; at }; _ } ->
      let root, terms, c = place sc x in
      let terms', c' = offset at in
      (root, terms @ terms', c + c')
  | _ -> (v, [], 0)

type entry = {
  win : Ir.var;  (** The window the cut opens first. *)
  root : Ir.var;  (** The window it lies in, a parameter. *)
  at : Ir.t;  (** Its position in [root], over the caller's variables. *)
  known : int;
  inside : (int * int) list;
      (** Each other window of bytes, by id, and its offset in [win]. *)
}

let rep_of : Ir.t -> Ir.rep = function
  | Var { ty = Rep r; _ } | Int (r, _) | Op (r, _, _, _) -> r
  | Conv { into; _ } -> into
  | _ -> Int

(* The entry of a cut of [vars]: [Some None] where it binds again no window
   of bytes, [None] where it cannot state those it does. *)
let entry sc vars =
  let wins =
    List.filter_map
      (fun ((v : Ir.var), i) ->
        match i.kind with
        | Window _ when i.known > 0 ->
            let root, terms, c = place sc v in
            Some (v, i.known, root, terms, c)
        | _ -> None)
      vars
  in
  match wins with
  | [] -> Some None
  | _ -> (
      let same a b = List.sort compare a = List.sort compare b in
      let contains (_, k, root, terms, c) (_, k', root', terms', c') =
        root.Ir.id = root'.Ir.id && same terms terms' && c <= c'
        && c' + k' <= c + k
      in
      match List.find_opt (fun e -> List.for_all (contains e) wins) wins with
      | None -> None
      | Some (win, known, root, terms, c) ->
          let at =
            match terms with
            | [] -> Ir.Int (Int, Int64.of_int c)
            | t :: rest ->
                (* Terms held apart, the [int] offset of a window and an
                   [int64_u] position in it on OxCaml, are summed as
                   [int]s. *)
                let r =
                  if List.for_all (fun x -> rep_of x = rep_of t) rest then
                    rep_of t
                  else Int
                in
                let held x =
                  if rep_of x = r then x
                  else
                    Ir.Conv { from = rep_of x; into = r; sign = Signed; e = x }
                in
                let sum =
                  List.fold_left
                    (fun a b -> Ir.Op (r, Add, a, held b))
                    (held t) rest
                in
                if c = 0 then sum else Op (r, Add, sum, Int (r, Int64.of_int c))
          in
          let inside =
            List.filter_map
              (fun ((v : Ir.var), _, _, _, c') ->
                if v.id = win.id then None else Some (v.id, c' - c))
              wins
          in
          Some (Some { win; root; at; known; inside }))

(* The windows whose extent [e] reads: those it guards bytes in, and those
   it opens a window in whose extent it reads, or at a position it
   computes, of bytes or of the rest of the window. *)
let rec extents (e : Ir.t) =
  let inner = List.concat_map extents (Tree.children e) in
  match e with
  | Guard { of_ = Var w; _ } -> w.id :: inner
  | Within { win; of_ = Var w; at; _ }
    when List.mem win.id inner || match at with Int _ -> false | _ -> true ->
      w.id :: inner
  | _ -> inner

(* Whether [body], cut out over [vars], opens a window of bytes, or one
   whose extent it reads, that only its caller's tests establish, other than
   those it binds again: at a position it would take, not inside a window
   it binds again. *)
let inherits (vars : (Ir.var * info) list) body =
  let read = extents body in
  let taken (x : Ir.var) =
    List.exists (fun ((v : Ir.var), _) -> v.id = x.id) vars
  in
  let known_of (w : Ir.var) =
    match List.find_opt (fun ((v : Ir.var), _) -> v.id = w.id) vars with
    | Some (_, (i : info)) -> i.known
    | None -> 0
  in
  Tree.exists
    (function
      | Ir.Within { of_ = Get _; _ } -> false
      | Within { of_ = Var w; at = Int (_, c); known; _ }
        when taken w && Int64.to_int c + known <= known_of w ->
          false
      | Within { win; of_; at; known; _ } when known > 0 || List.mem win.id read
        ->
          List.for_all taken (Tree.free of_ @ Tree.free at)
      | _ -> false)
    body

(* The windows a cut of [body] over [vars] binds again whose extent it
   reads, of no constant size or guarded in, each with the variable that
   counts its bytes: [None] where one has none the cut takes, whose extent
   it could not require. *)
let spans (vars : (Ir.var * info) list) body =
  let free = Tree.free body and read = extents body in
  let taken (x : Ir.var) =
    List.exists (fun ((v : Ir.var), _) -> v.id = x.id) vars
  in
  List.fold_left
    (fun acc ((v : Ir.var), (i : info)) ->
      match (acc, i.kind) with
      | None, _ -> None
      | Some _, Window _
        when List.mem v.id read
             || i.known = 0
                && List.exists (fun (x : Ir.var) -> x.id = v.id) free -> (
          match i.span with
          | Some n when taken n -> Option.map (fun l -> (v, n) :: l) acc
          | _ -> None)
      | Some _, _ -> acc)
    (Some []) vars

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
let digit c = c >= '0' && c <= '9'

let ident c =
  digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '\''

(* [b] without the name it ends with. *)
let unname b =
  let rec start k =
    if k > 0 && (ident (Buffer.nth b (k - 1)) || Buffer.nth b (k - 1) = '_')
    then start (k - 1)
    else k
  in
  Buffer.truncate b (start (Buffer.length b))

let shape e =
  let s = Fmt.str "%a" Ir.pp e in
  let n = String.length s and b = Buffer.create (String.length s) in
  let ids = Hashtbl.create 64 in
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
        if c = '/' then unname b;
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
  made : (string * Ir.ty list * Ir.ty * required list, string) Hashtbl.t;
      (** Each cut by its {!key}. *)
  mutable facts : (int * (int * int)) list;
      (** The range of each position the windows around the node give. *)
  ranges : (int, (int * int) option) Hashtbl.t;
      (** The range of each variable under [facts], once computed. *)
  assigned : (int, int) Hashtbl.t;
      (** The variables assigned so far, each with the count of {!field-writes}
          at its last assignment: the facts stated of it before then do not
          hold. *)
  mutable writes : int;  (** The assignments so far. *)
}

(* {1 Ranges}

   The values a variable takes where a cut takes it, which the cut requires
   ({!Ir.wf} computes them again at each call): what the windows around it
   give it ({!Ir.placed}), within what its own function requires of it, the
   range of the term it is bound to and the one its callee ensures of the
   [Ok] it holds ({!Ir.ensured}). *)

let meet a b =
  match (a, b) with
  | Some (lo, hi), Some (lo', hi') -> Some (max lo lo', min hi hi')
  | Some r, None | None, Some r -> Some r
  | None, None -> None

let rec range_of cx (v : Ir.var) =
  match Hashtbl.find_opt cx.ranges v.id with
  | Some r -> r
  | None ->
      let i = Hashtbl.find_opt cx.sc v.id in
      let own = Option.bind i (fun i -> i.range) in
      let def =
        match Option.map (fun i -> i.def) i with
        | Some (a :: rest) ->
            List.fold_left
              (fun r a ->
                match (r, Ir.range (range_of cx) a) with
                | Some (lo, hi), Some (lo', hi') -> Some (min lo lo', max hi hi')
                | _ -> None)
              (Ir.range (range_of cx) a)
              rest
        | _ -> None
      in
      let answer =
        Option.bind
          (Option.bind i (fun i -> i.answer))
          (fun (f, args) -> Ir.ensured (range_of cx) f args)
      in
      let facts =
        List.fold_left
          (fun r (x, r') -> if x = v.id then meet r (Some r') else r)
          None cx.facts
      in
      let r = meet facts (meet own (meet def answer)) in
      Hashtbl.replace cx.ranges v.id r;
      r

(* [k ()] where [placed] holds. Past [k], the facts before it hold but those
   of the variables [k] assigns: a fact of a variable assigned before [k]
   was stated after that assignment, where {!forget} dropped the older ones. *)
let placing cx placed k =
  let saved = cx.facts and writes = cx.writes in
  let placed = List.map (fun ((x : Ir.var), r) -> (x.id, r)) placed in
  cx.facts <- placed @ saved;
  Hashtbl.reset cx.ranges;
  let r = k () in
  cx.facts <-
    List.filter
      (fun (x, _) ->
        match Hashtbl.find_opt cx.assigned x with
        | Some w -> w <= writes
        | None -> true)
      saved;
  Hashtbl.reset cx.ranges;
  r

(* [xs] are assigned, so what the facts state of each is dropped. *)
let forget cx (xs : Ir.var list) =
  cx.writes <- cx.writes + 1;
  List.iter (fun (x : Ir.var) -> Hashtbl.replace cx.assigned x.id cx.writes) xs;
  cx.facts <-
    List.filter
      (fun (x, _) -> not (List.exists (fun (v : Ir.var) -> v.id = x) xs))
      cx.facts;
  Hashtbl.reset cx.ranges

(* Where a window of [n] bytes at [at] in its window lies: the bytes of that
   window, and those of the window its root holds. *)
let placed cx (win : Ir.var) at n =
  let _, terms, c = place cx.sc win and terms', c' = offset at in
  Ir.placed terms c n @ Ir.placed terms' c' n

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
      let span = Option.map renamed i.span in
      let range = range_of cx v in
      Hashtbl.replace cx.sc (renamed v).id
        { i with kind; span; range; def = []; answer = None })
    vars;
  (renamed, s)

(* The parameter a cut opens its [entry] at, and its argument: a variable
   the cut takes where that is the position, a parameter of its own
   otherwise. *)
let position renamed vars = function
  | None -> None
  | Some e -> (
      match (e.at : Ir.t) with
      | Var x when List.exists (fun ((v : Ir.var), _) -> v.id = x.id) vars ->
          Some (renamed x, None)
      | at ->
          let p = Ir.var "at" (Rep (rep_of at)) in
          Some (p, Some at))

(* [body] renamed by [s], in the windows of [vars] it binds again and
   reads: its [entry] first, at [pos], each other window of bytes inside it;
   and the entry, where it reads it. *)
let reopen renamed s vars entry pos body =
  let read (v : Ir.var) body =
    let (v' : Ir.var) = renamed v in
    List.exists (fun (x : Ir.var) -> x.id = v'.id) (Tree.free body)
  in
  let inner =
    List.fold_right
      (fun ((v : Ir.var), i) body ->
        match (i.kind, entry) with
        | Window _, _ when not (read v body) -> body
        | Window _, Some e when v.id = e.win.Ir.id -> body
        | Window _, Some e when List.mem_assoc v.id e.inside ->
            let c = List.assoc v.id e.inside in
            Ir.Within
              {
                win = renamed v;
                of_ = Var (renamed e.win);
                at = Int (Int, Int64.of_int c);
                known = i.known;
                in_ = body;
              }
        | Window { of_; at }, _ ->
            Ir.Within
              {
                win = renamed v;
                of_ = s of_;
                at = s at;
                known = i.known;
                in_ = body;
              }
        | (Value | Mutable | Fixed), _ -> body)
      vars (s body)
  in
  match (entry, pos) with
  | Some e, Some (p, _) when read e.win inner ->
      ( Ir.Within
          {
            win = renamed e.win;
            of_ = Var (renamed e.root);
            at = Var p;
            known = e.known;
            in_ = inner;
          },
        entry )
  | _ -> (inner, None)

(* [e] as a sum of variables, each with its sign, and a constant, through
   the sums [is] binds variables to. *)
let rec linear is (e : Ir.t) =
  match e with
  | Var x -> (
      match Hashtbl.find_opt is x.id with
      | Some a -> linear is a
      | None -> Some ([ (true, x) ], 0))
  | Int ((Int | I64 | U64), c) -> Some ([], Int64.to_int c)
  | Conv { from = Int | I64 | U64; into = Int | I64 | U64; e; _ } -> linear is e
  | Op ((Int | I64 | U64), ((Add | Sub) as op), a, b) -> (
      match (linear is a, linear is b) with
      | Some (ta, ca), Some (tb, cb) ->
          if op = Add then Some (ta @ tb, ca + cb)
          else Some (ta @ List.map (fun (s, x) -> (not s, x)) tb, ca - cb)
      | _ -> None)
  | _ -> None

let same_var (x : Ir.var) (y : Ir.var) = x.id = y.id

(* The window of [spanned], the parameters among [ints] and the [k] of
   [len - x - .. - k], a sum [e] states. *)
let rest ~spanned ints is e =
  match linear is e with
  | Some (terms, c) -> (
      match List.partition fst terms with
      | [ (_, n) ], taken
        when taken <> []
             && List.for_all (fun (_, x) -> List.exists (same_var x) ints) taken
        ->
          let xs = List.map snd taken in
          List.filter_map
            (fun (w, m) -> if same_var m n then Some (w, xs, -c) else None)
            spanned
      | _ -> [])
  | None -> []

(* The [len - x - .. - k] of [rest] that [c] holding, or failing, makes not
   negative. *)
let rec tested rest ~holds (c : Ir.t) =
  let minus a b k =
    rest (Ir.Op (Int, Sub, Op (Int, Sub, a, b), Int (Int, k)))
  in
  match c with
  | Not c -> tested rest ~holds:(not holds) c
  | And (a, b) when holds -> tested rest ~holds a @ tested rest ~holds b
  | Or (a, b) when not holds -> tested rest ~holds a @ tested rest ~holds b
  | Cmp (_, Signed, op, a, b) -> (
      match (op, holds) with
      | Lt, true | Ge, false -> minus b a 1L
      | Le, true | Gt, false -> minus b a 0L
      | Gt, true | Le, false -> minus a b 1L
      | Ge, true | Lt, false -> minus a b 0L
      | _ -> [])
  | _ -> []

(* What a walk of {!reached} holds: the sums [is] binds variables to; the
   joins around the node, innermost first, each with its parameters and the
   sums over them the errors of its body found; the joins whose jumps are
   being read, each with the arguments and the tests of its jumps so far;
   and what is required so far. *)
type reach = {
  spanned : (Ir.var * Ir.var) list;
  ints : Ir.var list;
  is : (int, Ir.t) Hashtbl.t;
  mutable joins : (Ir.var list * Ir.t list ref) list;
  mutable jumping :
    (string * (Ir.t list * (Ir.var * Ir.var list * int) list) list ref) list;
  mutable found : (Ir.var * Ir.var list * int) list;
}

let same_reach (w, xs, _) (w', xs', _) =
  let ids xs = List.sort compare (List.map (fun (x : Ir.var) -> x.id) xs) in
  same_var w w' && ids xs = ids xs'

let covered held ((_, _, k) as r) =
  List.exists (fun ((_, _, k') as h) -> same_reach r h && k' >= k) held

let note st ((w, xs, k) as r) =
  if k >= 0 then
    match List.partition (same_reach r) st.found with
    | [ (_, _, k') ], others -> st.found <- (w, xs, max k k') :: others
    | _ -> st.found <- r :: st.found

(* {!rest} past the parameters of the joins around the node as well. *)
let rest_open st e =
  rest ~spanned:st.spanned (st.ints @ List.concat_map fst st.joins) st.is e

(* The bytes [e] counts, found by an error: required, or left to the
   innermost join one of whose parameters they are past. *)
let found_by_error st held e =
  List.iter
    (fun ((_, xs, _) as r) ->
      if not (covered held r) then
        let past (ps, _) =
          List.exists (fun x -> List.exists (same_var x) ps) xs
        in
        match List.find_opt past st.joins with
        | Some (_, sums) -> sums := e :: !sums
        | None -> note st r)
    (rest_open st e)

(* The join [name] walked by [go]: its jumps first, then its body, then
   what the errors of the body found past its parameters, at each jump. *)
let reached_join st go held name (params : Ir.var list) ~body ~in_ =
  let jumps = ref [] and sums = ref [] in
  st.jumping <- (name, jumps) :: st.jumping;
  go held in_;
  st.jumping <- List.tl st.jumping;
  st.joins <- (params, sums) :: st.joins;
  go held body;
  st.joins <- List.tl st.joins;
  List.iter
    (fun (args, held) ->
      if List.length args = List.length params then (
        List.iter2
          (fun (p : Ir.var) a -> Hashtbl.replace st.is p.id a)
          params args;
        List.iter (found_by_error st held) !sums;
        List.iter (fun (p : Ir.var) -> Hashtbl.remove st.is p.id) params))
    !jumps

let reach ~spanned ints =
  {
    spanned;
    ints;
    is = Hashtbl.create 16;
    joins = [];
    jumping = [];
    found = [];
  }

(* What [body] requires of the windows of [spanned] it takes the rest of
   past a sum of parameters among [ints] and a constant: the bytes it counts
   there, [len - x - .. - k], the size a guard or the runtime takes where no
   test of its own bounds it, or the bytes an end of input error says it
   found, are not negative, as the caller's tests made them, so the window
   holds [x + .. + k] bytes. The bytes an error found past a parameter of a
   join are those past each value a jump passes it, under the tests that
   hold at that jump. *)
let reached ~spanned ints body =
  let st = reach ~spanned ints in
  let rest = rest ~spanned ints st.is in
  let tested = tested (rest_open st) in
  let rec go held (e : Ir.t) =
    let size e =
      List.iter (fun r -> if not (covered held r) then note st r) (rest e)
    in
    match e with
    | Cmp _ -> ()
    | Guard g ->
        size g.len;
        List.iter (go held) [ g.of_; g.at; g.len; g.fail ];
        go (tested ~holds:false g.fails @ held) g.ok
    | If (c, a, b) ->
        go held c;
        go (tested ~holds:true c @ held) a;
        go (tested ~holds:false c @ held) b
    | Let (x, a, b) ->
        go held a;
        if Option.is_some (linear st.is a) then Hashtbl.replace st.is x.id a;
        go held b
    | Jump (name, args) ->
        Option.iter
          (fun jumps -> jumps := (args, held) :: !jumps)
          (List.assoc_opt name st.jumping);
        List.iter (go held) args
    | Join { name; params; body; in_ } ->
        reached_join st go held name params ~body ~in_
    | e ->
        (match e with
        | Rt (_, args) -> List.iter (fun (_, a) -> size a) args
        | Err { error = Eof { got; _ }; _ } -> found_by_error st held got
        | _ -> ());
        ignore
          (Ir.map
             (fun c ->
               go held c;
               c)
             e)
  in
  go [] body;
  List.rev_map (fun (w, xs, k) -> Ir.Reaches (w, xs, k)) st.found

(* The parameters of a cut of [vars] and the arguments of its call, what it
   requires and its parameters taken [local]. A function of no variable
   takes [()]: without parameters it would be a value, computed once. *)
let signature cx renamed vars entry pos ~spanned body =
  let free = Tree.free body in
  let read (v : Ir.var) =
    let (v' : Ir.var) = renamed v in
    List.exists (fun (x : Ir.var) -> x.id = v'.id) free
  in
  let params =
    List.filter_map
      (fun ((v : Ir.var), i) ->
        match i.kind with
        | Window _ -> None
        | (Value | Mutable | Fixed) when read v -> Some (v, renamed v, i)
        | Value | Mutable | Fixed -> None)
      vars
  in
  let ints =
    List.filter_map
      (fun (_, (v' : Ir.var), _) ->
        match v'.ty with Rep (Int | I32 | I64 | U64) -> Some v' | _ -> None)
      params
  in
  let requires =
    List.filter_map
      (fun (_, (v' : Ir.var), (i : info)) ->
        if window_ty v' && i.known > 0 then Some (Ir.Holds (v', i.known))
        else None)
      params
    @ (match entry with
      | Some e -> [ Ir.Holds (renamed e.win, e.known) ]
      | None -> [])
    @ List.map (fun (w, n) -> Ir.Spans (renamed w, renamed n)) spanned
    @ reached
        ~spanned:(List.map (fun (w, n) -> (renamed w, renamed n)) spanned)
        ints body
    @ List.filter_map
        (fun v' ->
          Option.map (fun (lo, hi) -> Ir.Bounded (v', lo, hi)) (range_of cx v'))
        ints
  in
  let fresh =
    match (entry, pos) with
    | Some _, Some (p, Some at) -> [ ((Ir.Pos, p), (Ir.Pos, at)) ]
    | _ -> []
  in
  let locals =
    List.filter_map
      (fun (_, (v' : Ir.var), _) ->
        if Hashtbl.mem cx.locals v'.id then Some (Ir.Local v') else None)
      params
  in
  let formals, actuals =
    match params with
    | [] when fresh = [] ->
        ([ (Ir.Pos, Ir.var "unit" Unit) ], [ (Ir.Pos, Ir.Seq []) ])
    | l ->
        ( List.map (fun (_, v', _) -> (Ir.Pos, v')) l @ List.map fst fresh,
          List.map (fun (v, _, _) -> (Ir.Pos, Ir.Var v)) l @ List.map snd fresh
        )
  in
  (formals, actuals, requires, locals)

(* What makes two cuts one function: their {!shape}, the types of their
   parameters, their answer and what they require. *)
let key ~formals ~ret ~requires body =
  ( shape
      (List.fold_right
         (fun (_, v) b -> Ir.Lambda ([ (Ir.Pos, v) ], b))
         formals body),
    List.map (fun (_, (v : Ir.var)) -> v.ty) formals,
    ret,
    List.filter_map
      (function
        | Ir.Holds (_, n) -> Some (Bytes n)
        | Spans (_, n) ->
            let param (_, (v : Ir.var)) = v.id = n.id in
            Some (Extent (List.find_index param formals))
        | Reaches (_, xs, k) ->
            let index (x : Ir.var) =
              List.find_index (fun (_, (v : Ir.var)) -> v.id = x.id) formals
            in
            Some (Reach (List.map index xs, k))
        | Is _ | Bounded _ | Decreases _ | Ensures _ | Nat _ | Under _ -> None)
      requires )

(* The cut [name] called again where its parameters [formals] take the
   ranges [requires] states: each range it requires widened to hold both. *)
let widen cx name formals requires =
  let index (v : Ir.var) params =
    List.find_index (fun (_, (u : Ir.var)) -> u.id = v.id) params
  in
  let theirs =
    List.filter_map
      (function
        | Ir.Bounded (v, lo, hi) ->
            Option.map (fun i -> (i, (lo, hi))) (index v formals)
        | _ -> None)
      requires
  in
  let widened (f : Ir.fn) =
    let requires =
      List.filter_map
        (function
          | Ir.Bounded (v, lo, hi) -> (
              match
                Option.bind (index v f.params) (fun i ->
                    List.assoc_opt i theirs)
              with
              | Some (lo', hi') -> Some (Ir.Bounded (v, min lo lo', max hi hi'))
              | None -> None)
          | r -> Some r)
        f.requires
    in
    { f with requires }
  in
  cx.out :=
    List.map
      (fun (f : Ir.fn) -> if f.name = name then widened f else f)
      !(cx.out)

(* Where [body], the code of a cut of [vars], only calls a cut, as a record
   that starts where its case does, in the windows it binds again: that call
   in its caller, of [vars] and the position [pos] it takes. *)
let forwards renamed vars pos (body : Ir.t) =
  let outer (x : Ir.var) =
    match pos with
    | Some ((p : Ir.var), Some at) when p.id = x.id -> Some at
    | _ ->
        List.find_map
          (fun ((v : Ir.var), _) ->
            if (renamed v : Ir.var).id = x.id then Some (Ir.Var v) else None)
          vars
  in
  let rec call (e : Ir.t) =
    match e with
    | Within { win; in_; _ } when Option.is_some (outer win) -> call in_
    | Call (name, args) ->
        let arg (l, (e : Ir.t)) =
          match e with
          | Var x -> Option.map (fun a -> (l, a)) (outer x)
          | _ -> None
        in
        let args' = List.filter_map arg args in
        if List.length args' = List.length args then
          Some (Ir.Call (name, args'))
        else None
    | _ -> None
  in
  call body

(* [body], cut at [label] out of a function whose answer is [ret] where the
   cut is in tail position, into a function of the variables [vars] it
   takes: the call of it, or of the cut made before with its {!key}. *)
let rec cut cx ~used ~ret label body vars entry =
  let spanned = Option.value ~default:[] (spans vars body) in
  let renamed, s = rename cx vars in
  let pos = position renamed vars entry in
  (match (entry, pos) with
  | Some e, Some (p, Some _) ->
      let order = (Hashtbl.find cx.sc e.win.id).order in
      declare cx.sc ~order Value p
  | _ -> ());
  let body, entry = reopen renamed s vars entry pos body in
  rebind cx.sc body;
  let formals, actuals, requires, locals =
    signature cx renamed vars entry pos ~spanned body
  in
  let body = go cx ~acc:(ref 0) ~used ~tail:true ~ret body in
  let key = key ~formals ~ret ~requires body in
  match (Hashtbl.find_opt cx.made key, forwards renamed vars pos body) with
  | Some name, _ ->
      widen cx name formals requires;
      Ir.Call (name, actuals)
  | None, Some call -> call
  | None, None ->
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
  | Some (label, record, body) -> (
      let used = if label = "" then ref 0 else used in
      let ty = if tail then Some ret else type_of body in
      let due = if record then !acc > 0 else !acc > budget in
      let vars = if due then takes cx.sc body else None in
      let plan =
        Option.bind vars (fun vars ->
            if inherits vars body || Option.is_none (spans vars body) then None
            else Option.map (fun e -> (vars, e)) (entry cx.sc vars))
      in
      match (plan, ty) with
      | Some (vars, entry), Some ty ->
          let call = cut cx ~used ~ret:ty label body vars entry in
          acc := !acc + Tree.size call;
          call
      | _ -> go cx ~acc ~used ~tail ~ret body)
  | None -> (
      incr acc;
      let go ~tail = go cx ~acc ~used ~tail ~ret in
      match e with
      | Guard g ->
          let of_ = go ~tail:false g.of_ in
          let at = go ~tail:false g.at in
          let len = go ~tail:false g.len in
          let fails = go ~tail:false g.fails in
          let fail = go ~tail g.fail in
          let n = match g.len with Int (_, n) -> Int64.to_int n | _ -> 0 in
          let placed = placed cx g.win g.at n @ Ir.placed [ g.len ] 0 0 in
          let ok = placing cx placed (fun () -> go ~tail g.ok) in
          Guard { g with of_; at; len; fails; fail; ok }
      | Within w ->
          let of_ = go ~tail:false w.of_ in
          let at = go ~tail:false w.at in
          let placed =
            if w.known > 0 then placed cx w.win w.at w.known else []
          in
          let in_ = placing cx placed (fun () -> go ~tail w.in_) in
          Within { w with of_; at; in_ }
      | If (c, a, b) ->
          let c = go ~tail:false c in
          let t = Ir.tested (range_of cx) ~holds:true c in
          let f = Ir.tested (range_of cx) ~holds:false c in
          let a = placing cx t (fun () -> go ~tail a) in
          let b = placing cx f (fun () -> go ~tail b) in
          If (c, a, b)
      | Seq l ->
          let rec seq = function
            | [] -> []
            | [ x ] -> [ go ~tail x ]
            | x :: r ->
                let x = go ~tail:false x in
                x :: placing cx (Ir.checked x) (fun () -> seq r)
          in
          Seq (seq l)
      | Set (x, a) ->
          let a = go ~tail:false a in
          forget cx [ x ];
          Set (x, a)
      | While (c, b) ->
          (* The body first, as {!map_tail} visits it, where its test
             holds. *)
          forget cx (Ir.assigned e);
          let t = Ir.tested (range_of cx) ~holds:true c in
          let b = placing cx t (fun () -> go ~tail:false b) in
          While (go ~tail:false c, b)
      | Each { body; _ } ->
          forget cx (Ir.assigned body);
          map_tail ~tail go e
      | Join _ ->
          forget cx (Ir.assigned e);
          map_tail ~tail go e
      | e -> map_tail ~tail go e)

(* The function [f] with its marks resolved, after the functions cut out of
   it. *)
let fn ~fns ~path ~taken (f : Ir.fn) =
  let locals = Hashtbl.create 4 in
  List.iter
    (function Ir.Local v -> Hashtbl.replace locals v.id () | _ -> ())
    f.attrs;
  let cx =
    {
      prefix = cut_prefix f.name;
      taken;
      sc = scope ~fns ~path f;
      locals;
      out = ref [];
      made = Hashtbl.create 16;
      facts = [];
      ranges = Hashtbl.create 64;
      assigned = Hashtbl.create 16;
      writes = 0;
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
  let taken = Hashtbl.create 64 and fns' = Ir.functions items in
  List.iter (fun n -> Hashtbl.replace taken n ()) (List.fold_left fns [] items);
  let rec item path = function
    | Ir.Fn f when t.cuts && cut (path ^ f.name) ->
        List.map (fun f -> Ir.Fn f) (fn ~fns:fns' ~path ~taken f)
    | Fn f -> [ Ir.Fn (strip_fn f) ]
    | Rec fs -> [ Ir.Rec (List.map strip_fn fs) ]
    | Sub (n, l) -> [ Ir.Sub (n, List.concat_map (item (n ^ ".")) l) ]
    | (Type _ | Record _ | Variant _) as i -> [ i ]
  in
  List.concat_map (item "") items
