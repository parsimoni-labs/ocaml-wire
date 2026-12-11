(* What a code tree holds: its size, its loads and its calls. *)

let rec size (e : Ir.t) =
  let sum l = List.fold_left (fun n e -> n + size e) 1 l in
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _ -> 1
  | Not a
  | Conv { e = a; _ }
  | Wrap (_, a)
  | Unwrap (_, a)
  | Index (_, a)
  | Set (_, a)
  | Get (a, _)
  | Fail a
  | Return a ->
      sum [ a ]
  | Op (_, _, a, b)
  | Cmp (_, _, _, a, b)
  | And (a, b)
  | Or (a, b)
  | While (a, b)
  | Let (_, a, b)
  | Mut (_, a, b)
  | Let_tuple (_, a, b) ->
      sum [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> sum [ a; b; c ]
  | Load _ -> 1
  | Store { value; _ } -> sum [ value ]
  | Guard g -> sum [ g.of_; g.at; g.len; g.fails; g.ok; g.fail ]
  | Within x -> sum [ x.of_; x.at; x.in_ ]
  | Seq l | Jump (_, l) | Make (_, l) | Tuple l | Lane (_, l) -> sum l
  | Switch (a, cases, d) -> sum (a :: d :: List.map snd cases)
  | Match (a, arms) -> sum (a :: List.map (fun (_, _, b) -> b) arms)
  | Each { body; _ } -> sum [ body ]
  | Join { body; in_; _ } -> sum [ body; in_ ]
  | Lambda (_, b) -> sum [ b ]
  | Call (_, l) | Rt (_, l) -> sum (List.map snd l)
  | Apply (f, l) -> sum (f :: List.map snd l)
  | Err { at; _ } -> sum [ at ]
  | Catch { body; handler; _ } -> sum [ body; handler ]

(* The terms [e] holds. *)
let children (e : Ir.t) : Ir.t list =
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _
  | Load _ ->
      []
  | Not a
  | Conv { e = a; _ }
  | Wrap (_, a)
  | Unwrap (_, a)
  | Index (_, a)
  | Set (_, a)
  | Get (a, _)
  | Fail a
  | Return a
  | Lambda (_, a)
  | Each { over = Pairs _ | Items _; body = a; _ } ->
      [ a ]
  | Each { over = Chunks (_, n); body; _ } -> [ n; body ]
  | Op (_, _, a, b)
  | Cmp (_, _, _, a, b)
  | And (a, b)
  | Or (a, b)
  | While (a, b)
  | Let (_, a, b)
  | Mut (_, a, b)
  | Let_tuple (_, a, b)
  | Join { body = a; in_ = b; _ }
  | Catch { body = a; handler = b; _ } ->
      [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> [ a; b; c ]
  | Store { value; _ } -> [ value ]
  | Guard g -> [ g.of_; g.at; g.len; g.fails; g.ok; g.fail ]
  | Within x -> [ x.of_; x.at; x.in_ ]
  | Seq l | Jump (_, l) | Make (_, l) | Tuple l | Lane (_, l) -> l
  | Switch (a, cases, d) -> a :: d :: List.map snd cases
  | Match (a, arms) -> a :: List.map (fun (_, _, b) -> b) arms
  | Call (_, l) | Rt (_, l) -> List.map snd l
  | Apply (f, l) -> f :: List.map snd l
  | Err { at; error; _ } ->
      at
      ::
      (match error with
      | Eof { expected; got } -> [ expected; got ]
      | Enum (a, _) | Tag a | Range a -> [ a ]
      | Constraint (_, a) -> Option.to_list a
      | Static _ -> [])

let rec exists p e = p e || List.exists (exists p) (children e)

(* Whether [e] loads from a window. *)
let loads = exists (function Ir.Load _ -> true | _ -> false)

(* Whether [e] calls the function [name] of the module. *)
let calls name = exists (function Ir.Call (n, _) -> n = name | _ -> false)

(* The functions of the module [e] calls. *)
let callees e =
  let rec go acc (e : Ir.t) =
    let acc = match e with Call (n, _) -> n :: acc | _ -> acc in
    List.fold_left go acc (children e)
  in
  go [] e

(* The children of [e], each through [f]. *)
let map f (e : Ir.t) : Ir.t =
  let l = List.map f in
  let args = List.map (fun (lab, a) -> (lab, f a)) in
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Load _ | Extern _ | Invalid_arg _
  | Str _ ->
      e
  | Op (r, o, a, b) -> Op (r, o, f a, f b)
  | Checked (r, o, a, b, c) -> Checked (r, o, f a, f b, f c)
  | Cmp (r, s, c, a, b) -> Cmp (r, s, c, f a, f b)
  | Not a -> Not (f a)
  | And (a, b) -> And (f a, f b)
  | Or (a, b) -> Or (f a, f b)
  | Conv c -> Conv { c with e = f c.e }
  | Wrap (c, a) -> Wrap (c, f a)
  | Unwrap (c, a) -> Unwrap (c, f a)
  | Index (v, a) -> Index (v, f a)
  | Store s -> Store { s with value = f s.value }
  | Guard g ->
      Guard
        {
          g with
          of_ = f g.of_;
          at = f g.at;
          len = f g.len;
          fails = f g.fails;
          ok = f g.ok;
          fail = f g.fail;
        }
  | Within w -> Within { w with of_ = f w.of_; at = f w.at; in_ = f w.in_ }
  | Let (x, a, b) -> Let (x, f a, f b)
  | Mut (x, a, b) -> Mut (x, f a, f b)
  | Set (x, a) -> Set (x, f a)
  | Seq es -> Seq (l es)
  | If (a, b, c) -> If (f a, f b, f c)
  | Switch (a, cases, d) ->
      Switch (f a, List.map (fun (n, b) -> (n, f b)) cases, f d)
  | Match (a, arms) ->
      Match (f a, List.map (fun (c, xs, b) -> (c, xs, f b)) arms)
  | While (a, b) -> While (f a, f b)
  | Each e ->
      let over : Ir.over =
        match e.over with Chunks (v, n) -> Chunks (v, f n) | p -> p
      in
      Each { e with over; body = f e.body }
  | Join j -> Join { j with body = f j.body; in_ = f j.in_ }
  | Jump (n, es) -> Jump (n, l es)
  | Lambda (ps, b) -> Lambda (ps, f b)
  | Call (n, xs) -> Call (n, args xs)
  | Rt (n, xs) -> Rt (n, args xs)
  | Apply (g, xs) -> Apply (f g, args xs)
  | Make (c, es) -> Make (c, l es)
  | Tuple es -> Tuple (l es)
  | Let_tuple (xs, a, b) -> Let_tuple (xs, f a, f b)
  | Get (a, n) -> Get (f a, n)
  | Err { at; field; error } ->
      let error : Ir.error =
        match error with
        | Eof { expected; got } -> Eof { expected = f expected; got = f got }
        | Enum (v, vs) -> Enum (f v, vs)
        | Tag v -> Tag (f v)
        | Range v -> Range (f v)
        | Constraint (p, v) -> Constraint (p, Option.map f v)
        | Static _ -> error
      in
      Err { at = f at; field; error }
  | Fail a -> Fail (f a)
  | Catch c -> Catch { c with body = f c.body; handler = f c.handler }
  | Return a -> Return (f a)
  | Lane (ln, es) -> Lane (ln, l es)

(* The variables [e] reads or assigns where it names them, not through a
   child: those its binders bind are {!binds}'. *)
let named (e : Ir.t) : Ir.var list =
  match e with
  | Var v | Length v | Index (v, _) | Set (v, _) -> [ v ]
  | Load { win; _ } | Store { win; _ } -> [ win ]
  | Each { over = Chunks (v, _) | Items v; _ } -> [ v ]
  | Each { over = Pairs (a, b); _ } -> [ a; b ]
  | _ -> []

(* The variables [e] binds itself, for its children. *)
let binds (e : Ir.t) : Ir.var list =
  match e with
  | Let (x, _, _) | Mut (x, _, _) -> [ x ]
  | Let_tuple (xs, _, _) -> xs
  | Guard { win; rest; _ } -> win :: Option.to_list rest
  | Within { win; _ } -> [ win ]
  | Match (_, arms) -> List.concat_map (fun (_, xs, _) -> xs) arms
  | Each { vars; _ } -> vars
  | Join { params; _ } -> params
  | Lambda (ps, _) -> List.map snd ps
  | Catch { err; _ } -> [ err ]
  | _ -> []

(* The variables [e] reads but does not bind, each once, in the order they
   first appear. A variable is bound once in a module, so none is shadowed. *)
let free e =
  let bound = Hashtbl.create 64 and seen = Hashtbl.create 64 in
  let rec bind e =
    List.iter (fun (x : Ir.var) -> Hashtbl.replace bound x.id ()) (binds e);
    List.iter bind (children e)
  in
  bind e;
  let out = ref [] in
  let rec go e =
    List.iter
      (fun (v : Ir.var) ->
        if not (Hashtbl.mem bound v.id || Hashtbl.mem seen v.id) then begin
          Hashtbl.replace seen v.id ();
          out := v :: !out
        end)
      (named e);
    List.iter go (children e)
  in
  go e;
  List.rev !out

(* [e] with each variable [s] maps replaced by its image, where it is read,
   assigned or iterated over. *)
let rec rename s (e : Ir.t) : Ir.t =
  match map (rename s) e with
  | Var v -> Var (s v)
  | Length v -> Length (s v)
  | Index (v, a) -> Index (s v, a)
  | Set (v, a) -> Set (s v, a)
  | Load l -> Load { l with win = s l.win }
  | Store st -> Store { st with win = s st.win }
  | Each ({ over; _ } as x) ->
      let over : Ir.over =
        match over with
        | Chunks (v, n) -> Chunks (s v, n)
        | Pairs (a, b) -> Pairs (s a, s b)
        | Items v -> Items (s v)
      in
      Each { x with over }
  | e -> e

(* The one term every exit of [e] answers, where [e] only tests and reads
   to choose among its exits and each exit is the same term over variables
   bound outside [e]: [e] answers that term. *)
let answer (e : Ir.t) =
  let pure x =
    not
      (exists
         (function
           | Ir.Call _ | Apply _ | Rt _ | Set _ | Store _ | Fail _ | Return _
           | Catch _ | Mut _ | While _ | Each _ | Lambda _ | Invalid_arg _ ->
               true
           | _ -> false)
         x)
  in
  let rec exits (e : Ir.t) =
    match e with
    | If (c, a, b) when pure c ->
        Option.bind (exits a) (fun a -> Option.map (( @ ) a) (exits b))
    | (Let (_, x, b) | Let_tuple (_, x, b)) when pure x -> exits b
    | Within { of_; at; in_; _ } when pure of_ && pure at -> exits in_
    | Guard { of_; at; len; fails; ok; fail; _ }
      when pure of_ && pure at && pure len && pure fails ->
        Option.bind (exits ok) (fun a -> Option.map (( @ ) a) (exits fail))
    | Join { body; in_; _ } ->
        Option.bind (exits body) (fun a -> Option.map (( @ ) a) (exits in_))
    | Jump (_, args) when List.for_all pure args -> Some []
    | Switch (c, cases, d) when pure c ->
        List.fold_left
          (fun acc (_, b) ->
            Option.bind acc (fun a -> Option.map (( @ ) a) (exits b)))
          (exits d) cases
    | e when pure e -> Some [ e ]
    | _ -> None
  in
  let same a b = try a = b with Invalid_argument _ -> false in
  match exits e with
  | Some (x :: rest) when List.for_all (same x) rest ->
      let outside = free e in
      let held (v : Ir.var) =
        List.exists (fun (u : Ir.var) -> u.id = v.id) outside
      in
      if List.for_all held (free x) then Some x else None
  | _ -> None

(* {1 Sinking} *)

let reads (x : Ir.var) =
  exists (fun e -> List.exists (fun (v : Ir.var) -> v.id = x.id) (named e))

(* A value that only loads and computes: no call, write, failure, jump,
   loop or allocation, nor a division, which raises on a zero divisor. *)
let rec pure (v : Ir.t) =
  match v with
  | Var _ | Int _ | Bool _ | Length _ | Load _ -> true
  | Op (_, (Div | Rem), _, _) -> false
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) ->
      pure a && pure b
  | Not a | Conv { e = a; _ } | Wrap (_, a) | Unwrap (_, a) -> pure a
  | _ -> false

(* Whether [e] jumps to the join [n]; a join named [n] inside [e] shadows
   it. *)
let rec jumps n = function
  | Ir.Jump (m, _) when m = n -> true
  | Join j when j.name = n -> false
  | e -> List.exists (jumps n) (children e)

(* Code a value reading [vs] may not move past: it calls out, stores, or
   assigns one of [vs]. *)
let barrier vs =
  exists (function
    | Ir.Call _ | Apply _ | Rt _ | Store _ -> true
    | Set (u, _) -> List.exists (fun (v : Ir.var) -> v.id = u.id) vs
    | _ -> false)

(* The statements of [l] before the first that reads [x], that one, and
   those after it. *)
let split x l =
  let rec go acc = function
    | a :: rest when not (reads x a) -> go (a :: acc) rest
    | a :: rest -> Some (List.rev acc, a, rest)
    | [] -> None
  in
  go [] l

(* [b] with [x], bound to [v], which reads [vs], bound where it is first
   needed. *)
let rec push x v vs (b : Ir.t) : Ir.t =
  let here = Ir.Let (x, v, b) in
  (* [k] of the one term of [inside] that reads [x], where none of
     [before], the code [v] would move past, reads [x] or is a barrier. *)
  let only before inside k =
    if List.exists (fun e -> reads x e || barrier vs e) before then here
    else match List.filter (reads x) inside with [ t ] -> k t | _ -> here
  in
  let push = push x v vs in
  let into t a = if a == t then push a else a in
  match b with
  | Let (y, a, c) -> only [ a ] [ c ] (fun _ -> Let (y, a, push c))
  | Let_tuple (ys, a, c) ->
      only [ a ] [ c ] (fun _ -> Let_tuple (ys, a, push c))
  | Mut (y, a, c) -> only [ a ] [ c ] (fun _ -> Mut (y, a, push c))
  | If (c, a, d) -> only [ c ] [ a; d ] (fun t -> If (c, into t a, into t d))
  | Switch (c, cases, d) ->
      only [ c ] (d :: List.map snd cases) (fun t ->
          Switch (c, List.map (fun (i, a) -> (i, into t a)) cases, into t d))
  | Match (s, arms) ->
      only [ s ]
        (List.map (fun (_, _, a) -> a) arms)
        (fun t ->
          Match (s, List.map (fun (c, ys, a) -> (c, ys, into t a)) arms))
  | Guard g ->
      only [ g.of_; g.at; g.len; g.fails ] [ g.ok; g.fail ] (fun t ->
          Guard { g with ok = into t g.ok; fail = into t g.fail })
  | Within w ->
      only [ w.of_; w.at ] [ w.in_ ] (fun _ ->
          Within { w with in_ = push w.in_ })
  | Join j when not (jumps j.name j.body) -> (
      match List.filter (reads x) [ j.body; j.in_ ] with
      | [ t ] when t == j.in_ -> Join { j with in_ = push j.in_ }
      | [ _ ] ->
          only [ j.in_ ] [ j.body ] (fun _ ->
              Join { j with body = push j.body })
      | _ -> here)
  | Seq l -> (
      match split x l with
      | Some (before, t, after) ->
          only before (t :: after) (fun _ -> Seq (before @ (push t :: after)))
      | None -> here)
  | _ -> here

(* [e] with each [let] of a value that only loads and computes, and loads
   where [s] is [Loads], moved down to the one branch that uses it, past the bindings, tests, windows and
   joins on its way, and dropped where nothing uses it: ocamlopt and
   flambda2 compute a [let] where it stands, so a value bound above a test
   is computed, and held in a register, on the paths that never use it. A
   value is not moved past a call, a store or an assignment of a variable it
   reads, nor into a loop, a closure or a join that jumps to itself. *)
let rec sink s e =
  let movable v = pure v && (s = Target.Values || loads v) in
  match map (sink s) e with
  | Ir.Let (x, v, b) when movable v ->
      if reads x b then push x v (free v) b else b
  | e -> e
