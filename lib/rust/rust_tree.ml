(* The walks over a code tree that Print_rust makes: its subterms, and the
   joins it spells as a [match] on their value. *)

module Ir = Wire_gen.Ir

let error_terms : Ir.error -> Ir.t list = function
  | Eof { expected; got } -> [ expected; got ]
  | Enum (t, _) | Tag t | Range t | Trailing t -> [ t ]
  | Constraint (_, t) -> Option.to_list t
  | Static _ -> []

let children : Ir.t -> Ir.t list = function
  | Var _ | Int _ | Bool _ | Length _ | Load _ | Extern _ | Invalid_arg _
  | Str _ ->
      []
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | Let (_, a, b) | Mut (_, a, b) | Let_tuple (_, a, b) | While (a, b) ->
      [ a; b ]
  | Set_field (a, _, b) -> [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> [ a; b; c ]
  | Not a | Wrap (_, a) | Unwrap (_, a) | Index (_, a) | Fail a | Return a ->
      [ a ]
  | Set (_, a) | Get (a, _) | Lambda (_, a) -> [ a ]
  | Conv { e; _ } -> [ e ]
  | Store { value; _ } -> [ value ]
  | Guard g -> [ g.of_; g.at; g.len; g.ok; g.fail ]
  | Within w -> [ w.of_; w.at; w.in_ ]
  | Seq l | Tuple l | Make (_, l) | Lane (_, l) | Jump (_, l) -> l
  | Switch (a, cases, d) -> a :: d :: List.map snd cases
  | Match (a, cases) -> a :: List.map (fun (_, _, e) -> e) cases
  | Each { over = Chunks (_, n); body; _ } -> [ n; body ]
  | Each { over = Pairs _ | Items _; body; _ } -> [ body ]
  | Join { body; in_; _ } -> [ body; in_ ]
  | Call (_, args) | Rt (_, args) -> List.map snd args
  | Apply (f, args) -> f :: List.map snd args
  | Err { at; error; _ } -> at :: error_terms error
  | Catch { body; handler; _ } -> [ body; handler ]

let rec iter f e =
  f e;
  List.iter (iter f) (children e)

let rec exists p e = p e || List.exists (exists p) (children e)
let ( let* ) = Option.bind

let rec jumps j = function
  | Ir.Jump (n, _) when n = j -> true
  | e -> List.exists (jumps j) (children e)

(* [f] of each of [l], where each is [Some]. *)
let all f l =
  List.fold_right
    (fun x acc ->
      let* acc = acc in
      let* x = f x in
      Some (x :: acc))
    l (Some [])

(* [e] with each jump to [j] answering [jump] of its arguments and each other
   exit [exit] of its value, where every jump to [j] is an exit of [e]. A
   jump to a join [e] binds is left as it is: that join's exits are. *)
let results j ~jump ~exit (e : Ir.t) : Ir.t option =
  let inner = Hashtbl.create 8 in
  iter (function Ir.Join x -> Hashtbl.replace inner x.name () | _ -> ()) e;
  let rec go (e : Ir.t) : Ir.t option =
    let pure x = not (jumps j x) in
    match e with
    | Jump (n, args) when n = j -> Some (jump args)
    | Jump (n, _) when Hashtbl.mem inner n -> Some e
    | Fail _ | Return _ | Invalid_arg _ -> Some e
    | Let (v, a, x) when pure a -> Option.map (fun x -> Ir.Let (v, a, x)) (go x)
    | Mut (v, a, x) when pure a -> Option.map (fun x -> Ir.Mut (v, a, x)) (go x)
    | Let_tuple (vs, a, x) when pure a ->
        Option.map (fun x -> Ir.Let_tuple (vs, a, x)) (go x)
    | Seq l -> (
        match List.rev l with
        | x :: before when List.for_all pure before ->
            let* x = go x in
            Some (Ir.Seq (List.rev (x :: before)))
        | [] -> Some (exit e)
        | _ -> None)
    | If (c, a, x) when pure c ->
        let* a = go a in
        let* x = go x in
        Some (Ir.If (c, a, x))
    | Switch (c, cases, d) when pure c ->
        let* d = go d in
        let* cases =
          all (fun (i, x) -> Option.map (fun x -> (i, x)) (go x)) cases
        in
        Some (Ir.Switch (c, cases, d))
    | Match (t, cases) when pure t ->
        let* cases =
          all (fun (c, vs, x) -> Option.map (fun x -> (c, vs, x)) (go x)) cases
        in
        Some (Ir.Match (t, cases))
    | Guard g when List.for_all pure [ g.of_; g.at; g.len; g.fails ] ->
        let* ok = go g.ok in
        let* fail = go g.fail in
        Some (Ir.Guard { g with ok; fail })
    | Within w when pure w.of_ && pure w.at ->
        Option.map (fun in_ -> Ir.Within { w with in_ }) (go w.in_)
    | Join x ->
        let* body = go x.body in
        let* in_ = go x.in_ in
        Some (Ir.Join { x with body; in_ })
    | e when pure e -> Some (exit e)
    | _ -> None
  in
  if jumps j e then go e else None

(* The joins of [e] whose value is [e]'s. *)
let tail_joins e =
  let t = Hashtbl.create 4 in
  let rec go (e : Ir.t) =
    match e with
    | Let (_, _, x)
    | Mut (_, _, x)
    | Let_tuple (_, _, x)
    | Within { in_ = x; _ } ->
        go x
    | Seq l -> Option.iter go (List.nth_opt (List.rev l) 0)
    | If (_, a, b) | Guard { ok = a; fail = b; _ } ->
        go a;
        go b
    | Switch (_, cases, d) ->
        List.iter (fun (_, x) -> go x) cases;
        go d
    | Match (_, arms) -> List.iter (fun (_, _, x) -> go x) arms
    | Join j ->
        Hashtbl.replace t j.name ();
        go j.body
    | _ -> ()
  in
  go e;
  t
