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
  | Each { body = a; _ } ->
      [ a ]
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
