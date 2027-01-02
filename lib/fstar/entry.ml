module Ir = Wire_gen.Ir

(* {1 Where a function opens its windows}

   What the binders of a function state of its parameters follows from
   where its body opens windows of its buffer: at a parameter, past the
   bindings before it, and under the test of a [bool] parameter. *)

(* The index of [u] among the parameters of [f], or [-1]. *)
let index (f : Ir.fn) (u : Ir.var) =
  let rec go i = function
    | [] -> -1
    | (_, (x : Ir.var)) :: r -> if x.id = u.id then i else go (i + 1) r
  in
  go 0 f.params

(* The variables [e] reads, a window through its length. *)
let read (e : Ir.t) : Ir.var list =
  let found = ref [] in
  let rec go (e : Ir.t) =
    (match e with Var x | Length x -> found := x :: !found | _ -> ());
    ignore
      (Ir.map
         (fun c ->
           go c;
           c)
         e)
  in
  go e;
  !found

let over_params (f : Ir.fn) e = List.for_all (fun x -> index f x >= 0) (read e)

let kept_reads : Ir.req -> Ir.var list = function
  | Nat e -> read e
  | Under (k, es) -> k :: List.concat_map read es
  | Bounded (x, _, _) -> [ x ]
  | _ -> []

(* The variables [e] assigns, in the order it first assigns them. *)
let sets (e : Ir.t) : Ir.var list =
  let found = ref [] in
  let mem (x : Ir.var) = List.exists (fun (y : Ir.var) -> y.id = x.id) in
  let rec go (e : Ir.t) =
    (match e with
    | Set (x, _) when not (mem x !found) -> found := x :: !found
    | _ -> ());
    ignore
      (Ir.map
         (fun c ->
           go c;
           c)
         e)
  in
  go e;
  List.rev !found

let kept (f : Ir.fn) =
  let set = sets f.body in
  List.filter_map
    (fun (r : Ir.req) ->
      let keep =
        match r with
        | Nat e -> not (over_params f e)
        | Bounded (x, _, _) -> index f x < 0
        | Under _ -> true
        | _ -> false
      in
      let reads = kept_reads r in
      let read (x : Ir.var) =
        List.exists (fun (y : Ir.var) -> y.id = x.id) reads
      in
      if keep then Some (r, List.filter read set) else None)
    f.requires

let holds reqs (v : Ir.var) =
  List.find_map
    (function Ir.Holds (w, n) when w.id = v.id -> Some n | _ -> None)
    reqs

(* The windows the body of [f] opens, past the bindings before them, at a
   parameter of [f] or at the start of one opened there: each with that
   parameter. *)
let opened (f : Ir.fn) =
  let param (v : Ir.var) =
    List.exists (fun (_, (u : Ir.var)) -> u.id = v.id) f.params
  in
  let rec go bufs acc : Ir.t -> _ = function
    | Within { win; of_ = Var w; at = Var p; in_; _ }
      when List.mem w.id bufs && param p ->
        go bufs ((win.id, p) :: acc) in_
    | Within { win; of_ = Var w; at = Int (_, 0L); in_; _ }
      when List.mem_assoc w.id acc ->
        go bufs ((win.id, List.assoc w.id acc) :: acc) in_
    | Let (v, Var u, b) when v.ty = Window && List.mem u.id bufs ->
        go (v.id :: bufs) acc b
    | Let (_, _, b) | Mut (_, _, b) -> go bufs acc b
    | _ -> acc
  in
  match
    List.find_map
      (fun (_, (v : Ir.var)) -> if v.ty = Window then Some v else None)
      f.params
  with
  | None -> []
  | Some b -> go [ b.id ] [] f.body

let opens_at_param f (w : Ir.var) = List.mem_assoc w.id (opened f)

(* The windows the body of [f] opens, as {!opened} does, only where the
   parameter of type [bool] it tests first holds: each with its parameter
   and that test. *)
let opened_under (f : Ir.fn) =
  match f.body with
  | If (Var k, body, _)
    when k.ty = Bool
         && List.exists (fun (_, (u : Ir.var)) -> u.id = k.id) f.params ->
      List.map (fun (w, p) -> (w, (p, k))) (opened { f with body })
  | _ -> []

(* The parameter at which the body of [f] opens a [Within] of its buffer,
   past the bindings before it, the bytes it knows there, and the parameter
   of type [bool] the body tests first where it opens it only where that
   holds: what the loop that calls [f] tested. *)
let guarded (f : Ir.fn) =
  let param (v : Ir.var) =
    List.exists (fun (_, (u : Ir.var)) -> u.id = v.id) f.params
  in
  let buffer =
    List.find_map
      (fun (_, (v : Ir.var)) -> if v.ty = Window then Some v else None)
      f.params
  in
  (* [bufs] are the buffer and its aliases, [at] the windows opened at a
     parameter, which a window at their start opens there too. *)
  let rec within bufs at guard : Ir.t -> _ = function
    | Within { of_ = Var w; at = Var p; known; _ }
      when List.mem w.id bufs && known > 0 && param p ->
        Some (p, known, guard)
    | Within { win; of_ = Var w; at = Var p; known = 0; in_ }
      when List.mem w.id bufs && param p ->
        within bufs ((win.id, p) :: at) guard in_
    | Within { of_ = Var w; at = Int (_, 0L); known; _ }
      when known > 0 && List.mem_assoc w.id at ->
        Some (List.assoc w.id at, known, guard)
    | Let (v, Var u, b) when v.ty = Window && List.mem u.id bufs ->
        within (v.id :: bufs) at guard b
    | Let (_, _, b) | Mut (_, _, b) -> within bufs at guard b
    | _ -> None
  in
  match buffer with
  | None -> None
  | Some b -> (
      match f.body with
      | If (Var k, body, _) when k.ty = Bool && param k ->
          within [ b.id ] [] (Some k) body
      | body -> within [ b.id ] [] None body)

let kept_on rs (ls : Ir.var list) =
  let index (v : Ir.var) =
    let rec go i = function
      | [] -> -1
      | (x : Ir.var) :: r -> if x.id = v.id then i else go (i + 1) r
    in
    go 0 ls
  in
  let last (_, ws) = List.fold_left (fun a x -> max a (index x)) (-1) ws in
  let on i r = if last r = i then Some (fst r) else None in
  List.mapi (fun i v -> (v, List.filter_map (on i) rs)) ls

let kept_by rs (vs : Ir.var list) =
  let mem (x : Ir.var) = List.exists (fun (y : Ir.var) -> y.id = x.id) vs in
  List.filter_map
    (fun (r, ws) ->
      match List.rev ws with w :: _ when mem w -> Some r | _ -> None)
    rs

(* The condition of terms all evaluated: each one's. *)
let strict conds =
  match List.filter_map Fun.id conds with
  | [] -> None
  | c :: cs -> Some (List.fold_left (fun a c -> Ir.And (a, c)) c cs)

let window rt validate ~safe args =
  Fmt.str "(%s (fun (b:P.buf) (o:P.int{o == 0}) -> %s%s b o) %s)" rt
    (if safe then validate ^ "_safe b o; " else "")
    validate (String.concat " " args)
