module Ir = Wire_gen.Ir
open Code

let header_of f bs ret =
  match bs with
  | [] -> Fmt.str "let %s : %s =" (ident f) ret
  | bs -> Fmt.str "let %s %s : %s =" (ident f) (String.concat " " bs) ret

(* The buffer a function takes: its first window, or the buffer of its first
   view, which the body then binds once as [buf]. *)
let view_buffer env (f : Ir.fn) =
  if List.exists (fun (_, (v : Ir.var)) -> v.ty = Window) f.params then None
  else
    List.find_map
      (fun (_, (v : Ir.var)) ->
        match v.ty with
        | Named n -> (
            match records env n with
            | Some fields ->
                List.find_map
                  (fun (fld, (t : Ir.ty)) ->
                    if t = Window then
                      Fmt.kstr Option.some "(%s).%s" (name env v) (ident fld)
                    else None)
                  fields
            | None -> None)
        | _ -> None)
      f.params

let root_view env (f : Ir.fn) =
  match view_buffer env f with
  | None -> ""
  | Some src ->
      let n = bind env (Ir.var "buf" Window) in
      env.buf <- n;
      env.rooted <- true;
      env.view_src <- Some src;
      env.buf0 <- src;
      Fmt.str "let %s = %s in\n" n src

(* [ret], the type of what [f] answers, refined with what [f] ensures of the
   integer it answers or of the integer of its [Ok]. *)
let ensured env (f : Ir.fn) ret =
  match
    List.filter_map
      (function Ir.Ensures (lo, hi) -> Some (lo, hi) | _ -> None)
      f.requires
  with
  | [] -> ret
  | ranges -> (
      let r = fresh env "answer" and q = fresh env "end" in
      let within (lo, hi) =
        Fmt.str "%s <= %s /\\ %s <= %s" (term env ~tail:false lo) q q
          (term env ~tail:false hi)
      in
      let ranges = String.concat " /\\ " (List.map within ranges) in
      match f.ret with
      | Rep _ -> Fmt.str "(%s:%s{%s})" q ret ranges
      | _ ->
          Fmt.str "(%s:%s{(match %s with %s %s -> %s | _ -> True)})" r ret r
            (rt env "Ok") q ranges)

(* [f] as F*: a function that writes its buffer answers the bytes it leaves,
   of the same length; one that may raise Invalid_argument is [Pure] and
   requires [<f>_pre], defined before it, under which it does not. *)
(* [f]'s body as F*: a writer's is the state of its buffer after it. *)
let body env (f : Ir.fn) =
  if writes env f then state env [ buffer_var ] f.body
  else term env ~tail:true f.body

let callees (f : Ir.fn) =
  let rec go acc (e : Ir.t) =
    let acc =
      match e with
      | Call (g, _) when not (List.mem g acc) -> g :: acc
      | _ -> acc
    in
    List.fold_left go acc (children e)
  in
  List.rev (go [] f.body)

(* The parameters of [g], bound apart from the function being printed. *)
let binders_of ~ox sc g = binders (env ~ox sc) g

(* What a function that calls a loop with a visitor that stops requires of
   the visitor, where its caller passes no [invalid]: the laws of [stopped],
   and that the accumulator it starts from is not stopped. *)
let stop_laws env (f : Ir.fn) =
  let param test =
    List.find_map
      (fun (_, (v : Ir.var)) -> if test v.ty then Some (name env v) else None)
      f.params
  in
  let init =
    Option.value ~default:state_name
      (param (function Ir.Poly _ -> true | _ -> false))
  in
  let laws = Fmt.str "laws stopped /\\ not (stopped %s)" init in
  match param (function Ir.Option (Fun _) -> true | _ -> false) with
  | Some invalid -> Fmt.str "(None? %s ==> %s)" invalid laws
  | None -> laws

(* Whether [f], with no accumulator, calls a function taking [stopped]: it
   then takes the state the effects of its own function act on. *)
let stateful sc (f : Ir.fn) =
  List.exists (Hashtbl.mem sc.sexits) (callees f)
  && not
       (List.exists
          (fun (_, (v : Ir.var)) ->
            match v.ty with Poly _ -> true | _ -> false)
          f.params)

let with_state ~stateful env bs =
  if stateful then (
    Hashtbl.replace env.used state_name ();
    bs @ [ Fmt.str "(%s:S.t)" state_name ])
  else bs

(* A local named after a function the body calls would hide it. *)
let scoped ~ox sc (f : Ir.fn) =
  let env = env ~ox sc in
  env.sub <- Hashtbl.find_opt sc.sowners f.name;
  List.iter (fun g -> Hashtbl.replace env.used (ident g) ()) (callees f);
  env

(* [<f>_pre], the condition under which [f] raises no Invalid_argument, and
   its call on the parameters of [f]. *)
let pre ~ox ~stateful sc (f : Ir.fn) =
  let env = scoped ~ox sc f in
  let bs = with_state ~stateful env (binders env f) in
  match safe env f.body with
  | None -> None
  | Some cond ->
      let root = root_view env f in
      let args =
        List.filter_map
          (fun (_, (v : Ir.var)) ->
            if is_fun v then None else Some (name env v))
          f.params
        @ if stateful then [ state_name ] else []
      in
      let text = root ^ term env ~tail:false cond in
      Hashtbl.replace sc.sfns (f.name ^ "_pre")
        { f with name = f.name ^ "_pre"; ret = Bool; body = cond };
      Some
        ( Fmt.str "%s\n%s\n" (header_of (f.name ^ "_pre") bs "bool") text,
          Fmt.str "%s_pre %s" (ident f.name) (String.concat " " args) )

(* The binders and the precondition of [f], with [stopped] and its laws
   where [f] calls a loop with a visitor that stops. *)
let with_stopped env sc (f : Ir.fn) bs requires =
  if env.stops then (
    Hashtbl.replace sc.sexits f.name ();
    let laws = stop_laws env f in
    ( "(stopped:S.t -> bool)" :: bs,
      Some
        (match requires with
        | None -> laws
        | Some call -> Fmt.str "%s /\\ %s" call laws) ))
  else (bs, requires)

let print_fn ~ox sc (f : Ir.fn) =
  let stateful = stateful sc f in
  let pre = pre ~ox ~stateful sc f in
  let env = scoped ~ox sc f in
  env.measures <- measures f;
  env.kept <- Entry.kept f;
  let spec = Slots.of_fn ~ox ~binders:(binders_of ~ox sc) sc.sfns f in
  env.spec <- spec;
  let bs = with_state ~stateful env (binders env f) in
  let root = root_view env f in
  let writes = writes env f in
  let ret =
    if writes then (
      if f.ret <> Unit then Refusal.refuse Store_answers;
      Fmt.str "(b:P.buf{P.length b == P.length %s})" env.buf0)
    else ensured env f (ty env f.ret)
  in
  env.ret <- ret;
  let body = body env f in
  let bs, requires = with_stopped env sc f bs (Option.map snd pre) in
  let ret = Slots.answer spec ~pre:requires ret in
  let pre_text = match pre with None -> "" | Some (t, _) -> t ^ "\n" in
  let text = Fmt.str "%s\n%s%s\n" (header_of f.name bs ret) root body in
  (* A writer's precondition is that the check it makes of what it wrote
     passes, so the body of that walk is in the context of each query of
     the writer, and an overflow of the value it packs takes Z3 past its
     default limit. *)
  let text =
    if writes && Option.is_some pre then
      Fmt.str "#push-options \"--z3rlimit 20\"\n%s#pop-options\n" text
    else text
  in
  Slots.text spec ~pre:pre_text text
