(* What each value a walk binds holds in bytes of the buffer, read off its
   tree: a load is the bytes it reads ([be]), a shift or a mask of a load the
   bytes or the bits ([P.bits64]) it keeps. Each is a lemma Z3 proves on its
   own, for every position of the windows it reads, and applies where the
   value occurs. *)

module Ir = Wire_gen.Ir
open Code

type meaning =
  | Be of string * int  (** Big-endian bytes at a position. *)
  | Le of string * int  (** Little-endian bytes at a position. *)
  | Bits of Ir.rep * string * int * int
      (** Bits of a value of that rep, from the low one. *)
  | Shifted of meaning * int
      (** Bytes shifted up by that many bytes, which a [logor] joins to the
          bytes below them. *)

(* The position [k] bytes after [o], in one form: a literal, or a base
   and a literal. *)
let add_off o k =
  if k = 0 then o
  else
    match int_of_string_opt o with
    | Some n -> string_of_int (n + k)
    | None -> (
        match String.rindex_opt o ' ' with
        | Some i when i >= 2 && String.sub o (i - 2) 2 = " +" -> (
            match
              int_of_string_opt (String.sub o (i + 1) (String.length o - i - 1))
            with
            | Some n -> Fmt.str "%s + %d" (String.sub o 0 (i - 2)) (n + k)
            | None -> Fmt.str "%s + %d" o k)
        | _ -> Fmt.str "%s + %d" o k)

let at_text (w : win) at =
  if w.pos = "0" then string_of_int at else add_off w.pos at

(* Whether a load answers the unsigned value of its bytes. *)
let unsigned_load (width : Ir.width) (sign : Ir.sign) (into : Ir.rep) =
  match (width, sign, into) with
  | W64, _, Int -> false
  | W64, _, _ | _, Unsigned, _ | W32, Signed, I32 -> true
  | _ -> false

let pow2_minus_1 n =
  let rec go k =
    if k > 62 then None
    else if Int64.(sub (shift_left 1L k) 1L) = n then Some k
    else go (k + 1)
  in
  if Int64.compare n 0L > 0 then go 1 else None

(* [x] with a signed load that [bits] low bits of its value come from
   read as an unsigned one: a mask of no more bits than the load reads,
   alone or after a shift, keeps none of its sign, as the OxCaml walk
   reads a narrow field from a wider load. *)
let rec unsign ~bits (x : Ir.t) : Ir.t =
  match x with
  | Load ({ sign = Signed; width; _ } as l) when bits <= 8 * bytes_of width ->
      Load { l with sign = Unsigned }
  | Conv ({ e; _ } as c) -> Conv { c with e = unsign ~bits e }
  | Op (r, Shr, y, (Int (_, s) as k)) ->
      Op (r, Shr, unsign ~bits:(bits + Int64.to_int s) y, k)
  | x -> x

(* [x], each variable read as the value it was bound to. *)
let rec resolve env (x : Ir.t) =
  match x with
  | Var v -> (
      match Hashtbl.find_opt env.subst v.id with
      | Some y -> resolve env y
      | None -> x)
  | x -> x

(* The meaning of [e], each step from the bytes of a load to fewer of them,
   or of two runs of bytes to the one they make, named in [hints] as the
   lemma that takes it: Z3 then needs no split of a word into its bytes of
   its own. *)
let rec meaning ?(hints = ref []) env (e : Ir.t) =
  (* A byte is one in either order: its bits are those of [be]. *)
  let meaning env x =
    match meaning ~hints env x with
    | Some (Le (o, 1)) -> Some (Be (o, 1))
    | m -> m
  in
  let hint lemma o n k =
    hints :=
      Fmt.str "WireGen.Defs.%s %s (%s) %d %d" lemma env.buf o n k :: !hints
  in
  let join lemma o n m =
    hints :=
      Fmt.str "WireGen.Ints.%s %s (%s) (%s) %d %d" lemma env.buf o (add_off o n)
        n m
      :: !hints
  in
  match e with
  | Load { win; at; width; endian; sign; into }
    when unsigned_load width sign into -> (
      let o = at_text (window env win) at in
      match endian with
      | Big -> Some (Be (o, bytes_of width))
      | Little -> Some (Le (o, bytes_of width)))
  | Var v -> Option.bind (Hashtbl.find_opt env.subst v.id) (meaning env)
  | Conv { from = Int; into = I64 | U64; e; _ } -> meaning env e
  | Conv { from = I64 | U64; into = Int; e; _ } -> (
      (* [to_int] keeps a pattern below 2^62 as it is. *)
      match meaning env e with
      | Some (Be (_, n) | Le (_, n)) as m when n <= 7 -> m
      | Some (Bits (_, _, _, w)) as m when w <= 62 -> m
      | _ -> None)
  (* A cut of an [int] is one of its pattern: the loads an [int] cut holds
     are unsigned and narrower than 63 bits, so no sign comes in. *)
  | Op (((I64 | U64 | Int) as r), Shr, x, Int (_, s)) -> (
      let s = Int64.to_int s in
      match meaning env x with
      | Some (Be (o, n)) when s mod 8 = 0 && s / 8 < n ->
          hint "be_high" o n (s / 8);
          Some (Be (o, n - (s / 8)))
      | Some (Be (_, n)) when s < 8 * n ->
          Some (Bits (r, term env ~tail:false x, s, (8 * n) - s))
      | Some (Le (o, n)) when s mod 8 = 0 && s / 8 < n ->
          hint "le_high" o n (s / 8);
          Some (Le (add_off o (s / 8), n - (s / 8)))
      | _ -> None)
  | Op ((I64 | U64), Shl, x, Int (_, s)) when Int64.rem s 8L = 0L -> (
      match meaning env x with
      | Some ((Be _ | Le _) as m) -> Some (Shifted (m, Int64.to_int s / 8))
      | _ -> None)
  | Op ((I64 | U64), Or, a, b) -> (
      (* The bytes [hi] shifted past those of [lo]: big-endian where [hi]
         lies before [lo], little-endian where after. *)
      let as_be = function
        | Be (o, n) | Le (o, (1 as n)) -> Some (o, n)
        | _ -> None
      in
      let as_le = function
        | Le (o, n) | Be (o, (1 as n)) -> Some (o, n)
        | _ -> None
      in
      let joined hi k lo =
        match (as_be hi, as_be lo, as_le lo, as_le hi) with
        | Some (o, n), Some (o', k'), _, _ when k = k' && o' = add_off o n ->
            join "be_join" o n k;
            Some (Be (o, n + k))
        | _, _, Some (o, n), Some (o', m) when k = n && o' = add_off o n ->
            join "le_join" o n m;
            Some (Le (o, n + m))
        | _ -> None
      in
      match (meaning env a, meaning env b) with
      | Some (Shifted (hi, k)), Some lo | Some lo, Some (Shifted (hi, k)) ->
          joined hi k lo
      | _ -> None)
  | Op (((I64 | U64 | Int) as r), And, x, Int (_, m)) -> (
      match pow2_minus_1 m with
      | None -> None
      | Some k -> (
          (* An [int] cut of a signed 32-bit load: the mask drops the sign
             its [int] carries. *)
          (match (r, resolve env x) with
          | Int, Load ({ width = W32; sign = Signed; into = Int; _ } as l)
            when k <= 32 ->
              hints :=
                Fmt.str "WireGen.OCaml.land_int32_low (%s) %d %Ld"
                  (term env ~tail:false (Load { l with into = I32 }))
                  k m
                :: !hints
          | _ -> ());
          let x = unsign ~bits:k x in
          match (x, meaning env x) with
          | _, Some (Be (o, n)) when k mod 8 = 0 && k / 8 < n ->
              hint "be_low" o n (k / 8);
              Some (Be (add_off o (n - (k / 8)), k / 8))
          | _, Some (Be (_, n)) when k mod 8 = 0 && k / 8 >= n -> meaning env x
          | _, Some (Be _) -> Some (Bits (r, term env ~tail:false x, 0, k))
          | _, Some (Le (o, n)) when k mod 8 = 0 && k / 8 <= n ->
              if k / 8 < n then hint "le_low" o n (k / 8);
              Some (Le (o, k / 8))
          | Op ((I64 | U64 | Int), Shr, y, Int (_, s)), _ -> (
              match meaning env y with
              | Some (Be _) ->
                  Some (Bits (r, term env ~tail:false y, Int64.to_int s, k))
              | _ -> None)
          | _ -> None))
  | _ -> None

let rec meaning_text env = function
  | Be (o, n) | Le (o, (1 as n)) -> Fmt.str "be %s (%s) %d" env.buf o n
  | Le (o, n) -> Fmt.str "le %s (%s) %d" env.buf o n
  | Bits (Int, x, lo, w) -> Fmt.str "P.bits %s %d %d" x lo w
  | Bits (_, x, lo, w) -> Fmt.str "P.bits64 %s %d %d" x lo w
  | Shifted (m, k) -> Fmt.str "(%s * %d)" (meaning_text env m) (1 lsl (8 * k))

(* The loads of [e], each value it reads in place of its variable: the
   window, the constant and the bytes. *)
let rec loads env acc (e : Ir.t) =
  match e with
  | Load { win; at; width; _ } -> (win, at, bytes_of width) :: acc
  | Var v -> (
      match Hashtbl.find_opt env.subst v.id with
      | Some x -> loads env acc x
      | None -> acc)
  | Op (_, _, a, b) -> loads env (loads env acc a) b
  | Conv { e; _ } | Wrap (_, e) | Unwrap (_, e) -> loads env acc e
  | _ -> acc

type fact = {
  about : string;
  holds : string;
  roots : (string * string) list;
  requires : string list;
  hints : string list;  (** The lemmas that split its word, in order. *)
}

(* What the loads [ls] of a fact require: that each lies in the buffer. *)
let in_buffer env ls =
  List.sort_uniq compare
    (List.concat_map
       (fun ((w : Ir.var), at, n) ->
         let a = at_text (window env w) at in
         [ Fmt.str "0 <= %s" a; Fmt.str "%s + %d <= P.length %s" a n env.buf ])
       ls)

(* The fact of [x], the windows it reads named [o0], [o1], ... in the
   order it reads them, so that two walks state one fact once. *)
let fact env (x : Ir.t) =
  let ls = List.rev (loads env [] x) in
  let wins =
    List.fold_left
      (fun acc ((w : Ir.var), _, _) ->
        if (window env w).pos = "0" || List.mem_assoc w.id acc then acc
        else (w.id, Fmt.str "o%d" (List.length acc)) :: acc)
      [] ls
  in
  let saved = env.wins in
  env.wins <-
    List.map
      (fun (id, (w : win)) ->
        match List.assoc_opt id wins with
        | Some o -> (id, { w with pos = o })
        | None -> (id, w))
      env.wins;
  let hints = ref [] in
  let result =
    Option.map
      (fun m ->
        (* A byte read little-endian is stated as the big-endian one. *)
        (match m with
        | Le (o, 1) ->
            hints :=
              Fmt.str "WireGen.Runtime.le_be_one %s (%s)" env.buf o :: !hints
        | _ -> ());
        let about = term env ~tail:false x in
        let roots = List.rev_map (fun (_, o) -> (o, pos_ty env)) wins in
        {
          about;
          holds = meaning_text env m;
          roots;
          requires = in_buffer env ls;
          hints =
            List.fold_left
              (fun acc h -> if List.mem h acc then acc else acc @ [ h ])
              [] (List.rev !hints);
        })
      (meaning ~hints env x)
  in
  env.wins <- saved;
  result

(* The arguments of a call to [callee], by its parameters. *)
let call_args (callee : Ir.fn) args =
  let pos = ref (List.filter (fun ((l : Ir.label), _) -> l = Pos) args) in
  List.filter_map
    (fun ((l : Ir.label), (p : Ir.var)) ->
      match l with
      | Pos -> (
          match !pos with
          | (_, a) :: rest ->
              pos := rest;
              Some (p, a)
          | [] -> None)
      | Lab n | Opt n ->
          List.find_map
            (fun ((l' : Ir.label), a) ->
              match l' with
              | (Lab m | Opt m) when m = n -> Some (p, a)
              | _ -> None)
            args)
    callee.params

(* Each parameter of [callee] read as its argument in a call: a window as
   the caller's, a value as its term. *)
let bind_args env (callee : Ir.fn) args =
  List.iter
    (fun ((p : Ir.var), (a : Ir.t)) ->
      match (p.ty, a) with
      | Window, Var w -> (
          match List.assoc_opt w.id env.wins with
          | Some win -> env.wins <- (p.id, win) :: env.wins
          | None -> ())
      | Window, _ -> ()
      | _ -> Hashtbl.replace env.subst p.id a)
    (call_args callee args)

(* The window [win] at [at] of [of_], where a callee binds it and printing
   the caller does not: a fact names its position anew, so only its rep
   counts. *)
let bind_inner env (win : Ir.var) (of_ : Ir.t) at =
  match of_ with
  | Var o
    when List.mem_assoc o.id env.wins && not (List.mem_assoc win.id env.wins) ->
      let _, rep = pos_of (window env o) at "_" in
      env.wins <- (win.id, { pos = win.name; extent = None; rep }) :: env.wins
  | _ -> ()

(* The window [v], another name of [w], where a callee binds it. *)
let bind_alias env (v : Ir.var) (w : Ir.var) =
  if List.mem_assoc w.id env.wins && not (List.mem_assoc v.id env.wins) then
    env.wins <- (v.id, window env w) :: env.wins

(* The facts of the values handed to the visitor in [args], cut where they
   are handed and so bound to no variable: each is stated of its term, and
   of each operation in it, which no variable names either: the byte a
   mask keeps of a shifted load is the shift's fact. *)
let arg_facts fact args =
  let rec ops acc (x : Ir.t) =
    match x with
    | Op (_, _, a, b) -> ops (ops (x :: acc) a) b
    | Conv { e; _ } | Wrap (_, e) -> ops acc e
    | _ -> acc
  in
  List.concat_map
    (fun (_, (a : Ir.t)) -> List.filter_map fact (List.rev (ops [] a)))
    args

(* The facts of the values [body] binds, and of those the functions it
   calls bind, each parameter read as its argument: the proof of a walk
   cut into functions unfolds them. *)
let of_body env (body : Ir.t) =
  let out = ref [] in
  let visiting = ref [] in
  let fact env x = try fact env x with Refused _ -> None in
  let inner = bind_inner env in
  let rec go (e : Ir.t) =
    match e with
    | Let (v, x, b) when v.ty <> Window ->
        Option.iter
          (fun f ->
            out := f :: !out;
            Hashtbl.replace env.subst v.id x)
          (fact env x);
        go b
    | Call (g, args) when not (List.mem g !visiting) -> (
        match Hashtbl.find_opt env.fns g with
        | Some callee ->
            visiting := g :: !visiting;
            bind_args env callee args;
            go callee.body;
            visiting := List.tl !visiting
        | None -> ())
    | Let (v, Var w, b) when v.ty = Window ->
        bind_alias env v w;
        go b
    | Let (_, _, b) | Mut (_, _, b) | Let_tuple (_, _, b) -> go b
    | Within { win; of_; at; in_; _ } ->
        inner win of_ at;
        go in_
    | Guard { win; of_; at; ok; fail; _ } ->
        inner win of_ at;
        go ok;
        go fail
    | If (_, a, b) ->
        go a;
        go b
    | Seq es -> List.iter go es
    | Switch (_, cases, d) ->
        List.iter (fun (_, c) -> go c) cases;
        go d
    | Join { body; in_; _ } ->
        go body;
        go in_
    | Apply (_, args) -> out := arg_facts (fact env) args @ !out
    | _ -> ()
  in
  go body;
  Hashtbl.reset env.subst;
  List.sort_uniq compare !out

let pp_facts ppf facts =
  Fmt.pf ppf
    "(* What each value of the walk holds, in bytes of the buffer, read off@\n\
    \   its tree: Z3 proves each on its own, from the rules alone (no fuel)@\n\
    \   and in linear arithmetic (its offsets and masks are constants). *)@\n\
     #push-options \"--z3rlimit 50 --fuel 0 --ifuel 0 --z3smtopt '(set-option \
     :smt.arith.nl false)'\"@\n";
  List.iteri
    (fun i f ->
      Fmt.pf ppf "let fact%d (buf:P.buf) %s@\n  : Lemma (requires %s)@\n" i
        (String.concat " "
           (List.map (fun (x, t) -> Fmt.str "(%s:%s)" x t) f.roots))
        (if f.requires = [] then "True" else String.concat " /\\ " f.requires);
      Fmt.pf ppf "    (ensures (%s == %s))@\n    [SMTPat (%s)]@\n" f.about
        f.holds f.about;
      Fmt.pf ppf "  = WireGen.Tables.tables64 ()%s@\n@\n"
        (String.concat "" (List.map (fun h -> ";\n    " ^ h) f.hints)))
    facts;
  Fmt.pf ppf "#pop-options@\n@\n"

(* The facts of [f]'s body, its parameters bound as F* binds them. *)
let fn_facts ~ox sc (f : Ir.fn) =
  let env = env ~ox sc in
  ignore (binders env f);
  (* Bind the variables of the body as the printer does. *)
  ignore (body env f);
  of_body env f.body
