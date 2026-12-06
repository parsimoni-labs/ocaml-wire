module Ir = Wire_gen.Ir
module Target = Wire_gen.Target
open Code

(* {1 The proof's modules} *)

type kind = Stock | Ox

let step_name = function Stock -> "Step" | Ox -> "OxStep"
let step_proof_name k = step_name k ^ "Proof"
let scanner_name = function Stock -> "scanner" | Ox -> "OxCaml scanner"

let frame_name k ~index =
  (match k with Stock -> "" | Ox -> "Ox")
  ^ if index then "Index" else "Frames"

let header = Flat.header

let fns_of (m : Ir.modl) =
  List.filter_map (function Ir.Fn f -> Some f | _ -> None) m.items

(* {2 Submodules} An F* module holds no submodule: a function of the
   submodule of a record a field holds is printed in the module, as
   [inner__refused] for [Inner.refused], where none of its types is one the
   submodule defines (which the module would read as its own). Its calls
   into the submodule, and the module's, call it by that name. *)

let sub_fn sub f = String.uncapitalize_ascii sub ^ "__" ^ f

let rec mentions names (t : Ir.ty) =
  match t with
  | Named n -> List.mem n names
  | Array t | Ref t | Option t | List t -> mentions names t
  | Tuple ts -> List.exists (mentions names) ts
  | Result (a, b) -> mentions names a || mentions names b
  | Fun (ps, r) ->
      List.exists (fun (_, t) -> mentions names t) ps || mentions names r
  | _ -> false

let rec exists_node p (e : Ir.t) =
  p e
  ||
  let found = ref false in
  ignore
    (Ir.map
       (fun c ->
         if (not !found) && exists_node p c then found := true;
         c)
       e);
  !found

let rec rename_calls rn (e : Ir.t) : Ir.t =
  match e with
  | Call (g, args) ->
      let g = Option.value ~default:g (rn g) in
      Call (g, List.map (fun (l, a) -> (l, rename_calls rn a)) args)
  | e -> Ir.map (rename_calls rn) e

(* The functions of the submodule [n] F* can print, by their names in
   the module: none of their types is one the submodule defines. *)
let sub_items n items =
  let types =
    List.filter_map
      (function
        | Ir.Record { name; _ } | Type { name; _ } | Variant { name; _ } ->
            Some name
        | _ -> None)
      items
  in
  let own =
    List.filter_map
      (function Ir.Fn (f : Ir.fn) -> Some f.name | _ -> None)
      items
  in
  let local g = if List.mem g own then Some (sub_fn n g) else None in
  let printable (f : Ir.fn) =
    (not (mentions types f.ret))
    && List.for_all
         (fun (_, (v : Ir.var)) -> not (mentions types v.ty))
         f.params
    && not
         (exists_node
            (function
              | Ir.Var v | Let (v, _, _) | Mut (v, _, _) -> mentions types v.ty
              | Make (c, _) -> List.mem c types
              | _ -> false)
            f.body)
  in
  List.filter_map
    (function
      | Ir.Fn f when printable f ->
          Some
            (Ir.Fn
               {
                 f with
                 name = sub_fn n f.name;
                 body = rename_calls local f.body;
               })
      | _ -> None)
    items

(* The name in the module of [Sub.f], a function of one of [subs]. *)
let qualified subs g =
  match String.index_opt g '.' with
  | None -> None
  | Some i ->
      let n = String.sub g 0 i in
      let f = String.sub g (i + 1) (String.length g - i - 1) in
      List.find_map
        (fun (n', items) ->
          if
            n' = n
            && List.exists
                 (function Ir.Fn (x : Ir.fn) -> x.name = f | _ -> false)
                 items
          then Some (sub_fn n f)
          else None)
        subs

(* [m] with the functions of its submodules F* can print among its own. *)
let flatten (m : Ir.modl) =
  let subs =
    List.filter_map
      (function Ir.Sub (n, items) -> Some (n, items) | _ -> None)
      m.items
  in
  let items =
    List.concat_map
      (function
        | Ir.Sub (n, items) as sub -> sub_items n items @ [ sub ]
        | Ir.Fn f ->
            [ Ir.Fn { f with body = rename_calls (qualified subs) f.body } ]
        | item -> [ item ])
      m.items
  in
  { m with items }

let fn_named m name =
  List.find_opt (fun (f : Ir.fn) -> f.name = name) (fns_of m)

(* The fold with a visitor and its walk of a window, [<fold>_within]. *)
let fold_of (m : Ir.modl) =
  List.find_map
    (fun (f : Ir.fn) ->
      if List.exists (fun (_, v) -> is_fun v) f.params then
        Option.map (fun w -> (f, w)) (fn_named m (f.name ^ "_within"))
      else None)
    (fns_of m)

let ends_with ~suffix s = String.ends_with ~suffix s

let frames_of m =
  List.find_opt
    (fun (f : Ir.fn) -> ends_with ~suffix:"_frames_record" f.name)
    (fns_of m)

let index_of m =
  List.find_opt
    (fun (f : Ir.fn) -> ends_with ~suffix:"_index_record" f.name)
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
            | Option (Rep Int | Carrier (U8 | U16 | U32 | U63 | S8 | S16 | S32))
              ->
                `Opt
            | _ ->
                fail_unsupported "the output %s of %s: not an integer or a bool"
                  name fold.name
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
      | `Int | `Int64 -> Int);
  }

let visitor_module ~codec outs =
  let ty = function
    | `Bool -> "bool"
    | `Int -> "P.int"
    | `Int64 | `Wide -> "P.int64"
    | `Opt -> "option P.int"
  in
  let valid =
    match outs with
    | [] -> "t -> unit -> t"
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
    | [] -> ("()", "()")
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
     let visit (init:S.t) %s : S.t = S.valid init %s@\n\
     @\n"
    params args

(* {2 Facts}

   What each value a walk binds holds in bytes of the buffer, read off its
   tree: a load is the bytes it reads ([be]), a shift or a mask of a load the
   bytes or the bits ([P.bits64]) it keeps. Each is a lemma Z3 proves on its
   own, for every position of the windows it reads, and applies where the
   value occurs. *)

type meaning =
  | Be of string * int  (** Big-endian bytes at a position. *)
  | Le of string * int  (** Little-endian bytes at a position. *)
  | Bits of string * int * int  (** Bits of a value, from the low one. *)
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
  | Op ((I64 | U64), Shr, x, Int (_, s)) -> (
      let s = Int64.to_int s in
      match meaning env x with
      | Some (Be (o, n)) when s mod 8 = 0 && s / 8 < n ->
          hint "be_high" o n (s / 8);
          Some (Be (o, n - (s / 8)))
      | Some (Be (_, n)) when s < 8 * n ->
          Some (Bits (term env ~tail:false x, s, (8 * n) - s))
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
  | Op ((I64 | U64), And, x, Int (_, m)) -> (
      match pow2_minus_1 m with
      | None -> None
      | Some k -> (
          let x = unsign ~bits:k x in
          match (x, meaning env x) with
          | _, Some (Be (o, n)) when k mod 8 = 0 && k / 8 < n ->
              hint "be_low" o n (k / 8);
              Some (Be (add_off o (n - (k / 8)), k / 8))
          | _, Some (Be (_, n)) when k mod 8 = 0 && k / 8 >= n -> meaning env x
          | _, Some (Be _) -> Some (Bits (term env ~tail:false x, 0, k))
          | _, Some (Le (o, n)) when k mod 8 = 0 && k / 8 <= n ->
              if k / 8 < n then hint "le_low" o n (k / 8);
              Some (Le (o, k / 8))
          | Op ((I64 | U64), Shr, y, Int (_, s)), _ -> (
              match meaning env y with
              | Some (Be _) ->
                  Some (Bits (term env ~tail:false y, Int64.to_int s, k))
              | _ -> None)
          | _ -> None))
  | _ -> None

let rec meaning_text env = function
  | Be (o, n) | Le (o, (1 as n)) -> Fmt.str "be %s (%s) %d" env.buf o n
  | Le (o, n) -> Fmt.str "le %s (%s) %d" env.buf o n
  | Bits (x, lo, w) -> Fmt.str "P.bits64 %s %d %d" x lo w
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
        let about = term env ~tail:false x in
        let requires =
          List.sort_uniq compare
            (List.concat_map
               (fun ((w : Ir.var), at, n) ->
                 let a = at_text (window env w) at in
                 [
                   Fmt.str "0 <= %s" a;
                   Fmt.str "%s + %d <= P.length %s" a n env.buf;
                 ])
               ls)
        in
        let roots = List.rev_map (fun (_, o) -> (o, pos_ty env)) wins in
        {
          about;
          holds = meaning_text env m;
          roots;
          requires;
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

(* The facts of the values [body] binds, and of those the functions it
   calls bind, each parameter read as its argument: the proof of a walk
   cut into functions unfolds them. *)
let facts env (body : Ir.t) =
  let out = ref [] in
  let visiting = ref [] in
  let fact env x = try fact env x with Refused _ -> None in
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
    | Let (_, _, b)
    | Mut (_, _, b)
    | Let_tuple (_, _, b)
    | Within { in_ = b; _ } ->
        go b
    | Guard { ok; fail; _ } ->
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
  ignore (term env ~tail:true f.body);
  facts env f.body

(* {2 Modules} *)

let module_text ~codec ~m ~what ~visitor ~runtime items =
  Fmt.str "%a%s"
    (fun ppf () ->
      header ppf ~codec ~m what;
      Fmt.pf ppf "module P = WireGen.OCaml@\n";
      if runtime then Fmt.pf ppf "module R = WireGen.Runtime@\n";
      if visitor then Fmt.pf ppf "module S = %s.Visitor@\n" codec;
      (* A query in a Z3 that answered the queries before it searches
         differently, and may time out where a fresh one does not (IPv4's
         write, after its reads). *)
      Fmt.pf ppf
        "@\n\
         (* Each query to a fresh Z3, whose answer does not depend on the \
         queries before it. *)@\n\
         #set-options \"--z3refresh\"@\n\
         @\n")
    ()
    (String.concat "\n" (List.filter (fun s -> s <> "") items))

(* Each item of [m] the F* model covers, in order, and those it leaves out
   with the node it has no model for. A function the fold or a walk of a
   frame calls must be covered. *)
let step_items ~ox ~skip (m : Ir.modl) =
  let sc = scope () in
  let printed = ref [] and refused = ref [] in
  List.iter
    (fun (item : Ir.item) ->
      match item with
      | Fn f when List.mem f.name skip -> ()
      | Fn f -> (
          match print_fn ~ox sc f with
          | text ->
              Hashtbl.replace sc.sfns f.name f;
              printed := (f.name, text) :: !printed
          | exception Refused why -> refused := (f.name, why) :: !refused)
      | Rec fs ->
          List.iter
            (fun (f : Ir.fn) ->
              refused := (f.name, Refusal.message Rec) :: !refused)
            fs
      | Type { name; def; _ } -> (
          let env = env ~ox sc in
          match ty env def with
          | t ->
              Hashtbl.replace sc.stypes name [];
              printed :=
                (name, Fmt.str "type %s = %s\n" (ident name) t) :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Record { name; fields; _ } -> (
          let env = env ~ox sc in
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
                  Fmt.str "type %s = { %s }\n" (ident name)
                    (String.concat "; " fs) )
                :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Variant { name; _ } ->
          refused := (name, Refusal.message Variant) :: !refused
      | Sub (name, _) -> refused := (name, Refusal.message Sub) :: !refused)
    m.items;
  (sc, List.rev !printed, List.rev !refused)

let refusals_comment refused =
  match refused with
  | [] -> ""
  | rs ->
      Fmt.str "(* Not modelled in F*, so not proved:\n%s *)\n"
        (String.concat "\n"
           (List.map (fun (n, why) -> Fmt.str "   - %s: %s" n why) rs))

(* The statement of the fold's walks, as [Fstar_module] states it. *)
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
  fold : Ir.fn;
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

let step_of ~codec ~kind sc (fold : Ir.fn) (within : Ir.fn) =
  match (param_names fold, param_names within) with
  | [ _; _; _; _ ], [ buf; length; off; len; init ] ->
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
        fold.name within.name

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
    \           %s)\n\n\
     val %s_is_3d (%s:P.buf) (%s %s:P.int) (%s:S.t)\n\
    \  : Lemma (%s %s %s %s %s ==\n\
    \           %s)\n"
    st.within.name buf st.wlength
    (if ox then "P.int64" else "P.int")
    st.wlength (length_of ~ox buf) off len init st.within.name buf st.wlength
    off len init statement st.fold.name buf off len init st.fold.name buf off
    len init statement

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

let step_impl st =
  let ox = st.kind = Ox in
  let buf, off, len, init = st.args in
  let step = step_name st.kind in
  let unfold =
    String.concat "; "
      (List.map
         (fun n -> Fmt.str "`%%%s.%s.%s" st.codec step n)
         (st.within.name :: callees st.within)
      @ [ Fmt.str "`%%%s.Flat.flat" st.codec; "`%visit" ])
  in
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
        \         (Seq.slice %s %s (%s + %s))@\n\
         @\n\
         let %s_is_3d %s %s %s %s =@\n\
        \  %s@\n"
        buf off len init call flat call flat unfold st.within.name buf
        st.wlength off len init buf off len init off len off len buf init init
        buf off off len st.fold.name buf off len init lemma)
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
  let skip =
    List.filter_map
      (Option.map (fun (f : Ir.fn) -> f.name))
      [ frames_of m; index_of m ]
  in
  let sc, printed, refused = step_items ~ox ~skip m in
  let st = step_of ~codec ~kind sc fold within in
  let needed = (fold.name :: within.name :: callees fold) @ callees within in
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

(* The walk of a frame of a loop, [step_frames_record] or
   [step_index_record], typed with what the loop ensures: its binders and
   the frame's length, [stop] where it reads it, [stride] otherwise. *)
type frame = {
  fcodec : string;
  walk : string;
  what : string;
  fn : Ir.fn;
  binders : string;
  call : string;
  args : string;
  slice : string;
  current : string;
  need : int;  (** The bytes the loop knows the frame holds. *)
  facts : fact list;
  cuts : Ir.fn list;
      (** The functions of the scanner the walk calls, each after those it
          calls: the pieces of a walk cut into functions. *)
  fruntime : bool;  (** The walk calls [WireGen.Runtime]. *)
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

let param_of (f : Ir.fn) what pick =
  match List.find_map (fun (_, v) -> pick v) f.params with
  | Some x -> x
  | None -> fail_unsupported "%s: no %s" f.name what

let frame_of ~codec ~kind ~index sc (f : Ir.fn) =
  let ox = kind = Ox in
  let env = env ~ox sc in
  let bs = binders env f in
  let names = param_names f in
  let base, need =
    match entry f with
    | Some (p, known) -> (ident p.name, known)
    | None ->
        param_of f "window it holds bytes of" (fun (v : Ir.var) ->
            match (v.ty, holds f.requires v) with
            | Window, Some n -> Some (ident v.name, n)
            | _ -> None)
  in
  let current =
    param_of f "accumulator" (fun (v : Ir.var) ->
        match v.ty with Poly _ -> Some (ident v.name) | _ -> None)
  in
  let stop =
    List.find_map
      (function Ir.Spans (_, s) -> Some (ident s.name) | _ -> None)
      f.requires
  in
  let buf = List.hd names in
  (* The walk takes the stride where the loop names it: its binder is then
     the one the theorem refines, after the base it bounds. *)
  let bs, names_in_order =
    match List.find_index (String.equal "stride") names with
    | Some i when stop = None ->
        let drop l = List.filteri (fun j _ -> j <> i) l in
        (drop bs, drop names)
    | _ -> (bs, names)
  in
  let stride =
    match stop with
    | Some _ -> []
    | None ->
        [
          Fmt.str "(stride:%s{%d <= stride /\\ %s + stride <= P.length %s})"
            (pos_ty env) need base buf;
        ]
  in
  let stop = Option.value ~default:"stride" stop in
  {
    fcodec = codec;
    walk = frame_name kind ~index;
    what =
      Fmt.str "the walk of a frame of the loop of %s in its %s"
        (if index then "fold_step_index" else "fold_step_frames")
        (scanner_name kind);
    fn = f;
    binders = String.concat " " (bs @ stride);
    call = Fmt.str "%s %s" f.name (String.concat " " names);
    args =
      String.concat " "
        (names_in_order @ if stride = [] then [] else [ "stride" ]);
    slice = Fmt.str "(Seq.slice %s %s (%s + %s))" buf base base stop;
    current;
    need;
    facts = fn_facts ~ox sc f;
    cuts = called sc f;
    fruntime = !(sc.sruntime);
  }

let frame_header ppf fr =
  header ppf ~codec:fr.fcodec
    ~m:(fr.fcodec ^ "." ^ fr.walk ^ "Proof")
    (Fmt.str "that %s is the parser 3d.exe writes" fr.what)

let frame_iface fr ~outs =
  Fmt.str "%a"
    (fun ppf () ->
      frame_header ppf fr;
      Fmt.pf ppf "%s" (opens ~codec:fr.fcodec ~runtime:fr.fruntime fr.walk);
      pp_visit ppf outs;
      Fmt.pf ppf
        "(* A frame the loop knows to lie in the buffer and to hold the %d \
         bytes it tests, with the fields it loads ahead: its walk answers what \
         3d.exe's parser answers on the frame's bytes. *)@\n\
         val frame_is_3d %s@\n\
        \  : Lemma (%s ==@\n\
        \           Flat.answer (fun () -> S.invalid %s) (visit %s)@\n\
        \             (Flat.spec %s))@\n"
        fr.need fr.binders fr.call fr.current fr.current fr.slice)
    ()

let frame_impl fr =
  let flat =
    Fmt.str "Flat.flat (fun () -> S.invalid %s) (visit %s)\n             %s"
      fr.current fr.current fr.slice
  in
  Fmt.str "%a"
    (fun ppf () ->
      frame_header ppf fr;
      Fmt.pf ppf "open WireGen.Lib\nopen WireGen.Defs\n%s"
        (opens ~codec:fr.fcodec ~runtime:fr.fruntime fr.walk);
      pp_facts ppf fr.facts;
      Fmt.pf ppf
        "#push-options \"--z3rlimit 200 --fuel 1 --ifuel 1\"@\n\
         let frame_is_flat %s@\n\
        \  : Lemma (%s ==@\n\
        \           %s)@\n\
        \  = assert (%s ==@\n\
        \           %s)@\n\
        \      by (WireGen.Tac.unfold_step [%s`%%%s.%s.%s; `%%%s.Flat.flat; \
         `%%visit])@\n\
         #pop-options@\n\
         @\n\
         let frame_is_3d %s =@\n\
        \  frame_is_flat %s;@\n\
        \  Flat.flat_is_3d (fun () -> S.invalid %s) (visit %s)@\n\
        \    %s@\n"
        fr.binders fr.call flat fr.call flat
        (String.concat ""
           (List.map
              (fun (g : Ir.fn) ->
                Fmt.str "`%%%s.%s.%s; " fr.fcodec fr.walk g.name)
              fr.cuts))
        fr.fcodec fr.walk fr.fn.name fr.fcodec fr.args fr.args fr.current
        fr.current fr.slice)
    ()

let frame_files ~codec ~kind ~outs ~index sc (f : Ir.fn) =
  (* The frame's modules name WireGen.Runtime where its own walk and facts
     call it, not where the rest of the scanner does: its rules are then
     out of the frame proof's context, which they can only slow. *)
  let before = !(sc.sruntime) in
  sc.sruntime := false;
  let text (g : Ir.fn) =
    try print_fn ~ox:(kind = Ox) sc g
    with Refused why -> fail_unsupported "%s: %s" g.name why
  in
  let fr = frame_of ~codec ~kind ~index sc f in
  let texts = List.map text (fr.cuts @ [ f ]) in
  let fr = { fr with fruntime = !(sc.sruntime) } in
  sc.sruntime := before || fr.fruntime;
  let file name ext = Fmt.str "%s.%s.%s" codec name ext in
  [
    ( file fr.walk "fst",
      module_text ~codec
        ~m:(codec ^ "." ^ fr.walk)
        ~what:(fr.what ^ ", as F*") ~visitor:true ~runtime:fr.fruntime texts );
    (file (fr.walk ^ "Proof") "fsti", frame_iface fr ~outs);
    (file (fr.walk ^ "Proof") "fst", frame_impl fr);
  ]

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
        (holds f.requires w)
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
  }

let unfold st names extra = String.concat "; " (List.map st.q names @ extra)

let with_ w =
  String.concat ", " (List.map (fun (o, x) -> Fmt.str "%s %s" o x) w.sets)

let xs_of w = String.concat " " (List.map snd w.sets)

(* The theorem of a writer into a window of [need] bytes: the fold over
   [len] of its bytes. *)
let need_theorem st (fold : Ir.fn) need =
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
    \          (ensures %s %s %s len init ==\n\
    \                   %s)\n\
    \  = SP.%s_is_3d %s %s len init;\n\
    \    Flat.flat_is_3d (fun () -> S.invalid init) (SP.visit init) %s;\n\
    \    assert (%s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops]; T.smt ())\n"
    w.wfn.name (with_ w) w.wfn.name st.bs st.pre need w.pos w.buf fold.name
    st.call w.pos (reading w.buf st.set) fold.name st.call w.pos (slice st.call)
    (reading st.call "flat") (reading w.buf st.set)
    (unfold st st.names [ "`%Flat.flat"; Fmt.str "`%%Flat.%s" st.set ])

let to_end_slice w b = Fmt.str "(Seq.slice %s %s (P.length %s))" b w.pos w.buf

let to_end_req st =
  Fmt.str "%s0 <= %s /\\ %s <= P.length %s" st.pre st.w.pos st.w.pos st.w.buf

(* The theorem of a writer at an offset: the fold to the end of the buffer,
   for any visitor, one query per path and output (a record of fourteen
   bitfields is past Z3 as one). *)
let to_end_theorem st outs =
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
  Fmt.str
    "(* %s leaves a record the fold reads as the one before, with %s as its \
     value. *)\n\
     let %s_is_3d (#res:Type) (fl_invalid:unit -> res) (fl_valid:%s) %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s ==\n\
    \                   %s)\n\
    \  = assert (%s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops];\n\
    \          WireGen.Tac.split_writes [%s])\n"
    w.wfn.name (with_ w) w.wfn.name vt st.bs (to_end_req st) lhs rhs lhs rhs
    names names

(* A writer of every output that raises where the record it wrote fails
   its check leaves one the fold reads back. *)
let reads_back st (m : Ir.modl) outs =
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
  let pres =
    List.filter
      (fun n -> n <> w.wfn.name && not (List.mem n (writer_callees m w.wfn)))
      st.names
  in
  Fmt.str
    "\n\
     (* %s leaves a record the fold accepts and reads back the values it \
     wrote. *)\n\
     let %s_reads_back %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s ==\n\
    \                   %s)\n\
    \  = %s_is_3d %s %s;\n\
    \    assert (%s_pre %s ==> %s ==\n\
    \            %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops]; T.smt ())\n"
    w.wfn.name w.wfn.name st.bs (to_end_req st) back values w.wfn.name lams
    st.args (ident w.wfn.name) st.args before values
    (unfold st pres [ Fmt.str "`%%Flat.%s" st.set ])

let writer_theorem ~codec ~kind sc (m : Ir.modl) (fold : Ir.fn) outs w =
  let st = stated ~codec ~kind sc m w in
  match w.region with
  | Need need -> need_theorem st fold need
  | To_end ->
      let all = List.for_all (fun (o, _) -> List.mem_assoc o w.sets) outs in
      to_end_theorem st outs
      ^ if all && st.pre <> "" then reads_back st m outs else ""

let writer_files ~codec ~kind ~outs sc (m : Ir.modl) (fold : Ir.fn) ws =
  let ws = List.filter (fun w -> Hashtbl.mem sc.sfns w.wfn.name) ws in
  match ws with
  | [] -> []
  | ws ->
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
                 module T = FStar.Tactics\n\n\
                 #push-options \"--z3rlimit 100 --fuel 1 --ifuel 1\"\n"
                codec (step_name kind) codec codec codec (step_proof_name kind))
            ()
            (String.concat "\n"
               (List.map (writer_theorem ~codec ~kind sc m fold outs) ws)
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
                  Some { cfn = f; len; decoded = Some (n, List.map fst fields) }
              | _ -> Some { cfn = f; len; decoded = None })
          | _ -> Some { cfn = f; len; decoded = None })
      | _ -> None)
    (fns_of m)

(* The arguments of a check, and its binders. *)
let check_args c = if c.len then "len buf off" else "buf off"

let check_binders c =
  (if c.len then "(len:option P.int) " else "") ^ "(buf:P.buf) (off:P.int)"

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
    if c.len then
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
      ( Fmt.str "R.is_ok %s" call,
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
    (* A decoder's answer, a query per output (a word of fourteen
       bitfields is past Z3 as one); on OxCaml, with the rules of the masks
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
  match checks m outs sc with
  | [] -> []
  | cs ->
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

let files ~codec (s : Wire.Private.Types.struct_) modules =
  let modules = List.map (fun (t, m) -> (t, flatten m)) modules in
  match
    let fold =
      match modules with
      | [] -> fail_unsupported "no module to prove"
      | (_, m) :: _ -> (
          match fold_of m with
          | Some (f, _) -> f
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
      let sc, step = step_files ~codec ~kind ~outs m in
      let frame ~index = function
        | None -> []
        | Some f -> frame_files ~codec ~kind ~outs ~index sc f
      in
      let fold, _ = Option.get (fold_of m) in
      step
      @ frame ~index:false (frames_of m)
      @ frame ~index:true (index_of m)
      @ writer_files ~codec ~kind ~outs sc m fold (writers m outs)
      @ check_files ~codec ~kind ~outs sc m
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
    | Some (fold, within) when f.name = fold.name || f.name = within.name ->
        [ proof "StepProof" ]
    | _ -> []
  in
  let frame =
    List.filter_map
      (fun (o, n) ->
        match o with
        | Some (g : Ir.fn) when g.name = f.name -> Some (proof n)
        | _ -> None)
      [ (frames_of m, "FramesProof"); (index_of m, "IndexProof") ]
  in
  let writes =
    if List.exists (fun w -> w.wfn.name = f.name) (writers m outs) then
      [ proof "WriteProof" ]
    else []
  in
  let checks =
    if List.exists (fun c -> c.cfn.name = f.name) (checks m outs sc) then
      [ proof "CheckProof" ]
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
  fold @ frame @ writes @ checks @ round_trips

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
          let m = flatten m in
          let sc, _, refused = step_items ~ox:(kind = Ox) ~skip:[] m in
          let outs =
            match fold_of m with
            | Some (f, _) -> ( try fold_outputs ~wide f with Refused _ -> [])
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
