type rep = Int | I32 | I64 | U64
type width = W8 | W16 | W32 | W64
type endian = Big | Little
type sign = Signed | Unsigned
type carrier = U8 | U16 | U32 | U63 | U64 | S8 | S16 | S32 | F32 | F64
type label = Pos | Lab of string | Opt of string

type ty =
  | Rep of rep
  | Bool
  | Unit
  | Carrier of carrier
  | String
  | Slice
  | Fixed of int * ty
  | Window
  | Array of ty
  | Ref of ty
  | Option of ty
  | List of ty
  | Tuple of ty list
  | Result of ty * ty
  | Named of string
  | Poly of string
  | Fun of (label * ty) list * ty
  | Lanes of int * width
  | Err

type var = { name : string; ty : ty; id : int }

let count = Atomic.make 0
let var name ty = { name; ty; id = Atomic.fetch_and_add count 1 }

type op =
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | And
  | Or
  | Xor
  | Shl
  | Shr
  | Sar
  | Min
  | Max

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type lane =
  | Lop of op
  | Lcmp of cmp
  | Load_lanes
  | Store_lanes
  | Gather
  | Gather8
  | Splat
  | Extract of int
  | Sum
  | Before
  | All_zero

type t =
  | Var of var
  | Int of rep * int64
  | Bool of bool
  | Op of rep * op * t * t
  | Checked of rep * op * t * t * t
  | Cmp of rep * sign * cmp * t * t
  | Not of t
  | And of t * t
  | Or of t * t
  | Conv of { from : rep; into : rep; sign : sign; e : t }
  | Wrap of carrier * t
  | Unwrap of carrier * t
  | Length of var
  | Index of var * t
  | Load of {
      win : var;
      at : int;
      width : width;
      endian : endian;
      sign : sign;
      into : rep;
    }
  | Store of { win : var; at : int; width : width; endian : endian; value : t }
  | Guard of {
      win : var;
      of_ : t;
      at : t;
      len : t;
      fails : t;
      rest : var option;
      ok : t;
      fail : t;
    }
  | Within of { win : var; of_ : t; at : t; known : int; in_ : t }
  | Let of var * t * t
  | Mut of var * t * t
  | Set of var * t
  | Seq of t list
  | If of t * t * t
  | Switch of t * (int * t) list * t
  | Match of t * (string * var list * t) list
  | While of t * t
  | Each of { vars : var list; over : over; body : t; collect : bool }
  | Join of { name : string; params : var list; body : t; in_ : t }
  | Jump of string * t list
  | Lambda of (label * var) list * t
  | Call of string * (label * t) list
  | Rt of string * (label * t) list
  | Extern of string
  | Apply of t * (label * t) list
  | Make of string * t list
  | Tuple of t list
  | Let_tuple of var list * t * t
  | Get of t * string
  | Err of { at : t; field : string list; error : error }
  | Fail of t
  | Catch of { body : t; err : var; eof : bool; handler : t }
  | Return of t
  | Invalid_arg of string
  | Str of string
  | Lane of lane * t list

and over = Chunks of var * t | Pairs of var * var | Items of var

and error =
  | Eof of { expected : t; got : t }
  | Enum of t * int list
  | Tag of t
  | Range of t
  | Constraint of Wire.Error.predicate * t option
  | Static of Wire.Error.kind

type attr =
  | Inline
  | Inline_always
  | Inline_never
  | Zero_alloc
  | Zero_alloc_assume_error
  | Method
  | Local of var
  | Brand of var

type req =
  | Holds of var * int
  | Spans of var * var
  | Is of var * t
  | Decreases of var * t

type fn = {
  name : string;
  params : (label * var) list;
  requires : req list;
  ret : ty;
  attrs : attr list;
  body : t;
  doc : string option;
}

type item =
  | Fn of fn
  | Rec of fn list
  | Type of { name : string; def : ty; abstract : bool; doc : string }
  | Record of {
      name : string;
      fields : (string * ty) list;
      pp : bool;
      abstract : bool;
      doc : string;
    }
  | Variant of { name : string; cases : (string * ty list) list; doc : string }
  | Sub of string * item list

type modl = { name : string; doc : string; wide : bool; items : item list }

(* {1 S-expressions} *)

let rep : rep -> string = function
  | Int -> "int"
  | I32 -> "i32"
  | I64 -> "i64"
  | U64 -> "u64"

let bytes : width -> int = function W8 -> 1 | W16 -> 2 | W32 -> 4 | W64 -> 8
let endian = function Big -> "be" | Little -> "le"
let sign = function Signed -> "s" | Unsigned -> "u"

let carrier = function
  | U8 -> "u8"
  | U16 -> "u16"
  | U32 -> "u32"
  | U63 -> "u63"
  | U64 -> "u64"
  | S8 -> "s8"
  | S16 -> "s16"
  | S32 -> "s32"
  | F32 -> "f32"
  | F64 -> "f64"

let op : op -> string = function
  | Add -> "add"
  | Sub -> "sub"
  | Mul -> "mul"
  | Div -> "div"
  | Rem -> "rem"
  | And -> "and"
  | Or -> "or"
  | Xor -> "xor"
  | Shl -> "shl"
  | Shr -> "shr"
  | Sar -> "sar"
  | Min -> "min"
  | Max -> "max"

let cmp = function
  | Eq -> "eq"
  | Ne -> "ne"
  | Lt -> "lt"
  | Le -> "le"
  | Gt -> "gt"
  | Ge -> "ge"

let lane = function
  | Lop o -> op o
  | Lcmp c -> cmp c
  | Load_lanes -> "load"
  | Store_lanes -> "store"
  | Gather -> "gather"
  | Gather8 -> "gather8"
  | Splat -> "splat"
  | Extract i -> "extract " ^ string_of_int i
  | Sum -> "sum"
  | Before -> "before"
  | All_zero -> "all_zero"

let predicate = function
  | Wire.Error.Where -> "where"
  | Field -> "field"
  | Action -> "action"
  | Per_byte -> "per_byte"

let map f (e : t) : t =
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
      let over : over =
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
      let error : error =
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

let pp_var ppf (v : var) = Fmt.pf ppf "%s/%d" v.name v.id
let pp_vars = Fmt.(parens (list ~sep:sp pp_var))

let pp_label ppf = function
  | Pos -> ()
  | Lab l -> Fmt.pf ppf "~%s:" l
  | Opt l -> Fmt.pf ppf "?%s:" l

(* [(head a1 a2 ...)], broken where it does not fit. *)
let form ppf head args =
  Fmt.pf ppf "@[<hov 1>(%s" head;
  List.iter (fun f -> Fmt.pf ppf "@ %t" f) args;
  Fmt.pf ppf ")@]"

let sexp_str x ppf = Fmt.string ppf x
let sexp_int n ppf = Fmt.int ppf n
let sexp_var x ppf = pp_var ppf x
let sexp_vars xs ppf = pp_vars ppf xs

let rec pp ppf e =
  let t e ppf = pp ppf e in
  let ts = List.map t in
  let args = List.map (fun (l, e) ppf -> Fmt.pf ppf "%a%a" pp_label l pp e) in
  match e with
  | Var x -> pp_var ppf x
  | Int (Int, n) -> Fmt.pf ppf "%Ld" n
  | Int (r, n) -> form ppf (rep r) [ (fun ppf -> Fmt.pf ppf "%Ld" n) ]
  | Bool b -> Fmt.bool ppf b
  | Op (r, o, a, b) -> form ppf (op o) [ sexp_str (rep r); t a; t b ]
  | Checked (r, o, a, b, c) ->
      form ppf "checked" [ sexp_str (op o); sexp_str (rep r); t a; t b; t c ]
  | Cmp (r, g, c, a, b) ->
      form ppf (cmp c) [ sexp_str (rep r ^ sign g); t a; t b ]
  | Not a -> form ppf "not" [ t a ]
  | And (a, b) -> form ppf "and" [ t a; t b ]
  | Or (a, b) -> form ppf "or" [ t a; t b ]
  | Conv { from; into; sign = g; e } ->
      form ppf "conv" [ sexp_str (rep from); sexp_str (rep into ^ sign g); t e ]
  | Wrap (c, e) -> form ppf "wrap" [ sexp_str (carrier c); t e ]
  | Unwrap (c, e) -> form ppf "unwrap" [ sexp_str (carrier c); t e ]
  | Length x -> form ppf "length" [ sexp_var x ]
  | Index (x, e) -> form ppf "index" [ sexp_var x; t e ]
  | Load { win; at; width; endian = en; sign = g; into } ->
      let how = Fmt.str "%s%d%s" (sign g) (8 * bytes width) (endian en) in
      form ppf "load"
        [ sexp_var win; sexp_int at; sexp_str how; sexp_str (rep into) ]
  | Store { win; at; width; endian = en; value } ->
      let how = Fmt.str "%d%s" (8 * bytes width) (endian en) in
      form ppf "store" [ sexp_var win; sexp_int at; sexp_str how; t value ]
  | Guard { win; of_; at; len; fails; rest; ok; fail } ->
      let rest =
        Option.fold ~none:[]
          ~some:(fun r -> [ (fun ppf -> form ppf "rest" [ sexp_var r ]) ])
          rest
      in
      form ppf "guard"
        ([
           sexp_var win;
           t of_;
           t at;
           t len;
           (fun ppf -> form ppf "fails" [ t fails ]);
         ]
        @ rest
        @ [ t ok; t fail ])
  | Within { win; of_; at; known; in_ } ->
      form ppf "within" [ sexp_var win; t of_; t at; sexp_int known; t in_ ]
  | Let (x, e, b) -> form ppf "let" [ sexp_var x; t e; t b ]
  | Mut (x, e, b) -> form ppf "mut" [ sexp_var x; t e; t b ]
  | Set (x, e) -> form ppf "set" [ sexp_var x; t e ]
  | Seq es -> form ppf "seq" (ts es)
  | If (c, a, b) -> form ppf "if" [ t c; t a; t b ]
  | Switch (e, cases, d) ->
      let case (n, b) ppf = form ppf (string_of_int n) [ t b ] in
      form ppf "switch"
        ((t e :: List.map case cases) @ [ (fun ppf -> form ppf "_" [ t d ]) ])
  | Match (e, arms) ->
      let arm (c, xs, b) ppf = form ppf c [ sexp_vars xs; t b ] in
      form ppf "match" (t e :: List.map arm arms)
  | While (c, b) -> form ppf "while" [ t c; t b ]
  | Each { vars = xs; over; body; collect } ->
      let over ppf =
        match over with
        | Chunks (w, n) -> form ppf "chunks" [ sexp_var w; t n ]
        | Pairs (a, b) -> form ppf "pairs" [ sexp_var a; sexp_var b ]
        | Items l -> form ppf "items" [ sexp_var l ]
      in
      form ppf
        (if collect then "collect" else "each")
        [ sexp_vars xs; over; t body ]
  | Join { name; params; body; in_ } ->
      form ppf "join" [ sexp_str name; sexp_vars params; t body; t in_ ]
  | Jump (name, es) -> form ppf "jump" (sexp_str name :: ts es)
  | Lambda (ps, b) ->
      let param (l, x) ppf = Fmt.pf ppf "%a%a" pp_label l pp_var x in
      form ppf "fun" [ (fun ppf -> form ppf "" (List.map param ps)); t b ]
  | Call (name, xs) -> form ppf "call" (sexp_str name :: args xs)
  | Rt (path, xs) -> form ppf "rt" (sexp_str path :: args xs)
  | Extern path -> form ppf "extern" [ sexp_str path ]
  | Apply (f, xs) -> form ppf "apply" (t f :: args xs)
  | Make (c, es) -> form ppf "make" (sexp_str c :: ts es)
  | Tuple es -> form ppf "tuple" (ts es)
  | Let_tuple (xs, e, b) -> form ppf "let_tuple" [ sexp_vars xs; t e; t b ]
  | Get (e, f) -> form ppf "get" [ t e; sexp_str f ]
  | Err { at; field; error } ->
      form ppf "err"
        [
          t at;
          sexp_str (String.concat "." field);
          (fun ppf -> pp_error ppf error);
        ]
  | Fail e -> form ppf "fail" [ t e ]
  | Catch { body; err; eof; handler } ->
      form ppf
        (if eof then "catch_eof" else "catch")
        [ t body; sexp_var err; t handler ]
  | Return e -> form ppf "return" [ t e ]
  | Invalid_arg msg ->
      form ppf "invalid_arg" [ (fun ppf -> Fmt.pf ppf "%S" msg) ]
  | Str s -> Fmt.pf ppf "%S" s
  | Lane (l, es) -> form ppf "lane" (sexp_str (lane l) :: ts es)

and pp_error ppf e =
  let t e ppf = pp ppf e in
  match e with
  | Eof { expected; got } -> form ppf "eof" [ t expected; t got ]
  | Enum (e, cases) ->
      let cases ppf = Fmt.(parens (list ~sep:sp int)) ppf cases in
      form ppf "enum" [ t e; cases ]
  | Tag e -> form ppf "tag" [ t e ]
  | Range e -> form ppf "range" [ t e ]
  | Constraint (p, e) ->
      form ppf "constraint"
        (sexp_str (predicate p)
        :: Option.fold ~none:[] ~some:(fun e -> [ t e ]) e)
  | Static k -> form ppf "static" [ (fun ppf -> Wire.Error.pp_kind ppf k) ]

(* {1 Well-formedness}

   [known] maps each window in scope to the bytes it is proved to hold: a
   guard's constant length, a [Within]'s [known], a [Holds] its function
   requires. A guard of a length known only at run time proves none of them;
   when that length is a variable, [spans] maps the window to it, as a
   [Spans] its function requires does. A window is bound once, so [spans] is
   one table for the module, as is [places], where each window lies.

   A [Within] that claims bytes at a position its caller gives, one its
   parameters make, holds them only where the function's [requires] say so,
   [Holds] of its window, and each call checks it as it checks any
   requirement: the caller holds a window of those bytes at that place. One
   under a test of a [bool] parameter, the test its caller made, and one at
   a position the function makes, at a loop's index or frame or past a field
   it read, whose tests the loops' proofs cover, are taken as given.

   Where such a window ends is stated only by a [Spans] its function
   requires, or by the test of a [bool] parameter: otherwise its extent is
   [open], and so is that of every window opened in it. A window parameter
   of [Holds] and no [Spans] is [open] too; one of neither is a buffer,
   whose extent is its length. A guard tests bytes against the extent of
   the window it lies in, so a guard in an [open] window is refused, as is
   a [Within] in one that claims bytes at a position the function makes
   outside those its function requires it to hold. *)

module Imap = Map.Make (Int)

exception Ill of string

type cx = {
  fns : (string, fn) Hashtbl.t;
  bound : (int, unit) Hashtbl.t;
  spans : (int, int) Hashtbl.t;
  is : (int, t) Hashtbl.t;
      (** The term a variable is: its [Let], or the [Is] its function requires.
      *)
  places : (int, t * t) Hashtbl.t;
      (** The window and the position each window lies at. *)
  params : (int, unit) Hashtbl.t;  (** Those of the function checked. *)
  mutable fn : string;
  mutable held : (int * int) list;
      (** The windows the function checked requires, and their bytes. *)
  mutable spanned : int list;
      (** The windows whose extent the function checked requires. *)
  open_ : (int, unit) Hashtbl.t;  (** The windows whose extent nothing states. *)
}

let fail_wf cx fmt = Fmt.kstr (fun s -> raise (Ill (cx.fn ^ ": " ^ s))) fmt

let bind cx (x : var) =
  if Hashtbl.mem cx.bound x.id then fail_wf cx "%a is bound twice" pp_var x;
  Hashtbl.replace cx.bound x.id ()

let access cx known what (win : var) at width =
  match Imap.find_opt win.id known with
  | None -> fail_wf cx "a %s from %a, which no guard binds" what pp_var win
  | Some n ->
      if at < 0 || at + bytes width > n then
        fail_wf cx "a %s of %d bytes at %d of %a, which holds %d" what
          (bytes width) at pp_var win n

(* The argument a call passes for the parameter [p] of [callee]. *)
let arg_of (callee : fn) args p =
  let named l =
    List.find_map
      (function (Lab m | Opt m), e when m = l -> Some e | _ -> None)
      args
  in
  let positional = List.filter_map (function Pos, e -> Some e | _ -> None) in
  let rec find k = function
    | [] -> None
    | (Pos, q) :: _ when q.id = p.id -> List.nth_opt (positional args) k
    | ((Lab l | Opt l), q) :: _ when q.id = p.id -> named l
    | (Pos, _) :: rest -> find (k + 1) rest
    | _ :: rest -> find k rest
  in
  find 0 callee.params

(* [e], over the callee's parameters, over the caller's arguments. *)
let rec subst arg e =
  let go = subst arg in
  match e with
  | Var x -> Option.value (arg x) ~default:e
  | Length x -> ( match arg x with Some (Var y) -> Length y | _ -> e)
  | Index (x, i) -> Index (x, go i)
  | Op (r, o, a, b) -> Op (r, o, go a, go b)
  | Checked (r, o, a, b, c) -> Checked (r, o, go a, go b, go c)
  | Cmp (r, g, c, a, b) -> Cmp (r, g, c, go a, go b)
  | Not a -> Not (go a)
  | And (a, b) -> And (go a, go b)
  | Or (a, b) -> Or (go a, go b)
  | Conv c -> Conv { c with e = go c.e }
  | Wrap (c, a) -> Wrap (c, go a)
  | Unwrap (c, a) -> Unwrap (c, go a)
  | Get (a, f) -> Get (go a, f)
  | Tuple es -> Tuple (List.map go es)
  | Make (c, es) -> Make (c, List.map go es)
  | e -> e

let holds known (w : var) n =
  match Imap.find_opt w.id known with Some m -> m >= n | None -> false

(* The terms of [e], a sum, that are not constants, and the sum of those
   that are; a position is the same held as an [int] or an [int64_u]. *)
let rec offset (e : t) =
  match e with
  | Int (_, c) -> ([], Int64.to_int c)
  | Op (_, Add, a, b) ->
      let ta, ca = offset a and tb, cb = offset b in
      (ta @ tb, ca + cb)
  | Conv { e; _ } -> offset e
  | e -> ([ e ], 0)

(* Where [e] lies: the window no other one holds, the terms of its offset in
   it that are not constants, and the sum of those that are. *)
let rec place cx (e : t) =
  match e with
  | Var w -> (
      match Hashtbl.find_opt cx.places w.id with
      | Some (of_, at) ->
          let root, terms, c = place cx of_ in
          let terms', c' = offset at in
          (root, List.sort compare (terms @ terms'), c + c')
      | None -> (Some w.id, [], 0))
  | _ -> (None, [ e ], 0)

(* Whether the caller, in [known], holds a window of [n] bytes at [at] of
   the window [w]. *)
let holds_at cx known (w : var) at n =
  let root, terms, c = place cx (Var w) in
  let terms', c' = offset at in
  let want = (root, List.sort compare (terms @ terms'), c + c') in
  Option.is_some root
  && Imap.exists
       (fun x m ->
         let r, ts, cx' = place cx (Var { w with id = x }) in
         let wr, wts, wc = want in
         r = wr && ts = wts && cx' <= wc && wc + n <= cx' + m)
       known

(* Whether the caller, in [known], holds a window at [at] of the window [w]
   whose bytes the variable [n] counts. *)
let spans_at cx known (w : var) at (n : var) =
  let root, terms, c = place cx (Var w) in
  let terms', c' = offset at in
  let want = (root, List.sort compare (terms @ terms'), c + c') in
  Option.is_some root
  && Imap.exists
       (fun x _ ->
         Hashtbl.find_opt cx.spans x = Some n.id
         && place cx (Var { w with id = x }) = want)
       known

(* The window a [Within] of [f]'s body binds as [v], and where. *)
let opened (f : fn) (v : var) =
  let found = ref None in
  let rec go (e : t) =
    match e with
    | Within { win; of_; at; _ } when win.id = v.id -> found := Some (of_, at)
    | e ->
        ignore
          (map
             (fun c ->
               go c;
               c)
             e)
  in
  go f.body;
  !found

(* The window parameter of [f] that the window [v] its body opens lies in,
   and where: through each window [v] lies in that the body opens. *)
let rec rooted (f : fn) (v : var) =
  match opened f v with
  | Some (Var b, at)
    when List.exists (fun (_, (q : var)) -> q.id = b.id) f.params ->
      Some (b, at)
  | Some (Var b, at) ->
      Option.map (fun (r, at') -> (r, Op (Int, Add, at', at))) (rooted f b)
  | _ -> None

let meets cx known name args =
  match Hashtbl.find_opt cx.fns name with
  | None -> ()
  | Some callee ->
      let arg = arg_of callee args in
      List.iter
        (function
          | Holds (p, n) -> (
              let bad () =
                fail_wf cx "the call of %s passes %a no window of %d bytes" name
                  pp_var p n
              in
              match (arg p, rooted callee p) with
              | Some (Var w), _ when holds known w n -> ()
              | None, Some (b, at) -> (
                  match arg b with
                  | Some (Var w) when holds_at cx known w (subst arg at) n -> ()
                  | _ -> bad ())
              | _ -> bad ())
          | Spans (p, q) -> (
              match (arg p, arg q, rooted callee p) with
              | Some (Var w), Some (Var n), _
                when Hashtbl.find_opt cx.spans w.id = Some n.id ->
                  ()
              | Some (Var w), Some (Int (_, n)), _
                when holds known w (Int64.to_int n) ->
                  ()
              | None, Some (Var n), Some (b, at)
                when match arg b with
                     | Some (Var w) -> spans_at cx known w (subst arg at) n
                     | _ -> false ->
                  ()
              | _ ->
                  fail_wf cx "the call of %s passes %a no window of %a bytes"
                    name pp_var p pp_var q)
          | Is (p, e) -> (
              let e = subst arg e in
              match arg p with
              | Some a when a = e -> ()
              | Some (Var x) when Hashtbl.find_opt cx.is x.id = Some e -> ()
              | _ ->
                  fail_wf cx "the call of %s passes %a no %a" name pp_var p pp e
              )
          | Decreases _ -> ())
        callee.requires

(* Whether [e], a position, is one the caller gives: it reads parameters of
   the function checked and nothing else but constants. *)
let given_by_caller cx (e : t) =
  let rec go (e : t) =
    match e with
    | Var x -> if Hashtbl.mem cx.params x.id then Some true else None
    | Int _ -> Some false
    | Op (_, _, a, b) -> (
        match (go a, go b) with Some a, Some b -> Some (a || b) | _ -> None)
    | Conv { e; _ } -> go e
    | _ -> None
  in
  go e = Some true

(* That the [n] bytes a [Within] binds as [win] at [at] are established: at
   a position the caller gives, by the function's [requires] or under a test
   of a [bool] parameter, the caller's test. *)
let justified cx ~tested (win : var) at n =
  let required = List.exists (fun (x, m) -> x = win.id && m >= n) cx.held in
  if given_by_caller cx at && not (required || tested) then
    fail_wf cx
      "a window of %d bytes at %a, a position its caller gives, which its \
       requires do not establish"
      n pp at

(* That the extent of the window [of_] is stated, where a guard tests bytes
   against it. *)
let sized cx what (of_ : t) =
  match of_ with
  | Var w when Hashtbl.mem cx.open_ w.id ->
      fail_wf cx
        "a %s in %a, a window whose extent no guard and no requires state" what
        pp_var w
  | _ -> ()

(* That the [n] bytes at [at], a position the function makes, of [of_], a
   window whose end nothing states, lie inside the bytes it holds. *)
let inside cx known of_ at n =
  match of_ with
  | Var w when holds_at cx known w at n -> ()
  | _ ->
      fail_wf cx
        "a window of %d bytes at %a of %a, a window whose extent no guard and \
         no requires state"
        n pp at pp of_

(* That the [n] bytes a [Within] binds as [win] at [at] of [of_] lie in
   [of_], where nothing states where [of_] ends, and whether [win] ends
   where nothing states: in such a window, or at a position the caller
   gives, unless the function requires its extent or the caller's test
   holds it. *)
let extent cx known ~tested (win : var) of_ at n =
  let given = given_by_caller cx at in
  let in_open =
    match of_ with Var w -> Hashtbl.mem cx.open_ w.id | _ -> false
  in
  if in_open && n > 0 && not (given || tested) then inside cx known of_ at n;
  if (in_open || given) && not (tested || List.mem win.id cx.spanned) then
    Hashtbl.replace cx.open_ win.id ()

let rec check cx known e =
  let go = check cx known in
  let args = List.iter (fun (_, a) -> go a) in
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _ -> ()
  | Not a | Conv { e = a; _ } | Wrap (_, a) | Unwrap (_, a) | Index (_, a) ->
      go a
  | Set (_, a) | Get (a, _) | Fail a | Return a -> go a
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) | While (a, b)
    ->
      go a;
      go b
  | If ((Var k as a), (Within _ as b), c)
    when k.ty = Bool && Hashtbl.mem cx.params k.id ->
      go a;
      within cx known ~tested:true b;
      go c
  | Checked (_, _, a, b, c) | If (a, b, c) -> List.iter go [ a; b; c ]
  | Load { win; at; width; _ } -> access cx known "load" win at width
  | Store { win; at; width; value; _ } ->
      access cx known "store" win at width;
      go value
  | Guard { win; of_; at; len; fails; rest; ok; fail } ->
      List.iter go [ of_; at; len; fails ];
      sized cx "guard" of_;
      bind cx win;
      Hashtbl.replace cx.places win.id (of_, at);
      Option.iter (bind cx) rest;
      (match len with Var n -> Hashtbl.replace cx.spans win.id n.id | _ -> ());
      let n = match len with Int (_, n) -> Int64.to_int n | _ -> 0 in
      check cx (Imap.add win.id n known) ok;
      go fail
  | Within _ -> within cx known ~tested:false e
  | Let (x, a, b) ->
      go a;
      bind cx x;
      Hashtbl.replace cx.is x.id a;
      (match a with
      | Var w when Hashtbl.mem cx.open_ w.id -> Hashtbl.replace cx.open_ x.id ()
      | _ -> ());
      go b
  | Mut (x, a, b) ->
      go a;
      bind cx x;
      go b
  | Let_tuple (xs, a, b) ->
      go a;
      List.iter (bind cx) xs;
      go b
  | Seq es | Jump (_, es) | Make (_, es) | Tuple es | Lane (_, es) ->
      List.iter go es
  | Switch (a, cases, d) ->
      go a;
      List.iter (fun (_, b) -> go b) cases;
      go d
  | Match (a, arms) ->
      go a;
      List.iter
        (fun (_, xs, b) ->
          List.iter (bind cx) xs;
          go b)
        arms
  | Each { vars; over; body; _ } ->
      (match over with Chunks (_, n) -> go n | Pairs _ | Items _ -> ());
      List.iter (bind cx) vars;
      go body
  | Join { params; body; in_; _ } ->
      List.iter (bind cx) params;
      go body;
      go in_
  | Lambda (ps, b) ->
      List.iter (fun (_, x) -> bind cx x) ps;
      go b
  | Call (name, xs) ->
      args xs;
      meets cx known name xs
  | Rt (_, xs) -> args xs
  | Apply (f, xs) ->
      go f;
      args xs
  | Err { at; error; _ } -> (
      go at;
      match error with
      | Eof { expected; got } ->
          go expected;
          go got
      | Enum (a, _) | Tag a | Range a -> go a
      | Constraint (_, a) -> Option.iter go a
      | Static _ -> ())
  | Catch { body; err; handler; _ } ->
      go body;
      bind cx err;
      go handler

and within cx known ~tested = function
  | Within { win; of_; at; known = n; in_ } ->
      check cx known of_;
      check cx known at;
      if n > 0 then justified cx ~tested win at n;
      extent cx known ~tested win of_ at n;
      bind cx win;
      Hashtbl.replace cx.places win.id (of_, at);
      check cx (Imap.add win.id n known) in_
  | e -> check cx known e

let rec fns_of acc = function
  | Fn f -> f :: acc
  | Rec fs -> List.rev_append fs acc
  | Sub (_, items) -> List.fold_left fns_of acc items
  | Type _ | Record _ | Variant _ -> acc

let check_fn cx (f : fn) =
  cx.fn <- f.name;
  Hashtbl.reset cx.params;
  List.iter
    (fun (_, (x : var)) ->
      bind cx x;
      Hashtbl.replace cx.params x.id ())
    f.params;
  cx.held <-
    List.filter_map
      (function Holds (w, n) -> Some (w.id, n) | _ -> None)
      f.requires;
  cx.spanned <-
    List.filter_map
      (function Spans (w, _) -> Some w.id | _ -> None)
      f.requires;
  List.iter
    (fun (_, (x : var)) ->
      if
        x.ty = Window
        && List.mem_assoc x.id cx.held
        && not (List.mem x.id cx.spanned)
      then Hashtbl.replace cx.open_ x.id ())
    f.params;
  let known =
    List.fold_left
      (fun k -> function
        | Holds (w, n) -> Imap.add w.id n k
        | Spans (w, n) ->
            Hashtbl.replace cx.spans w.id n.id;
            k
        | Is (x, e) ->
            Hashtbl.replace cx.is x.id e;
            k
        | Decreases _ -> k)
      Imap.empty f.requires
  in
  check cx known f.body;
  List.iter
    (function
      | Decreases (x, _) when not (Hashtbl.mem cx.bound x.id) ->
          fail_wf cx "decreases %a, which it does not bind" pp_var x
      | _ -> ())
    f.requires

let wf (m : modl) =
  let fns = List.rev (List.fold_left fns_of [] m.items) in
  let cx =
    {
      fns = Hashtbl.create 16;
      bound = Hashtbl.create 64;
      spans = Hashtbl.create 16;
      is = Hashtbl.create 16;
      places = Hashtbl.create 64;
      params = Hashtbl.create 16;
      fn = m.name;
      held = [];
      spanned = [];
      open_ = Hashtbl.create 16;
    }
  in
  List.iter (fun (f : fn) -> Hashtbl.replace cx.fns f.name f) fns;
  match List.iter (check_fn cx) fns with
  | () -> Ok ()
  | exception Ill why -> Error why
