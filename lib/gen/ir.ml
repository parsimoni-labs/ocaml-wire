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
  | Local of ty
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
  | Set_field of t * string * t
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
  | Trailing of t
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
  | Reaches of var * var list * int
  | Is of var * t
  | Bounded of var * int * int
  | Decreases of var * t
  | Nat of t
  | Under of var * t list
  | Ensures of t * t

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
      mutable_ : string list;
      same : string option;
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
  | Set_field (a, n, b) -> Set_field (f a, n, f b)
  | Err { at; field; error } ->
      let error : error =
        match error with
        | Eof { expected; got } -> Eof { expected = f expected; got = f got }
        | Enum (v, vs) -> Enum (f v, vs)
        | Tag v -> Tag (f v)
        | Range v -> Range (f v)
        | Trailing v -> Trailing (f v)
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
  | Set_field (e, f, v) -> form ppf "set_field" [ t e; sexp_str f; t v ]
  | Err { at; field; error } ->
      form ppf "err"
        [ t at; sexp_str (String.concat "." field); Fun.flip pp_error error ]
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
  | Trailing e -> form ppf "trailing" [ t e ]
  | Constraint (p, e) ->
      form ppf "constraint"
        (sexp_str (predicate p)
        :: Option.fold ~none:[] ~some:(fun e -> [ t e ]) e)
  | Static k -> form ppf "static" [ (fun ppf -> Wire.Error.pp_kind ppf k) ]

(* {1 Ranges}

   The values an integer term may take, from those of the variables it
   reads: a load holds what its width does, a carrier what its type does, a
   buffer is at most [Sys.max_string_length] bytes long, [nul_end] answers
   at most the bytes it scans, and an operation spans the corners of its
   operands. A range stays within [2^60] of 0, so that no corner wraps, and
   within what its representation holds; a [U64] holds 64 bits that its
   signed comparisons read as an [int64], and so does its range. *)

let max_length = Sys.max_string_length
let limit = 1 lsl 60

let held (r : rep) (lo, hi) =
  let within a b = lo >= a && hi <= b && lo <= hi in
  match r with
  | Int | I64 | U64 -> if within (-limit) limit then Some (lo, hi) else None
  | I32 -> if within (-0x8000_0000) 0x7fff_ffff then Some (lo, hi) else None

(* [a * b], or an end past [limit] of the sign it has where it would wrap. *)
let mul a b =
  if a = 0 || b = 0 then 0
  else if abs a > limit / abs b then
    if a > 0 = (b > 0) then max_int else min_int
  else a * b

let corners r f (a, b) (c, d) =
  let xs = [ f a c; f a d; f b c; f b d ] in
  held r (List.fold_left min max_int xs, List.fold_left max min_int xs)

let constant c =
  if
    Int64.compare c (Int64.of_int (-limit)) >= 0
    && Int64.compare c (Int64.of_int limit) <= 0
  then Some (Int64.to_int c)
  else None

let of_width width sign =
  let bits = 8 * bytes width in
  match sign with
  | Unsigned -> (0, (1 lsl bits) - 1)
  | Signed -> (-(1 lsl (bits - 1)), (1 lsl (bits - 1)) - 1)

let of_carrier : carrier -> (int * int) option = function
  | U8 -> Some (0, 0xff)
  | U16 -> Some (0, 0xffff)
  | U32 -> Some (0, 0xffff_ffff)
  | S8 -> Some (-0x80, 0x7f)
  | S16 -> Some (-0x8000, 0x7fff)
  | S32 -> Some (-0x8000_0000, 0x7fff_ffff)
  | U63 | U64 | F32 | F64 -> None

(* The bits of a word of [r]. *)
let bits : rep -> int = function Int -> 63 | I32 -> 32 | I64 | U64 -> 64

let op_range r (op : op) a b =
  match (op, a, b) with
  | Add, Some x, Some y -> corners r ( + ) x y
  | Sub, Some x, Some y -> corners r ( - ) x y
  | Mul, Some x, Some y -> corners r mul x y
  | Min, Some x, Some y -> corners r min x y
  | Max, Some x, Some y -> corners r max x y
  | And, _, Some (lo, hi) when lo >= 0 -> held r (0, hi)
  | And, Some (lo, hi), _ when lo >= 0 -> held r (0, hi)
  | (Shr | Sar), Some (lo, hi), Some (k, k')
    when lo >= 0 && k = k' && k >= 0 && k < 63 ->
      held r (lo asr k, hi asr k)
  | Shr, _, Some (k, k') when k = k' && k >= 1 && bits r - k <= 60 ->
      (* A logical shift of any word. *)
      held r (0, (1 lsl (bits r - k)) - 1)
  | Shl, Some x, Some (k, k') when k = k' && k >= 0 && k < 61 ->
      corners r mul x (1 lsl k, 1 lsl k)
  | Div, Some (lo, hi), Some (c, c') when lo >= 0 && c > 0 ->
      held r (lo / c', hi / c)
  | Rem, Some (lo, hi), Some (c, c') when lo >= 0 && c > 0 ->
      held r (0, min hi (c' - 1))
  | _ -> None

let rec range env (e : t) =
  let go = range env in
  match e with
  | Int (r, c) -> Option.bind (constant c) (fun c -> held r (c, c))
  | Var ({ ty = Carrier c; _ } as x) -> (
      match (env x, of_carrier c) with
      | Some (lo, hi), Some (lo', hi') -> held Int (max lo lo', min hi hi')
      | r, None | None, r -> Option.bind r (held Int))
  | Var x -> Option.bind (env x) (held Int)
  | Rt ("Unchecked.nul_end", [ _; (_, n) ]) ->
      let hi =
        match go n with Some (_, hi) -> min hi max_length | None -> max_length
      in
      held Int (-1, max hi 0)
  | Length _ -> Some (0, max_length)
  | Load { width = W64; _ } -> None
  | Load { width; sign; into; _ } -> held into (of_width width sign)
  | Conv { into; sign; e; _ } -> (
      match go e with
      | Some (lo, hi) when sign = Signed || lo >= 0 -> held into (lo, hi)
      | _ -> None)
  | Wrap (c, a) | Unwrap (c, a) -> (
      (* A value its carrier does not hold may wrap into it. *)
      match (go a, of_carrier c) with
      | Some (lo, hi), Some (lo', hi') when lo' <= lo && hi <= hi' ->
          Some (lo, hi)
      | _, r -> r)
  | Op (r, op, a, b) -> op_range r op (go a) (go b)
  | If (_, a, b) -> (
      match (go a, go b) with
      | Some (lo, hi), Some (lo', hi') -> Some (min lo lo', max hi hi')
      | _ -> None)
  | Let (x, a, b) ->
      range (fun (v : var) -> if v.id = x.id then go a else env v) b
  | Within { in_; _ } -> go in_
  | _ -> None

let placed terms c n =
  let rec var (e : t) =
    match e with Var x -> Some x | Conv { e; _ } -> var e | _ -> None
  in
  match terms with
  | [ a ] -> (
      match var a with
      | Some x -> [ (x, (-c, max_length - n - c)) ]
      | None -> [])
  | _ -> []

let assigned e =
  let found = ref [] in
  let rec go (e : t) =
    (match e with Set (x, _) -> found := x :: !found | _ -> ());
    ignore
      (map
         (fun c ->
           go c;
           c)
         e)
  in
  go e;
  !found

(* The values each [Set] of [x] in [e] assigns. *)
let set_values (x : var) e =
  let found = ref [] in
  let rec go (e : t) =
    (match e with
    | Set (y, v) when y.id = x.id -> found := v :: !found
    | _ -> ());
    ignore
      (map
         (fun c ->
           go c;
           c)
         e)
  in
  go e;
  !found

(* The arguments each jump to the join [name] of [params] passes each of
   them, where no jump lies in its [body] and none reads them: a join a
   dispatch defines for the code after it. *)
let jumped name params ~body ~in_ =
  let found = ref [] and loops = ref false in
  let rec go ~inside (e : t) =
    (match e with
    | Jump (n, args) when n = name ->
        if inside then loops := true else found := args :: !found
    | _ -> ());
    ignore
      (map
         (fun c ->
           go ~inside c;
           c)
         e)
  in
  go ~inside:true body;
  go ~inside:false in_;
  let reads (a : t) =
    let r = ref false in
    let rec go (e : t) =
      (match e with
      | Var x when List.exists (fun (p : var) -> p.id = x.id) params ->
          r := true
      | _ -> ());
      ignore
        (map
           (fun c ->
             go c;
             c)
           e)
    in
    go a;
    !r
  in
  if !loops || !found = [] || List.exists (List.exists reads) !found then []
  else
    List.mapi
      (fun i p -> (p, List.filter_map (fun args -> List.nth_opt args i) !found))
      params

(* What [e] returning states of the variables it checks: [check_unsigned
   ~bits x] raises unless [x] fits [bits] bits, and a sequence returns
   where each of its terms does. *)
let rec checked (e : t) =
  match e with
  | Rt ("Errors.check_unsigned", [ (_, Int (_, bits)); (_, Var x) ])
    when bits >= 0L && bits < 61L ->
      [ (x, (0, (1 lsl Int64.to_int bits) - 1)) ]
  | Seq es -> List.concat_map checked es
  | _ -> []

(* What [c] holding, or failing where [holds] is false, states of the
   variables it compares with a term of a known range: an atom of a
   conjunction that holds, or of a disjunction that fails. A bound on one
   side leaves the other at [min_int] or [max_int]. *)
let rec tested env ~holds (c : t) =
  let rec var (e : t) =
    match e with Var x -> Some x | Conv { e; _ } -> var e | _ -> None
  in
  let atom op x t =
    match range env t with
    | None -> []
    | Some (lo, hi) -> (
        let below k = [ (x, (min_int, k)) ]
        and above k = [ (x, (k, max_int)) ] in
        match (op, holds) with
        | Lt, true | Ge, false -> below (hi - 1)
        | Le, true | Gt, false -> below hi
        | Gt, true | Le, false -> above (lo + 1)
        | Ge, true | Lt, false -> above lo
        | Eq, true | Ne, false -> [ (x, (lo, hi)) ]
        | Eq, false | Ne, true -> [])
  in
  let flip : cmp -> cmp = function
    | Lt -> Gt
    | Le -> Ge
    | Gt -> Lt
    | Ge -> Le
    | (Eq | Ne) as c -> c
  in
  match c with
  | Not c -> tested env ~holds:(not holds) c
  | And (a, b) when holds -> tested env ~holds a @ tested env ~holds b
  | Or (a, b) when not holds -> tested env ~holds a @ tested env ~holds b
  | Cmp (_, Signed, op, a, b) -> (
      (match var a with Some x -> atom op x b | None -> [])
      @ match var b with Some x -> atom (flip op) x a | None -> [])
  | _ -> []

(* {1 Well-formedness}

   [known] maps each window in scope to the bytes it is proved to hold: a
   guard's constant length, a [Within]'s [known], a [Holds] its function
   requires. Where a guard's length is a variable, [spans] maps the window to
   that variable, as a [Spans] its function requires does. A window is bound
   once, so [spans] and [places], where each window lies, are one table for
   the module.

   A [Within] or a guard that tests nothing, at a position the caller gives,
   holds its bytes only through a [Holds] or [Spans] of its function, which
   each call checks, or under a test of a [bool] parameter. At a position the
   function makes (a loop's index or frame, past a field it read) the loops'
   proofs cover it.

   The extent of a window is where it ends: a buffer's length, or what a
   [Spans] or a [bool] test states, and otherwise [open], as is every window
   opened in an [open] one. A guard tests bytes against the extent of its
   window, so a guard in an [open] window is refused, and so is a [Within]
   there that claims bytes its function does not require.

   Sums are compared once the terms they add and take away cancel, so the
   bytes past a field a walk read, [off + e] and [room - e], are those of its
   window. An integer parameter that arithmetic reads is bounded by its
   function's requires, by a test in the body, or as the position of a
   window that holds bytes.

   A [Reaches] states that a window holds a position its function takes
   the rest of the window past; each call checks it from the sums the
   tests around it make not negative, as [n > len - 2] failing makes
   [len - 2 - n]. *)

module Imap = Map.Make (Int)

exception Ill of string

type functions = (string, fn) Hashtbl.t

type cx = {
  fns : functions;
  mutable path : string;
      (** The path of the submodule of the function checked: [""] or ["M."]. *)
  bound : (int, unit) Hashtbl.t;
  spans : (int, int) Hashtbl.t;
  is : (int, t) Hashtbl.t;
      (** The term a variable is: its [Let], or the [Is] its function requires.
      *)
  answers : (int, fn * (label * t) list) Hashtbl.t;
      (** The call whose [Ok] a variable holds. *)
  places : (int, t * t) Hashtbl.t;
      (** The window and the position each window lies at. *)
  params : (int, unit) Hashtbl.t;  (** Those of the function checked. *)
  mutable fn : string;
  mutable held : (int * int) list;
      (** The windows the function checked requires, and their bytes. *)
  mutable spanned : int list;
      (** The windows whose extent the function checked requires. *)
  open_ : (int, unit) Hashtbl.t;
      (** The windows whose extent nothing states. *)
  args : (int, t list) Hashtbl.t;
      (** The arguments the jumps to a join pass each of its parameters. *)
  joins : (string, var list) Hashtbl.t;  (** The parameters of each join. *)
  jump_sums : (int, (t * t list) list) Hashtbl.t;
      (** For each parameter of a join, the argument each jump checked so far
          passes it, with the {!field-sums} known at that jump. *)
  values : (int, t list) Hashtbl.t;
      (** The values a mutable variable takes: its first and each one a [Set] of
          it assigns. *)
  parts : (int, int * t) Hashtbl.t;
      (** The term a variable a [Let_tuple] binds is a part of, and which. *)
  visiting : (int, unit) Hashtbl.t;
      (** The variables whose range is being computed. *)
  assigned : (int, int) Hashtbl.t;
      (** The variables assigned so far, each with the count of {!field-writes}
          at its last assignment: the facts stated of it before then do not
          hold. *)
  mutable writes : int;  (** The assignments so far. *)
  mutable facts : (int * (int * int)) list;
      (** The range of each variable the function checked requires, or the
          windows around the node checked establish. *)
  mutable sums : t list;
      (** The sums the function checked knows are not negative: what the tests
          around the node checked compare, and a {!constructor-Reaches} it
          requires. *)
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

(* The window a [Within] or a [Guard] of [f]'s body binds as [v], and
   where. *)
let opened (f : fn) (v : var) =
  let found = ref None in
  let rec go (e : t) =
    match e with
    | (Within { win; of_; at; _ } | Guard { win; of_; at; _ })
      when win.id = v.id ->
        found := Some (of_, at)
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

(* The [bool] parameter of [f] whose test its body starts with, where the
   window [v] its body binds is opened only where that parameter holds. *)
let guard_of (f : fn) (v : var) =
  match f.body with
  | If ((Var k : t), body, _)
    when k.ty = Bool
         && List.exists (fun (_, (p : var)) -> p.id = k.id) f.params
         && Option.is_some (opened { f with body } v) ->
      Some k
  | _ -> None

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

(* The range of [v] where it is read: what the facts state of it, within
   that of the term it is bound to. *)
let meet a b =
  match (a, b) with
  | Some (lo, hi), Some (lo', hi') -> Some (max lo lo', min hi hi')
  | Some r, None | None, Some r -> Some r
  | None, None -> None

(* Each function of [items], with the path of its submodule. *)
let rec members path acc = function
  | Fn f -> (path, f) :: acc
  | Rec fs -> List.fold_left (fun acc f -> (path, f) :: acc) acc fs
  | Sub (m, items) -> List.fold_left (members (path ^ m ^ ".")) acc items
  | Type _ | Record _ | Variant _ -> acc

let functions items =
  let fns = Hashtbl.create 16 in
  List.iter
    (fun (path, (f : fn)) -> Hashtbl.replace fns (path ^ f.name) f)
    (List.fold_left (members "") [] items);
  fns

let callee fns ~in_ name =
  match Hashtbl.find_opt fns (in_ ^ name) with
  | Some f -> Some f
  | None -> Hashtbl.find_opt fns name

let ensured env (f : fn) args =
  let arg = arg_of f args in
  List.fold_left
    (fun r -> function
      | Ensures (lo, hi) -> (
          match (range env (subst arg lo), range env (subst arg hi)) with
          | Some (l, _), Some (_, h) -> meet r (Some (l, h))
          | _ -> r)
      | Holds _ | Spans _ | Reaches _ | Is _ | Bounded _ | Decreases _ | Nat _
      | Under _ ->
          r)
    None f.requires

(* What the {!constructor-Ensures} of [f] make not negative of [q], the
   integer of the [Ok] a call of [f] with [args] answers: [q] less each lower
   term and each upper term less [q]. *)
let ensured_sums (f : fn) args (q : var) =
  let arg = arg_of f args in
  List.concat_map
    (function
      | Ensures (lo, hi) ->
          [
            Op (Int, Sub, Var q, subst arg lo);
            Op (Int, Sub, subst arg hi, Var q);
          ]
      | Holds _ | Spans _ | Reaches _ | Is _ | Bounded _ | Decreases _ | Nat _
      | Under _ ->
          [])
    f.requires

let hull a b =
  match (a, b) with
  | Some (lo, hi), Some (lo', hi') -> Some (min lo lo', max hi hi')
  | _ -> None

(* The range of the part [i] of the tuple [e] answers. *)
let rec part cx i (e : t) =
  match e with
  | Tuple es -> Option.bind (List.nth_opt es i) (range (fun _ -> None))
  | If (_, a, b) -> hull (part cx i a) (part cx i b)
  | Within { in_; _ } -> part cx i in_
  | Call (name, _) ->
      Option.bind (callee cx.fns ~in_:cx.path name) (fun f -> part cx i f.body)
  | _ -> None

(* The range of [v], [None] while it is being computed: a variable whose
   values read it is not bounded by them. *)
let rec bound cx (v : var) =
  if Hashtbl.mem cx.visiting v.id then None
  else (
    Hashtbl.replace cx.visiting v.id ();
    let r = bound_of cx v in
    Hashtbl.remove cx.visiting v.id;
    r)

and bound_of cx (v : var) =
  let facts =
    List.fold_left
      (fun r (x, r') -> if x = v.id then meet r (Some r') else r)
      None cx.facts
  in
  let term = Option.bind (Hashtbl.find_opt cx.is v.id) (value cx) in
  let hull_of = function
    | a :: rest ->
        List.fold_left (fun r a -> hull r (value cx a)) (value cx a) rest
    | [] -> None
  in
  let args = Option.bind (Hashtbl.find_opt cx.args v.id) hull_of in
  let part =
    Option.bind (Hashtbl.find_opt cx.parts v.id) (fun (i, a) -> part cx i a)
  in
  (* A fact about a variable holds where it is read, not where each of its
     values was assigned, so the values are ranged with no facts. *)
  let values =
    Option.bind (Hashtbl.find_opt cx.values v.id) (fun vs ->
        let facts = cx.facts in
        cx.facts <- [];
        let r = hull_of vs in
        cx.facts <- facts;
        r)
  in
  let answer =
    Option.bind (Hashtbl.find_opt cx.answers v.id) (fun (f, xs) ->
        ensured (bound cx) f xs)
  in
  meet facts (meet term (meet args (meet part (meet values answer))))

(* The range of [e]: a call's is what its callee's body answers. *)
and value cx (e : t) =
  match e with
  | Call (name, _) ->
      Option.bind (callee cx.fns ~in_:cx.path name) (fun f ->
          range (fun _ -> None) f.body)
  | e -> range (bound cx) e

(* Whether [e] reads one of the variables [xs]. *)
let rec mentions (xs : int list) (e : t) =
  match e with
  | Var x -> List.mem x.id xs
  | e ->
      let found = ref false in
      ignore
        (map
           (fun c ->
             if mentions xs c then found := true;
             c)
           e);
      !found

(* [f ()] where [facts] hold and [sums] are not negative. Past [f], the
   facts and sums before it hold but those of the variables [f] assigns: a
   fact of a variable assigned before [f] was stated after that assignment,
   where {!forget} dropped the older ones. *)
let under ?(sums = []) cx facts f =
  let saved = cx.facts and saved_sums = cx.sums and writes = cx.writes in
  cx.facts <- facts @ saved;
  cx.sums <- sums @ saved_sums;
  f ();
  let since =
    Hashtbl.fold
      (fun x w acc -> if w > writes then x :: acc else acc)
      cx.assigned []
  in
  cx.facts <- List.filter (fun (x, _) -> not (List.mem x since)) saved;
  cx.sums <- List.filter (fun e -> not (mentions since e)) saved_sums

(* [xs] are assigned, so what the facts and sums state of each is dropped. *)
let forget cx (xs : var list) =
  cx.writes <- cx.writes + 1;
  List.iter (fun (x : var) -> Hashtbl.replace cx.assigned x.id cx.writes) xs;
  cx.facts <-
    List.filter
      (fun (x, _) -> not (List.exists (fun (v : var) -> v.id = x) xs))
      cx.facts;
  cx.sums <-
    List.filter
      (fun e -> not (mentions (List.map (fun (v : var) -> v.id) xs) e))
      cx.sums

(* [e] as a sum of terms, each with its sign, and a constant: through the
   sums and differences of [int]s the variables are bound to, so that a
   term added and taken away cancels. *)
let rec linear cx (e : t) =
  match e with
  | Int ((Int | I64 | U64), c) -> ([], Int64.to_int c)
  | Op ((Int | I64 | U64), Add, a, b) ->
      let ta, ca = linear cx a and tb, cb = linear cx b in
      (ta @ tb, ca + cb)
  | Op ((Int | I64 | U64), Sub, a, b) ->
      let ta, ca = linear cx a and tb, cb = linear cx b in
      (ta @ List.map (fun (s, t) -> (not s, t)) tb, ca - cb)
  | Conv { from = Int | I64 | U64; into = Int | I64 | U64; e; _ } -> linear cx e
  | Var x -> (
      match Hashtbl.find_opt cx.is x.id with
      | Some
          (( Op ((Int | I64 | U64), (Add | Sub), _, _)
           | Int ((Int | I64 | U64), _) ) as a) ->
          linear cx a
      | Some (Var y as a) when y.id <> x.id && y.ty = x.ty -> linear cx a
      | Some (Length _ as a) -> ([ (true, a) ], 0)
      | _ -> ([ (true, e) ], 0))
  | e -> ([ (true, e) ], 0)

(* Terms equal as the same variable, whatever its name says. *)
let same_term (a : t) (b : t) =
  match (a, b) with Var x, Var y -> x.id = y.id | _ -> a = b

let rec cancel = function
  | [] -> []
  | (s, t) :: rest -> (
      let rec drop = function
        | [] -> None
        | (s', t') :: r when s' <> s && same_term t t' -> Some r
        | x :: r -> Option.map (fun r -> x :: r) (drop r)
      in
      match drop rest with
      | Some rest -> cancel rest
      | None -> (s, t) :: cancel rest)

(* Whether the sum of [terms] and [c] is not negative: once the terms added
   and taken away cancel, none is taken away and each added is not negative;
   or a variable a join binds is so where each value its jumps pass is. *)
let rec settled cx depth (terms, c) =
  let nonneg t =
    match range (bound cx) t with Some (lo, _) -> lo >= 0 | None -> false
  in
  let terms = cancel terms in
  match List.filter (fun (s, t) -> not (s && nonneg t)) terms with
  | [] -> c >= 0
  | (s, (Var v as t)) :: _ when depth > 0 -> (
      match Hashtbl.find_opt cx.args v.id with
      | Some (_ :: _ as values) ->
          let rest =
            let rec drop = function
              | [] -> []
              | (s', t') :: r when s' = s && same_term t t' -> r
              | x :: r -> x :: drop r
            in
            drop terms
          in
          List.for_all
            (fun a ->
              let ta, ca = linear cx a in
              let ta =
                if s then ta else List.map (fun (s, t) -> (not s, t)) ta
              in
              settled cx (depth - 1) (rest @ ta, if s then c + ca else c - ca))
            values
      | _ -> false)
  | _ -> false

let negated = List.map (fun (s, t) -> (not s, t))

(* Whether the sum of [terms] and [c], the parameter [v] of a join taken out
   with the sign [s], is not negative with [v] as each value a jump passes
   it, less a sum that jump knows not to be negative. *)
let settled_at_jumps cx (terms, c) s (v : var) =
  match (Hashtbl.find_opt cx.args v.id, Hashtbl.find_opt cx.jump_sums v.id) with
  | Some (_ :: _ as values), Some (_ :: _ as seen) ->
      let assigned = Hashtbl.fold (fun x _ acc -> x :: acc) cx.assigned [] in
      let less (terms, c) r =
        (not (mentions assigned r))
        &&
        let tr, cr = linear cx r in
        settled cx 4 (terms @ negated tr, c - cr)
      in
      List.for_all
        (fun a ->
          let ta, ca = linear cx a in
          let sum =
            if s then (terms @ ta, c + ca) else (terms @ negated ta, c - ca)
          in
          match List.filter (fun (a', _) -> a' = a) seen with
          | [] -> false
          | at -> List.for_all (fun (_, sums) -> List.exists (less sum) sums) at)
        values
  | _ -> false

(* Whether the sum [e] is not negative: as {!settled} says; or so once a sum
   known not to be negative, or two, is taken away; or so at each jump to a
   join one of whose parameters it reads. *)
let natural cx e =
  let at_jumps () =
    let terms, c = linear cx e in
    let rec pick before = function
      | [] -> false
      | (s, Var v) :: after
        when settled_at_jumps cx (List.rev_append before after, c) s v ->
          true
      | x :: after -> pick (x :: before) after
    in
    pick [] (cancel terms)
  in
  let less e r = Op (Int, Sub, e, r) in
  let known e = List.exists (fun r -> settled cx 4 (linear cx (less e r))) in
  settled cx 4 (linear cx e)
  || known e cx.sums || at_jumps ()
  || List.exists (fun r -> known (less e r) cx.sums) cx.sums

(* Whether the sums [a] and [b] are equal once their terms cancel. *)
let same cx a b =
  let ta, ca = linear cx a and tb, cb = linear cx b in
  ca = cb && cancel (ta @ List.map (fun (s, t) -> (not s, t)) tb) = []

let sum terms c =
  List.fold_left
    (fun a t -> Op (Int, Add, a, t))
    (Int (Int, Int64.of_int c))
    terms

(* [terms] without each of [ts], if it has them all. *)
let rec without ts terms =
  match ts with
  | [] -> Some terms
  | t :: ts' ->
      let rec drop = function
        | [] -> None
        | t' :: r when same_term t' t -> Some r
        | x :: r -> Option.map (fun r -> x :: r) (drop r)
      in
      Option.bind (drop terms) (without ts')

(* Whether the caller, in [known], holds a window at [at] of the window [w]
   whose bytes [n] counts: the bytes past the first [d] of a window of extent
   [n + d], so that both end at the same byte, where [d], or the window's
   position plus [d], is not negative. *)
let spans_past cx known (w : var) at (n : t) =
  let root, terms, c = place cx (Var w) in
  let terms', c' = offset at in
  let terms = terms @ terms' and c = c + c' in
  let ends x held d =
    match Hashtbl.find_opt cx.spans x with
    | Some m when same cx (Op (Int, Add, n, d)) (Var { w with id = m }) -> true
    | _ -> (
        match range (fun _ -> None) (Op (Int, Add, n, d)) with
        | Some (lo, hi) -> lo = hi && lo <= held
        | None -> same cx (Op (Int, Add, n, d)) (Int (Int, Int64.of_int held)))
  in
  Option.is_some root
  && Imap.exists
       (fun x held ->
         let r, ts, cx' = place cx (Var { w with id = x }) in
         r = root
         &&
         match without ts terms with
         | None -> false
         | Some dt ->
             let d = sum dt (c - cx') in
             ends x held d && (natural cx d || natural cx (sum (ts @ dt) c)))
       known

(* That the call of [name], [callee], whose arguments are [arg], passes a
   window [p] that spans the bytes [q] counts. *)
let meets_spans cx known name callee arg p q =
  match (arg p, arg q, rooted callee p) with
  | _
    when match guard_of callee p with
         | Some k -> arg k <> Some (Bool true)
         | None -> false ->
      (* The window opens where the caller's test holds, which establishes
         its bytes, as it does a [Within]'s there. *)
      ()
  | Some (Var w), Some (Var n), _
    when Hashtbl.find_opt cx.spans w.id = Some n.id ->
      ()
  | Some (Var w), Some (Int (_, n)), _ when holds known w (Int64.to_int n) -> ()
  | None, Some (Var n), Some (b, at)
    when match arg b with
         | Some (Var w) -> spans_at cx known w (subst arg at) n
         | _ -> false ->
      ()
  | None, Some n, Some (b, at)
    when match arg b with
         | Some (Var w) -> spans_past cx known w (subst arg at) n
         | _ -> false ->
      ()
  | _ ->
      fail_wf cx "the call of %s passes %a no window of %a bytes" name pp_var p
        pp_var q

(* Whether [e] reads parameters of [f] alone. *)
let over_params (f : fn) (e : t) =
  let ok = ref true in
  let rec go (e : t) =
    (match e with
    | Var x | Length x ->
        if not (List.exists (fun (_, (p : var)) -> p.id = x.id) f.params) then
          ok := false
    | _ -> ());
    ignore
      (map
         (fun c ->
           go c;
           c)
         e)
  in
  go e;
  !ok

(* The variable that counts the bytes of the window [w] [f] requires an
   extent of. *)
let extent_of (f : fn) (w : var) =
  List.find_map
    (function Spans (p, n) when p.id = w.id -> Some n | _ -> None)
    f.requires

(* That the call of [name], [callee], whose arguments are [arg], passes a
   position, the sum of [xs] and [k], its window [p] holds: one the extent
   it passes is not below. *)
let meets_reaches cx name callee arg p xs k =
  let args = List.map arg xs in
  match Option.bind (extent_of callee p) arg with
  | Some n
    when List.for_all Option.is_some args
         && natural cx
              (List.fold_left
                 (fun e a -> Op (Int, Sub, e, Option.get a))
                 (Op (Int, Sub, n, Int (Int, Int64.of_int k)))
                 args) ->
      ()
  | _ ->
      fail_wf cx "the call of %s passes %a, which the window %a may not hold"
        name
        Fmt.(list ~sep:(any " + ") pp_var)
        xs pp_var p

(* That a call of [name] with [args] meets its callee's requires, a
   function of the module's or of a submodule's alike. *)
let meets cx known name args =
  match callee cx.fns ~in_:cx.path name with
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
          | Spans (p, q) -> meets_spans cx known name callee arg p q
          | Reaches (p, xs, k) -> meets_reaches cx name callee arg p xs k
          | Nat e when over_params callee e ->
              if not (natural cx (subst arg e)) then
                fail_wf cx "the call of %s may make %a negative" name pp e
          | Nat _ | Under _ -> ()
          | Bounded (p, _, _) when not (over_params callee (Var p)) -> ()
          | Is (p, e) -> (
              let e = subst arg e in
              match arg p with
              | Some a when a = e -> ()
              | Some (Var x) when Hashtbl.find_opt cx.is x.id = Some e -> ()
              | _ ->
                  fail_wf cx "the call of %s passes %a no %a" name pp_var p pp e
              )
          | Bounded (p, lo, hi) -> (
              let r = Option.bind (arg p) (range (bound cx)) in
              match r with
              | Some (l, h) when lo <= l && h <= hi -> ()
              | _ ->
                  fail_wf cx
                    "the call of %s passes %a a value that may leave [%d, %d]"
                    name pp_var p lo hi)
          | Decreases _ | Ensures _ -> ())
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

(* The term each variable [e] binds with a [Let] or a [Let_tuple] is, and
   the values each mutable variable it binds takes, known before [e] is
   checked: a value a mutable variable takes later in a loop may be bound
   after a read of it. A variable is bound once. *)
let terms cx e =
  let rec go (e : t) =
    (match e with
    | Let (x, a, _) -> Hashtbl.replace cx.is x.id a
    | Mut (x, a, b) -> Hashtbl.replace cx.values x.id (a :: set_values x b)
    | Let_tuple (xs, a, _) ->
        List.iteri (fun i (x : var) -> Hashtbl.replace cx.parts x.id (i, a)) xs
    | _ -> ());
    ignore
      (map
         (fun c ->
           go c;
           c)
         e)
  in
  go e

let facts_of cx ~holds c =
  List.map (fun ((x : var), r) -> (x.id, r)) (tested (bound cx) ~holds c)

(* What [c] holding, or failing where [holds] is false, states of the two
   positions or sizes it compares: the sums it makes not negative, as
   [n > len - 2] failing makes [len - 2 - n]. *)
let rec sums_of ~holds (c : t) =
  let minus a b k = Op (Int, Sub, Op (Int, Sub, a, b), Int (Int, k)) in
  match c with
  | Not c -> sums_of ~holds:(not holds) c
  | And (a, b) when holds -> sums_of ~holds a @ sums_of ~holds b
  | Or (a, b) when not holds -> sums_of ~holds a @ sums_of ~holds b
  | Cmp ((Int | I64 | U64), Signed, op, a, b) -> (
      match (op, holds) with
      | Lt, true | Ge, false -> [ minus b a 1L ]
      | Le, true | Gt, false -> [ minus b a 0L ]
      | Gt, true | Le, false -> [ minus a b 1L ]
      | Ge, true | Lt, false -> [ minus a b 0L ]
      | Eq, true | Ne, false -> [ minus a b 0L; minus b a 0L ]
      | Eq, false | Ne, true -> [])
  | _ -> []

(* The sums not negative of [x], bound to [a]: where [a] rounds a term that
   is not negative down to a multiple of a constant, [x] and what it leaves
   of the term. *)
let rounded cx (x : var) (a : t) =
  match a with
  | Op (Int, Mul, Op (Int, Div, e, Int (_, n)), Int (_, m))
    when n = m && n > 0L && natural cx e ->
      [ Var x; Op (Int, Sub, e, Var x) ]
  | _ -> []

(* Whether the sum [e] reads no variable but [x]. *)
let rec only (x : var) (e : t) =
  match e with
  | Var y -> y.id = x.id
  | Int _ -> true
  | Op (_, (Add | Sub), a, b) -> only x a && only x b
  | _ -> false

(* The sums not negative past the statement [e]: what the test of a raise
   of Invalid_argument compares, where it did not raise. An arm of a match
   that tests what it binds states it of that variable alone, which a later
   match on the same option binds again. *)
let rec passed (e : t) =
  match e with
  | If (c, Invalid_arg _, _) -> sums_of ~holds:false c
  | If (c, _, Invalid_arg _) -> sums_of ~holds:true c
  | Match (Var _, arms) ->
      List.concat_map
        (function _, [ x ], b -> List.filter (only x) (passed b) | _ -> [])
        arms
  | _ -> []

(* The call whose [Ok] the arm [c] of a match on [a] binds [xs] to. *)
let answered cx (a : t) c (xs : var list) =
  match (a, c, xs) with
  | Call (name, args), "Ok", [ q ] ->
      Option.map (fun f -> (q, f, args)) (callee cx.fns ~in_:cx.path name)
  | _ -> None

(* The arm of a match that binds [xs], its body [b] checked by [go]: where
   it binds the [Ok] of a call, under what the callee ensures of it. *)
let arm cx answer xs go b =
  List.iter (bind cx) xs;
  match answer with
  | Some ((q : var), f, args) ->
      Hashtbl.replace cx.answers q.id (f, args);
      under ~sums:(ensured_sums f args q) cx [] (fun () -> go b)
  | None -> go b

(* The variable [x] an arm of a match on the variable [a] binds is the one an
   earlier match on [a] bound. *)
let again cx (a : t) (xs : var list) =
  match (a, xs) with
  | Var o, [ x ] -> (
      match Hashtbl.find_opt cx.is o.id with
      | Some (Var y) when y.id <> x.id -> Hashtbl.replace cx.is x.id (Var y)
      | Some _ -> ()
      | None -> Hashtbl.replace cx.is o.id (Var x))
  | _ -> ()

(* The jump to [name] with [es], recorded with the sums known at it. *)
let jumps_with_sums cx name es =
  match Hashtbl.find_opt cx.joins name with
  | Some params when List.length params = List.length es ->
      List.iter2
        (fun (x : var) a ->
          let seen =
            Option.value ~default:[] (Hashtbl.find_opt cx.jump_sums x.id)
          in
          Hashtbl.replace cx.jump_sums x.id ((a, cx.sums) :: seen))
        params es
  | _ -> ()

let rec check cx known e =
  let go = check cx known in
  let args = List.iter (fun (_, a) -> go a) in
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _ -> ()
  | Not a | Conv { e = a; _ } | Wrap (_, a) | Unwrap (_, a) | Index (_, a) ->
      go a
  | Set (x, a) ->
      go a;
      forget cx [ x ]
  | Get (a, _) | Fail a | Return a -> go a
  | While (a, b) ->
      forget cx (assigned e);
      go a;
      under cx (facts_of cx ~holds:true a) (fun () -> go b)
  | Op (_, _, a, b)
  | Cmp (_, _, _, a, b)
  | And (a, b)
  | Or (a, b)
  | Set_field (a, _, b) ->
      go a;
      go b
  | If ((Var k as a), ((Within _ | Guard { fails = Bool false; _ }) as b), c)
    when k.ty = Bool && Hashtbl.mem cx.params k.id ->
      go a;
      within cx known ~tested:true b;
      go c
  | Checked (_, _, a, b, c) -> List.iter go [ a; b; c ]
  | If (a, b, c) ->
      go a;
      let t = facts_of cx ~holds:true a and f = facts_of cx ~holds:false a in
      under ~sums:(sums_of ~holds:true a) cx t (fun () -> go b);
      under ~sums:(sums_of ~holds:false a) cx f (fun () -> go c)
  | Load { win; at; width; _ } -> access cx known "load" win at width
  | Store { win; at; width; value; _ } ->
      access cx known "store" win at width;
      go value
  | Guard { fails = Bool false; _ } -> within cx known ~tested:false e
  | Guard _ -> guard cx known e
  | Within _ -> within cx known ~tested:false e
  | Let (x, a, b) ->
      go a;
      bind cx x;
      Hashtbl.replace cx.is x.id a;
      (match a with
      | Var w when Hashtbl.mem cx.open_ w.id -> Hashtbl.replace cx.open_ x.id ()
      | _ -> ());
      under ~sums:(rounded cx x a) cx [] (fun () -> go b)
  | Mut (x, a, b) ->
      go a;
      bind cx x;
      go b
  | Let_tuple (xs, a, b) ->
      go a;
      List.iter (bind cx) xs;
      go b
  | Seq es ->
      let rec seq = function
        | [] -> ()
        | e :: rest ->
            go e;
            let facts =
              List.map (fun ((x : var), r) -> (x.id, r)) (checked e)
            in
            under ~sums:(passed e) cx facts (fun () -> seq rest)
      in
      seq es
  | Jump (name, es) ->
      jumps_with_sums cx name es;
      List.iter go es
  | Make (_, es) | Tuple es | Lane (_, es) -> List.iter go es
  | Switch (a, cases, d) ->
      go a;
      List.iter (fun (_, b) -> go b) cases;
      go d
  | Match (a, arms) ->
      go a;
      List.iter
        (fun (c, xs, b) ->
          again cx a xs;
          arm cx (answered cx a c xs) xs go b)
        arms
  | Each { vars; over; body; _ } ->
      forget cx (assigned body);
      (match over with Chunks (_, n) -> go n | Pairs _ | Items _ -> ());
      List.iter (bind cx) vars;
      go body
  | Join { name; params; body; in_ } ->
      forget cx (assigned e);
      List.iter (bind cx) params;
      Hashtbl.replace cx.joins name params;
      List.iter
        (fun ((x : var), args) -> Hashtbl.replace cx.args x.id args)
        (jumped name params ~body ~in_);
      (* The jumps first, which bind what they pass. *)
      go in_;
      go body
  | Lambda (ps, b) ->
      List.iter (fun (_, x) -> bind cx x) ps;
      go b
  | Call (name, xs) ->
      args xs;
      if Option.is_none (callee cx.fns ~in_:cx.path name) then
        fail_wf cx "calls %s, a function the module does not define" name;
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
      | Enum (a, _) | Tag a | Range a | Trailing a -> go a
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
      let _, terms, c = place cx (Var win) and terms', c' = offset at in
      let facts =
        if n > 0 then
          List.map
            (fun ((x : var), r) -> (x.id, r))
            (placed terms c n @ placed terms' c' n)
        else []
      in
      under cx facts (fun () -> check cx (Imap.add win.id n known) in_)
  | Guard { win; at; len; fails = Bool false; _ } as e ->
      (match len with
      | Var n
        when given_by_caller cx at && Hashtbl.mem cx.params n.id
             && not (tested || List.mem win.id cx.spanned) ->
          fail_wf cx
            "a guard that tests nothing of %a bytes at %a, which its caller \
             gives and its requires do not span"
            pp_var n pp at
      | _ -> ());
      guard cx known e
  | e -> check cx known e

and guard cx known = function
  | Guard { win; of_; at; len; fails; rest; ok; fail } ->
      List.iter (check cx known) [ of_; at; len; fails ];
      sized cx "guard" of_;
      bind cx win;
      Hashtbl.replace cx.places win.id (of_, at);
      Option.iter (bind cx) rest;
      (match len with Var n -> Hashtbl.replace cx.spans win.id n.id | _ -> ());
      let n = match len with Int (_, n) -> Int64.to_int n | _ -> 0 in
      let _, terms, c = place cx (Var win) and terms', c' = offset at in
      let facts =
        List.map
          (fun ((x : var), r) -> (x.id, r))
          (placed terms c n @ placed terms' c' n @ placed [ len ] 0 0)
      in
      let sums = sums_of ~holds:false fails in
      under ~sums cx facts (fun () -> check cx (Imap.add win.id n known) ok);
      check cx known fail
  | e -> check cx known e

(* The parameters among [ints] that [e] reads, through the variables bound
   to them; a difference wraps, as OCaml's [-] does, and what it reads is
   not followed. *)
let rec reads cx ints (e : t) =
  match e with
  | Var x when List.exists (fun (p : var) -> p.id = x.id) ints -> [ x ]
  | Var x -> (
      match Hashtbl.find_opt cx.is x.id with
      | Some a -> reads cx ints a
      | None -> [])
  | Op (_, Sub, _, _) -> []
  | Op (_, _, a, b) | If (_, a, b) -> reads cx ints a @ reads cx ints b
  | Conv { e; _ } | Wrap (_, e) | Unwrap (_, e) -> reads cx ints e
  | _ -> []

(* [test] each parameter an operand of a comparison reads through
   operations that do not wrap. *)
let rec compared cx ints test (e : t) =
  match e with
  | Var _ -> test (reads cx ints e)
  | Conv { e; _ } | Wrap (_, e) | Unwrap (_, e) -> compared cx ints test e
  | Op (_, (Shr | Sar | And | Or | Xor), a, b) ->
      compared cx ints test a;
      compared cx ints test b
  | _ -> ()

(* What the body of [f] does with its integer parameters [ints]: the ones a
   test bounds, and each sum with the operand of it that reads one. *)
let uses cx (f : fn) ints =
  let param (e : t) =
    match e with
    | Var x -> List.exists (fun (_, (p : var)) -> p.id = x.id) f.params
    | _ -> false
  in
  let reads = reads cx ints in
  let tested = Hashtbl.create 8 in
  let test e = List.iter (fun (x : var) -> Hashtbl.replace tested x.id ()) e in
  let summed = ref [] in
  let rec scan (e : t) =
    (match e with
    | Cmp (_, _, _, a, b) ->
        compared cx ints test a;
        compared cx ints test b
    | Guard { of_; at; len; _ } when param of_ -> test (reads at @ reads len)
    | Within { of_; at; _ } when param of_ -> test (reads at)
    | Guard { at; _ } | Within { at; _ } -> summed := (at, at) :: !summed
    | Op (Int, (Add | Mul | Shl), a, b) -> summed := (e, a) :: (e, b) :: !summed
    | _ -> ());
    ignore
      (map
         (fun c ->
           scan c;
           c)
         e)
  in
  scan f.body;
  (tested, !summed)

(* That arithmetic in [f], a function whose callers meet its requires,
   reads no integer parameter that nothing bounds: its requires, a test of
   it, or the window it places in a window [f] takes, which a guard tests or
   [f]'s requires hold. The position of a window in another one is a sum, as
   the F* rendering writes it. *)
let bounded_params cx (f : fn) =
  let ints =
    List.filter_map
      (fun (_, (x : var)) ->
        match x.ty with Rep (Int | I32 | I64 | U64) -> Some x | _ -> None)
      f.params
  in
  let rec read (e : t) =
    match e with
    | Var x -> [ x.id ]
    | Op (_, _, a, b) -> read a @ read b
    | _ -> []
  in
  let stated =
    List.concat_map
      (function
        | Bounded (x, _, _) | Is (x, _) | Spans (_, x) -> [ x.id ]
        | Nat e -> read e
        | Under _ -> []
        | Holds _ | Reaches _ | Decreases _ | Ensures _ -> [])
      f.requires
  in
  let tested, summed = uses cx f ints in
  List.iter
    (fun (e, a) ->
      List.iter
        (fun (x : var) ->
          if not (List.mem x.id stated || Hashtbl.mem tested x.id) then
            fail_wf cx
              "%a reads %a, a parameter that neither its requires nor a test \
               bound"
              pp e pp_var x)
        (reads cx ints a))
    summed

(* The range of each integer [f] requires: those it bounds, and the extent
   of a window. *)
let required_facts cx (f : fn) =
  List.concat_map
    (function
      | Bounded (x, lo, hi) ->
          if lo > hi then fail_wf cx "%a bounded by an empty range" pp_var x;
          if Hashtbl.mem cx.params x.id then [ (x.id, (lo, hi)) ] else []
      | Spans (_, n) -> [ (n.id, (0, max_length)) ]
      | Holds _ | Reaches _ | Is _ | Decreases _ | Ensures _ | Nat _ | Under _
        ->
          [])
    f.requires

(* The sums [f] knows are not negative: the extent of a window less each
   position it requires the window to hold, and each sum over its parameters
   it requires not to be negative. *)
let required_sums (f : fn) =
  List.filter_map
    (function
      | Reaches (w, xs, k) ->
          Option.map
            (fun n ->
              List.fold_left
                (fun e x -> Op (Int, Sub, e, Var x))
                (Op (Int, Sub, Var n, Int (Int, Int64.of_int k)))
                xs)
            (extent_of f w)
      | Nat e when over_params f e -> Some e
      | _ -> None)
    f.requires

(* That an [Ensures (lo, hi)] of [f] states the range of the integer of an
   [Ok] it answers, over its parameters alone. *)
let ensures cx (f : fn) lo hi =
  (match f.ret with
  | Rep _ | Result (Rep _, _) -> ()
  | _ -> fail_wf cx "ensures the range of an answer that is no integer");
  let rec go (e : t) =
    match e with
    | Var x | Length x ->
        if not (Hashtbl.mem cx.params x.id) then
          fail_wf cx "ensures a range over %a, which is not a parameter" pp_var
            x
    | e ->
        ignore
          (map
             (fun c ->
               go c;
               c)
             e)
  in
  go lo;
  go hi

(* That the requirement [r] of [f], checked, is about what [f] binds. *)
let stated cx (f : fn) = function
  | Decreases (x, _) when not (Hashtbl.mem cx.bound x.id) ->
      fail_wf cx "decreases %a, which it does not bind" pp_var x
  | Bounded (x, _, _) when not (Hashtbl.mem cx.bound x.id) ->
      fail_wf cx "bounds %a, which it does not bind" pp_var x
  | Ensures (lo, hi) -> ensures cx f lo hi
  | Reaches (w, _, _) when Option.is_none (extent_of f w) ->
      fail_wf cx "requires %a holds a position, but no extent of it" pp_var w
  | Reaches (_, xs, _)
    when not (List.for_all (fun (x : var) -> Hashtbl.mem cx.params x.id) xs) ->
      fail_wf cx "requires a window holds a position of no parameter"
  | Holds _ | Spans _ | Reaches _ | Is _ | Bounded _ | Decreases _ | Nat _
  | Under _ ->
      ()

let check_fn cx (path, (f : fn)) =
  cx.fn <- path ^ f.name;
  cx.path <- path;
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
        | Reaches _ | Bounded _ | Decreases _ | Ensures _ | Nat _ | Under _ -> k)
      Imap.empty f.requires
  in
  Hashtbl.reset cx.assigned;
  cx.facts <- required_facts cx f;
  cx.sums <- required_sums f;
  terms cx f.body;
  check cx known f.body;
  if f.requires <> [] then bounded_params cx f;
  List.iter (stated cx f) f.requires

let wf (m : modl) =
  let fns = List.rev (List.fold_left (members "") [] m.items) in
  let cx =
    {
      fns = functions m.items;
      path = "";
      bound = Hashtbl.create 64;
      spans = Hashtbl.create 16;
      is = Hashtbl.create 16;
      answers = Hashtbl.create 16;
      places = Hashtbl.create 64;
      params = Hashtbl.create 16;
      fn = m.name;
      held = [];
      spanned = [];
      open_ = Hashtbl.create 16;
      args = Hashtbl.create 16;
      joins = Hashtbl.create 16;
      jump_sums = Hashtbl.create 16;
      values = Hashtbl.create 16;
      parts = Hashtbl.create 16;
      visiting = Hashtbl.create 16;
      assigned = Hashtbl.create 16;
      writes = 0;
      facts = [];
      sums = [];
    }
  in
  match List.iter (check_fn cx) fns with
  | () -> Ok ()
  | exception Ill why -> Error why
