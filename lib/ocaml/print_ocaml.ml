(* The OCaml and OxCaml text of a module's code tree, and its interface. The
   tree takes every decision: the printer names variables apart and spells. *)

module Ir = Wire_gen.Ir
module Target = Wire_gen.Target
module Imap = Map.Make (Int)

let rt = "Wire_runtime"
let fail fmt = Fmt.invalid_arg ("Print_ocaml: " ^^ fmt)

type cx = {
  target : Target.t;
  ox : bool;  (** OxCaml: local buffers, unboxed values, modes. *)
  wide : bool;  (** The module binds [mask32]. *)
  records : (string * (string * Ir.ty) list) list;
      (** Each record's fields, by its path from the module's top. *)
  variants : (string * (string * Ir.ty list) list) list;
      (** Each variant's cases, by its path from the module's top. *)
  scope : string;  (** The path of the submodule printed, ending in a dot. *)
  fns : string list;  (** The module's functions, which no local shadows. *)
  branded : (string * int list) list;
      (** The positions of the branded windows each function takes. *)
  subs : string list;  (** The module's submodules, which no alias names. *)
}

(* The short name the module binds the runtime's module [a] to: [a], or [a]
   with underscores where a submodule of the module is named [a]. *)
let al cx a =
  let rec go n = if List.mem n cx.subs then go (n ^ "_") else n in
  go a

(* The fields of the record [name], in the submodule printed or, by its
   path, from the top. *)
let record_fields cx name =
  match List.assoc_opt (cx.scope ^ name) cx.records with
  | Some fs -> Some fs
  | None -> List.assoc_opt name cx.records

(* A window is a buffer and the offset of its first byte: a variable held as
   [orep], or none, plus a constant. *)
type win = {
  buf : string;
  off : string option;
  orep : Ir.rep;
  k : int;
  untagged : string option;
      (** On OxCaml, [off] as the [int64_u] a load of more than a byte takes,
          bound once. *)
}

(* How a variable is read: as itself, through the [ref] of a slot on OCaml,
   as an OxCaml [let mutable], through a [Target.cell], or as a window. *)
type slot =
  | Plain of string
  | Deref of string
  | Mutable of string
  | Cell of string
  | Win of win

type env = {
  cx : cx;
  vars : slot Imap.t;
  names : (string, unit) Hashtbl.t;  (** The names the function binds. *)
  loops : string list;  (** The joins in scope that jump to themselves. *)
  closure : bool;  (** Inside a closure, where a [Return] raises. *)
  raises : bool ref;  (** A [Return] raised: the function catches it. *)
  brands : (int * string) list;
      (** The branded windows of the function, by id: the names of their
          ['b Buf.t], which a call passes on to a branded parameter. *)
}

(* {1 Names} *)

(* The constructor [n] of a variant of the module, named by its type's path,
   [Body.t.Case_1]: [Body.Case_1] and its type, [Body.t]. *)
let constructor n =
  match List.rev (String.split_on_char '.' n) with
  | c :: t :: up when t <> "" && Char.lowercase_ascii t.[0] = t.[0] ->
      let up = String.concat "" (List.rev_map (fun m -> m ^ ".") up) in
      Some (up ^ c, up ^ t)
  | _ -> None

let keywords =
  [ "and"; "as"; "asr"; "assert"; "begin"; "class"; "constraint"; "do";
    "done"; "downto"; "else"; "end"; "exception"; "exclave_"; "external";
    "false"; "for"; "fun"; "function"; "functor"; "global_"; "if"; "in";
    "include"; "inherit"; "initializer"; "land"; "lazy"; "let"; "local_";
    "lor"; "lsl"; "lsr"; "lxor"; "match"; "method"; "mod"; "module";
    "mutable"; "new"; "nonrec"; "object"; "of"; "once_"; "open"; "or";
    "private"; "rec"; "sig"; "stack_"; "struct"; "then"; "to"; "true"; "try";
    "type"; "unique_"; "val"; "virtual"; "when"; "while"; "with" ]
[@@ocamlformat "disable"]

(* The names the printer's own text reads, which no local shadows. *)
let reserved =
  [ "cast"; "mask32"; "uint32_eq"; "sint32_eq"; "min_int"; "invalid_arg";
    "raise_notrace"; "not"; "ref"; "ignore"; "fst"; "snd" ]
[@@ocamlformat "disable"]

let fresh env base =
  let base = if List.mem base keywords then base ^ "_" else base in
  let rec go i =
    let n = if i = 1 then base else Fmt.str "%s_%d" base i in
    if Hashtbl.mem env.names n then go (i + 1)
    else (
      Hashtbl.add env.names n ();
      n)
  in
  go 1

let bind env (v : Ir.var) slot = { env with vars = Imap.add v.id slot env.vars }

(* [v] under a name of its own, as a window where it is one. *)
let bind_var env (v : Ir.var) =
  let n = fresh env v.name in
  let slot =
    match v.ty with
    | Window -> Win { buf = n; off = None; orep = Int; k = 0; untagged = None }
    | _ -> Plain n
  in
  (bind env v slot, n)

let slot env (v : Ir.var) =
  match Imap.find_opt v.id env.vars with
  | Some s -> s
  | None -> fail "the variable %s (%d) is not bound" v.name v.id

(* [uses text name] is [true] iff the identifier [name] occurs in [text],
   unqualified by a module; with [~dot], as the
   module of a path. *)
let uses ?(dot = false) text name =
  let n = String.length name and len = String.length text in
  let ident c =
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
    | _ -> false
  in
  let after j =
    if dot then j + n < len && text.[j + n] = '.'
    else j + n = len || not (ident text.[j + n])
  in
  let rec from i =
    match String.index_from_opt text i name.[0] with
    | None -> false
    | Some j when j + n > len -> false
    | Some j ->
        String.sub text j n = name
        && (j = 0 || not (ident text.[j - 1] || text.[j - 1] = '.'))
        && after j
        || from (j + 1)
  in
  n > 0 && from 0

(* {1 The tree} *)

let errors_of (e : Ir.error) : Ir.t list =
  match e with
  | Eof { expected; got } -> [ expected; got ]
  | Enum (v, _) | Tag v | Range v | Trailing v | Constraint (_, Some v) -> [ v ]
  | Constraint (_, None) | Static _ -> []

(* The variables a node reads or assigns itself. *)
let reads (e : Ir.t) : Ir.var list =
  match e with
  | Var v | Set (v, _) | Length v | Index (v, _) -> [ v ]
  | Load { win; _ } | Store { win; _ } -> [ win ]
  | Each { over = Chunks (v, _); _ } -> [ v ]
  | Each { over = Pairs (a, b); _ } -> [ a; b ]
  | Each { over = Items l; _ } -> [ l ]
  | _ -> []

(* The terms [e] holds. A window over a variable that its body does not read
   prints nothing of that variable, so its [of_] is not one of them; nor are
   the [of_] and [at] of a window its body does not read. *)
let rec children (e : Ir.t) : Ir.t list =
  match e with
  | Var _ | Int _ | Bool _ | Length _ | Load _ | Extern _ | Invalid_arg _
  | Str _ ->
      []
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> [ a; b; c ]
  | Not a
  | Conv { e = a; _ }
  | Wrap (_, a)
  | Unwrap (_, a)
  | Index (_, a)
  | Store { value = a; _ }
  | Set (_, a)
  | Fail a
  | Return a
  | Get (a, _)
  | Lambda (_, a) ->
      [ a ]
  | Guard { win; of_; at; fails = Bool false; ok = in_; _ }
  | Within { win; of_; at; in_; _ } ->
      (* A window its body does not read prints nothing but the body. *)
      if read win in_ then [ of_; at; in_ ] else [ in_ ]
  | Guard { win; of_; at; len; fails; ok; fail; _ } ->
      opened win of_ ok @ [ at; len; fails; ok; fail ]
  | Let (_, a, b)
  | Mut (_, a, b)
  | Let_tuple (_, a, b)
  | While (a, b)
  | Set_field (a, _, b) ->
      [ a; b ]
  | Seq l | Tuple l | Make (_, l) | Jump (_, l) | Lane (_, l) -> l
  | Switch (a, cases, d) -> (a :: List.map snd cases) @ [ d ]
  | Match (a, arms) -> a :: List.map (fun (_, _, b) -> b) arms
  | Each { over = Chunks (_, n); body; _ } -> [ n; body ]
  | Each { over = Pairs _ | Items _; body; _ } -> [ body ]
  | Join { body; in_; _ } -> [ body; in_ ]
  | Call (_, args) | Rt (_, args) -> List.map snd args
  | Apply (f, args) -> f :: List.map snd args
  | Err { at; error; _ } -> at :: errors_of error
  | Catch { body; handler; _ } -> [ body; handler ]

and opened win of_ body =
  match of_ with Var _ when not (read win body) -> [] | _ -> [ of_ ]

(* Whether [e] reads [v] where it prints it: {!children} of a window, whose
   test of its body is asked only where [v] is in its [of_] or [at], so
   that nested windows are not each walked again at every level. *)
and read (v : Ir.var) (e : Ir.t) =
  List.exists (fun (w : Ir.var) -> w.id = v.id) (reads e)
  ||
  match e with
  | Guard { win; of_; at; fails = Bool false; ok = in_; _ }
  | Within { win; of_; at; in_; _ } ->
      read v in_ || ((read v of_ || read v at) && read win in_)
  | Guard { win; of_; at; len; fails; ok; fail; _ } -> (
      List.exists (read v) [ at; len; fails; ok; fail ]
      || (read v of_ && match of_ with Var _ -> read win ok | _ -> true))
  | e -> List.exists (read v) (children e)

let rec exists f e = f e || List.exists (exists f) (children e)

(* The loads and stores of more than a byte in [e] of the windows [ids] or
   of a window at a constant offset in one. *)
let rec multi_byte ids (e : Ir.t) =
  let below ids = List.fold_left (fun n c -> n + multi_byte ids c) 0 in
  match e with
  | (Load { win; width; _ } | Store { win; width; _ })
    when width <> W8 && List.mem win.id ids ->
      1 + below ids (children e)
  | Guard { win = w; of_ = Var v; at = Int _; _ }
  | Within { win = w; of_ = Var v; at = Int _; _ }
    when List.mem v.id ids ->
      below (w.id :: ids) (children e)
  | _ -> below ids (children e)

let occurs (v : Ir.var) e =
  exists (fun e -> List.exists (fun (w : Ir.var) -> w.id = v.id) (reads e)) e

(* Whether a local function or a closure in [e] reads [v]. *)
let rec captured v (e : Ir.t) =
  match e with
  | Join { body; in_; _ } -> occurs v body || captured v in_
  | Lambda (_, b) -> occurs v b
  | e -> List.exists (captured v) (children e)

let jumps name e =
  exists (function Ir.Jump (j, _) -> String.equal j name | _ -> false) e

let rec joins acc (e : Ir.t) =
  let acc = match e with Join { name; _ } -> name :: acc | _ -> acc in
  List.fold_left joins acc (children e)

(* {1 Types} *)

let carrier_module : Ir.carrier -> string = function
  | U8 -> "UInt8"
  | U16 -> "UInt16"
  | U32 -> "UInt32"
  | U63 -> "UInt63"
  | U64 -> "UInt64"
  | S8 -> "SInt8"
  | S16 -> "SInt16"
  | S32 -> "SInt32"
  | F32 -> "Float32"
  | F64 -> "Float"

let need_ox cx what = if not cx.ox then fail "%s on OCaml" what

let rep_ty cx : Ir.rep -> string = function
  | Int -> "int"
  | I32 -> if cx.ox then "int32_u" else "int32"
  | I64 -> "int64"
  | U64 ->
      need_ox cx "int64_u";
      "int64_u"

(* [t] as OCaml writes it; a type the caller picks is ['a] where [quote], the
   locally abstract [a] of its function otherwise. A tuple is unboxed on
   OxCaml, except where a type constructor holds it ([boxed]): a [result] or
   a [list] holds values. *)
let rec ty ?(quote = false) ?(boxed = false) cx (t : Ir.ty) =
  let arg = ty ~quote ~boxed:true cx in
  match t with
  | Rep r -> rep_ty cx r
  | Bool -> "bool"
  | Unit -> "unit"
  | Carrier (F32 | F64) -> "float"
  | Carrier c -> Fmt.str "%s.%s.t" rt (carrier_module c)
  | String -> "string"
  | Slice -> "Bytesrw.Bytes.Slice.t"
  | Fixed (_, t) -> ty ~quote ~boxed cx t
  | Window -> "bytes"
  | Array t -> arg t ^ " array"
  | Ref t -> arg t ^ " ref"
  | Option t -> arg t ^ " option"
  | List t -> arg t ^ " list"
  | Tuple ts ->
      Fmt.str "%s(%s)"
        (if cx.ox && not boxed then "#" else "")
        (String.concat " * " (List.map arg ts))
  | Result (a, b) -> Fmt.str "(%s, %s) result" (arg a) (arg b)
  | Named s -> s
  | Poly s -> if quote then "'" ^ s else s
  | Fun (args, r) -> Fmt.str "(%s)" (arrows ~quote cx args r)
  | Local t -> ty ~quote ~boxed cx t ^ if cx.ox then " @ local" else ""
  | Lanes _ ->
      need_ox cx "SIMD lanes";
      rt ^ ".Vec.t"
  | Err -> rt ^ ".Error.t"

and arrows ~quote cx args r =
  let one ((l : Ir.label), t) =
    match (l, t) with
    | Pos, t -> ty ~quote cx t
    | Lab l, t -> l ^ ":" ^ ty ~quote cx t
    | Opt l, (Ir.Option t | t) -> "?" ^ l ^ ":" ^ ty ~quote ~boxed:true cx t
  in
  String.concat " -> " (List.map one args @ [ ty ~quote cx r ])

let rec polys acc (t : Ir.ty) =
  match t with
  | Poly s -> if List.mem s acc then acc else acc @ [ s ]
  | Array t | Ref t | Option t | List t | Local t -> polys acc t
  | Tuple ts -> List.fold_left polys acc ts
  | Result (a, b) -> polys (polys acc a) b
  | Fun (args, r) -> polys (List.fold_left polys acc (List.map snd args)) r
  | Rep _ | Bool | Unit | Carrier _ | String | Slice | Fixed _ | Window
  | Named _ | Lanes _ | Err ->
      acc

(* {1 Integers} *)

let max31 = Int64.of_int ((1 lsl 30) - 1)
let min31 = Int64.(sub (neg max31) 1L)

(* A mask of low bits is written in hexadecimal. *)
let is_mask n = Int64.compare n 9L > 0 && Int64.(logand n (add n 1L)) = 0L
let digits n = if is_mask n then Fmt.str "0x%Lx" n else Int64.to_string n

(* The literal [n] held as [rep]: an [int] past 31 bits goes through [int64],
   so the module compiles where ints have 32
   bits and refuses to load there. *)
let lit cx (rep : Ir.rep) n =
  let neg s = if Int64.compare n 0L < 0 then "(" ^ s ^ ")" else s in
  match rep with
  | Int ->
      if cx.wide && n = 0xffff_ffffL then "mask32"
      else if Int64.compare n max31 > 0 || Int64.compare n min31 < 0 then
        Fmt.str "(Int64.to_int %s)" (neg (Int64.to_string n ^ "L"))
      else neg (digits n)
  | I32 -> neg ((if cx.ox then "#" else "") ^ digits n ^ "l")
  | I64 -> neg (digits n ^ "L")
  | U64 ->
      need_ox cx "int64_u";
      if Int64.compare n 0L >= 0 then "#" ^ digits n ^ "L"
      else if Int64.equal n Int64.min_int then "(-#9223372036854775808L)"
      else Fmt.str "(-#%sL)" (digits (Int64.neg n))

let modl cx : Ir.rep -> string = function
  | Int -> "Int"
  | I32 -> if cx.ox then al cx "Int32_u" else "Int32"
  | I64 -> "Int64"
  | U64 ->
      need_ox cx "int64_u";
      al cx "U"

let infix : Ir.op -> string = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Rem -> "mod"
  | And -> "land"
  | Or -> "lor"
  | Xor -> "lxor"
  | Shl -> "lsl"
  | Shr -> "lsr"
  | Sar -> "asr"
  | Min -> "min"
  | Max -> "max"

let named : Ir.op -> string = function
  | Add -> "add"
  | Sub -> "sub"
  | Mul -> "mul"
  | Div -> "div"
  | Rem -> "rem"
  | And -> "logand"
  | Or -> "logor"
  | Xor -> "logxor"
  | Shl -> "shift_left"
  | Shr -> "shift_right_logical"
  | Sar -> "shift_right"
  | Min -> "min"
  | Max -> "max"

(* [a op b] on values held as [rep]; a shift's count is an [int]. *)
let op cx (rep : Ir.rep) (o : Ir.op) a b =
  match (rep, o) with
  | Int, (Min | Max) -> Fmt.str "(Int.%s %s %s)" (named o) a b
  | Int, _ -> Fmt.str "(%s %s %s)" a (infix o) b
  | r, _ -> Fmt.str "(%s.%s %s %s)" (modl cx r) (named o) a b

let symbol : Ir.cmp -> string = function
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="

(* The type annotation lets the stock compiler compare two integers inline;
   [int64_u] compares through [U.compare] or the runtime's one unsigned
   comparison. *)
let cmp cx (rep : Ir.rep) (sign : Ir.sign) (c : Ir.cmp) a b =
  let s = symbol c in
  let unsigned = sign = Unsigned && c <> Eq && c <> Ne in
  match (rep, unsigned) with
  | Int, false -> Fmt.str "((%s : int) %s %s)" a s b
  | Int, true -> Fmt.str "((%s + min_int : int) %s %s + min_int)" a s b
  | I32, false when not cx.ox -> Fmt.str "((%s : int32) %s %s)" a s b
  | I64, false -> Fmt.str "((%s : int64) %s %s)" a s b
  | (I32 | I64), _ ->
      let f = if unsigned then "unsigned_compare" else "compare" in
      Fmt.str "(%s.%s %s %s %s 0)" (modl cx rep) f a b s
  | U64, false -> Fmt.str "(%s.compare %s %s %s 0)" (al cx "U") a b s
  | U64, true -> Fmt.str "(%s.unsigned_compare %s %s %s 0)" (al cx "B") a b s

(* The value [x] held as [from], held as [into]: [sign] says how a narrower
   value widens. *)
let conv cx ~(from : Ir.rep) ~(into : Ir.rep) ~(sign : Ir.sign) x =
  let unsigned = sign = Unsigned in
  let m32 = modl cx I32 in
  match (from, into) with
  | Int, Int | I32, I32 | I64, I64 | U64, U64 -> x
  | Int, I32 -> Fmt.str "(%s.of_int %s)" m32 x
  | Int, I64 -> Fmt.str "(Int64.of_int %s)" x
  | Int, U64 -> Fmt.str "(%s.of_int %s)" (modl cx U64) x
  | I32, Int ->
      if unsigned then
        Fmt.str "(%s.to_int %s land %s)" m32 x (lit cx Int 0xffff_ffffL)
      else Fmt.str "(%s.to_int %s)" m32 x
  | I32, I64 ->
      let x =
        if cx.ox then Fmt.str "(%s.to_int32 %s)" (al cx "Int32_u") x else x
      in
      let v = Fmt.str "(Int64.of_int32 %s)" x in
      if unsigned then Fmt.str "(Int64.logand %s 0xffffffffL)" v else v
  | I32, U64 ->
      let v = Fmt.str "(%s.of_int32_u %s)" (modl cx U64) x in
      if unsigned then Fmt.str "(%s.logand %s #0xffffffffL)" (al cx "U") v
      else v
  | I64, Int -> Fmt.str "(Int64.to_int %s)" x
  | I64, I32 ->
      if cx.ox then
        Fmt.str "(%s.of_int32 (Int64.to_int32 %s))" (al cx "Int32_u") x
      else Fmt.str "(Int64.to_int32 %s)" x
  | I64, U64 -> Fmt.str "(%s.of_int64 %s)" (modl cx U64) x
  | U64, Int -> Fmt.str "(%s.to_int %s)" (al cx "U") x
  | U64, I32 -> Fmt.str "(%s.to_int32_u %s)" (al cx "U") x
  | U64, I64 -> Fmt.str "(%s.to_int64 %s)" (al cx "U") x

(* The rep of a carrier's value in the walk. *)
let walk_rep : Ir.carrier -> Ir.rep = function
  | U64 | F64 -> I64
  | F32 -> I32
  | U8 | U16 | U32 | U63 | S8 | S16 | S32 -> Int

(* {1 Loads and stores} *)

let suffix : Ir.endian -> string = function Big -> "be" | Little -> "le"

(* The address [at] bytes into [w]: an [int], or on OxCaml an [int64_u] for a
   load of more than a byte ([u16be_at]), which takes the field's distance
   itself so that a block's loads share one addition. *)
let addr cx w ~at ~(width : Ir.width) =
  let k = w.k + at in
  let plus o = if k = 0 then o else Fmt.str "(%s + %d)" o k in
  match (w.off, w.orep, width) with
  | None, _, _ -> `Int (string_of_int k)
  | Some o, Int, W8 -> `Int (plus o)
  | Some o, Int, _ when not cx.ox -> `Int (plus o)
  | Some o, Int, _ ->
      let u =
        match w.untagged with
        | Some u -> u
        | None -> Fmt.str "(%s.of_int %s)" (al cx "Int64_u") o
      in
      `At
        (if k = 0 then u else Fmt.str "(%s.add %s #%dL)" (al cx "Int64_u") u k)
  | Some o, U64, W8 -> `Int (Fmt.kstr plus "(%s.offset %s)" (al cx "B") o)
  | Some o, U64, _ ->
      `At
        (if k = 0 then o
         else
           Fmt.str "(%s.add %s %s)" (al cx "U") o (lit cx U64 (Int64.of_int k)))
  | Some _, (I32 | I64), _ -> fail "a window at an int32 or int64 offset"

let int_addr cx w ~at = match addr cx w ~at ~width:W8 with `Int a | `At a -> a
let unchecked cx = if cx.ox then al cx "L" else rt ^ ".Unchecked"

let load_name (width : Ir.width) endian =
  let e = suffix endian in
  match width with
  | W8 -> "u8"
  | W16 -> "u16" ^ e
  | W32 -> "i32" ^ e
  | W64 -> "i64" ^ e

let load cx w ~at ~(width : Ir.width) ~endian ~(sign : Ir.sign) ~into =
  let name = load_name width endian in
  let raw =
    match addr cx w ~at ~width with
    | `Int a -> Fmt.str "(%s.%s %s %s)" (unchecked cx) name w.buf a
    | `At a -> Fmt.str "(%s.%s_at %s %s)" (unchecked cx) name w.buf a
  in
  let raw, (from : Ir.rep) =
    match (width, sign) with
    | (W8 | W16), Signed ->
        let n = if width = W8 then 8 else 16 in
        ( Fmt.str "((%s lsl (Sys.int_size - %d)) asr (Sys.int_size - %d))" raw n
            n,
          Int )
    | (W8 | W16), Unsigned -> (raw, Int)
    | W32, _ -> (raw, I32)
    | W64, _ -> (raw, if cx.ox then U64 else I64)
  in
  conv cx ~from ~into ~sign raw

(* A store of [value], held as [vrep]. OxCaml stores a 32-bit word from an
   [int64_u] ([set_u32be]). *)
let store cx w ~at ~(width : Ir.width) ~endian ~value ~(vrep : Ir.rep) =
  let e = suffix endian in
  let name, (want : Ir.rep) =
    match width with
    | W8 -> ("set_u8", Int)
    | W16 -> ("set_u16" ^ e, Int)
    | W32 when cx.ox && vrep = U64 -> ("set_u32" ^ e, U64)
    | W32 -> ("set_i32" ^ e, I32)
    | W64 -> ("set_i64" ^ e, if cx.ox then U64 else I64)
  in
  let v = conv cx ~from:vrep ~into:want ~sign:Unsigned value in
  match addr cx w ~at ~width with
  | `Int a -> Fmt.str "(%s.%s %s %s %s)" (unchecked cx) name w.buf a v
  | `At a -> Fmt.str "(%s.%s_at %s %s %s)" (unchecked cx) name w.buf a v

(* {1 Text} *)

(* Whether [s] reads as one argument: a name, a path or a literal, or text
   inside one pair of parentheses. *)
let atomic s =
  let n = String.length s in
  let rec plain i =
    i >= n
    ||
    match s.[i] with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' | '#' ->
        plain (i + 1)
    | _ -> false
  in
  let rec closes i depth str =
    if i >= n then false
    else
      match (s.[i], str) with
      | '\\', true -> closes (i + 2) depth str
      | '"', _ -> closes (i + 1) depth (not str)
      | _, true -> closes (i + 1) depth str
      | ('(' | '{' | '['), _ -> closes (i + 1) (depth + 1) str
      | (')' | '}' | ']'), _ ->
          if depth = 1 then i = n - 1 else closes (i + 1) (depth - 1) str
      | _ -> closes (i + 1) depth str
  in
  (n > 0 && plain 0)
  || (n > 1 && s.[0] = '!' && plain 1)
  || (n > 1 && (s.[0] = '(' || s.[0] = '{') && closes 0 0 false)

let paren s = if atomic s then s else "(" ^ s ^ ")"

let ident s =
  String.length s > 0
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
         | _ -> false)
       s

(* {1 Inference}

   What a term holds, read from its variables' types: the rep an operand of a
   load, a store or a conversion is held as. *)

let field_ty cx name f =
  match record_fields cx name with
  | Some fields -> List.assoc_opt f fields
  | None -> None

let rec rep_of cx (e : Ir.t) : Ir.rep option =
  match e with
  | Var { ty = Rep r; _ } -> Some r
  | Int (r, _) | Op (r, _, _, _) | Checked (r, _, _, _, _) -> Some r
  | Conv { into; _ } | Load { into; _ } -> Some into
  | Length _ -> Some Int
  | Index ({ ty = Array (Rep r); _ }, _) -> Some r
  | Unwrap (c, _) -> Some (walk_rep c)
  | Get (Var { ty = Named n; _ }, f) -> (
      match field_ty cx n f with Some (Rep r) -> Some r | _ -> None)
  | Let (_, _, b)
  | Mut (_, _, b)
  | Let_tuple (_, _, b)
  | Within { in_ = b; _ }
  | Join { in_ = b; _ } ->
      rep_of cx b
  | If (_, a, b) | Guard { ok = a; fail = b; _ } -> (
      match rep_of cx a with Some r -> Some r | None -> rep_of cx b)
  | Seq l -> ( match List.rev l with x :: _ -> rep_of cx x | [] -> None)
  | Lane ((Extract _ | Sum), _) -> Some Int
  | _ -> None

let is_bool (e : Ir.t) =
  match e with
  | Bool _ | Cmp _ | Not _ | And _ | Or _ | Var { ty = Bool; _ } -> true
  | Lane (All_zero, _) -> true
  | _ -> false

let rec lane_bits (e : Ir.t) =
  match e with
  | Var { ty = Lanes (_, W8); _ } | Lane (Gather8, _) -> Some 8
  | Var { ty = Lanes _; _ } | Lane (Gather, _) -> Some 32
  | Lane ((Lop _ | Lcmp _ | Before), args) -> List.find_map lane_bits args
  | _ -> None

(* {1 Errors} *)

let lit_i64 v =
  if Int64.compare v 0L < 0 then Fmt.str "(%LdL)" v else Fmt.str "%LdL" v

let predicate (p : Wire.Error.predicate) =
  rt ^ ".Error."
  ^
  match p with
  | Where -> "Where"
  | Field -> "Field"
  | Action -> "Action"
  | Per_byte -> "Per_byte"

let error_kind (k : Wire.Error.kind) =
  let e = rt ^ ".Error." in
  match k with
  | Unexpected_eof { expected; got } ->
      Fmt.str "%sUnexpected_eof { expected = %d; got = %d }" e expected got
  | Trailing_bytes n -> Fmt.str "(%sTrailing_bytes %d)" e n
  | Invalid_enum { value; valid } ->
      Fmt.str "%sInvalid_enum { value = %d; valid = [ %s ] }" e value
        (String.concat "; " (List.map string_of_int valid))
  | Invalid_tag n -> Fmt.str "(%sInvalid_tag %s)" e (lit_i64 n)
  | Missing_terminator -> e ^ "Missing_terminator"
  | Non_zero_padding -> e ^ "Non_zero_padding"
  | Value_out_of_range { value } ->
      Fmt.str "%sValue_out_of_range { value = %s }" e (lit_i64 value)
  | Zero_divisor -> e ^ "Zero_divisor"
  | Constraint_failed { which; value } ->
      Fmt.str "%sConstraint_failed { which = %s; value = %s }" e
        (predicate which)
        (match value with
        | None -> "None"
        | Some v -> Fmt.str "(Some %s)" (lit_i64 v))
  | Encoding_rule s -> Fmt.str "(%sEncoding_rule %S)" e s

(* {1 Terms} *)

(* The name of [v], [_] first where [body] does not read it. *)
let unused n v body = if occurs v body then n else "_" ^ n

let bind_vars env vs body =
  List.fold_left
    (fun (env, ns) v ->
      let env, n = bind_var env v in
      (env, ns @ [ unused n v body ]))
    (env, []) vs

let var env v =
  match slot env v with
  | Plain n | Mutable n -> n
  | Deref n -> "!" ^ n
  | Cell n -> Fmt.str "%s.%s.cell" n (al env.cx "B")
  | Win w -> w.buf

let window env (v : Ir.var) =
  match slot env v with
  | Win w -> w
  | Plain n -> { buf = n; off = None; orep = Int; k = 0; untagged = None }
  | Deref _ | Mutable _ | Cell _ -> fail "the window %s is mutable" v.name

let set env (v : Ir.var) x =
  match (slot env v, v.ty) with
  | (Deref n | Plain n), Ref _ | Deref n, _ -> Fmt.str "(%s := %s)" n x
  | Mutable n, _ -> Fmt.str "(%s <- %s)" n x
  | Cell n, _ -> Fmt.str "(%s.%s.cell <- %s)" n (al env.cx "B") x
  | (Plain _ | Win _), _ ->
      fail "an assignment of %s, which is immutable" v.name

let unwrap cx (c : Ir.carrier) x =
  let m = Fmt.str "%s.%s" rt (carrier_module c) in
  match c with
  | U8 | U16 | S8 | S16 -> Fmt.str "(%s : %s.t :> int)" x m
  | U32 | S32 | U63 -> Fmt.str "(%s.to_int %s)" m x
  | U64 -> Fmt.str "(%s.to_int64 %s)" m x
  | F32 ->
      if cx.ox then Fmt.str "(%s.Target.float32_bits %s)" rt x
      else Fmt.str "(%s.to_bits %s)" m x
  | F64 -> Fmt.str "(Int64.bits_of_float %s)" x

(* Whether [v] is one of the windows [brands] that carry a brand, and the
   type of one. *)
let branded brands (v : Ir.var) =
  List.exists (fun (w : Ir.var) -> w.id = v.id) brands

let brand_ty = "'b " ^ rt ^ ".Buf.t"

(* The parameters of a function or a closure, each named apart, an unused
   one with a leading [_], [local] where the function takes it so on
   OxCaml. *)
let params_text ?(brands = []) ?(inferred = fun _ -> false) env params ~body
    ~locals =
  let cx = env.cx in
  List.fold_left
    (fun (env, text) ((l : Ir.label), (v : Ir.var)) ->
      let env, n = bind_var env v in
      let n = unused n v body in
      let local =
        cx.ox && List.exists (fun (w : Ir.var) -> w.id = v.id) locals
      in
      let annot =
        (if branded brands v then brand_ty else ty cx v.ty)
        ^ if local then " @ local" else ""
      in
      let p =
        match l with
        | Pos when v.ty = Unit && n.[0] = '_' -> "()"
        | Pos when inferred (l, v) -> n
        | Pos -> Fmt.str "(%s : %s)" n annot
        | Lab l when inferred (Lab l, v) ->
            if n = l then "~" ^ n else Fmt.str "~%s:%s" l n
        | Lab l when n = l -> Fmt.str "~(%s : %s)" n annot
        | Lab l -> Fmt.str "~%s:(%s : %s)" l n annot
        | Opt l when n = l -> "?" ^ l
        | Opt l -> Fmt.str "?%s:%s" l n
      in
      (env, if text = "" then p else text ^ " " ^ p))
    (env, "") params

(* The offset [a] of [rep] past the window [base]. *)
let window_at cx base rep a =
  let k = Int64.of_int base.k in
  match base.off with
  | None when base.k = 0 -> a
  | None -> op cx rep Add a (lit cx rep k)
  | Some o ->
      let o =
        if base.k = 0 then o else op cx base.orep Add o (lit cx base.orep k)
      in
      op cx rep Add (conv cx ~from:base.orep ~into:rep ~sign:Unsigned o) a

(* [term env ~tail e] is the text of [e], in tail position of its function
   where [tail]. A binding or a test reads as a [let] or an [if] whose body
   follows; anything else is one expression. *)
let rec term env ~tail (e : Ir.t) =
  let cx = env.cx in
  match e with
  | Var v -> var env v
  | Int (rep, n) -> lit cx rep n
  | Bool b -> string_of_bool b
  | Op (rep, ((Shl | Shr | Sar) as o), a, b) when rep <> Int ->
      op cx rep o (expr env a) (int_of env b)
  | Op (rep, o, a, b) -> op cx rep o (expr env a) (expr env b)
  | Checked (rep, o, a, b, d) -> checked env rep o a b d
  | Cmp (_, _, c, a, b) when is_bool a || is_bool b ->
      Fmt.str "((%s : bool) %s %s)" (expr env a) (symbol c) (expr env b)
  | Cmp (rep, sign, c, a, b) -> cmp cx rep sign c (expr env a) (expr env b)
  | Not a -> Fmt.str "(not %s)" (expr env a)
  | And (a, b) -> Fmt.str "(%s && %s)" (expr env a) (expr env b)
  | Or (a, b) -> Fmt.str "(%s || %s)" (expr env a) (expr env b)
  | Conv { from; into; sign; e } -> conv cx ~from ~into ~sign (expr env e)
  | Wrap (c, x) -> wrap env c x
  | Unwrap (c, x) -> unwrap cx c (expr env x)
  | Length v -> (
      match v.ty with
      | Array _ -> Fmt.str "(Array.length %s)" (var env v)
      | String | Fixed (_, String) -> Fmt.str "(String.length %s)" (var env v)
      | Slice | Fixed (_, Slice) ->
          Fmt.str "(Bytesrw.Bytes.Slice.length %s)" (var env v)
      | List _ -> Fmt.str "(List.length %s)" (var env v)
      | _ -> Fmt.str "(Bytes.length %s)" (var env v))
  | Index (a, i) -> Fmt.str "(Array.unsafe_get %s %s)" (var env a) (expr env i)
  | Load { win; at; width; endian; sign; into } ->
      load cx (window env win) ~at ~width ~endian ~sign ~into
  | Store { win; at; width; endian; value } ->
      let vrep = Option.value ~default:Ir.Int (rep_of cx value) in
      store cx (window env win) ~at ~width ~endian ~value:(expr env value) ~vrep
  | Guard { win; of_; at; fails = Bool false; ok; _ } ->
      (* A guard that cannot fail opens the window with no test. *)
      let env', pre = open_window env win of_ at ~in_:ok in
      pre ^ term env' ~tail ok
  | Guard { win; of_; at; fails; ok; fail; _ } ->
      let fails = expr env fails and fail = branch env ~tail fail in
      let env', pre = open_window env win of_ at ~in_:ok in
      Fmt.str "if %s then %s else\n%s%s" fails fail pre (term env' ~tail ok)
  | Within { win; of_; at; in_; _ } ->
      let env', pre = open_window env win of_ at ~in_ in
      pre ^ term env' ~tail in_
  | Let (v, x, body) ->
      let x = bound env v x in
      let env', n = bind_var env v in
      Fmt.str "let %s = %s in\n%s" (unused n v body) x (term env' ~tail body)
  | Mut (v, x, body) -> mut env ~tail v x body
  | Set (v, x) -> set env v (expr env x)
  | Seq [] -> "()"
  | Seq [ x ] -> term env ~tail x
  | Seq l ->
      let rec go = function
        | [] -> []
        | [ x ] -> [ term env ~tail x ]
        | x :: r -> branch env ~tail:false x :: go r
      in
      Fmt.str "(%s)" (String.concat ";\n" (go l))
  | If (c, a, b) ->
      Fmt.str "if %s then %s else\n%s" (expr env c) (branch env ~tail a)
        (term env ~tail b)
  | Switch (x, cases, d) ->
      let case (n, b) = Fmt.str "| %d -> %s\n" n (term env ~tail b) in
      Fmt.str "(match %s with\n%s| _ -> %s)" (expr env x)
        (String.concat "" (List.map case cases))
        (term env ~tail d)
  | Match (x, arms) ->
      let x = expr env x in
      let x =
        match List.find_map (fun (c, _, _) -> constructor c) arms with
        | Some (_, t) -> Fmt.str "(%s : %s)" x t
        | None -> x
      in
      Fmt.str "(match %s with\n%s)" x
        (String.concat "\n" (List.map (arm env ~tail) arms))
  | While (c, body) ->
      Fmt.str "while %s do\n%s\ndone" (expr env c) (term env ~tail:false body)
  | Each { vars; over; body; collect } -> each env ~vars ~over ~body ~collect
  | Join { name; params; body; in_ } -> join env ~tail ~name ~params ~body ~in_
  | Jump (name, l) ->
      let a =
        match l with
        | [] -> "()"
        | l -> String.concat " " (List.map (expr env) l)
      in
      (* On OxCaml a join closes over a buffer that may be [local], which
         only a call that is not a tail call may apply: the compiler still
         makes the join a jump. A loop's calls stay tail calls. *)
      if cx.ox && not (List.mem name env.loops) then
        Fmt.str "%s %s [@nontail]" name a
      else Fmt.str "%s %s" name a
  | Lambda (params, body) ->
      let env' = { env with closure = true } in
      let env', ps = params_text env' params ~body ~locals:[] in
      Fmt.str "fun %s ->\n%s"
        (if ps = "" then "()" else ps)
        (term env' ~tail:false body)
  | Call (f, l) -> call env f l
  | Rt (f, l) -> rt_call env f l
  | Extern p -> p
  | Apply (f, l) -> call env (expr env f) l
  | Make (c, l) -> construct env c l
  | Tuple l -> tuple env ~boxed:false l
  | Let_tuple (vs, x, body) ->
      let x = expr env x in
      let env', ns = bind_vars env vs body in
      Fmt.str "let %s(%s) = %s in\n%s"
        (if cx.ox then "#" else "")
        (String.concat ", " ns) x (term env' ~tail body)
  | Get (x, f) ->
      let x = expr env x in
      let x = if x <> "" && x.[0] = '!' then "(" ^ x ^ ")" else x in
      x ^ "." ^ f
  | Set_field (x, f, v) ->
      (* The field by its module's path, for a record whose type OCaml
         infers from the assignment. *)
      let path =
        match x with
        | Var { ty = Named n; _ } -> (
            match String.rindex_opt n '.' with
            | Some i -> String.sub n 0 (i + 1)
            | None -> "")
        | _ -> ""
      in
      Fmt.str "(%s.%s%s <- %s)" (expr env x) path f (expr env v)
  | Err { at; field; error } ->
      Fmt.str "{ %s.Error.at = %s; field = [%s]; kind = %s }" rt (expr env at)
        (match field with
        | [] -> ""
        | l -> " " ^ String.concat "; " (List.map (Fmt.str "%S") l) ^ " ")
        (kind env error)
  | Fail x -> Fmt.str "(%s.Errors.fail %s)" rt (expr env x)
  | Catch { body; err; eof; handler } ->
      catch env ~tail ~body ~err ~eof ~handler
  | Return x ->
      if tail && not env.closure then term env ~tail x
      else (
        env.raises := true;
        Fmt.str "(raise_notrace (Return %s))" (expr env x))
  | Invalid_arg s -> Fmt.str "(invalid_arg %S)" s
  | Str s -> Fmt.str "%S" s
  | Lane (l, xs) -> lane env l xs

and expr env e = paren (term env ~tail:false e)

(* The value [x] a variable [v] is bound to: a lane operation whose operands
   do not say the width of its lanes, a constant spread over them, takes
   that of [v]. *)
and bound env (v : Ir.var) (x : Ir.t) =
  match (v.ty, x) with
  | Lanes (_, W8), Lane (l, xs) -> paren (lane env ~bits:8 l xs)
  | _ -> expr env x

and branch env ~tail e = paren (term env ~tail e)

(* An [int] of [e]: a shift's count, a lane's constant. *)
and int_of env (e : Ir.t) =
  match e with
  | Int (_, n) -> Int64.to_string n
  | e -> (
      match rep_of env.cx e with
      | None | Some Int -> expr env e
      | Some from -> conv env.cx ~from ~into:Int ~sign:Signed (expr env e))

and args env l =
  let one ((l : Ir.label), e) =
    let s = expr env e in
    match l with
    | Pos -> s
    | Lab l -> if s = l then "~" ^ l else Fmt.str "~%s:%s" l s
    | Opt l -> if s = l then "?" ^ l else Fmt.str "?%s:%s" l s
  in
  String.concat " " (List.map one l)

and call env f l =
  match l with
  | [] -> f
  | l -> (
      match List.assoc_opt f env.cx.branded with
      | None -> Fmt.str "(%s %s)" f (args env l)
      | Some ks ->
          (* A branded window passes on its ['b Buf.t]. *)
          let one k ((lbl : Ir.label), e) =
            match (e : Ir.t) with
            | Var v when List.mem k ks && List.mem_assoc v.id env.brands -> (
                let n = List.assoc v.id env.brands in
                match lbl with
                | Pos -> n
                | Lab l | Opt l -> Fmt.str "~%s:%s" l n)
            | _ -> args env [ (lbl, e) ]
          in
          Fmt.str "(%s %s)" f (String.concat " " (List.mapi one l)))

(* A function of the runtime: [Unchecked]'s scans are [L]'s on OxCaml, as its
   loads are, and a window they take is its buffer and its offset. *)
and rt_call env f l =
  let cx = env.cx in
  let path =
    match String.split_on_char '.' f with
    | "Unchecked" :: rest -> String.concat "." (unchecked cx :: rest)
    | _ -> rt ^ "." ^ f
  in
  let one = function
    | Ir.Pos, Ir.Var ({ ty = Window; _ } as v) ->
        let w = window env v in
        w.buf ^ " " ^ paren (int_addr cx w ~at:0)
    | a -> args env [ a ]
  in
  match l with
  | [] -> path
  | l -> Fmt.str "(%s %s)" path (String.concat " " (List.map one l))

and arm env ~tail (c, vs, b) =
  let c = match constructor c with Some (c, _) -> c | None -> c in
  let env', ns = bind_vars env vs b in
  let pat =
    match ns with
    | [] -> c
    | [ n ] -> c ^ " " ^ n
    | ns -> Fmt.str "%s (%s)" c (String.concat ", " ns)
  in
  Fmt.str "| %s -> %s" pat (term env' ~tail b)

and join env ~tail ~name ~params ~body ~in_ =
  let recursive = jumps name body in
  let env = if recursive then { env with loops = name :: env.loops } else env in
  let inner, ps = bind_vars env params body in
  Fmt.str "let%s %s %s =\n%s\nin\n%s"
    (if recursive then " rec" else "[@local]")
    name
    (match ps with [] -> "()" | ps -> String.concat " " ps)
    (term inner ~tail body) (term env ~tail in_)

and catch env ~tail ~body ~err ~eof ~handler =
  let b = term env ~tail:false body in
  let r = fresh env "r" and exn = fresh env "exn" in
  let env', n = bind_var env err in
  let handler =
    if occurs err handler then
      Fmt.str "let %s = %s.Errors.error_of %s in\n%s" n rt exn
        (term env' ~tail handler)
    else term env' ~tail handler
  in
  let only =
    if eof then
      Fmt.str
        " && (match (%s.Errors.error_of %s).%s.Error.kind with \
         %s.Error.Unexpected_eof _ -> true | _ -> false)"
        rt exn rt rt
    else ""
  in
  Fmt.str
    "(match %s with\n\
     | %s -> %s\n\
     | exception %s when %s.Errors.is_error %s%s ->\n\
     %s)"
    b r r exn rt exn only handler

(* An operation that answers [d] where its result leaves [rep]: a division
   by zero, an overflow, a shift past the width. *)
and checked env rep o a b d =
  let cx = env.cx in
  let a = expr env a and b = expr env b and d = expr env d in
  let zero = lit cx rep 0L in
  let x = fresh env "x" and y = fresh env "y" and r = fresh env "r" in
  let bind body = Fmt.str "(let %s = %s and %s = %s in %s)" x a y b body in
  let guarded test value =
    Fmt.kstr bind "let %s = %s in if %s then %s else %s" r value test d r
  in
  let neg v = cmp cx rep Signed Lt v zero in
  let xor = op cx rep Xor and band = op cx rep And in
  let eq u v = cmp cx rep Signed Eq u v and ne u v = cmp cx rep Signed Ne u v in
  match (o : Ir.op) with
  | Div | Rem ->
      Fmt.kstr bind "if %s then %s else %s" (eq y zero) d (op cx rep o x y)
  | Add -> guarded (neg (band (xor x r) (xor y r))) (op cx rep Add x y)
  | Sub -> guarded (neg (band (xor x y) (xor x r))) (op cx rep Sub x y)
  | Mul ->
      let min =
        match rep with Int -> "min_int" | r -> modl cx r ^ ".min_int"
      in
      guarded
        (Fmt.str "(%s && (%s || (%s && %s)))" (ne x zero)
           (ne (op cx rep Div r x) y)
           (eq x (lit cx rep (-1L)))
           (eq y min))
        (op cx rep Mul x y)
  | Shl | Shr | Sar ->
      let bits =
        match rep with Int -> "Sys.int_size" | I32 -> "32" | I64 | U64 -> "64"
      in
      let n = conv cx ~from:rep ~into:Int ~sign:Unsigned y in
      Fmt.kstr bind "if %s || %s then %s else %s"
        (cmp cx Int Signed Lt n "0")
        (cmp cx Int Signed Ge n bits)
        d (op cx rep o x n)
  | And | Or | Xor | Min | Max -> bind (op cx rep o x y)

(* A value of the walk as its carrier: an integer narrower than 32 bits by
   the carrier's [unsafe_of_int], a primitive that OCaml without flambda
   compiles to nothing; a 32-bit one by the proof the module binds; a [uint]
   by [UInt63.unsafe_of_int], since the bytes it read are in range. *)
and wrap env (c : Ir.carrier) x =
  let cx = env.cx in
  let m = Fmt.str "%s.%s" rt (carrier_module c) in
  let from = Option.value ~default:(walk_rep c) (rep_of cx x) in
  let x = expr env x in
  match c with
  | U8 | U16 | S8 | S16 -> Fmt.str "(%s.unsafe_of_int %s)" m x
  | U32 -> Fmt.str "(cast uint32_eq %s)" x
  | S32 -> Fmt.str "(cast sint32_eq %s)" x
  | U63 -> Fmt.str "(%s.unsafe_of_int %s)" m x
  | U64 ->
      Fmt.str "(%s.of_int64 %s)" m (conv cx ~from ~into:I64 ~sign:Unsigned x)
  | F32 ->
      let bits =
        match from with
        | I32 when cx.ox -> Fmt.str "(%s.to_int32 %s)" (al cx "Int32_u") x
        | I32 -> x
        | from ->
            Fmt.str "(Int32.of_int %s)"
              (conv cx ~from ~into:Int ~sign:Unsigned x)
      in
      Fmt.str "(%s.of_bits %s)" m bits
  | F64 ->
      Fmt.str "(Int64.float_of_bits %s)"
        (conv cx ~from ~into:I64 ~sign:Unsigned x)

and kind env (e : Ir.error) =
  let k = rt ^ ".Error." in
  let as_rep into x =
    match rep_of env.cx x with
    | Some from -> conv env.cx ~from ~into ~sign:Signed (expr env x)
    | None -> expr env x
  in
  let i64 = as_rep I64 and int = as_rep Int in
  match e with
  | Eof { expected; got } ->
      Fmt.str "%sUnexpected_eof { expected = %s; got = %s }" k
        (expr env expected) (expr env got)
  | Enum (v, valid) ->
      Fmt.str "%sInvalid_enum { value = %s; valid = [ %s ] }" k (int v)
        (String.concat "; " (List.map string_of_int valid))
  | Tag v -> Fmt.str "(%sInvalid_tag %s)" k (i64 v)
  | Range v -> Fmt.str "%sValue_out_of_range { value = %s }" k (i64 v)
  | Trailing v -> Fmt.str "(%sTrailing_bytes %s)" k (int v)
  | Constraint (p, v) ->
      Fmt.str "%sConstraint_failed { which = %s; value = %s }" k (predicate p)
        (match v with None -> "None" | Some v -> Fmt.str "(Some %s)" (i64 v))
  | Static kind -> error_kind kind

(* The window [win] at [at] in [of_] for [in_]: the environment that holds
   it, and the bindings of a buffer or an offset that is not a variable;
   nothing where [in_] reads none of it. *)
and open_window env win of_ at ~in_ =
  if not (occurs win in_) then (env, "")
  else
    let base, pre =
      match (of_ : Ir.t) with
      | Var v -> (window env v, "")
      | e ->
          let x = expr env e in
          let n = fresh env "buf" in
          ( { buf = n; off = None; orep = Int; k = 0; untagged = None },
            Fmt.str "let %s = %s in\n" n x )
    in
    match (at : Ir.t) with
    | Int (_, k) ->
        (bind env win (Win { base with k = base.k + Int64.to_int k }), pre)
    | at -> (
        let rep = Option.value ~default:Ir.Int (rep_of env.cx at) in
        let a = expr env at in
        match base with
        | { off = None; k = 0; _ } when ident a ->
            (* On OxCaml, the offset of two loads of more than a byte or
               more is untagged once. *)
            if env.cx.ox && rep = Int && multi_byte [ win.id ] in_ >= 2 then
              let u = fresh env "o" in
              ( bind env win
                  (Win { base with off = Some a; orep = rep; untagged = Some u }),
                pre
                ^ Fmt.str "let %s = %s.of_int %s in\n" u (al env.cx "Int64_u") a
              )
            else (bind env win (Win { base with off = Some a; orep = rep }), pre)
        | _ ->
            let n = fresh env win.name in
            ( bind env win
                (Win
                   {
                     base with
                     off = Some n;
                     orep = rep;
                     k = 0;
                     untagged = None;
                   }),
              pre ^ Fmt.str "let %s = %s in\n" n (window_at env.cx base rep a)
            ))

(* A mutable local: [let mutable] on OxCaml, a [Target.cell] there for an
   [int64_u] a local function reads, else a [ref], which the compiler makes
   a mutable variable where no closure takes it. *)
and mut env ~tail (v : Ir.var) x body =
  let cx = env.cx in
  let x = bound env v x in
  let n = fresh env v.name in
  let slot, init =
    match v.ty with
    | Ref _ -> (Plain n, Fmt.str "ref %s" x)
    | _ when not cx.target.mutable_locals -> (Deref n, Fmt.str "ref %s" x)
    | _ when not (captured v body) -> (Mutable n, x)
    | Rep U64 -> (Cell n, Fmt.str "{ %s.cell = %s }" (al cx "B") x)
    | _ -> (Deref n, Fmt.str "ref %s" x)
  in
  Fmt.str "let %s%s = %s in\n%s"
    (match slot with Mutable _ -> "mutable " | _ -> "")
    n init
    (term (bind env v slot) ~tail body)

(* A tuple, unboxed on OxCaml where no block holds it; a tuple a block
   holds holds its own tuples boxed. *)
and tuple env ~boxed l =
  let elt (e : Ir.t) =
    match e with Tuple l when boxed -> tuple env ~boxed l | e -> expr env e
  in
  Fmt.str "%s(%s)"
    (if env.cx.ox && not boxed then "#" else "")
    (String.concat ", " (List.map elt l))

and construct env c l =
  let expr env (e : Ir.t) =
    match e with Tuple l -> tuple env ~boxed:true l | e -> expr env e
  in
  match record_fields env.cx c with
  | _ when c = "::" -> (
      match l with
      | [ x; xs ] -> Fmt.str "(%s :: %s)" (expr env x) (expr env xs)
      | _ -> fail "a cons of %d values" (List.length l))
  | _ when c = "[]" -> "[]"
  | _ when c = "[||]" ->
      Fmt.str "[| %s |]" (String.concat "; " (List.map (expr env) l))
  | _ when Option.is_some (constructor c) -> (
      let c, t = Option.get (constructor c) in
      match l with
      | [] -> Fmt.str "(%s : %s)" c t
      | [ x ] -> Fmt.str "(%s %s : %s)" c (expr env x) t
      | l ->
          Fmt.str "(%s (%s) : %s)" c
            (String.concat ", " (List.map (expr env) l))
            t)
  | Some fields when List.length fields = List.length l ->
      (* A record of another module is named by its first field's path. *)
      let path =
        match String.rindex_opt c '.' with
        | Some i -> String.sub c 0 (i + 1)
        | None -> ""
      in
      let field i (f, _) e =
        let s = expr env e in
        let f' = if i = 0 then path ^ f else f in
        if s = f' then f' else Fmt.str "%s = %s" f' s
      in
      Fmt.str "{ %s }"
        (String.concat "; "
           (List.mapi (fun i (f, e) -> field i f e) (List.combine fields l)))
  | _ when c <> "" && Char.uppercase_ascii c.[0] = c.[0] -> (
      match l with
      | [] -> c
      | [ x ] -> Fmt.str "(%s %s)" c (expr env x)
      | l -> Fmt.str "(%s (%s))" c (String.concat ", " (List.map (expr env) l)))
  | _ -> fail "the value %s, which is no constructor nor record" c

(* [body] on each frame, the slots of a window or the frames of an index of
   offsets and lengths, or the list of its values. *)
and each env ~vars ~over ~body ~collect =
  match ((over : Ir.over), vars) with
  | Items l, [ x ] -> items env ~l ~i:None ~x ~body ~collect
  | Items l, [ i; x ] -> items env ~l ~i:(Some i) ~x ~body ~collect
  | _ -> frames env ~vars ~over ~body ~collect

(* [body] on each element of the list [l], [x] bound to it and [i] to its
   index: [List.map] or [List.iter] of a closure, which a [Return] leaves by
   raising. *)
and items env ~l ~i ~x ~body ~collect =
  let l = var env l in
  let env' = { env with closure = true } in
  let env', fi =
    match i with
    | None -> (env', "")
    | Some i ->
        let env', n = bind_var env' i in
        (env', unused n i body ^ " ")
  in
  let env', fx = bind_var env' x in
  Fmt.str "(List.%s%s (fun %s%s ->\n%s) %s)"
    (if collect then "map" else "iter")
    (if Option.is_some i then "i" else "")
    fi (unused fx x body)
    (term env' ~tail:false body)
    l

and frames env ~vars ~over ~body ~collect =
  let cx = env.cx in
  let index, frame =
    match ((over : Ir.over), vars) with
    | Chunks _, [ i; f ] -> (Some i, [ f ])
    | Pairs _, [ i; o; l ] -> (Some i, [ o; l ])
    | _ -> (None, vars)
  in
  let i, env =
    match index with
    | Some v ->
        let i = fresh env v.name in
        (i, bind env v (Plain i))
    | None -> (fresh env "i", env)
  in
  let n = fresh env "n" in
  let count, binds, env =
    match (over, frame) with
    | Chunks (w, size), [ f ] ->
        let w = window env w and size = expr env size in
        let base = int_addr cx w ~at:0 in
        let fname = fresh env f.name in
        let off, room =
          if base = "0" then
            (Fmt.str "(%s * %s)" i size, Fmt.str "Bytes.length %s" w.buf)
          else
            ( Fmt.str "(%s + (%s * %s))" base i size,
              Fmt.str "(Bytes.length %s - %s)" w.buf base )
        in
        ( Fmt.str "(%s / %s)" room size,
          Fmt.str "let %s = %s in\n" fname off,
          bind env f
            (Win
               {
                 buf = w.buf;
                 off = Some fname;
                 orep = Int;
                 k = 0;
                 untagged = None;
               }) )
    | Pairs (offs, lens), [ off; len ] ->
        let o = var env offs and l = var env lens in
        let env, fo = bind_var env off in
        let env, fl = bind_var env len in
        ( Fmt.str "(Int.min (Array.length %s) (Array.length %s))" o l,
          Fmt.str
            "let %s = Array.unsafe_get %s %s in\n\
             let %s = Array.unsafe_get %s %s in\n"
            (unused fo off body) o i (unused fl len body) l i,
          env )
    | _ -> fail "a loop over frames that binds %d variables" (List.length vars)
  in
  let body = term env ~tail:false body in
  if collect then
    let go = fresh env "go" and acc = fresh env "acc" in
    Fmt.str
      "(let %s = %s in\n\
       let rec %s %s %s =\n\
       if %s >= %s then List.rev %s else\n\
       %s%s (%s + 1) (%s :: %s)\n\
       in\n\
       %s 0 [])"
      n count go i acc i n acc binds go i (paren body) acc go
  else
    Fmt.str "(let %s = %s in\nfor %s = 0 to %s - 1 do\n%s%s\ndone)" n count i n
      binds body

(* A SIMD operation of [Wire_runtime.Vec], on 32-bit lanes or, where the
   lanes are bytes, on its [8] variant. *)
and lane env ?bits (l : Ir.lane) xs =
  let cx = env.cx in
  if not (cx.ox && cx.target.simd) then
    fail "SIMD lanes on a target without them";
  let bits =
    match List.find_map lane_bits xs with
    | Some b -> b
    | None -> Option.value ~default:32 bits
  in
  let s8 f = if bits = 8 then f ^ "8" else f in
  let x (e : Ir.t) =
    match e with Lane (l, xs) -> paren (lane env ~bits l xs) | e -> expr env e
  in
  let v f l = Fmt.str "(%s.%s %s)" (al cx "V") f (String.concat " " l) in
  let at w = int_addr cx (window env w) ~at:0 and buf w = (window env w).buf in
  match (l, xs) with
  | Lop ((Add | Sub | Min | Max) as o), [ a; b ] ->
      v (s8 (named o)) [ x a; x b ]
  | Lop ((And | Or | Xor) as o), [ a; b ] -> v (named o) [ x a; x b ]
  | Lop ((Shl | Shr) as o), [ a; n ] -> v (s8 (named o)) [ int_of env n; x a ]
  | Lcmp Eq, [ a; b ] -> v (s8 "equal") [ x a; x b ]
  | Lcmp Ne, [ a; b ] -> v "lognot" [ v (s8 "equal") [ x a; x b ] ]
  | Lcmp Gt, [ a; b ] -> v (s8 "greater") [ x a; x b ]
  | Lcmp Lt, [ a; b ] -> v (s8 "greater") [ x b; x a ]
  | Lcmp Le, [ a; b ] -> v "lognot" [ v (s8 "greater") [ x a; x b ] ]
  | Lcmp Ge, [ a; b ] -> v "lognot" [ v (s8 "greater") [ x b; x a ] ]
  | Load_lanes, [ Var w ] -> v "load" [ buf w; at w ]
  | Store_lanes, [ Var w; a ] -> v "store" [ buf w; at w; x a ]
  | Gather, [ Var w; stride ] -> v "gather" [ buf w; at w; expr env stride ]
  | Gather8, [ Var w; stride ] -> v "gather8" [ buf w; at w; expr env stride ]
  | Splat, [ a ] -> v (if bits = 8 then "splat8" else "splat") [ expr env a ]
  | Extract i, [ a ] -> v (s8 "get") [ x a; string_of_int i ]
  | Sum, [ a ] -> v (s8 "sum") [ x a ]
  | Before, [ p; a ] -> v (s8 "before") [ x p; x a ]
  | All_zero, [ a ] -> v "is_all_zero" [ x a ]
  | ( ( Lop _ | Lcmp _ | Load_lanes | Store_lanes | Gather | Gather8 | Splat
      | Extract _ | Sum | Before | All_zero ),
      _ ) ->
      fail "a lane operation on %d arguments" (List.length xs)

(* {1 Items} *)

let attr cx (a : Ir.attr) =
  match a with
  | Inline -> "[@inline]"
  | Inline_always -> "[@inline always]"
  | Inline_never -> "[@inline never]"
  | Zero_alloc -> if cx.ox then "[@zero_alloc]" else ""
  | Zero_alloc_assume_error ->
      if cx.ox then "[@zero_alloc assume error]" else ""
  (* OCaml has no methods: a method is a function of the module. *)
  | Method | Local _ | Brand _ -> ""

let locals (f : Ir.fn) =
  List.filter_map (function Ir.Local v -> Some v | _ -> None) f.attrs

(* The windows of [f] that carry a brand: ['b Wire_runtime.Buf.t], which
   its body reads as [bytes]. *)
let brands (f : Ir.fn) =
  List.filter_map (function Ir.Brand v -> Some v | _ -> None) f.attrs

(* The windows [brands] as the [bytes] the body reads, under names of
   their own: the environment that reads them, and their bindings. *)
let unbranded env brands =
  List.fold_left
    (fun (env, pre) (v : Ir.var) ->
      let n = var env v in
      let b = fresh env (n ^ "_bytes") in
      let env =
        bind env v
          (Win { buf = b; off = None; orep = Int; k = 0; untagged = None })
      in
      ( { env with brands = (v.id, n) :: env.brands },
        pre ^ Fmt.str "let %s = (%s : _ %s.Buf.t :> bytes) in\n" b n rt ))
    (env, "") brands

(* Whether the parameter [(l, v)] of [f] is printed without its type: the
   visitor of a function the interface does not declare, a function other
   than [invalid], or one with the views it hands out again, that no mode
   annotates, whose type OCaml infers from its calls; written out, it spells
   every output of the fold again. *)
let inferred (f : Ir.fn) ((l : Ir.label), (v : Ir.var)) =
  let local = List.exists (function Ir.Local w -> w.id = v.id | _ -> false) in
  f.doc = None
  && (match v.ty with Fun _ | Tuple (Fun _ :: _) -> true | _ -> false)
  && (match l with Lab "invalid" | Opt "invalid" -> false | _ -> true)
  && v.name <> "invalid"
  && not (local f.attrs)

(* The locally abstract types of [f]: the type variables of the types its
   header states. *)
let abstract_types (f : Ir.fn) ~inferred =
  let stated acc ((_, (v : Ir.var)) as p) =
    if inferred p then acc else polys acc v.ty
  in
  polys (List.fold_left stated [] f.params) f.ret

let fn cx ~kw ?(rec_ = false) (f : Ir.fn) =
  let names = Hashtbl.create 16 in
  List.iter
    (fun n -> Hashtbl.replace names n ())
    (reserved @ cx.fns @ joins [] f.body);
  let env =
    {
      cx;
      vars = Imap.empty;
      names;
      loops = [];
      closure = false;
      raises = ref false;
      brands = [];
    }
  in
  let brands = brands f in
  let inferred = inferred f in
  let env, ps =
    params_text ~brands ~inferred env f.params ~body:f.body ~locals:(locals f)
  in
  let types = abstract_types f ~inferred in
  let attrs =
    if f.params = [] then "" else String.concat "" (List.map (attr cx) f.attrs)
  in
  let env, pre = unbranded env brands in
  let body = pre ^ term env ~tail:true f.body in
  let body =
    if !(env.raises) then
      Fmt.str
        "let exception Return of %s in\n\
         match\n\
         %s\n\
         with\n\
         | r -> r\n\
         | exception Return r -> r"
        (ty cx f.ret) body
    else body
  in
  Fmt.str "%s%s%s %s%s%s : %s =\n%s\n\n" kw attrs
    (if rec_ then " rec" else "")
    f.name
    (String.concat "" (List.map (fun a -> " (type " ^ a ^ ")") types))
    (if ps = "" then "" else " " ^ ps)
    (ty cx f.ret) body

(* The printer of a record's field: a carrier's own, or one of those
   [record_pp] binds. *)
let rec printer variants (t : Ir.ty) =
  let printer = printer variants in
  (* [ctor (v)], [v] printed by [pp]. *)
  let wrap ctor pp v =
    Fmt.str
      "Format.pp_print_string ppf \"%s (\"; %s ppf %s; Format.pp_print_char \
       ppf ')'"
      ctor pp v
  in
  match t with
  | Rep Int -> "int"
  | Rep I64 -> "int64"
  | Bool -> "Format.pp_print_bool"
  | Carrier (F32 | F64) -> "float"
  | Carrier c -> Fmt.str "%s.%s.pp" rt (carrier_module c)
  | String | Fixed (_, String) -> "string"
  | Slice ->
      "(fun ppf s -> Format.pp_print_string ppf (String.escaped \
       (Bytesrw.Bytes.Slice.to_string s)))"
  | Option t ->
      Fmt.str
        "(fun ppf -> function None -> Format.pp_print_string ppf \"None\" | \
         Some x -> %s)"
        (wrap "Some" (printer t) "x")
  | Named n when String.ends_with ~suffix:".record" n -> (
      let md = String.sub n 0 (String.length n - String.length ".record") in
      match List.assoc_opt n variants with
      | None -> md ^ ".pp"
      | Some cases ->
          let case (c, tys) =
            match tys with
            | [] -> Fmt.str "%s.%s -> Format.pp_print_string ppf %S" md c c
            | [ t ] -> Fmt.str "%s.%s (x) -> %s" md c (wrap c (printer t) "x")
            | [ tag; t ] ->
                Fmt.str
                  "%s.%s (t, x) -> Format.pp_print_string ppf \"%s (\"; %s ppf \
                   t; Format.pp_print_string ppf \", \"; %s ppf x; \
                   Format.pp_print_char ppf ')'"
                  md c c (printer tag) (printer t)
            | _ -> "_ -> opaque ppf ()"
          in
          Fmt.str "(fun ppf (c : %s) -> match c with %s)" n
            (String.concat " | " (List.map case cases)))
  | _ -> "opaque"

let pp_name name = if name = "record" then "pp" else "pp_" ^ name

let record_pp variants name fields =
  let pps = List.map (fun (_, t) -> printer variants t) fields in
  let all = String.concat " " pps in
  let line cond s = if uses all cond then s else "" in
  String.concat ""
    [
      Fmt.str "let %s ppf (r : %s) =\n" (pp_name name) name;
      "  let field name pp_v v =\n\
      \    Format.pp_print_space ppf ();\n\
      \    Format.pp_print_string ppf (name ^ \" = \");\n\
      \    pp_v ppf v;\n\
      \    Format.pp_print_char ppf ';'\n\
      \  in\n";
      line "int" "  let int = Format.pp_print_int in\n";
      line "int64"
        "  let int64 ppf v = Format.pp_print_string ppf (Int64.to_string v) in\n";
      line "float" "  let float = Format.pp_print_float in\n";
      line "string"
        "  let string ppf s = Format.pp_print_string ppf (String.escaped s) in\n";
      line "opaque" "  let opaque ppf _ = Format.pp_print_string ppf \"_\" in\n";
      "  Format.pp_open_hvbox ppf 2;\n  Format.pp_print_char ppf '{';\n";
      String.concat ""
        (List.map2
           (fun (f, _) p -> Fmt.str "  field %S %s r.%s;\n" f p f)
           fields pps);
      "  Format.pp_print_string ppf \" }\";\n  Format.pp_close_box ppf ()\n\n";
    ]

let type_params ts =
  match List.fold_left polys [] ts with
  | [] -> ""
  | [ a ] -> "'" ^ a ^ " "
  | l -> Fmt.str "(%s) " (String.concat ", " (List.map (( ^ ) "'") l))

(* A record's type, equal to the record [same] where the implementation
   says so; on OxCaml a buffer it holds is [global], so that a view on the
   stack holds a buffer on the heap. *)
let record_type cx ~mli ?(mutable_ = []) ?same name fields =
  let field (f, (t : Ir.ty)) =
    Fmt.str "  %s%s : %s%s;\n"
      (if List.mem f mutable_ then "mutable " else "")
      f (ty ~quote:true cx t)
      (if cx.ox && t = Window && not mli then " @@ global" else "")
  in
  Fmt.str "type %s%s =%s {\n%s}\n"
    (type_params (List.map snd fields))
    name
    (match same with Some s when not mli -> " " ^ s ^ " =" | _ -> "")
    (String.concat "" (List.map field fields))

(* A sum type: each constructor with the types it holds. *)
(* [type name = ...], equal to the variant [same] declares, if any. *)
let variant_type ?same cx name cases =
  let case (c, tys) =
    match tys with
    | [] -> Fmt.str "  | %s\n" c
    | tys ->
        Fmt.str "  | %s of %s\n" c
          (String.concat " * " (List.map (ty ~quote:true ~boxed:true cx) tys))
  in
  Fmt.str "type %s =%s\n%s" name
    (match same with Some s -> " " ^ s ^ " =" | None -> "")
    (String.concat "" (List.map case cases))

(* The variant of [items] before [name] with the same [cases], whose type a
   variant [name] then equals, as [type t = record = ...]. *)
let same_variant items name cases =
  let rec go = function
    | Ir.Variant v :: _ when v.name = name -> None
    | Ir.Variant v :: _ when v.cases = cases -> Some v.name
    | _ :: rest -> go rest
    | [] -> None
  in
  go items

let rec item_ml cx (i : Ir.item) =
  match i with
  | Fn f -> fn cx ~kw:"let" f
  | Rec [] -> ""
  | Rec (f :: fs) ->
      fn cx ~kw:"let" ~rec_:true f
      ^ String.concat "" (List.map (fn cx ~kw:"and") fs)
  | Type { name; def; _ } ->
      Fmt.str "type %s%s = %s\n\n" (type_params [ def ]) name
        (ty ~quote:true cx def)
  | Record { name; fields; pp; mutable_; same; _ } ->
      record_type cx ~mli:false ~mutable_ ?same name fields
      ^ "\n"
      ^ if pp then record_pp cx.variants name fields else ""
  | Variant { name; cases; _ } -> variant_type cx name cases ^ "\n"
  | Sub (n, items) ->
      let cx = { cx with scope = cx.scope ^ n ^ "." } in
      Fmt.str "module %s = struct\n%send\n\n" n
        (String.concat "" (List.map (sub_item_ml cx items) items))

(* An item of the submodule of [items]: a variant equal to one before it is
   declared equal to it. *)
and sub_item_ml cx items = function
  | Ir.Variant { name; cases; _ } ->
      variant_type ?same:(same_variant items name cases) cx name cases ^ "\n"
  | i -> item_ml cx i

(* {1 The interface} *)

(* Whether the function of path [p] is [portable] on OxCaml: unless it
   calls the caller's code, a map, [Bytesrw], or a function that does. A
   function is known by its path, [Stack_tcp.of_view] inside [Stack_tcp], and
   a call from a submodule names one of its own, else one by its path. *)
let portable items =
  let rec fns scope acc (i : Ir.item) =
    match i with
    | Fn f -> (scope, f) :: acc
    | Rec fs -> List.fold_left (fun acc f -> (scope, f) :: acc) acc fs
    | Sub (n, is) -> List.fold_left (fns (scope ^ n ^ ".")) acc is
    | Type _ | Record _ | Variant _ -> acc
  in
  let fns = List.fold_left (fns "") [] items in
  let paths = List.map (fun (scope, (f : Ir.fn)) -> scope ^ f.name) fns in
  let path scope g = if List.mem (scope ^ g) paths then scope ^ g else g in
  let own (f : Ir.fn) =
    List.exists
      (fun (_, (v : Ir.var)) -> match v.ty with Fun _ -> true | _ -> false)
      f.params
    || exists
         (function
           | Ir.Apply _ | Extern _ -> true
           (* [Bytesrw]'s functions are not portable. *)
           | Length { ty = Slice; _ } -> true
           | _ -> false)
         f.body
  in
  let rec fix bad =
    let calls bad scope (f : Ir.fn) =
      exists
        (function Ir.Call (g, _) -> List.mem (path scope g) bad | _ -> false)
        f.body
    in
    let bad' =
      List.filter_map
        (fun (scope, (f : Ir.fn)) ->
          let p = scope ^ f.name in
          if List.mem p bad || calls bad scope f then Some p else None)
        fns
    in
    if List.length bad' = List.length bad then bad else fix bad'
  in
  let bad =
    fix
      (List.filter_map
         (fun (scope, (f : Ir.fn)) ->
           if own f then Some (scope ^ f.name) else None)
         fns)
  in
  fun p -> not (List.mem p bad)

let val_text cx ~portable (f : Ir.fn) doc =
  let locals = locals f in
  let arg ((l : Ir.label), (v : Ir.var)) =
    let local = cx.ox && List.exists (fun (w : Ir.var) -> w.id = v.id) locals in
    let t =
      (match (l, v.ty) with
        | _ when branded (brands f) v -> brand_ty
        | Opt _, Option t -> ty ~quote:true ~boxed:true cx t
        | _, t -> ty ~quote:true cx t)
      ^ if local then " @ local" else ""
    in
    match l with Pos -> t | Lab l -> l ^ ":" ^ t | Opt l -> "?" ^ l ^ ":" ^ t
  in
  let typ =
    String.concat " -> " (List.map arg f.params @ [ ty ~quote:true cx f.ret ])
  in
  Fmt.str "val%s %s : %s%s\n(** %s *)\n\n"
    (if cx.ox && List.mem Ir.Zero_alloc f.attrs then "[@zero_alloc]" else "")
    f.name typ
    (if cx.ox && portable (cx.scope ^ f.name) then " @@ portable" else "")
    doc

(* Whether the printer of a value of type [t] is [portable] on OxCaml: not
   where it prints a slice, whose [Bytesrw] conversion is not, or a record
   of another module, whose printer may print one. *)
let rec pp_portable (t : Ir.ty) =
  match t with
  | Slice | Named _ -> false
  | Option t | List t | Array t | Ref t -> pp_portable t
  | Tuple ts -> List.for_all pp_portable ts
  | _ -> true

(* [items] are those of the submodule [i] is in, where a variant may be
   another's, none at the top. *)
let item_mli cx ~portable ~items (i : Ir.item) =
  let val_ (f : Ir.fn) =
    match f.doc with Some d -> val_text cx ~portable f d | None -> ""
  in
  match i with
  | Fn f -> val_ f
  | Rec fs -> String.concat "" (List.map val_ fs)
  | Type { name; def; abstract; doc } ->
      Fmt.str "type %s%s%s\n(** %s *)\n\n" (type_params [ def ]) name
        (if abstract then "" else " = " ^ ty ~quote:true cx def)
        doc
  | Record { name; fields; abstract; mutable_; doc; _ } ->
      (if abstract then
         Fmt.str "type %s%s\n" (type_params (List.map snd fields)) name
       else record_type cx ~mli:true ~mutable_ name fields)
      ^ Fmt.str "(** %s *)\n\n" doc
  | Variant { name; cases; doc } ->
      let same = Option.bind items (fun l -> same_variant l name cases) in
      variant_type ?same cx name cases ^ Fmt.str "(** %s *)\n\n" doc
  | Sub _ -> ""

(* The interface of [items], in the parts {!Wire_gen.Sections} orders them
   in: each section's heading, then its members. *)
let rec parts_mli cx ~portable ~items parts =
  let part : Wire_gen.Sections.part -> string = function
    | Heading { anchor; title } -> Fmt.str "(** {1:%s %s} *)\n\n" anchor title
    | Item i -> item_mli cx ~portable ~items i
    | Printer { name; record; doc } ->
        let fields =
          Option.value ~default:[]
            (List.assoc_opt (cx.scope ^ record) cx.records)
        in
        Fmt.str "val %s : Format.formatter -> %s -> unit%s\n(** %s *)\n\n" name
          record
          (if cx.ox && List.for_all (fun (_, t) -> pp_portable t) fields then
             " @@ portable"
           else "")
          doc
    | Module { name; items; parts } -> (
        let cx = { cx with scope = cx.scope ^ name ^ "." } in
        match parts_mli cx ~portable ~items:(Some items) parts with
        | "" -> ""
        | body -> Fmt.str "module %s : sig\n%send\n\n" name body)
  in
  String.concat "" (List.map part parts)

(* {1 The module} *)

let header (m : Ir.modl) =
  Fmt.str
    "(* Generated by Wire_ocaml from the codec %s. Do not edit: generate it \
     again when the codec changes. *)\n\n"
    m.name

let cx target (m : Ir.modl) =
  let rec records path acc (i : Ir.item) =
    match i with
    | Record { name; fields; _ } -> (path ^ name, fields) :: acc
    | Sub (n, is) -> List.fold_left (records (path ^ n ^ ".")) acc is
    | Fn _ | Rec _ | Type _ | Variant _ -> acc
  in
  let rec variants path acc (i : Ir.item) =
    match i with
    | Variant { name; cases; _ } -> (path ^ name, cases) :: acc
    | Sub (n, is) -> List.fold_left (variants (path ^ n ^ ".")) acc is
    | Fn _ | Rec _ | Type _ | Record _ -> acc
  in
  let rec fns acc (i : Ir.item) =
    match i with
    | Fn f -> f.name :: acc
    | Rec fs -> List.map (fun (f : Ir.fn) -> f.name) fs @ acc
    | Record { name; pp = true; _ } -> pp_name name :: acc
    | Sub (_, is) -> List.fold_left fns acc is
    | Record _ | Type _ | Variant _ -> acc
  in
  let rec subs acc (i : Ir.item) =
    match i with
    | Sub (n, is) -> List.fold_left subs (n :: acc) is
    | Fn _ | Rec _ | Type _ | Record _ | Variant _ -> acc
  in
  let rec branded acc (i : Ir.item) =
    match i with
    | Fn f -> (
        let ids =
          List.filter_map
            (function Ir.Brand v -> Some v.id | _ -> None)
            f.attrs
        in
        match
          List.filteri
            (fun _ x -> x >= 0)
            (List.mapi
               (fun k (_, (v : Ir.var)) -> if List.mem v.id ids then k else -1)
               f.params)
        with
        | [] -> acc
        | ks -> (f.name, ks) :: acc)
    | Rec fs -> List.fold_left branded acc (List.map (fun f -> Ir.Fn f) fs)
    | Sub (_, is) -> List.fold_left branded acc is
    | Record _ | Type _ | Variant _ -> acc
  in
  {
    target;
    ox = target.Target.local;
    wide = m.wide;
    records = List.fold_left (records "") [] m.items;
    variants = List.fold_left (variants "") [] m.items;
    scope = "";
    fns = List.fold_left fns [] m.items;
    branded = List.fold_left branded [] m.items;
    subs = List.fold_left subs [] m.items;
  }

(* What the body reads of the runtime under short names, the proofs that a
   32-bit carrier is an [int], and the refusal to load where ints have 32
   bits, each written where the body needs it. *)
let preamble cx (m : Ir.modl) body =
  let b = Buffer.create 1024 in
  let add s = Buffer.add_string b s in
  add (header m);
  if uses body "cast" then
    add
      "let[@inline] cast : type a b. (a, b) Type.eq -> b -> a = fun eq v ->\n\
      \  match eq with Type.Equal -> v\n\n";
  let aliases =
    List.filter_map
      (fun (a, p) ->
        let a = al cx a in
        if cx.ox && uses ~dot:true body a then Some (a, p) else None)
      [
        ("Int32_u", rt ^ ".Target.Int32_u");
        ("Int64_u", rt ^ ".Target.Int64_u");
        ("U", rt ^ ".Target.Int64_u");
        ("B", rt ^ ".Target");
        ("L", rt ^ ".Target.Local");
        ("V", rt ^ ".Vec");
      ]
  in
  List.iter (fun (a, p) -> Fmt.kstr add "module %s = %s\n" a p) aliases;
  if aliases <> [] then add "\n";
  if cx.wide then begin
    Fmt.kstr add
      "let () =\n  if Sys.int_size <= 32 then\n    invalid_arg\n      %S\n\n"
      (Fmt.str
         "Wire_ocaml: the code generated from %s holds integers of more than \
          31 bits, which needs ints wider than 32 bits"
         m.name);
    if uses body "mask32" then add "let mask32 = Int64.to_int 0xFFFF_FFFFL\n\n"
  end;
  List.iter
    (fun (name, carrier) ->
      if uses body name then
        Fmt.kstr add
          "let %s : (%s.%s.t, int) Type.eq =\n\
          \  match %s.%s.int_eq with\n\
          \  | Some eq -> eq\n\
          \  | None -> invalid_arg \"%s: no 32-bit int\"\n\n"
          name rt carrier rt carrier m.name)
    [ ("uint32_eq", "UInt32"); ("sint32_eq", "SInt32") ];
  add body;
  Buffer.contents b

let ml target (m : Ir.modl) =
  let cx = cx target m in
  preamble cx m (String.concat "" (List.map (item_ml cx) m.items))

let mli target (m : Ir.modl) =
  let cx = cx target m in
  let portable = portable m.items in
  String.concat ""
    [
      header m;
      (if m.doc = "" then "" else Fmt.str "(** %s *)\n\n" m.doc);
      parts_mli cx ~portable ~items:None
        (Wire_gen.Sections.of_items target m.items);
    ]
