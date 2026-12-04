module Ir = Wire_gen.Ir
module Target = Wire_gen.Target

(* {1 The code tree as F*}

   Each function of a module is printed as F* over the primitives of
   [WireGen.OCaml] ([proofs/fstar-gen/lib]): an operation, a comparison, a
   conversion and a load as the primitive that means what the OCaml or
   OxCaml one means, so that F* checks the very tree the other printers
   print. A function's windows are positions into its buffer, the first
   window it takes: a guard binds a window at a position refined by the
   bytes it lies in, which F* proves from the test, and a load requires its
   bytes in the buffer, so the code is typable only if no load leaves it. *)

exception Refused = Flat.Refused

let fail_unsupported fmt = Fmt.kstr (fun s -> raise (Refused s)) fmt

(* F*'s keywords, which an identifier of the tree may spell. *)
let keywords =
  [
    "and";
    "as";
    "assert";
    "assume";
    "attributes";
    "begin";
    "by";
    "calc";
    "class";
    "decreases";
    "default";
    "effect";
    "else";
    "end";
    "ensures";
    "exception";
    "exists";
    "false";
    "forall";
    "fun";
    "function";
    "if";
    "in";
    "include";
    "inline";
    "instance";
    "introduce";
    "irreducible";
    "let";
    "logic";
    "match";
    "module";
    "new";
    "noeq";
    "of";
    "open";
    "opaque";
    "private";
    "rec";
    "requires";
    "returns";
    "then";
    "total";
    "true";
    "try";
    "type";
    "unfold";
    "val";
    "when";
    "with";
    "friend";
    "eliminate";
  ]

let ident s = if List.mem s keywords then s ^ "_" else s

(* {2 Scope} *)

(* A window: its position in the buffer and, where known, the bytes it
   holds, both as F* text. *)
type win = { pos : string; extent : string option }
type visitor = Valid of (Ir.label * Ir.ty) list | Invalid

type env = {
  ox : bool;  (** Positions are [int64_u] patterns. *)
  mutable buf : string;
  names : (int, string) Hashtbl.t;
  used : (string, unit) Hashtbl.t;
  mutable wins : (int * win) list;
  mutable visitors : (int * visitor) list;
  mutable joins : string list;
  fns : (string, Ir.fn) Hashtbl.t;  (** The functions printed before. *)
  types : (string, unit) Hashtbl.t;  (** The records printed before. *)
  mutable ret : string;
  mutable measures : (Ir.var * Ir.t) list;
      (** Each loop's measure, by a variable it steps. *)
  mutable fresh : int;
  subst : (int, Ir.t) Hashtbl.t;
      (** The values a fact reads in place of their variables. *)
}

type scope = {
  sfns : (string, Ir.fn) Hashtbl.t;
  stypes : (string, unit) Hashtbl.t;
}

let scope () = { sfns = Hashtbl.create 16; stypes = Hashtbl.create 16 }

let env ~ox sc =
  {
    ox;
    buf = "buf";
    names = Hashtbl.create 16;
    used = Hashtbl.create 16;
    wins = [];
    visitors = [];
    joins = [];
    fns = sc.sfns;
    types = sc.stypes;
    ret = "_";
    measures = [];
    fresh = 0;
    subst = Hashtbl.create 16;
  }

let bind env (v : Ir.var) =
  let base = ident v.name in
  let rec free k =
    let n = Fmt.str "%s_%d" base k in
    if Hashtbl.mem env.used n then free (k + 1) else n
  in
  let name = if Hashtbl.mem env.used base then free 1 else base in
  Hashtbl.replace env.used name ();
  Hashtbl.replace env.names v.id name;
  name

let name env (v : Ir.var) =
  match Hashtbl.find_opt env.names v.id with
  | Some n -> n
  | None -> fail_unsupported "the variable %s, read before it is bound" v.name

let fresh env prefix =
  env.fresh <- env.fresh + 1;
  let n = Fmt.str "%s_%d" prefix env.fresh in
  Hashtbl.replace env.used n ();
  n

let window env (v : Ir.var) =
  match List.assoc_opt v.id env.wins with
  | Some w -> w
  | None -> fail_unsupported "the window %s, which no guard binds" v.name

(* {2 Types} *)

let pos_ty env = if env.ox then "P.int64" else "P.int"

let rec ty env : Ir.ty -> string = function
  | Rep Int -> "P.int"
  | Rep (I64 | U64) -> "P.int64"
  | Rep I32 -> "P.int32"
  | Bool -> "bool"
  | Unit -> "unit"
  | Carrier (U8 | U16 | U32 | U63 | S8 | S16 | S32) -> "P.int"
  | Carrier U64 -> "P.int64"
  | Carrier (F32 | F64) ->
      fail_unsupported "Carrier F32/F64: F* has no model of a float"
  | Window -> pos_ty env
  | Poly _ -> "S.t"
  | Option t -> Fmt.str "(option %s)" (ty env t)
  | Tuple [] -> "unit"
  | Tuple ts -> Fmt.str "(%s)" (String.concat " & " (List.map (ty env) ts))
  | Named n -> ident n
  | String -> fail_unsupported "String: F* has no model of an OCaml string"
  | Slice -> fail_unsupported "Slice: F* has no model of a slice"
  | Array _ -> fail_unsupported "Array: F* has no model of an index of frames"
  | Ref _ ->
      fail_unsupported "Ref: F* has no model of a reference a callee assigns"
  | List _ -> fail_unsupported "List: F* has no model of a collected list"
  | Result _ -> fail_unsupported "Result: F* has no model of the codec's error"
  | Fun _ ->
      fail_unsupported
        "Fun: F* has no model of a closure but the fold's visitor"
  | Lanes _ -> fail_unsupported "Lanes: F* has no model of a SIMD register"
  | Err -> fail_unsupported "Err: F* has no model of the codec's error"

(* {2 Terms} *)

let rep_name : Ir.rep -> string = function
  | Int -> "Int"
  | I32 -> "I32"
  | I64 -> "I64"
  | U64 -> "U64"

let op_name : Ir.op -> string = function
  | Add -> "Add"
  | Sub -> "Sub"
  | Mul -> "Mul"
  | Div -> "Div"
  | Rem -> "Rem"
  | And -> "And"
  | Or -> "Or"
  | Xor -> "Xor"
  | Shl -> "Shl"
  | Shr -> "Shr"
  | Sar -> "Sar"
  | Min -> "Min"
  | Max -> "Max"

(* A literal of [rep]: an [int64] is the decimal of its 64-bit pattern. *)
let lit (rep : Ir.rep) n =
  match rep with
  | Int ->
      if Int64.compare n 0L < 0 then Fmt.str "(%Ld)" n else Int64.to_string n
  | I64 | U64 -> Fmt.str "%Lu" n
  | I32 -> Fmt.str "%Lu" (Int64.logand n 0xFFFF_FFFFL)

(* The rep of an integer term, where the tree says it. *)
let rec rep_of : Ir.t -> Ir.rep option = function
  | Var { ty = Rep r; _ } -> Some r
  | Var { ty = Carrier (U8 | U16 | U32 | U63 | S8 | S16 | S32); _ } -> Some Int
  | Var { ty = Carrier U64; _ } -> Some I64
  | Var { ty = Window; _ } -> None
  | Int (r, _) | Op (r, _, _, _) | Checked (r, _, _, _, _) -> Some r
  | Conv { into; _ } -> Some into
  | Load { into; _ } -> Some into
  | Unwrap ((U8 | U16 | U32 | U63 | S8 | S16 | S32), _) -> Some Int
  | Unwrap (U64, _) -> Some I64
  | Let (_, _, b) | Mut (_, _, b) | Let_tuple (_, _, b) -> rep_of b
  | If (_, a, b) -> ( match rep_of a with Some r -> Some r | None -> rep_of b)
  | _ -> None

let shift_amount what = function
  | Ir.Int (_, k) when Int64.compare k 0L >= 0 && Int64.compare k 63L < 0 ->
      Int64.to_string k
  | _ ->
      fail_unsupported "%s by a variable: its primitive takes a constant" what

(* The position [at] bytes into the window [w]. *)
let pos_at env (w : win) at =
  if at = "0" then w.pos
  else if w.pos = "0" then at
  else if env.ox then Fmt.str "(P.int64_add %s %s)" w.pos at
  else Fmt.str "(P.add %s %s)" w.pos at

(* The primitive that loads [width] bytes of [endian] order at a position,
   and the rep of what it answers: an [int] of the unsigned value, an
   [int32] or an [int64] pattern. *)
let load_prim env (width : Ir.width) (endian : Ir.endian) =
  match (env.ox, width, endian) with
  | false, W8, _ -> ("P.u8", `Int)
  | false, W16, Big -> ("P.u16be", `Int)
  | false, W32, Big -> ("P.i32be", `I32)
  | false, W64, Big -> ("P.i64be", `I64)
  | true, W16, Little -> ("P.u16le_at", `Int)
  | true, W16, Big -> ("P.u16be_at", `Int)
  | true, W32, Big -> ("P.i32be_at", `I32)
  | true, W32, Little -> ("P.i32le_at", `I32)
  | true, W64, Big -> ("P.i64be_at", `I64)
  | true, W8, _ ->
      fail_unsupported
        "Load W8 at an int64_u position: WireGen.OCaml has no u8_at"
  | false, (W16 | W32 | W64), Little ->
      fail_unsupported
        "Load of a little-endian word at an int position: WireGen.OCaml has no \
         primitive for it"
  | true, W64, Little ->
      fail_unsupported
        "Load of a little-endian 64-bit word: WireGen.OCaml has no primitive \
         for it"

let bytes_of : Ir.width -> int = function
  | W8 -> 1
  | W16 -> 2
  | W32 -> 4
  | W64 -> 8

(* The loaded value as [into]. *)
let load_as raw natural (sign : Ir.sign) (width : Ir.width) (into : Ir.rep) =
  match (natural, sign, into) with
  | `Int, Signed, _ when width <> W64 ->
      fail_unsupported
        "Load of a signed %d-bit field: WireGen.OCaml has no primitive that \
         sign-extends it"
        (8 * bytes_of width)
  | `Int, _, Int -> raw
  | `Int, _, (I64 | U64) -> Fmt.str "(P.int64_of_int %s)" raw
  | `I32, Unsigned, Int -> Fmt.str "(P.land (P.int32_to_int %s) 4294967295)" raw
  | `I32, Unsigned, (I64 | U64) ->
      Fmt.str "(P.int64_logand (P.int64_of_int32 %s) 0xffffffff)" raw
  | `I32, Signed, Int -> Fmt.str "(P.int32_to_int %s)" raw
  | `I32, Signed, (I64 | U64) -> Fmt.str "(P.int64_of_int32 %s)" raw
  | `I32, _, I32 -> raw
  | `I64, _, (I64 | U64) -> raw
  | `I64, _, Int -> Fmt.str "(P.to_int %s)" raw
  | (`Int | `I64), _, I32 ->
      fail_unsupported "Load into I32 of other than a 32-bit word"

let load env ~win ~at ~width ~endian ~sign ~into =
  let w = window env win in
  let prim, natural = load_prim env width endian in
  let raw =
    Fmt.str "(%s %s %s)" prim env.buf (pos_at env w (string_of_int at))
  in
  load_as raw natural sign width into

let int_op (op : Ir.op) a b k =
  match op with
  | Add -> Fmt.str "(P.add %s %s)" a b
  | Sub -> Fmt.str "(P.sub %s %s)" a b
  | Mul -> Fmt.str "(P.mul %s %s)" a b
  | And -> Fmt.str "(P.land %s %s)" a b
  | Shr -> Fmt.str "(P.lsr %s %s)" a (k ())
  | Shl -> Fmt.str "(P.lsl %s %s)" a (k ())
  | Min -> Fmt.str "(if P.le %s %s then %s else %s)" a b a b
  | Max -> Fmt.str "(if P.ge %s %s then %s else %s)" a b a b
  | Div | Rem | Or | Xor | Sar ->
      fail_unsupported "Op %s at Int: WireGen.OCaml has no primitive for it"
        (op_name op)

let int64_op (op : Ir.op) a b k =
  match op with
  | Add -> Fmt.str "(P.int64_add %s %s)" a b
  | Sub -> Fmt.str "(P.int64_sub %s %s)" a b
  | Mul -> Fmt.str "(P.int64_mul %s %s)" a b
  | And -> Fmt.str "(P.int64_logand %s %s)" a b
  | Or -> Fmt.str "(P.int64_logor %s %s)" a b
  | Shr -> Fmt.str "(P.shift_right_logical %s %s)" a (k ())
  | Shl -> Fmt.str "(P.shift_left %s %s)" a (k ())
  | Min | Max | Div | Rem | Xor | Sar ->
      fail_unsupported "Op %s at I64: WireGen.OCaml has no primitive for it"
        (op_name op)

let cmp_name : Ir.cmp -> string = function
  | Eq -> "eq"
  | Ne -> "ne"
  | Lt -> "lt"
  | Le -> "le"
  | Gt -> "gt"
  | Ge -> "ge"

let compare_ (rep : Ir.rep) (sign : Ir.sign) (c : Ir.cmp) a b =
  match (rep, sign, c) with
  | Int, Signed, c -> Fmt.str "(P.%s %s %s)" (cmp_name c) a b
  | (I64 | U64), _, ((Eq | Ne) as c) | (I64 | U64), Signed, c ->
      Fmt.str "(P.int64_%s %s %s)" (cmp_name c) a b
  | (I64 | U64), Unsigned, Gt -> Fmt.str "(P.int64_unsigned_gt %s %s)" a b
  | (I64 | U64), Unsigned, Lt -> Fmt.str "(P.int64_unsigned_gt %s %s)" b a
  | (I64 | U64), Unsigned, Ge -> Fmt.str "(not (P.int64_unsigned_gt %s %s))" b a
  | (I64 | U64), Unsigned, Le -> Fmt.str "(not (P.int64_unsigned_gt %s %s))" a b
  | Int, Unsigned, _ ->
      fail_unsupported "Cmp Unsigned at Int: OCaml's int is signed"
  | I32, _, _ -> fail_unsupported "Cmp at I32: WireGen.OCaml compares no int32"

let conv (from : Ir.rep) (into : Ir.rep) (sign : Ir.sign) e =
  match (from, into, sign) with
  | Int, Int, _ | I64, I64, _ | U64, U64, _ | I32, I32, _ -> e
  | Int, (I64 | U64), Signed -> Fmt.str "(P.int64_of_int %s)" e
  | (I64 | U64), Int, _ -> (
      match from with
      | U64 -> Fmt.str "(P.offset %s)" e
      | _ -> Fmt.str "(P.to_int %s)" e)
  | I64, U64, _ | U64, I64, _ -> Fmt.str "(P.to_int64 %s)" e
  | I32, (I64 | U64), Signed -> Fmt.str "(P.int64_of_int32 %s)" e
  | I32, (I64 | U64), Unsigned ->
      Fmt.str "(P.int64_logand (P.int64_of_int32 %s) 0xffffffff)" e
  | I32, Int, Signed -> Fmt.str "(P.int32_to_int %s)" e
  | I32, Int, Unsigned -> Fmt.str "(P.land (P.int32_to_int %s) 4294967295)" e
  | Int, (I64 | U64), Unsigned ->
      fail_unsupported "Conv Unsigned of an int: OCaml's int is signed"
  | _, I32, _ -> fail_unsupported "Conv into I32: WireGen.OCaml makes no int32"

(* The terms [e] holds, in order. *)
let children : Ir.t -> Ir.t list = function
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _
  | Load _ ->
      []
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | Let (_, a, b) | Mut (_, a, b) | Let_tuple (_, a, b) -> [ a; b ]
  | Checked (_, _, a, b, c) | If (a, b, c) -> [ a; b; c ]
  | Not a | Wrap (_, a) | Unwrap (_, a) | Conv { e = a; _ } | Index (_, a) ->
      [ a ]
  | Get (a, _) | Fail a | Return a | Set (_, a) | Lambda (_, a) -> [ a ]
  | Store { value; _ } -> [ value ]
  | Guard { of_; at; len; fails; ok; fail; _ } ->
      [ of_; at; len; fails; ok; fail ]
  | Within { of_; at; in_; _ } -> [ of_; at; in_ ]
  | Seq es | Make (_, es) | Tuple es | Lane (_, es) | Jump (_, es) -> es
  | Switch (s, cases, d) -> (s :: List.map snd cases) @ [ d ]
  | Match (s, cases) -> s :: List.map (fun (_, _, c) -> c) cases
  | While (test, body) -> [ test; body ]
  | Each { body; _ } -> [ body ]
  | Join { body; in_; _ } -> [ body; in_ ]
  | Call (_, args) | Rt (_, args) -> List.map snd args
  | Apply (f, args) -> f :: List.map snd args
  | Err { at; _ } -> [ at ]
  | Catch { body; handler; _ } -> [ body; handler ]

let mem (v : Ir.var) = List.exists (fun (u : Ir.var) -> u.id = v.id)

(* The variables a statement assigns, in order, but those it binds itself. *)
let assigned e =
  let rec go (bound, out) (e : Ir.t) =
    match e with
    | Set (v, x) ->
        let bound, out = go (bound, out) x in
        if mem v bound || mem v out then (bound, out) else (bound, v :: out)
    | Mut (v, i, b) ->
        let bound, out = go (bound, out) i in
        go (v :: bound, out) b
    | e -> List.fold_left go (bound, out) (children e)
  in
  List.rev (snd (go ([], []) e))

(* Whether [e] jumps to the join [j]. *)
let rec jumps_to j (e : Ir.t) =
  match e with
  | Jump (k, _) when k = j -> true
  | e -> List.exists (jumps_to j) (children e)

(* The variables [e] sets outside the loops it holds. *)
let rec stepped (e : Ir.t) =
  match e with
  | Set (v, x) -> v :: stepped x
  | While _ -> []
  | e -> List.concat_map stepped (children e)

let measure env (vs : Ir.var list) what =
  match List.find_opt (fun (v, _) -> mem v vs) env.measures with
  | Some (_, m) -> m
  | None ->
      fail_unsupported "%s without a Decreases measure: F* cannot prove it ends"
        what

let while_measure env body = measure env (stepped body) "a While"

let join_measure env j params =
  measure env params (Fmt.str "the Join %s, which jumps to itself," j)

(* An integer term as F* arithmetic on [Prims.int], for a refinement and a
   measure: each variable is the integer it holds, an [int64] its pattern. *)
let rec math env (e : Ir.t) =
  match e with
  | Var v -> (
      match List.assoc_opt v.id env.wins with
      | Some w -> w.pos
      | None -> name env v)
  | Int (_, n) ->
      if Int64.compare n 0L < 0 then Fmt.str "(%Ld)" n else Fmt.str "%Lu" n
  | Op (_, Add, a, b) -> Fmt.str "(%s + %s)" (math env a) (math env b)
  | Op (_, Sub, a, b) -> Fmt.str "(%s - %s)" (math env a) (math env b)
  | Op (_, Mul, a, b) -> Fmt.str "(%s * %s)" (math env a) (math env b)
  | Length _ -> Fmt.str "(P.length %s)" env.buf
  | Conv { from = Int; into = I64 | U64; e; _ }
  | Conv { from = I64 | U64; into = Int; e; _ }
  | Conv { from = I64; into = U64; e; _ }
  | Conv { from = U64; into = I64; e; _ }
  | Wrap (_, e)
  | Unwrap (_, e) ->
      math env e
  | _ -> term env ~tail:false e

(* [e] as an F* term; [tail] where it is the function's answer. *)
and term env ~tail (e : Ir.t) : string =
  let t x = term env ~tail:false x in
  match e with
  | Var v -> (
      match Hashtbl.find_opt env.subst v.id with
      | Some x -> t x
      | None -> (
          match List.assoc_opt v.id env.wins with
          | Some w -> w.pos
          | None -> name env v))
  | Int (rep, n) -> lit rep n
  | Bool b -> string_of_bool b
  | Op (rep, op, a, b) -> (
      let k () = shift_amount ("Op " ^ op_name op) b in
      match rep with
      | Int -> int_op op (t a) (t b) k
      | I64 | U64 -> int64_op op (t a) (t b) k
      | I32 ->
          fail_unsupported "Op %s at I32: WireGen.OCaml computes on no int32"
            (op_name op))
  | Checked (rep, op, a, b, e) -> checked env rep op (t a) (t b) (t e)
  | Cmp (rep, sign, c, a, b) -> compare_ rep sign c (t a) (t b)
  | Not a -> Fmt.str "(not %s)" (t a)
  | And (a, b) -> Fmt.str "(%s && %s)" (t a) (t b)
  | Or (a, b) -> Fmt.str "(%s || %s)" (t a) (t b)
  | Conv { from; into; sign; e } -> conv from into sign (t e)
  | Wrap (c, e) | Unwrap (c, e) ->
      ignore (ty env (Carrier c));
      t e
  | Length v -> (
      match v.ty with
      | Window ->
          if env.ox then Fmt.str "(P.int64_of_int (P.length %s))" env.buf
          else Fmt.str "(P.length %s)" env.buf
      | _ ->
          fail_unsupported
            "Length of an array: F* has no model of an index of frames")
  | Index _ -> fail_unsupported "Index: F* has no model of an index of frames"
  | Load { win; at; width; endian; sign; into } ->
      load env ~win ~at ~width ~endian ~sign ~into
  | Store _ ->
      fail_unsupported
        "Store: WireGen.OCaml has no primitive that writes the buffer"
  | Guard { rest = Some _; _ } ->
      fail_unsupported "Guard.rest: F* has no model of a slice a guard splits"
  | Guard { win; of_; at; len; fails; rest = None; ok; fail } ->
      let outer = outer_window env of_ in
      let fails = t fails and fail = term env ~tail fail in
      let pos = pos_at env outer (t at) in
      let b = bind_window env win ~outer ~pos ~len:(math env len) in
      branch ~test:fails ~yes:fail ~no:(b ^ term env ~tail ok)
  | Within { win; of_; at; known; in_ } ->
      let outer = outer_window env of_ in
      let pos = pos_at env outer (t at) in
      let b = bind_window env win ~outer ~pos ~len:(string_of_int known) in
      b ^ term env ~tail in_
  | Let (v, x, b) when v.ty = Window ->
      let w = window_of env x in
      env.wins <- (v.id, w) :: env.wins;
      term env ~tail b
  | Let (v, x, b) ->
      no_assign "Let" x;
      let x = t x in
      let v = bind env v in
      Fmt.str "let %s = %s in\n%s" v (block x) (term env ~tail b)
  | Mut (v, x, b) ->
      no_assign "Mut" x;
      let x = t x in
      let v = bind env v in
      Fmt.str "let %s = %s in\n%s" v (block x) (term env ~tail b)
  | Set (v, _) ->
      fail_unsupported "Set of %s outside a statement: its value is lost" v.name
  | Seq [] -> "()"
  | Seq es -> seq env ~tail es
  | If (c, a, b) ->
      let test = t c in
      let yes = term env ~tail a in
      branch ~test ~yes ~no:(term env ~tail b)
  | Switch (s, cases, d) -> switch env ~tail s cases d (term env ~tail)
  | Match (s, cases) -> match_ env ~tail s cases
  | While _ -> fail_unsupported "While outside a statement: it answers no value"
  | Each _ -> fail_unsupported "Each: F* has no model of the frames of an index"
  | Join { name = j; params; body; in_ } ->
      let j' = ident j in
      let decreases =
        if jumps_to j body then Some (join_measure env j params) else None
      in
      env.joins <- j :: env.joins;
      let params =
        List.map
          (fun (p : Ir.var) -> Fmt.str "(%s:%s)" (bind env p) (ty env p.ty))
          params
      in
      let params = if params = [] then [ "()" ] else params in
      let head =
        match decreases with
        | None -> Fmt.str "let %s %s =" j' (String.concat " " params)
        | Some m ->
            Fmt.str "let rec %s %s : Tot %s (decreases %s) =" j'
              (String.concat " " params) env.ret (math env m)
      in
      let body = term env ~tail body in
      Fmt.str "%s\n%s in\n%s" head body (term env ~tail in_)
  | Jump (j, args) ->
      if not (List.mem j env.joins) then
        fail_unsupported "Jump to %s, which no Join binds" j;
      let args = if args = [] then [ "()" ] else List.map t args in
      Fmt.str "(%s %s)" (ident j) (String.concat " " args)
  | Lambda _ ->
      fail_unsupported
        "Lambda: F* has no model of a closure the module passes on"
  | Call (f, args) -> call env f args
  | Rt (path, _) ->
      fail_unsupported "Rt %s: F* has no model of the runtime" path
  | Extern path ->
      fail_unsupported "Extern %s: F* has no model of the caller's map" path
  | Apply (Var f, args) -> apply env f args
  | Apply _ -> fail_unsupported "Apply of a computed closure"
  | Make ("Some", [ x ]) -> Fmt.str "(Some %s)" (t x)
  | Make ("None", []) -> "None"
  | Make (n, args) ->
      if Hashtbl.mem env.types n then
        Fmt.str "(Mk%s %s)" (ident n) (String.concat " " (List.map t args))
      else fail_unsupported "Make %s: F* has no model of it" n
  | Tuple [] -> "()"
  | Tuple es -> Fmt.str "(%s)" (String.concat ", " (List.map t es))
  | Let_tuple (vs, x, b) ->
      no_assign "Let_tuple" x;
      let x = t x in
      let vs = List.map (bind env) vs in
      Fmt.str "let (%s) = %s in\n%s" (String.concat ", " vs) (block x)
        (term env ~tail b)
  | Get (x, f) -> Fmt.str "(%s).%s" (t x) (ident f)
  | Err _ -> fail_unsupported "Err: F* has no model of the codec's error"
  | Fail _ ->
      fail_unsupported
        "Fail: F* has no model of a walk that leaves with an error"
  | Catch _ ->
      fail_unsupported "Catch: F* has no model of an error raised and caught"
  | Return x ->
      if tail then t x
      else fail_unsupported "Return before the end of its function"
  | Invalid_arg _ -> fail_unsupported "Invalid_arg: F* has no model of a raise"
  | Str _ -> fail_unsupported "Str: F* has no model of a string"
  | Lane _ -> fail_unsupported "Lane: F* has no model of a SIMD register"

and block x = if String.contains x '\n' then "(\n" ^ x ^ "\n)" else x

and branch ~test ~yes ~no =
  if String.contains yes '\n' then
    Fmt.str "if %s then (\n%s\n) else (\n%s\n)" test yes no
  else Fmt.str "if %s then %s else\n%s" test yes no

and no_assign what x =
  match assigned x with
  | [] -> ()
  | v :: _ ->
      fail_unsupported "Set of %s inside the value a %s binds" v.name what

and outer_window env (of_ : Ir.t) =
  match of_ with
  | Var v -> window env v
  | _ -> fail_unsupported "a window of a computed window"

and window_of env (x : Ir.t) =
  match x with
  | Var v -> window env v
  | _ -> fail_unsupported "a window bound to a computed term"

(* [win] the [len] bytes at [pos] of [outer]: its refinement, which F*
   proves where it is bound, states that it lies in the buffer and in
   [outer]. *)
and bind_window env (win : Ir.var) ~outer ~pos ~len =
  let n = bind env win in
  let inside =
    match outer.extent with
    | Some x when outer.pos <> "0" ->
        Fmt.str " /\\ %s <= %s /\\ %s + %s <= %s + %s" outer.pos n n len
          outer.pos x
    | _ -> ""
  in
  env.wins <- (win.id, { pos = n; extent = Some len }) :: env.wins;
  Fmt.str "let %s : (%s:%s{0 <= %s /\\ %s + %s <= P.length %s%s}) = %s in\n" n n
    (pos_ty env) n n len env.buf inside pos

and checked env (rep : Ir.rep) (op : Ir.op) a b e =
  let x = fresh env "x" and y = fresh env "y" in
  let exact, prim =
    match (rep, op) with
    | Int, Add -> (Fmt.str "%s + %s" x y, "P.add")
    | Int, Sub -> (Fmt.str "%s - %s" x y, "P.sub")
    | Int, Mul -> (Fmt.str "%s * %s" x y, "P.mul")
    | (I64 | U64), Add ->
        (Fmt.str "P.signed64 %s + P.signed64 %s" x y, "P.int64_add")
    | (I64 | U64), Sub ->
        (Fmt.str "P.signed64 %s - P.signed64 %s" x y, "P.int64_sub")
    | (I64 | U64), Mul ->
        (Fmt.str "P.signed64 %s * P.signed64 %s" x y, "P.int64_mul")
    | _ ->
        fail_unsupported "Checked %s at %s: no overflow test is modelled"
          (op_name op) (rep_name rep)
  in
  let test =
    match rep with
    | Int -> Fmt.str "P.fits (%s)" exact
    | _ ->
        Fmt.str "(-9223372036854775808 <= %s && %s <= 9223372036854775807)"
          exact exact
  in
  Fmt.str "(let %s = %s in let %s = %s in if %s then %s %s %s else %s)" x a y b
    test prim x y e

and seq env ~tail es =
  match es with
  | [] -> "()"
  | [ last ] -> term env ~tail last
  | s :: rest -> (
      match assigned s with
      | [] -> (
          match s with
          | Seq _ | If _ | Let _ | Switch _ | Store _ | Apply _ | Call _
          | Guard _ | Within _ | Mut _ | Join _ | While _ ->
              (* A statement that assigns nothing and answers [unit] has
                 no effect in F*, but for an exit, refused where it is. *)
              ignore (term env ~tail:false s);
              seq env ~tail rest
          | _ -> seq env ~tail rest)
      | vs ->
          let names = List.map (name env) vs in
          let st = state env vs s in
          Fmt.str "let %s = %s in\n%s" (tuple names) (block st)
            (seq env ~tail rest))

and tuple = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")"

(* [s] as the values of [vs] after it: a [Set] is the value it gives, a
   [While] a recursive function of the variables its body assigns. *)
and state env (vs : Ir.var list) (s : Ir.t) : string =
  let now () = tuple (List.map (name env) vs) in
  let st = state env vs in
  match s with
  | Set (v, x) ->
      no_assign "Set" x;
      let x = term env ~tail:false x in
      tuple
        (List.map
           (fun (u : Ir.var) -> if u.id = v.id then x else name env u)
           vs)
  | Seq [] -> now ()
  | Seq (s :: rest) -> (
      match assigned s with
      | [] -> st (Seq rest)
      | ws ->
          let names = List.map (name env) ws in
          let x = state env ws s in
          Fmt.str "let %s = %s in\n%s" (tuple names) (block x) (st (Seq rest)))
  | If (c, a, b) ->
      let c = term env ~tail:false c in
      let a = st a in
      Fmt.str "if %s then (\n%s\n) else (\n%s\n)" c a (st b)
  | Switch (s, cases, d) -> switch env ~tail:false s cases d st
  | Let (v, x, b) when v.ty = Window ->
      env.wins <- (v.id, window_of env x) :: env.wins;
      st b
  | Let (v, x, b) | Mut (v, x, b) ->
      no_assign "Let" x;
      let x = term env ~tail:false x in
      let v = bind env v in
      Fmt.str "let %s = %s in\n%s" v (block x) (st b)
  | Within { win; of_; at; known; in_ } ->
      let outer = outer_window env of_ in
      let pos = pos_at env outer (term env ~tail:false at) in
      bind_window env win ~outer ~pos ~len:(string_of_int known) ^ st in_
  | While (test, body) ->
      let decreases = while_measure env body in
      let ls = assigned body in
      let loop = fresh env "loop" in
      let names = List.map (name env) ls in
      let tys = List.map (fun (v : Ir.var) -> ty env v.ty) ls in
      let params =
        String.concat " "
          (List.map2 (fun n t -> Fmt.str "(%s:%s)" n t) names tys)
      in
      let rty =
        match tys with [ t ] -> t | ts -> "(" ^ String.concat " & " ts ^ ")"
      in
      let test = term env ~tail:false test in
      let m = math env decreases in
      let step = state env ls body in
      Fmt.str
        "let %s = (\n\
         let rec %s %s : Tot %s (decreases %s) =\n\
         if %s then (\n\
         let %s = %s in\n\
         %s %s\n\
         ) else %s in\n\
         %s %s\n\
         ) in\n\
         %s"
        (tuple names) loop params rty m test (tuple names) (block step) loop
        (String.concat " " names) (tuple names) loop (String.concat " " names)
        (now ())
  | Join _ | Jump _ ->
      fail_unsupported
        "a Join that assigns a mutable local: F* has no model of it"
  | Store _ ->
      fail_unsupported
        "Store: WireGen.OCaml has no primitive that writes the buffer"
  | _ -> (
      match assigned s with
      | [] -> now ()
      | v :: _ -> fail_unsupported "Set of %s inside a %s" v.name (node_name s))

and node_name : Ir.t -> string = function
  | Guard _ -> "Guard"
  | Match _ -> "Match"
  | Each _ -> "Each"
  | Catch _ -> "Catch"
  | Lambda _ -> "Lambda"
  | Call _ -> "Call"
  | Apply _ -> "Apply"
  | _ -> "term"

and switch env ~tail s cases d k =
  let rep = match rep_of s with Some r -> r | None -> Int in
  let s' = term env ~tail:false s in
  let bind_s, sv =
    match s with
    | Var _ -> ("", s')
    | _ ->
        let v = fresh env "tag" in
        (Fmt.str "let %s = %s in\n" v s', v)
  in
  ignore tail;
  let rec go = function
    | [] -> k d
    | (n, c) :: rest ->
        let test = compare_ rep Signed Eq sv (lit rep (Int64.of_int n)) in
        let c = k c in
        Fmt.str "if %s then (\n%s\n) else (\n%s\n)" test c (go rest)
  in
  bind_s ^ go cases

and match_ env ~tail s cases =
  let s = term env ~tail:false s in
  let case (c, vs, body) =
    match (c, vs) with
    | "Some", [ v ] ->
        let v = bind env v in
        Fmt.str "| Some %s -> (\n%s\n)" v (term env ~tail body)
    | "None", [] -> Fmt.str "| None -> (\n%s\n)" (term env ~tail body)
    | c, _ -> fail_unsupported "Match on %s: F* has no model of it" c
  in
  Fmt.str "(match %s with\n%s)" s (String.concat "\n" (List.map case cases))

(* The arguments of a call in the order of the callee's parameters. *)
and call env f args =
  match Hashtbl.find_opt env.fns f with
  | None -> fail_unsupported "Call of %s, which F* does not model" f
  | Some callee ->
      let pos_args = ref (List.filter (fun (l, _) -> l = Ir.Pos) args) in
      let take (l : Ir.label) =
        match l with
        | Pos -> (
            match !pos_args with
            | (_, a) :: rest ->
                pos_args := rest;
                a
            | [] -> fail_unsupported "Call of %s with too few arguments" f)
        | Lab n | Opt n -> (
            match
              List.find_opt
                (fun ((l : Ir.label), _) -> l = Lab n || l = Opt n)
                args
            with
            | Some (_, a) -> a
            | None -> fail_unsupported "Call of %s without ~%s" f n)
      in
      let first_window = ref true in
      let arg (l, (p : Ir.var)) =
        match p.ty with
        | Fun _ -> None
        | Window ->
            let a = take l in
            let root = !first_window in
            first_window := false;
            if root then Some env.buf else Some (term env ~tail:false a)
        | _ -> Some (term env ~tail:false (take l))
      in
      let args = List.filter_map arg callee.params in
      if args = [] then ident f
      else Fmt.str "(%s %s)" (ident f) (String.concat " " args)

and apply env (f : Ir.var) args =
  match List.assoc_opt f.id env.visitors with
  | Some Invalid ->
      Fmt.str "(S.invalid %s)"
        (String.concat " "
           (List.map (fun (_, a) -> term env ~tail:false a) args))
  | Some (Valid labels) ->
      let pos = List.filter (fun (l, _) -> l = Ir.Pos) args in
      let named (l : Ir.label) =
        List.find_map
          (fun ((l' : Ir.label), a) ->
            match (l, l') with
            | (Lab n | Opt n), (Lab m | Opt m) when n = m -> Some a
            | _ -> None)
          args
      in
      let rec order pos = function
        | [] -> []
        | ((Ir.Pos : Ir.label), _) :: rest -> (
            match pos with
            | (_, a) :: pos -> a :: order pos rest
            | [] -> fail_unsupported "Apply of %s with too few arguments" f.name
            )
        | (l, _) :: rest -> (
            match named l with
            | Some a -> a :: order pos rest
            | None -> fail_unsupported "Apply of %s without an output" f.name)
      in
      Fmt.str "(S.valid %s)"
        (String.concat " " (List.map (term env ~tail:false) (order pos labels)))
  | None ->
      fail_unsupported "Apply of %s, which is not the fold's visitor" f.name

(* {2 Functions} *)

let is_fun (v : Ir.var) = match v.ty with Fun _ -> true | _ -> false

(* The visitor a [Fun] parameter is: [invalid] is called on a window the
   codec refuses, any other on the outputs. *)
let visitor_of (l, (v : Ir.var)) =
  match (v.ty, l) with
  | Fun _, (Ir.Lab "invalid" | Opt "invalid") -> Invalid
  | Fun _, _ when v.name = "invalid" -> Invalid
  | Fun (labels, _), _ -> Valid labels
  | _ -> assert false

let holds reqs (v : Ir.var) =
  List.find_map
    (function Ir.Holds (w, n) when w.id = v.id -> Some n | _ -> None)
    reqs

(* The buffer, the first window a function takes. *)
let buffer_binder env (v : Ir.var) =
  let n = bind env v in
  env.buf <- n;
  env.wins <- (v.id, { pos = "0"; extent = Some ("P.length " ^ n) }) :: env.wins;
  Fmt.str "(%s:P.buf)" n

(* A window a caller establishes holds bytes of the buffer: its position. *)
let window_binder env (f : Ir.fn) (v : Ir.var) =
  let n = bind env v in
  let k = Option.value ~default:0 (holds f.requires v) in
  let spans =
    List.find_map
      (function
        | Ir.Spans (w, s) when w.id = v.id -> Some (ident s.name) | _ -> None)
      f.requires
  in
  let extent = Option.value ~default:(string_of_int k) spans in
  env.wins <- (v.id, { pos = n; extent = Some extent }) :: env.wins;
  Fmt.str "(%s:%s{0 <= %s /\\ %s + %d <= P.length %s})" n (pos_ty env) n n k
    env.buf

(* What [requires] states of the value [v], named [n]. *)
let refinement env (f : Ir.fn) (v : Ir.var) n = function
  | Ir.Is (x, e) when x.id = v.id -> Some (n ^ " == " ^ term env ~tail:false e)
  | Ir.Spans (w, s) when s.id = v.id ->
      let pos = (window env w).pos in
      let k = Option.value ~default:0 (holds f.requires w) in
      Fmt.kstr Option.some "%d <= %s /\\ %s + %s <= P.length %s" k n pos n
        env.buf
  | Ir.Holds (x, _) when x.id = v.id ->
      fail_unsupported "Holds of %s, which is not a window" v.name
  | _ -> None

let value_binder env (f : Ir.fn) (v : Ir.var) =
  let n = bind env v in
  let t = ty env v.ty in
  match List.filter_map (refinement env f v n) f.requires with
  | [] -> Fmt.str "(%s:%s)" n t
  | rs -> Fmt.str "(%s:%s{%s})" n t (String.concat " /\\ " rs)

(* The parameters of [f] as F* binders, each with the refinement its
   [requires] gives: the first window is the buffer, any other a position
   in it; the visitor's are [S]'s. *)
let binders env (f : Ir.fn) =
  let first = ref true in
  List.filter_map
    (fun (l, (v : Ir.var)) ->
      match v.ty with
      | Fun _ ->
          env.visitors <- (v.id, visitor_of (l, v)) :: env.visitors;
          None
      | Window when !first ->
          first := false;
          Some (buffer_binder env v)
      | Window -> Some (window_binder env f v)
      | _ -> Some (value_binder env f v))
    f.params

let measures (f : Ir.fn) =
  List.filter_map
    (function Ir.Decreases (v, m) -> Some (v, m) | _ -> None)
    f.requires

let print_fn ~ox sc (f : Ir.fn) =
  let env = env ~ox sc in
  env.measures <- measures f;
  let bs = binders env f in
  let ret = ty env f.ret in
  env.ret <- ret;
  let body = term env ~tail:true f.body in
  match bs with
  | [] -> Fmt.str "let %s : %s =\n%s\n" (ident f.name) ret body
  | bs ->
      Fmt.str "let %s %s : %s =\n%s\n" (ident f.name) (String.concat " " bs) ret
        body

(* The functions [f] calls, by name. *)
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
            | Rep Int | Carrier (U8 | U16 | U32 | U63) -> `Int
            | Rep (I64 | U64) | Carrier U64 -> `Int64
            | _ ->
                fail_unsupported "the output %s of %s: not an integer or a bool"
                  name fold.name
          in
          (name, rep))
        outs
  | Some _ ->
      fail_unsupported "the visitor of %s takes no accumulator first" fold.name

let visitor_module ~codec outs =
  let ty = function `Bool -> "bool" | `Int -> "P.int" | `Int64 -> "P.int64" in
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
                 Fmt.str "(%s:%s)" x (if r = `Bool then "bool" else "P.int"))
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

let at_text (w : win) at =
  if w.pos = "0" then string_of_int at
  else if at = 0 then w.pos
  else Fmt.str "%s + %d" w.pos at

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

let rec meaning env (e : Ir.t) =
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
          Some (Be (o, n - (s / 8)))
      | Some (Be (_, n)) when s < 8 * n ->
          Some (Bits (term env ~tail:false x, s, (8 * n) - s))
      | Some (Le (o, n)) when s mod 8 = 0 && s / 8 < n ->
          Some (Le (Fmt.str "%s + %d" o (s / 8), n - (s / 8)))
      | _ -> None)
  | Op ((I64 | U64), And, x, Int (_, m)) -> (
      match pow2_minus_1 m with
      | None -> None
      | Some k -> (
          match (x, meaning env x) with
          | _, Some (Be (o, n)) when k mod 8 = 0 && k / 8 < n ->
              Some (Be (Fmt.str "%s + %d" o (n - (k / 8)), k / 8))
          | _, Some (Be (_, n)) when k mod 8 = 0 && k / 8 >= n -> meaning env x
          | _, Some (Be _) -> Some (Bits (term env ~tail:false x, 0, k))
          | _, Some (Le (o, n)) when k mod 8 = 0 && k / 8 <= n ->
              Some (Le (o, k / 8))
          | Op ((I64 | U64), Shr, y, Int (_, s)), _ -> (
              match meaning env y with
              | Some (Be _) ->
                  Some (Bits (term env ~tail:false y, Int64.to_int s, k))
              | _ -> None)
          | _ -> None))
  | _ -> None

let meaning_text env = function
  | Be (o, n) | Le (o, (1 as n)) -> Fmt.str "be %s (%s) %d" env.buf o n
  | Le (o, n) -> Fmt.str "le %s (%s) %d" env.buf o n
  | Bits (x, lo, w) -> Fmt.str "P.bits64 %s %d %d" x lo w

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
        { about; holds = meaning_text env m; roots; requires })
      (meaning env x)
  in
  env.wins <- saved;
  result

(* The facts of the values [body] binds. *)
let facts env (body : Ir.t) =
  let out = ref [] in
  let rec go (e : Ir.t) =
    match e with
    | Let (v, x, b) when v.ty <> Window ->
        Option.iter
          (fun f ->
            out := f :: !out;
            Hashtbl.replace env.subst v.id x)
          (fact env x);
        go b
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
      Fmt.pf ppf "  = WireGen.Tables.tables64 ()@\n@\n")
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

let module_text ~codec ~m ~what ~visitor items =
  Fmt.str "%a%s"
    (fun ppf () ->
      header ppf ~codec ~m what;
      Fmt.pf ppf "module P = WireGen.OCaml@\n";
      if visitor then Fmt.pf ppf "module S = %s.Visitor@\n" codec;
      Fmt.pf ppf "@\n")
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
              refused :=
                (f.name, "Rec: mutually recursive functions have no measure")
                :: !refused)
            fs
      | Type { name; def; _ } -> (
          let env = env ~ox sc in
          match ty env def with
          | t ->
              Hashtbl.replace sc.stypes name ();
              printed :=
                (name, Fmt.str "type %s = %s\n" (ident name) t) :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Record { name; fields; _ } -> (
          let env = env ~ox sc in
          match
            List.map
              (fun (f, t) -> Fmt.str "%s : %s" (ident f) (ty env t))
              fields
          with
          | fs ->
              Hashtbl.replace sc.stypes name ();
              printed :=
                ( name,
                  Fmt.str "type %s = { %s }\n" (ident name)
                    (String.concat "; " fs) )
                :: !printed
          | exception Refused why -> refused := (name, why) :: !refused)
      | Variant { name; _ } ->
          refused :=
            (name, "Variant: F* has no model of a case's value") :: !refused
      | Sub (name, _) ->
          refused := (name, "Sub: an F* module holds no submodule") :: !refused)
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

let opens ~codec walk =
  Fmt.str
    "open %s.%s\n\
     module P = WireGen.OCaml\n\
     module S = %s.Visitor\n\
     module Flat = %s.Flat\n\n"
    codec walk codec codec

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
}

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
      Fmt.pf ppf "%s" (opens ~codec:st.codec (step_name st.kind));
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
        (opens ~codec:st.codec step);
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
          ~visitor:true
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
  facts : fact list;
}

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
    args = String.concat " " (names @ if stride = [] then [] else [ "stride" ]);
    slice = Fmt.str "(Seq.slice %s %s (%s + %s))" buf base base stop;
    current;
    facts = fn_facts ~ox sc f;
  }

let frame_header ppf fr =
  header ppf ~codec:fr.fcodec
    ~m:(fr.fcodec ^ "." ^ fr.walk ^ "Proof")
    (Fmt.str "that %s is the parser 3d.exe writes" fr.what)

let frame_iface fr ~outs ~need =
  Fmt.str "%a"
    (fun ppf () ->
      frame_header ppf fr;
      Fmt.pf ppf "%s" (opens ~codec:fr.fcodec fr.walk);
      pp_visit ppf outs;
      Fmt.pf ppf
        "(* A frame the loop knows to lie in the buffer and to hold the %d \
         bytes it tests, with the fields it loads ahead: its walk answers what \
         3d.exe's parser answers on the frame's bytes. *)@\n\
         val frame_is_3d %s@\n\
        \  : Lemma (%s ==@\n\
        \           Flat.answer (fun () -> S.invalid %s) (visit %s)@\n\
        \             (Flat.spec %s))@\n"
        need fr.binders fr.call fr.current fr.current fr.slice)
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
        (opens ~codec:fr.fcodec fr.walk);
      pp_facts ppf fr.facts;
      Fmt.pf ppf
        "#push-options \"--z3rlimit 200 --fuel 1 --ifuel 1\"@\n\
         let frame_is_flat %s@\n\
        \  : Lemma (%s ==@\n\
        \           %s)@\n\
        \  = assert (%s ==@\n\
        \           %s)@\n\
        \      by (WireGen.Tac.unfold_step [`%%%s.%s.%s; `%%%s.Flat.flat; \
         `%%visit])@\n\
         #pop-options@\n\
         @\n\
         let frame_is_3d %s =@\n\
        \  frame_is_flat %s;@\n\
        \  Flat.flat_is_3d (fun () -> S.invalid %s) (visit %s)@\n\
        \    %s@\n"
        fr.binders fr.call flat fr.call flat fr.fcodec fr.walk fr.fn.name
        fr.fcodec fr.args fr.args fr.current fr.current fr.slice)
    ()

let frame_files ~codec ~kind ~outs ~index sc (f : Ir.fn) =
  let text =
    try print_fn ~ox:(kind = Ox) sc f
    with Refused why -> fail_unsupported "%s: %s" f.name why
  in
  let fr = frame_of ~codec ~kind ~index sc f in
  let need =
    Option.value ~default:0
      (List.find_map
         (function Ir.Holds (_, n) -> Some n | _ -> None)
         f.requires)
  in
  let file name ext = Fmt.str "%s.%s.%s" codec name ext in
  [
    ( file fr.walk "fst",
      module_text ~codec
        ~m:(codec ^ "." ^ fr.walk)
        ~what:(fr.what ^ ", as F*") ~visitor:true [ text ] );
    (file (fr.walk ^ "Proof") "fsti", frame_iface fr ~outs ~need);
    (file (fr.walk ^ "Proof") "fst", frame_impl fr);
  ]

let kind_of (t : Target.t) =
  match t.pos with
  | Int when not t.slices -> Stock
  | U64 -> Ox
  | _ ->
      fail_unsupported
        "the Rust target: the F* proof covers the modules of the OCaml and \
         OxCaml targets"

let files ~codec (s : Wire.Private.Types.struct_) modules =
  match
    let fold =
      match modules with
      | [] -> fail_unsupported "no module to prove"
      | (_, m) :: _ -> (
          match fold_of m with
          | Some (f, _) -> f
          | None -> fail_unsupported "%s: no fold with a visitor" m.Ir.name)
    in
    let outs = outputs fold in
    let flat_outputs =
      List.map (fun (name, r) -> { Flat.name; is_bool = r = `Bool }) outs
    in
    let flat = Flat.files ~codec ~outputs:flat_outputs s in
    let visitor = (codec ^ ".Visitor.fsti", visitor_module ~codec outs) in
    let per_target (t, (m : Ir.modl)) =
      let kind = kind_of t in
      let sc, step = step_files ~codec ~kind ~outs m in
      let frame ~index = function
        | None -> []
        | Some f -> frame_files ~codec ~kind ~outs ~index sc f
      in
      step @ frame ~index:false (frames_of m) @ frame ~index:true (index_of m)
    in
    let targets = List.concat_map per_target modules in
    flat @ [ visitor ] @ targets
  with
  | files -> Ok files
  | exception Refused why -> Error why
