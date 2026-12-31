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
let ident = Keywords.ident

(* {2 Scope} *)

type win = { pos : string; extent : string option; rep : Ir.rep }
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
  types : (string, (string * Ir.ty) list) Hashtbl.t;
      (** The records printed before, with their fields. *)
  runtime : bool ref;
      (** Whether a primitive of [WireGen.Runtime] is called. *)
  mutable rooted : bool;  (** Whether [buf] is the function's buffer. *)
  mutable view_src : string option;
      (** The field of a view [buf] was bound to, once at the start. *)
  mutable buf0 : string;  (** The buffer the function took. *)
  mutable ret : string;
  mutable measures : (Ir.var * Ir.t) list;
      (** Each loop's measure, by a variable it steps. *)
  mutable kept : (Ir.req * Ir.var list) list;
      (** What each iteration of a loop of the function keeps. *)
  mutable spec : Slots.spec option;  (** What the function's loops answer. *)
  mutable fresh : int;
  subst : (int, Ir.t) Hashtbl.t;
      (** The values a fact reads in place of their variables. *)
  mutable sub : string option;
      (** The submodule of the function or record printed, whose own types its
          names mean first. *)
}

type scope = {
  sfns : (string, Ir.fn) Hashtbl.t;
  stypes : (string, (string * Ir.ty) list) Hashtbl.t;
  sowners : (string, string) Hashtbl.t;
  sruntime : bool ref;
}

let scope () =
  {
    sfns = Hashtbl.create 16;
    stypes = Hashtbl.create 16;
    sowners = Hashtbl.create 16;
    sruntime = ref false;
  }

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
    runtime = sc.sruntime;
    rooted = false;
    view_src = None;
    buf0 = "buf";
    ret = "_";
    measures = [];
    kept = [];
    spec = None;
    fresh = 0;
    subst = Hashtbl.create 16;
    sub = None;
  }

(* The path of the record [n] names: in a submodule, its own first. *)
let record_path env n =
  match env.sub with
  | Some s when Hashtbl.mem env.types (s ^ "." ^ n) -> s ^ "." ^ n
  | _ -> n

(* The F* name of the type at [path]: [inner__record] for [Inner.record], as
   a function of a submodule is printed. *)
let type_name path =
  match String.index_opt path '.' with
  | None -> ident path
  | Some i ->
      String.uncapitalize_ascii (String.sub path 0 i)
      ^ "__"
      ^ String.sub path (i + 1) (String.length path - i - 1)

let records env n = Hashtbl.find_opt env.types (record_path env n)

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

(* The buffer as a mutable local, which a store assigns: a function that
   writes its buffer answers the bytes it leaves. *)
let buffer_var = Ir.var "buf" Window
let is_buffer (v : Ir.var) = v.id = buffer_var.id

let name env (v : Ir.var) =
  if is_buffer v then env.buf
  else
    match Hashtbl.find_opt env.names v.id with
    | Some n -> n
    | None -> fail_unsupported "the variable %s, read before it is bound" v.name

let fresh env prefix =
  env.fresh <- env.fresh + 1;
  let n = Fmt.str "%s_%d" prefix env.fresh in
  Hashtbl.replace env.used n ();
  n

(* A primitive of [WireGen.Runtime]. *)
let rt env name =
  env.runtime := true;
  "R." ^ name

(* The functions of the runtime that raise Invalid_argument whatever their
   arguments, a misuse of the API: [Errors.negative_offset] and the
   others. *)
let raisers =
  [
    "Errors.negative_offset";
    "Errors.encode_too_short";
    "Errors.encode_rejected";
    "Errors.unsigned_too_wide";
  ]

(* The runtime's functions of the [n] bytes at a window's position, each
   with the WireGen.Runtime function of the same name, which requires them in
   the buffer. *)
let of_window =
  [
    ("Unchecked.sub_string", "sub_string");
    ("Unchecked.nul_end", "nul_end");
    ("Unchecked.zeros", "zeros");
  ]

let window env (v : Ir.var) =
  match List.assoc_opt v.id env.wins with
  | Some w -> w
  | None -> fail_unsupported "the window %s, which no guard binds" v.name

(* {2 Types} *)

(* The rep of a position the tree does not type: an [int64_u] on OxCaml. *)
let pos_rep env : Ir.rep = if env.ox then I64 else Int

let rep_ty : Ir.rep -> string = function
  | Int | I32 -> "P.int"
  | I64 | U64 -> "P.int64"

let pos_ty env = rep_ty (pos_rep env)
let wide : Ir.rep -> bool = function I64 | U64 -> true | Int | I32 -> false

let rec ty env : Ir.ty -> string = function
  | Rep Int -> "P.int"
  | Rep (I64 | U64) -> "P.int64"
  | Rep I32 -> "P.int32"
  | Bool -> "bool"
  | Unit -> "unit"
  | Carrier U8 -> rt env "uint8"
  | Carrier U16 -> rt env "uint16"
  | Carrier U32 -> rt env "uint32"
  | Carrier U63 -> rt env "uint63"
  | Carrier S8 -> rt env "sint8"
  | Carrier S16 -> rt env "sint16"
  | Carrier S32 -> rt env "sint32"
  | Carrier U64 -> "P.int64"
  | Carrier F32 -> "P.float32"
  | Carrier F64 -> "P.float64"
  | Window -> pos_ty env
  | Poly _ -> "S.t"
  | Option t -> Fmt.str "(option %s)" (ty env t)
  | Tuple [] -> "unit"
  | Tuple ts -> Fmt.str "(%s)" (String.concat " & " (List.map (ty env) ts))
  | Named n when Hashtbl.mem env.types (record_path env n) ->
      type_name (record_path env n)
  | Named n -> Refusal.refuse ~detail:n Named
  (* An OCaml string, a copy of bytes of the buffer: the sequence of its
     bytes. *)
  | String | Fixed (_, String) -> rt env "string"
  | Slice | Fixed (_, Slice) -> Refusal.refuse Slice
  | Fixed _ -> Refusal.refuse ~detail:"Fixed" String
  | Array (Rep Int) -> "P.array"
  | Array _ -> Refusal.refuse Array
  | Ref _ -> Refusal.refuse Ref
  | List _ -> Refusal.refuse List
  | Result (a, b) ->
      Fmt.str "(%s %s %s)" (rt env "result") (ty env a) (ty env b)
  | Fun _ -> Refusal.refuse Closure
  | Local t -> ty env t
  | Lanes _ -> Refusal.refuse Lanes
  | Err -> rt env "error"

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
  | Unwrap ((U64 | F64), _) -> Some I64
  | Unwrap (F32, _) -> Some I32
  | Let (_, _, b) | Mut (_, _, b) | Let_tuple (_, _, b) -> rep_of b
  | If (_, a, b) -> ( match rep_of a with Some r -> Some r | None -> rep_of b)
  | _ -> None

(* A shift's count, an [int]: a literal, or a term F* proves in range. *)
let shift_count = function
  | Ir.Int (_, k) when Int64.compare k 0L >= 0 && Int64.compare k 63L < 0 ->
      `Lit (Int64.to_string k)
  | e -> `Term e

(* The position [at] bytes into the window [w], in [w]'s rep. *)
let pos_at (w : win) at =
  if at = "0" then w.pos
  else if w.pos = "0" then at
  else if wide w.rep then Fmt.str "(P.int64_add %s %s)" w.pos at
  else Fmt.str "(P.add %s %s)" w.pos at

(* [w]'s position held in [rep], as [Print_ocaml.window_at] converts it. *)
let pos_in (w : win) (rep : Ir.rep) =
  if w.pos = "0" || wide w.rep = wide rep then w.pos
  else if wide w.rep then Fmt.str "(P.offset %s)" w.pos
  else Fmt.str "(P.int64_of_int %s)" w.pos

(* The position [at] (of the tree's term [e]) into the window [w], and its
   rep: that of [e], as [Print_ocaml.open_window] holds it, or [w]'s for a
   literal. *)
let pos_of (w : win) (e : Ir.t) at =
  match e with
  | Int _ -> (pos_at w at, w.rep)
  | _ ->
      let rep =
        match rep_of e with
        | Some (I32 | Int) -> (Int : Ir.rep)
        | Some r -> r
        | None -> w.rep
      in
      let o = pos_in w rep in
      ( (if at = "0" then o
         else if o = "0" then at
         else if wide rep then Fmt.str "(P.int64_add %s %s)" o at
         else Fmt.str "(P.add %s %s)" o at),
        rep )

let bytes_of : Ir.width -> int = function
  | W8 -> 1
  | W16 -> 2
  | W32 -> 4
  | W64 -> 8

(* The primitive that loads [width] bytes of [endian] order, as
   [Print_ocaml.load] calls it, and the rep of what it answers: an [int] of
   the unsigned value, an [int32] or an [int64] pattern. A byte on OxCaml is
   loaded at an [int] position, the window's offset as an [int]. *)
let load_raw env ~(w : win) ~at (width : Ir.width) (endian : Ir.endian) =
  let at_int () =
    if w.pos = "0" then string_of_int at
    else
      let o = pos_in w Int in
      if at = 0 then o else Fmt.str "(P.add %s %d)" o at
  in
  let pos () = pos_at w (string_of_int at) in
  let prim, natural, where =
    match (env.ox, width, endian) with
    | _, W8, _ -> ("P.u8", (Int : Ir.rep), at_int ())
    | false, W16, Big -> ("P.u16be", Int, pos ())
    | false, W16, Little -> (rt env "u16le", Int, pos ())
    | false, W32, Big -> ("P.i32be", I32, pos ())
    | false, W32, Little -> (rt env "i32le", I32, pos ())
    | false, W64, Big -> ("P.i64be", I64, pos ())
    | false, W64, Little -> (rt env "i64le", I64, pos ())
    | true, W16, Big -> ("P.u16be_at", Int, pos ())
    | true, W16, Little -> ("P.u16le_at", Int, pos ())
    | true, W32, Big -> ("P.i32be_at", I32, pos ())
    | true, W32, Little -> ("P.i32le_at", I32, pos ())
    | true, W64, Big -> ("P.i64be_at", I64, pos ())
    | true, W64, Little -> (rt env "i64le_at", I64, pos ())
  in
  (Fmt.str "(%s %s %s)" prim env.buf where, natural)

let int_op env (op : Ir.op) a b k =
  match op with
  | Add -> Fmt.str "(P.add %s %s)" a b
  | Sub -> Fmt.str "(%s %s %s)" (rt env "sub") a b
  | Mul -> Fmt.str "(P.mul %s %s)" a b
  | And -> Fmt.str "(P.land %s %s)" a b
  | Shr -> Fmt.str "(P.lsr %s %s)" a (k ())
  | Shl -> Fmt.str "(P.lsl %s %s)" a (k ())
  | Min -> Fmt.str "(if P.le %s %s then %s else %s)" a b a b
  | Max -> Fmt.str "(if P.ge %s %s then %s else %s)" a b a b
  | Div -> Fmt.str "(%s %s %s)" (rt env "div") a b
  | Rem -> Fmt.str "(%s %s %s)" (rt env "rem") a b
  | Or -> Fmt.str "(%s %s %s)" (rt env "lor") a b
  | Xor -> Fmt.str "(%s %s %s)" (rt env "lxor") a b
  | Sar -> Fmt.str "(%s %s %s)" (rt env "asr") a (k ())

let int64_op env (op : Ir.op) a b k =
  match op with
  | Add -> Fmt.str "(P.int64_add %s %s)" a b
  | Sub -> Fmt.str "(P.int64_sub %s %s)" a b
  | Mul -> Fmt.str "(P.int64_mul %s %s)" a b
  | And -> Fmt.str "(P.int64_logand %s %s)" a b
  | Or -> Fmt.str "(P.int64_logor %s %s)" a b
  | Shr -> Fmt.str "(P.shift_right_logical %s %s)" a (k ())
  | Shl -> Fmt.str "(P.shift_left %s %s)" a (k ())
  | Xor -> Fmt.str "(%s %s %s)" (rt env "int64_logxor") a b
  | Sar -> Fmt.str "(%s %s %s)" (rt env "int64_shift_right") a (k ())
  | Div -> Fmt.str "(%s %s %s)" (rt env "int64_div") a b
  | Rem -> Fmt.str "(%s %s %s)" (rt env "int64_rem") a b
  | Min -> Fmt.str "(%s %s %s)" (rt env "int64_min") a b
  | Max -> Fmt.str "(%s %s %s)" (rt env "int64_max") a b

let int32_op env (op : Ir.op) a b k =
  let name =
    match op with
    | Add -> "int32_add"
    | Sub -> "int32_sub"
    | Mul -> "int32_mul"
    | And -> "int32_logand"
    | Or -> "int32_logor"
    | Xor -> "int32_logxor"
    | Shl -> "int32_shift_left"
    | Shr -> "int32_shift_right_logical"
    | Sar -> "int32_shift_right"
    | Div -> "int32_div"
    | Rem -> "int32_rem"
    | Min -> "int32_min"
    | Max -> "int32_max"
  in
  let b = match op with Shl | Shr | Sar -> k () | _ -> b in
  Fmt.str "(%s %s %s)" (rt env name) a b

let cmp_name : Ir.cmp -> string = function
  | Eq -> "eq"
  | Ne -> "ne"
  | Lt -> "lt"
  | Le -> "le"
  | Gt -> "gt"
  | Ge -> "ge"

(* A comparison as [Print_ocaml.cmp] writes it: an unsigned [=] or [<>] is
   the signed one. *)
let compare_ env (rep : Ir.rep) (sign : Ir.sign) (c : Ir.cmp) a b =
  let sign : Ir.sign = match c with Eq | Ne -> Signed | _ -> sign in
  match (rep, sign, c) with
  | Int, Signed, c -> Fmt.str "(P.%s %s %s)" (cmp_name c) a b
  | Int, Unsigned, c -> Fmt.str "(%s %s %s)" (rt env ("u" ^ cmp_name c)) a b
  | (I64 | U64), Signed, c -> Fmt.str "(P.int64_%s %s %s)" (cmp_name c) a b
  | (I64 | U64), Unsigned, Gt -> Fmt.str "(P.int64_unsigned_gt %s %s)" a b
  | (I64 | U64), Unsigned, Lt -> Fmt.str "(P.int64_unsigned_gt %s %s)" b a
  | (I64 | U64), Unsigned, Ge -> Fmt.str "(not (P.int64_unsigned_gt %s %s))" b a
  | (I64 | U64), Unsigned, _ -> Fmt.str "(not (P.int64_unsigned_gt %s %s))" a b
  | I32, Signed, c -> Fmt.str "(%s %s %s)" (rt env ("int32_" ^ cmp_name c)) a b
  | I32, Unsigned, c ->
      Fmt.str "(%s %s %s)" (rt env ("int32_u" ^ cmp_name c)) a b

(* A conversion as [Print_ocaml.conv] writes it: [Int64.of_int] widens an
   [int] whatever [sign] says. *)
let conv env (from : Ir.rep) (into : Ir.rep) (sign : Ir.sign) e =
  match (from, into, sign) with
  | Int, Int, _ | I64, I64, _ | U64, U64, _ | I32, I32, _ -> e
  | Int, (I64 | U64), _ -> Fmt.str "(P.int64_of_int %s)" e
  | U64, Int, _ -> Fmt.str "(P.offset %s)" e
  | I64, Int, _ -> Fmt.str "(P.to_int %s)" e
  | I64, U64, _ | U64, I64, _ -> Fmt.str "(P.to_int64 %s)" e
  | I32, (I64 | U64), Signed -> Fmt.str "(P.int64_of_int32 %s)" e
  | I32, (I64 | U64), Unsigned ->
      Fmt.str "(P.int64_logand (P.int64_of_int32 %s) 0xffffffff)" e
  | I32, Int, Signed -> Fmt.str "(P.int32_to_int %s)" e
  | I32, Int, Unsigned -> Fmt.str "(P.land (P.int32_to_int %s) 4294967295)" e
  | Int, I32, _ -> Fmt.str "(%s %s)" (rt env "int32_of_int") e
  | (I64 | U64), I32, _ -> Fmt.str "(%s %s)" (rt env "int32_of_int64") e

(* A load as [Print_ocaml.load] writes it: the raw load, the sign of a
   narrow signed field taken, then the conversion into [into]. *)
let load env ~(w : win) ~at ~width ~endian ~(sign : Ir.sign) ~into =
  let raw, natural = load_raw env ~w ~at width endian in
  let raw =
    match ((width : Ir.width), sign) with
    | (W8 | W16), Signed ->
        Fmt.str "(%s %s %d)" (rt env "sign_extend") raw (8 * bytes_of width)
    | _ -> raw
  in
  conv env natural into sign raw

(* The terms [e] holds, in order. *)
let children : Ir.t -> Ir.t list = function
  | Var _ | Int _ | Bool _ | Length _ | Extern _ | Invalid_arg _ | Str _
  | Load _ ->
      []
  | Op (_, _, a, b) | Cmp (_, _, _, a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | Let (_, a, b) | Mut (_, a, b) | Let_tuple (_, a, b) | Set_field (a, _, b) ->
      [ a; b ]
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

(* The variables a statement assigns, in order, but those it binds itself:
   the buffer where it stores or calls a function [stores] says writes it. *)
let assigned ?(stores = fun _ -> false) e =
  let add v (bound, out) =
    if mem v bound || mem v out then (bound, out) else (bound, v :: out)
  in
  let rec go (bound, out) (e : Ir.t) =
    match e with
    | Set (v, x) -> add v (go (bound, out) x)
    | Store { value; _ } -> add buffer_var (go (bound, out) value)
    | Call (g, args) when stores g ->
        add buffer_var (List.fold_left go (bound, out) (List.map snd args))
    | Mut (v, i, b) ->
        let bound, out = go (bound, out) i in
        go (v :: bound, out) b
    | e -> List.fold_left go (bound, out) (children e)
  in
  List.rev (snd (go ([], []) e))

(* [assigned] in [env]: a call of a function printed before that writes its
   buffer assigns it. *)
let rec assigned_in env e =
  let stores g =
    match Hashtbl.find_opt env.fns g with
    | Some (f : Ir.fn) ->
        (* A writer answers unit; a precondition, a bool, writes nothing. *)
        f.ret = Unit && List.exists is_buffer (assigned_in env f.body)
    | None -> false
  in
  assigned ~stores e

let writes env (f : Ir.fn) = List.exists is_buffer (assigned_in env f.body)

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

(* The loop a walk runs over the elements of a list ([Lower_walk_leaves.
   while_all]): [while ok && i < n], whose body walks the element of [k]
   bytes at [i], each of its paths ending in [i := i + k] or in
   [ok := false], and assigning nothing else. Its variables [i] and [ok],
   [n], [k] and the rep of positions, [int] or, on OxCaml, [int64]:
   WireGen.Loop.elems is that loop. *)
let elems_loop (vs : Ir.var list) (test : Ir.t) (body : Ir.t) =
  let is (v : Ir.var) (u : Ir.var) = v.id = u.id in
  match (test, body) with
  | ( And (Var ok, Cmp (((Int | U64) as rep), Signed, Lt, Var i, n)),
      Within { at = Var i'; known = k; in_; _ } )
    when is i i' && k > 0
         && (not (is i ok))
         && List.length vs = 2
         && List.for_all (fun v -> is v i || is v ok) vs ->
      (* Each path of [e], to the statement it ends in. *)
      let rec ends (e : Ir.t) =
        match e with
        | If (_, a, b) -> ends a && ends b
        | Seq [] -> false
        | Seq es ->
            let rev = List.rev es in
            List.for_all (fun s -> stepped s = []) (List.tl rev)
            && ends (List.hd rev)
        | Let (_, x, b) | Mut (_, x, b) -> stepped x = [] && ends b
        | Within { in_; _ } -> ends in_
        | Set (v, Bool false) -> is v ok
        | Set (v, Op (r, Add, Var u, Int (r', s))) ->
            r = rep && r' = rep && is v i && is u i && Int64.to_int s = k
        | _ -> false
      in
      if ends in_ then Some (i, ok, n, k, rep) else None
  | _ -> None

let join_measure env j params =
  measure env params (Fmt.str "the Join %s, which jumps to itself," j)

(* Whether [e] reads the window [w], or binds a window in it. *)
let rec reads_window (w : Ir.var) (e : Ir.t) =
  let is v = v.Ir.id = w.id in
  match e with
  | Load { win; _ } | Store { win; _ } -> is win
  | (Guard { of_ = Var v; _ } | Within { of_ = Var v; _ }) when is v -> true
  | Let (_, Var v, _) when is v -> true
  | Each { over = Chunks (v, _); _ } when is v -> true
  | (Length v | Index (v, _)) when is v -> true
  | Call (_, args)
    when List.exists (function _, Ir.Var v -> is v | _ -> false) args ->
      true
  | Rt (f, (_, Var v) :: _) when List.mem_assoc f of_window && is v -> true
  | e -> List.exists (reads_window w) (children e)

(* Whether [g] raises Invalid_argument whatever its arguments. *)
let always_raises env g =
  match Hashtbl.find_opt env.fns (g ^ "_pre") with
  | Some { body = Bool false; _ } -> true
  | _ -> false

(* Whether [e] may raise Invalid_argument: itself, by a raiser of the
   runtime, by [Errors.check_unsigned] or by calling a function that may. *)
let rec raises env (e : Ir.t) =
  match e with
  | Invalid_arg _ -> true
  | Rt (r, _) when List.mem r raisers -> true
  | Rt (("Errors.check_unsigned" | "UInt63.check_encode"), _) -> true
  | Call (g, _) when Hashtbl.mem env.fns (g ^ "_pre") -> true
  | Rt ("Errors.window", _) -> false
  | e -> List.exists (raises env) (children e)

(* An integer term as F* arithmetic on [Prims.int], for a refinement and a
   measure: each variable is the integer it holds, an [int64] its pattern. *)
(* Whether a range from [lo] is stated of [v]. An [int64] is its 64-bit
   pattern, which a range from 0 bounds as the value; one below 0 is two
   ranges of patterns, not stated. *)
let range_stated (v : Ir.var) lo =
  match v.ty with Rep Int -> true | Rep (I64 | U64) -> lo >= 0 | _ -> false

(* Whether [e] holds a loop. *)
let rec loops (e : Ir.t) =
  match e with While _ -> true | e -> List.exists loops (children e)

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
  | Wrap ((U8 | U16 | U32 | U63 | U64 | S8 | S16 | S32), e)
  | Unwrap ((U8 | U16 | U32 | U63 | U64 | S8 | S16 | S32), e) ->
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
      let k () =
        match shift_count b with
        | `Lit n -> n
        | `Term e -> (
            match rep_of e with
            | None | Some Int -> t e
            | Some from -> conv env from Int Signed (t e))
      in
      match rep with
      | Int -> int_op env op (t a) (t b) k
      | I64 | U64 -> int64_op env op (t a) (t b) k
      | I32 -> int32_op env op (t a) (t b) k)
  | Checked (rep, op, a, b, e) -> checked env rep op (t a) (t b) (t e)
  | Cmp (rep, sign, c, a, b) -> compare_ env rep sign c (t a) (t b)
  | Not a -> Fmt.str "(not %s)" (t a)
  | And (a, b) -> Fmt.str "(%s && %s)" (t a) (t b)
  | Or (a, b) -> Fmt.str "(%s || %s)" (t a) (t b)
  | Conv { from; into; sign; e } -> conv env from into sign (t e)
  | Wrap (F32, e) ->
      (* [Float32.of_bits] of the value as an [int32], as OCaml converts
         it. *)
      let bits =
        match Option.value ~default:Ir.I32 (rep_of e) with
        | I32 -> t e
        | from -> conv env Int I32 Unsigned (conv env from Int Unsigned (t e))
      in
      Fmt.str "(P.float32_of_bits %s)" bits
  | Wrap (F64, e) ->
      let from = Option.value ~default:Ir.I64 (rep_of e) in
      Fmt.str "(P.float64_of_bits %s)" (conv env from I64 Unsigned (t e))
  | Unwrap (F32, e) -> Fmt.str "(P.float32_bits %s)" (t e)
  | Unwrap (F64, e) -> Fmt.str "(P.float64_bits %s)" (t e)
  | Wrap (c, e) | Unwrap (c, e) ->
      ignore (ty env (Carrier c));
      t e
  | Length v -> (
      match v.ty with
      | Window -> Fmt.str "(P.length %s)" env.buf
      | Array (Rep Int) -> Fmt.str "(P.array_length %s)" (name env v)
      | _ -> Refusal.refuse Length_array)
  | Index (({ ty = Array (Rep Int); _ } as v), i) ->
      Fmt.str "(P.unsafe_get %s %s)" (name env v) (t i)
  | Index _ -> Refusal.refuse Index
  | Load { win; at; width; endian; sign; into } ->
      load env ~w:(window env win) ~at ~width ~endian ~sign ~into
  | Store _ -> fail_unsupported "a Store outside a statement"
  | Guard { rest = Some _; _ } -> Refusal.refuse Guard_rest
  | Guard { win; of_; at; len; fails; rest = None; ok; fail } ->
      let outer = outer_window env of_ in
      let fails = t fails and fail = term env ~tail fail in
      let pos, rep = pos_of outer at (t at) in
      let b = guard_window env win ~ok ~outer ~pos ~rep ~len:(math env len) in
      branch ~test:fails ~yes:fail ~no:(b ^ term env ~tail ok)
  | Within { win; of_; at; known; in_ } ->
      let outer = outer_window env of_ in
      let pos, rep = pos_of outer at (t at) in
      let b = within_window env win ~outer ~pos ~rep ~known in
      b ^ term env ~tail in_
  | Let (v, x, b) when v.ty = Window ->
      let w = window_of env x in
      env.wins <- (v.id, w) :: env.wins;
      term env ~tail b
  | Let (v, x, b) | Mut (v, x, b) ->
      no_assign env (node_name e) x;
      let head = let_in env v (t x) in
      head ^ term env ~tail b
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
  | Each _ -> Refusal.refuse Each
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
  | Lambda _ -> Refusal.refuse Lambda
  | Call (f, args) -> call env f args
  | Rt (r, _) when List.mem r raisers ->
      Fmt.str "(%s ())" (rt env "unreachable")
  | Rt (("Errors.check_unsigned" | "UInt63.check_encode"), _) -> "()"
  | Rt ("UInt63.below", [ (_, x); (_, Int (_, n)) ]) ->
      Fmt.str "(%s %s %Ld)" (rt env "below") (t x) n
  | Rt ("Errors.is_eof", [ (Pos, e) ]) ->
      Fmt.str "(%s %s)" (rt env "is_eof") (t e)
  | Rt ("Errors.window", [ (_, Lambda (_, Call (v, _))); m; _; o; n ]) ->
      if not (Hashtbl.mem env.fns v) then
        fail_unsupported "Call of %s, which F* does not model" v;
      Entry.window (rt env "window") (ident v)
        ~safe:(Hashtbl.mem env.fns (v ^ "_safe"))
        [ t (snd m); env.buf; t (snd o); t (snd n) ]
  | Rt ("Errors.within", [ (Pos, Str name); (Pos, e) ]) ->
      Fmt.str "(%s %S %s)" (rt env "within") name (t e)
  | Rt (f, [ (Pos, Var g); (Pos, n) ]) when List.mem_assoc f of_window ->
      let w = window env g in
      Fmt.str "(%s %s %s %s)"
        (rt env (List.assoc f of_window))
        env.buf (pos_in w Int) (t n)
  | Rt ("Errors.framed", args) -> (
      let arg l = List.assoc_opt (Ir.Lab l) args in
      match
        (arg "at", arg "expected", arg "got", List.assoc_opt Ir.Pos args)
      with
      | Some at, Some expected, Some got, Some r ->
          Fmt.str "(%s %s %s %s %s)" (rt env "framed") (t at) (t expected)
            (t got) (t r)
      | _ -> Refusal.refuse ~detail:"Errors.framed" Rt)
  | Rt (path, _) -> Refusal.refuse ~detail:path Rt
  (* With nothing to write, the store of a size needs no bytes. *)
  | Extern "Bytes.empty" -> "(Seq.empty <: P.buf)"
  | Extern path -> Refusal.refuse ~detail:path Extern
  | Apply (Var f, args) -> apply env f args
  | Apply _ -> Refusal.refuse Apply_computed
  | Make ("Some", [ x ]) -> Fmt.str "(Some %s)" (t x)
  | Make ((("Ok" | "Error") as c), [ x ]) -> Fmt.str "(%s %s)" (rt env c) (t x)
  | Make ("None", []) -> "None"
  | Make (n, args) -> (
      match records env n with
      | Some fields when List.length fields = List.length args ->
          (* A view holds its buffer: the function's. *)
          let arg (_, (fty : Ir.ty)) (a : Ir.t) =
            match (fty, a) with
            | Window, Var v when (window env v).pos = "0" -> env.buf
            | Window, _ -> Refusal.refuse Window_computed
            | _ -> block (t a)
          in
          Fmt.str "(Mk%s %s)"
            (type_name (record_path env n))
            (String.concat " " (List.map2 arg fields args))
      | _ -> Refusal.refuse ~detail:n Make)
  | Tuple [] -> "()"
  | Tuple es -> Fmt.str "(%s)" (String.concat ", " (List.map t es))
  | Let_tuple (vs, x, b) ->
      no_assign env "Let_tuple" x;
      let x = t x in
      let vs = List.map (bind env) vs in
      Fmt.str "let (%s) = %s in\n%s" (String.concat ", " vs) (block x)
        (term env ~tail b)
  | Get (x, f) -> Fmt.str "(%s).%s" (t x) (ident f)
  | Set_field _ -> Refusal.refuse ~detail:"Set_field" Ref
  | Err { at; field; error } ->
      Fmt.str "(%s (%s) [%s] %s)" (rt env "Mkerror") (t at)
        (String.concat "; " (List.map (Fmt.str "%S") field))
        (error_kind env error)
  | Fail _ -> Refusal.refuse Fail
  | Catch _ -> Refusal.refuse Catch
  | Return x -> if tail then t x else Refusal.refuse Return_early
  | Invalid_arg _ -> Fmt.str "(%s ())" (rt env "unreachable")
  (* A string literal is a value only as the empty bytes of a field that is
     absent. *)
  | Str "" -> rt env "empty_string"
  | Str _ -> Refusal.refuse ~detail:"literal" String
  | Lane _ -> Refusal.refuse Lanes

and block x = if String.contains x '\n' then "(\n" ^ x ^ "\n)" else x

(* [let v = x in], a value of many lines at its type where F* models it:
   F* infers an unannotated [if] from each branch in turn, which costs time
   and memory exponential in the nesting of the tests. *)
and let_in env (v : Ir.var) x =
  let name = bind env v in
  match if String.contains x '\n' then Some (ty env v.ty) else None with
  | Some t -> Fmt.str "let %s : %s = %s in\n" name t (block x)
  | None | (exception Refused _) -> Fmt.str "let %s = %s in\n" name (block x)

and branch ~test ~yes ~no =
  if String.contains yes '\n' then
    Fmt.str "if %s then (\n%s\n) else (\n%s\n)" test yes no
  else Fmt.str "if %s then %s else\n%s" test yes no

and no_assign env what x =
  match assigned_in env x with
  | [] -> ()
  | v :: _ ->
      fail_unsupported "Set of %s inside the value a %s binds" v.name what

and outer_window env (of_ : Ir.t) =
  match of_ with
  | Var v -> window env v
  | Get (x, f) when field_ty env x f = Some Ir.Window ->
      (* The buffer of a view: the function's buffer. *)
      let b = term env ~tail:false of_ in
      if env.view_src = Some b then ()
      else if not env.rooted then (
        env.buf <- b;
        env.rooted <- true;
        env.view_src <- Some b)
      else Refusal.refuse ~detail:"of a second buffer" Window_computed;
      { pos = "0"; extent = Some ("P.length " ^ env.buf); rep = pos_rep env }
  | _ -> Refusal.refuse Window_computed

(* The type of the field [f] of [x], a value of a record of the module. *)
and field_ty env (x : Ir.t) f =
  match x with
  | Var { ty = Named n; _ } -> Option.bind (records env n) (List.assoc_opt f)
  | _ -> None

(* The window a [Let] binds: another, or the buffer of a view. *)
and window_of env (x : Ir.t) = outer_window env x

(* [win] the [len] bytes at [pos] of [outer]: its refinement, which F*
   proves where it is bound, states that it lies in the buffer and in
   [outer]. *)
and bind_window env (win : Ir.var) ~outer ~pos ~rep ~len =
  let n = bind env win in
  let inside =
    match outer.extent with
    | Some x when outer.pos <> "0" ->
        Fmt.str " /\\ %s <= %s /\\ %s + %s <= %s + %s" outer.pos n n len
          outer.pos x
    | _ -> ""
  in
  env.wins <- (win.id, { pos = n; extent = Some len; rep }) :: env.wins;
  Fmt.str "let %s : (%s:%s{0 <= %s /\\ %s + %s <= P.length %s%s}) = %s in\n" n n
    (rep_ty rep) n n len env.buf inside pos

(* The window of a [Guard]: refined by the bytes it lies in, which the
   guard's test establishes, where [ok] reads it. One nothing reads may lie
   anywhere, as a test that leaves out a negative offset where no field is
   read lets it: it is bound at the position it is given, of the type that
   position has (an [int] offset of the caller's stays an [int] on OxCaml,
   as [Print_ocaml] keeps it). *)
and guard_window env (win : Ir.var) ~ok ~outer ~pos ~rep ~len =
  if reads_window win ok then bind_window env win ~outer ~pos ~rep ~len
  else
    let n = bind env win in
    env.wins <- (win.id, { pos = n; extent = None; rep }) :: env.wins;
    if env.ox then Fmt.str "let %s = %s in\n" n pos
    else Fmt.str "let %s : %s = %s in\n" n (rep_ty rep) pos

(* The window of a [Within]: its first [known] bytes in the buffer, which
   its caller establishes, and none known after them, so that a guard in it
   reaches to the end of the buffer. One of no known bytes may lie anywhere,
   past the end of the buffer too: no load reads it. *)
and within_window env (win : Ir.var) ~outer ~pos ~rep ~known =
  if known = 0 then (
    let n = bind env win in
    env.wins <- (win.id, { pos = n; extent = None; rep }) :: env.wins;
    Fmt.str "let %s : %s = %s in\n" n (rep_ty rep) pos)
  else
    let b = bind_window env win ~outer ~pos ~rep ~len:(string_of_int known) in
    let w = window env win in
    env.wins <- (win.id, { w with extent = None }) :: env.wins;
    b

and checked env (rep : Ir.rep) (op : Ir.op) a b e =
  let x = fresh env "x" and y = fresh env "y" in
  match op with
  | Div | Rem ->
      (* A division by zero answers [e], as OCaml tests it before it
         divides. *)
      let prim =
        match rep with Int -> int_op | I64 | U64 -> int64_op | I32 -> int32_op
      in
      Fmt.str "(let %s = %s in let %s = %s in if %s = 0 then %s else %s)" x a y
        b y e
        (prim env op x y (fun () -> y))
  | _ -> checked_overflow rep op a b e ~x ~y

and checked_overflow (rep : Ir.rep) (op : Ir.op) a b e ~x ~y =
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
        Refusal.refuse ~detail:(op_name op ^ " at " ^ rep_name rep) Checked_op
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
      match assigned_in env s with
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
          let after = after env vs s and loops = loops s in
          let b = bind_state ~after ~loops env vs (state env vs s) in
          b ^ seq env ~tail rest)

and tuple = function [ x ] -> x | xs -> "(" ^ String.concat ", " xs ^ ")"

(* The F* type of a variable a statement assigns: the buffer keeps its
   length. *)
and var_ty env (v : Ir.var) =
  if is_buffer v then Fmt.str "(b:P.buf{P.length b == P.length %s})" env.buf
  else ty env v.ty

(* [let (vs) = st in], each variable typed, so that a branch's facts reach
   the code after it. *)
and bind_state ?after ?loops env vs st =
  let names = List.map (name env) vs in
  let ty = state_ty ?after ?loops env vs in
  Fmt.str "let %s : %s = %s in\n" (tuple names) ty (block st)

and plain_ty env (vs : Ir.var list) =
  match List.map (var_ty env) vs with
  | [ t ] -> t
  | ts -> "(" ^ String.concat " & " ts ^ ")"

(* The type of the values of [vs] a loop answers, with what the function's
   loops keep that reads one of them. *)
and state_ty ?(after = (None, None)) ?(loops = false) env (vs : Ir.var list) =
  let ty = plain_ty env vs and names = List.map (name env) vs in
  let kept = List.map (kept_text env) (Entry.kept_by env.kept vs) in
  match Slots.kept env.spec ~names ~after ~loops kept with
  | None -> ty
  | Some refined -> refined ~r:(fresh env "s") ~ty ~names:(tuple names)

(* What holds of the state after the statement [s] of a function whose loops
   answer [env.spec]: the state a branch with no loop leaves, under its
   test, and that the last loop has ended, the last of either branch where
   both end with one. *)
and after env vs (s : Ir.t) =
  let rec reads bound (e : Ir.t) =
    match e with
    | Var v -> List.exists (fun (b : Ir.var) -> b.id = v.id) bound
    | e -> List.exists (reads bound) (children e)
  in
  let rec ended bound (e : Ir.t) =
    match e with
    | While (test, _) when not (reads bound test) ->
        Some (term env ~tail:false test)
    | Let (v, _, b) | Mut (v, _, b) -> ended (v :: bound) b
    | Seq (_ :: _ as l) -> ended bound (List.nth l (List.length l - 1))
    | If (c, a, b) when not (reads bound c) -> (
        match (ended bound a, ended bound b) with
        | Some a, Some b ->
            Fmt.kstr
              (fun s -> Some s)
              "(if %s then %s else %s)" (term env ~tail:false c) a b
        | _ -> None)
    | _ -> None
  in
  match (env.spec, s) with
  | None, _ -> (None, None)
  | Some _, If (c, a, b) when not (loops a) ->
      (Some (term env ~tail:false c, state env vs a), ended [] b)
  | Some _, s -> (None, ended [] s)

(* What a loop keeps, of the variables as they are named. *)
and kept_text env : Ir.req -> string = function
  | Nat e -> "0 <= " ^ math env e
  | Under (k, es) ->
      Fmt.str "(%s ==> (%s))" (name env k)
        (String.concat " /\\ " (List.map (fun e -> "0 <= " ^ math env e) es))
  | Bounded (x, lo, hi) when range_stated x lo ->
      Fmt.str "(%d) <= %s /\\ %s <= %d" lo (name env x) (name env x) hi
  | _ -> "True"

(* A store as [Print_ocaml.store] writes it: the primitive, the rep of the
   value it takes and the position, an [int] for a byte. *)
and store_prim env ~(w : win) ~at (width : Ir.width) (endian : Ir.endian)
    (vrep : Ir.rep) =
  let e = match endian with Big -> "be" | Little -> "le" in
  let pos () = pos_at w (string_of_int at) in
  let at_int () =
    if w.pos = "0" then string_of_int at
    else
      let o = pos_in w Int in
      if at = 0 then o else Fmt.str "(P.add %s %d)" o at
  in
  let suffix = if env.ox then "_at" else "" in
  let want = store_rep env width vrep in
  match width with
  | W8 -> ("set_u8", want, at_int ())
  | W16 -> ("set_u16" ^ e ^ suffix, want, pos ())
  | W32 when want = U64 -> ("set_u32" ^ e ^ suffix, want, pos ())
  | W32 -> ("set_i32" ^ e ^ suffix, want, pos ())
  | W64 -> ("set_i64" ^ e ^ suffix, want, pos ())

(* The rep the store of [width] takes a value of rep [vrep] in. *)
and store_rep env (width : Ir.width) (vrep : Ir.rep) : Ir.rep =
  match width with
  | W8 | W16 -> Int
  | W32 when env.ox && vrep = U64 -> U64
  | W32 -> I32
  | W64 -> if env.ox then U64 else I64

and store_into env ~buf ~pos ~at ~width ~endian value =
  let w = { pos; extent = None; rep = Int } in
  let vrep = Option.value ~default:Ir.Int (rep_of value) in
  let prim, _, where = store_prim env ~w ~at width endian vrep in
  Fmt.str "(%s %s %s %s)" (rt env prim) buf where (stored env ~width value)

(* The value a store of [width] writes, as its primitive takes it. *)
and stored env ~(width : Ir.width) (value : Ir.t) =
  let vrep = Option.value ~default:Ir.Int (rep_of value) in
  let v =
    conv env vrep (store_rep env width vrep) Unsigned
      (term env ~tail:false value)
  in
  (* A value that is a test, as a [bool] map stores 1 or 0. *)
  match value with
  | If _ -> Fmt.str "(%s)" v
  | _ -> v

(* The value [R.set_be] writes for a store of [width]: a store that keeps
   the low bytes of its value writes it modulo their range. *)
and set_be_value env ~(width : Ir.width) (value : Ir.t) =
  let v = stored env ~width value in
  let vrep = Option.value ~default:Ir.Int (rep_of value) in
  match (width, store_rep env width vrep) with
  | W8, _ -> Fmt.str "(%s %% 256)" v
  | W16, _ -> Fmt.str "(%s %% 65536)" v
  | W32, U64 -> Fmt.str "(%s %% 4294967296)" v
  | _ -> v

(* [s] as the values of [vs] after it: a [Set] is the value it gives, a
   [While] a recursive function of the variables its body assigns. *)
and state env (vs : Ir.var list) (s : Ir.t) : string =
  let now () = tuple (List.map (name env) vs) in
  let st = state env vs in
  match s with
  | Set (v, x) ->
      no_assign env "Set" x;
      let x = term env ~tail:false x in
      tuple
        (List.map
           (fun (u : Ir.var) -> if u.id = v.id then x else name env u)
           vs)
  | Seq [] -> now ()
  | Seq (s :: rest) -> (
      match assigned_in env s with
      | [] when raises env s ->
          let x = term env ~tail:false s in
          Fmt.str "let _ = %s in\n%s" (block x) (st (Seq rest))
      | [] -> st (Seq rest)
      | ws ->
          let after = after env ws s in
          let b = bind_state ~after env ws (state env ws s) in
          b ^ st (Seq rest))
  | If (c, a, b) ->
      let c = term env ~tail:false c in
      let a = st a in
      Fmt.str "if %s then (\n%s\n) else (\n%s\n)" c a (st b)
  | Switch (s, cases, d) -> switch env ~tail:false s cases d st
  | Let (v, x, b) when v.ty = Window ->
      env.wins <- (v.id, window_of env x) :: env.wins;
      st b
  | Let (v, x, b) | Mut (v, x, b) ->
      no_assign env "Let" x;
      let head = let_in env v (term env ~tail:false x) in
      head ^ st b
  | Within { win; of_; at; known; in_ } ->
      let outer = outer_window env of_ in
      let pos, rep = pos_of outer at (term env ~tail:false at) in
      let b = within_window env win ~outer ~pos ~rep ~known in
      b ^ st in_
  | Guard { rest = Some _; _ } -> Refusal.refuse Guard_rest
  | Guard { win; of_; at; len; fails; rest = None; ok; fail } ->
      let outer = outer_window env of_ in
      let fails = term env ~tail:false fails and fail = st fail in
      let pos, rep = pos_of outer at (term env ~tail:false at) in
      let b = guard_window env win ~ok ~outer ~pos ~rep ~len:(math env len) in
      Fmt.str "if %s then (\n%s\n) else (\n%s%s\n)" fails fail b (st ok)
  | Store { win; at; width; endian; value } ->
      let w = window env win in
      let vrep = Option.value ~default:Ir.Int (rep_of value) in
      let prim, _, where = store_prim env ~w ~at width endian vrep in
      let v = stored env ~width value in
      let after = Fmt.str "(%s %s %s %s)" (rt env prim) env.buf where v in
      tuple (List.map (fun u -> if is_buffer u then after else name env u) vs)
  | Call _ when mem buffer_var (assigned_in env s) ->
      (* A function that writes the buffer answers the bytes it leaves. *)
      let after = term env ~tail:false s in
      tuple (List.map (fun u -> if is_buffer u then after else name env u) vs)
  | Invalid_arg _ -> Fmt.str "(%s ())" (rt env "unreachable")
  | While (test, body) when Option.is_some (elems_loop vs test body) ->
      let loop = elems_state env (Option.get (elems_loop vs test body)) body in
      loop ^ now ()
  | While (test, body) ->
      let decreases = while_measure env body in
      let ls = assigned_in env body in
      let loop = fresh env "loop" in
      let names = List.map (name env) ls in
      let params = String.concat " " (loop_params env ls) in
      let rty = state_ty env ls in
      let test = term env ~tail:false test in
      let m = math env decreases in
      let step = state env ls body in
      let params, unit_, out =
        Slots.loop env.spec ~names:(tuple names) ~test ~params ~rty
      in
      Fmt.str
        "let %s = (\n\
         let rec %s %s : Tot %s (decreases %s) =\n\
         if %s then (\n\
         let %s : %s = %s in\n\
         %s %s%s\n\
         ) else %s in\n\
         %s %s%s\n\
         ) in\n\
         %s"
        (tuple names) loop params out m test (tuple names) rty (block step) loop
        (String.concat " " names) unit_ (tuple names) loop
        (String.concat " " names) unit_ (now ())
  | Join _ | Jump _ -> Refusal.refuse Join_assigns
  | _ -> (
      match assigned_in env s with
      | [] when raises env s ->
          (* A raise its precondition rules out, called as it is. *)
          Fmt.str "let _ = %s in\n%s" (term env ~tail:false s) (now ())
      | [] -> now ()
      | v :: _ -> fail_unsupported "Set of %s inside a %s" v.name (node_name s))

(* The variables [ls] a loop assigns as the parameters of its function, each
   with what the function's loops keep that reads it and none of those after
   it. *)
and loop_params env (ls : Ir.var list) =
  List.map
    (fun ((v : Ir.var), rs) ->
      match rs with
      | [] -> Fmt.str "(%s:%s)" (name env v) (var_ty env v)
      | rs ->
          Fmt.str "(%s:%s{%s})" (name env v) (var_ty env v)
            (String.concat " /\\ " (List.map (kept_text env) rs)))
    (Entry.kept_on env.kept ls)

(* The loop [elems_loop] recognises, as WireGen.Loop.elems from [i], its
   body the test of the element at [i]: [true] where it steps to the next
   one. *)
and elems_state env (i, ok, n, k, (rep : Ir.rep)) body =
  let lo = fresh env "lo" and r = fresh env "r" in
  let iv = name env i and okv = name env ok in
  (* An [int64] position is the [int] it holds, under 2{^63}. *)
  let n =
    match rep with
    | U64 -> Fmt.str "(P.signed64 %s)" (term env ~tail:false n)
    | _ -> term env ~tail:false n
  in
  let step = state env [ i; ok ] body in
  Fmt.str
    "let (%s, %s) = (\n\
     if %s then (\n\
     let %s = %s in\n\
     let %s = WireGen.Loop.elems %s %s %d () (fun (%s:WireGen.Loop.at %s %s \
     %d) ->\n\
     let %s = true in\n\
     snd %s) %s in\n\
     (fst %s, snd %s)\n\
     ) else (%s, %s)) in\n"
    iv okv okv lo iv r lo n k iv lo n k okv (block step) lo r r iv okv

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
        let test = compare_ env rep Signed Eq sv (lit rep (Int64.of_int n)) in
        let c = k c in
        Fmt.str "if %s then (\n%s\n) else (\n%s\n)" test c (go rest)
  in
  bind_s ^ go cases

(* The codec's error as [Print_ocaml.kind] writes it, an [int64] value
   widened as it does. *)
and error_kind env (e : Ir.error) =
  let t x = Fmt.str "(%s)" (term env ~tail:false x) in
  let i64 x =
    match rep_of x with
    | Some from -> conv env from I64 Signed (t x)
    | None -> t x
  in
  let k c = rt env c in
  match e with
  | Eof { expected; got } ->
      Fmt.str "(%s %s %s)" (k "Unexpected_eof") (t expected) (t got)
  | Enum (v, valid) ->
      Fmt.str "(%s %s [%s])" (k "Invalid_enum") (t v)
        (String.concat "; " (List.map string_of_int valid))
  | Tag v -> Fmt.str "(%s %s)" (k "Invalid_tag") (i64 v)
  | Range v -> Fmt.str "(%s %s)" (k "Value_out_of_range") (i64 v)
  | Trailing v -> Fmt.str "(%s %s)" (k "Trailing_bytes") (t v)
  | Constraint (p, v) ->
      Fmt.str "(%s %s %s)" (k "Constraint_failed") (predicate env p)
        (match v with None -> "None" | Some v -> Fmt.str "(Some %s)" (i64 v))
  | Static kind -> static_kind env kind

and predicate env (p : Wire.Error.predicate) =
  rt env
    (match p with
    | Where -> "Where"
    | Field -> "Field"
    | Action -> "Action"
    | Per_byte -> "Per_byte")

and static_kind env (k : Wire.Error.kind) =
  let c = rt env in
  let i64 v = Fmt.str "%Lu" v in
  match k with
  | Unexpected_eof { expected; got } ->
      Fmt.str "(%s %d %d)" (c "Unexpected_eof") expected got
  | Trailing_bytes n -> Fmt.str "(%s %d)" (c "Trailing_bytes") n
  | Invalid_enum { value; valid } ->
      Fmt.str "(%s %d [%s])" (c "Invalid_enum") value
        (String.concat "; " (List.map string_of_int valid))
  | Invalid_tag n -> Fmt.str "(%s %s)" (c "Invalid_tag") (i64 n)
  | Missing_terminator -> c "Missing_terminator"
  | Non_zero_padding -> c "Non_zero_padding"
  | Value_out_of_range { value } ->
      Fmt.str "(%s %s)" (c "Value_out_of_range") (i64 value)
  | Zero_divisor -> c "Zero_divisor"
  | Constraint_failed { which; value } ->
      Fmt.str "(%s %s %s)" (c "Constraint_failed") (predicate env which)
        (match value with
        | None -> "None"
        | Some v -> Fmt.str "(Some %s)" (i64 v))
  | Encoding_rule s -> Fmt.str "(%s %S)" (c "Encoding_rule") s

and match_ env ~tail s cases =
  let s = term env ~tail:false s in
  let case (c, vs, body) =
    match (c, vs) with
    | "Some", [ v ] ->
        let v = bind env v in
        Fmt.str "| Some %s -> (\n%s\n)" v (term env ~tail body)
    | "None", [] -> Fmt.str "| None -> (\n%s\n)" (term env ~tail body)
    | (("Ok" | "Error") as c), [ v ] ->
        let v = bind env v in
        Fmt.str "| %s %s -> (\n%s\n)" (rt env c) v (term env ~tail body)
    | c, _ -> Refusal.refuse ~detail:("on " ^ c) Match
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
        | Fun _ ->
            (* A visitor is [S]'s, not an argument; a positional one still
               takes its place among the arguments. *)
            if l = Ir.Pos then ignore (take l);
            None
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
      (* With no outputs, [S.valid] takes the accumulator alone, as the
         visitor declares it. *)
      let args = List.map (term env ~tail:false) (order pos labels) in
      Fmt.str "(S.valid %s)" (String.concat " " args)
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

(* The buffer, the first window a function takes. *)
let buffer_binder env (v : Ir.var) =
  let n = bind env v in
  env.buf <- n;
  env.buf0 <- n;
  env.rooted <- true;
  env.wins <-
    (v.id, { pos = "0"; extent = Some ("P.length " ^ n); rep = pos_rep env })
    :: env.wins;
  Fmt.str "(%s:P.buf)" n

(* A window a caller establishes holds bytes of the buffer: its position. *)
let window_binder env (f : Ir.fn) (v : Ir.var) =
  let n = bind env v in
  let k = Option.value ~default:0 (Entry.holds f.requires v) in
  let spans =
    List.find_map
      (function
        | Ir.Spans (w, s) when w.id = v.id -> Some (ident s.name) | _ -> None)
      f.requires
  in
  let extent = Option.value ~default:(string_of_int k) spans in
  env.wins <-
    (v.id, { pos = n; extent = Some extent; rep = pos_rep env }) :: env.wins;
  Fmt.str "(%s:%s{0 <= %s /\\ %s + %d <= P.length %s})" n (pos_ty env) n n k
    env.buf

(* What [requires] states of the value [v], named [n]. *)
let refinement env (f : Ir.fn) (v : Ir.var) n = function
  | Ir.Is (x, e) when x.id = v.id -> Some (n ^ " == " ^ term env ~tail:false e)
  | Ir.Spans (w, s)
    when s.id = v.id
         && (not (Entry.opens_at_param f w))
         && not (List.mem_assoc w.id (Entry.opened_under f)) ->
      let pos = (window env w).pos in
      let k = Option.value ~default:0 (Entry.holds f.requires w) in
      Fmt.kstr Option.some "%d <= %s /\\ %s + %s <= P.length %s" k n pos n
        env.buf
  | Ir.Holds (x, _) when x.id = v.id ->
      fail_unsupported "Holds of %s, which is not a window" v.name
  | Ir.Bounded (x, lo, hi) when x.id = v.id ->
      let lit k = lit Int (Int64.of_int k) in
      if range_stated v lo then
        Fmt.kstr Option.some "%s <= %s /\\ %s <= %s" (lit lo) n n (lit hi)
      else None
  | _ -> None

(* Whether [e] is a position only the view [u] gives. *)
let rec only_view (u : Ir.var) (e : Ir.t) =
  match e with
  | Get (Var w, _) -> w.id = u.id
  | Int _ -> true
  | Op (_, (Add | Sub), a, b) -> only_view u a && only_view u b
  | Conv { e; _ } -> only_view u e
  | _ -> false

(* [e], a position only the view [u] gives, as given by [v]. *)
let rec as_view (u : Ir.var) (v : Ir.var) (e : Ir.t) : Ir.t =
  match e with
  | Get (Var w, fld) when w.id = u.id -> Get (Var v, fld)
  | Op (r, o, a, b) -> Op (r, o, as_view u v a, as_view u v b)
  | Conv c -> Conv { c with e = as_view u v c.e }
  | e -> e

(* Each parameter of [callee] with the argument [args] give it. *)
let arguments (callee : Ir.fn) args =
  let rec pair ps pos =
    match ps with
    | [] -> []
    | ((Ir.Pos : Ir.label), p) :: ps -> (
        match pos with
        | (_, a) :: pos -> (p, a) :: pair ps pos
        | [] -> pair ps [])
    | (l, p) :: ps -> (
        match List.assoc_opt l args with
        | Some a -> (p, a) :: pair ps pos
        | None -> pair ps pos)
  in
  pair callee.params (List.filter (fun ((l : Ir.label), _) -> l = Pos) args)

(* What the body of [f] takes as given of the view [v]: each window a
   [Within] binds in its buffer at a position that only [v] gives holds the
   bytes it knows, and the end of its window, where it reads it, lies in
   its buffer, as the view's check ensured; and what each function it
   hands [v] takes as given of it. *)
let view_requires env (f : Ir.fn) (v : Ir.var) =
  let x = name env v in
  (* The facts the body [e] takes of the view [u], [seen] the functions on
     the way, [bufs] the windows a [Let] binds to the view's buffer. *)
  let rec go seen (u : Ir.var) bufs acc (e : Ir.t) =
    let of_view : Ir.t -> _ = function
      | Get (Var w, b) when w.id = u.id -> Some b
      | Var w -> List.assoc_opt w.id bufs
      | _ -> None
    in
    let acc =
      match e with
      | Get (Var w, "stop") when w.id = u.id ->
          Fmt.str "(%s).off <= (%s).stop /\\ (%s).stop <= P.length (%s).buf" x x
            x x
          :: acc
      | Within { of_; at; known; _ }
        when Option.is_some (of_view of_) && only_view u at ->
          let at = term env ~tail:false (as_view u v at) in
          Fmt.str "0 <= %s /\\ %s + %d <= P.length (%s).%s" at at known x
            (ident (Option.get (of_view of_)))
          :: acc
      | Call (g, args) when not (List.mem g seen) -> (
          match Hashtbl.find_opt env.fns g with
          | Some callee ->
              List.fold_left
                (fun acc ((p : Ir.var), (a : Ir.t)) ->
                  match a with
                  | Var w when w.id = u.id && p.ty = v.ty ->
                      go (g :: seen) p [] acc callee.body
                  | _ -> acc)
                acc (arguments callee args)
          | None -> acc)
      | _ -> acc
    in
    let bufs =
      match e with
      | Let (w, y, _) when w.ty = Window -> (
          match of_view y with Some b -> (w.id, b) :: bufs | None -> bufs)
      | _ -> bufs
    in
    List.fold_left (go seen u bufs) acc (children e)
  in
  match v.ty with
  | Named _ -> List.sort_uniq compare (go [ f.name ] v [] [] f.body)
  | _ -> []

(* What the body of [f] takes as given of the position [v] it opens its
   window at: the window there holds the bytes it knows, where its guard
   holds. *)
let entry_requires env (f : Ir.fn) (v : Ir.var) n =
  match Entry.guarded f with
  | Some (p, known, guard) when p.id = v.id ->
      let holds =
        Fmt.str "0 <= %s /\\ %s + %d <= P.length %s" n n known env.buf
      in
      [
        (match guard with
        | None -> holds
        | Some k -> Fmt.str "(%s ==> (%s))" (name env k) holds);
      ]
  | _ -> []

(* What [f] requires of a window it opens at a parameter [p] that spans the
   [s] bytes a parameter counts: stated on the later of [p] and [s], once
   both are bound. *)
let entry_spans env (f : Ir.fn) (v : Ir.var) n =
  let opened = Entry.opened f in
  let index = Entry.index f in
  let later p s = (if index p > index s then p else s).id = v.id in
  let nm (u : Ir.var) = if u.id = v.id then n else name env u in
  let spans k p s =
    Fmt.str "%d <= %s /\\ 0 <= %s /\\ %s + %s <= P.length %s" k (nm s) (nm p)
      (nm p) (nm s) env.buf
  in
  (* A window opened where the caller's test holds spans its bytes there:
     those it knows, as {!entry_requires} states. *)
  let under (p : Ir.var) =
    match Entry.guarded f with
    | Some (p', known, _) when p'.id = p.id -> known
    | _ -> 0
  in
  List.filter_map
    (function
      | Ir.Spans (w, s) -> (
          match
            ( List.assoc_opt w.id opened,
              List.assoc_opt w.id (Entry.opened_under f) )
          with
          | Some p, _ when later p s ->
              Some
                (spans (Option.value ~default:0 (Entry.holds f.requires w)) p s)
          | None, Some (p, g) when later p s ->
              Fmt.kstr Option.some "(%s ==> (%s))" (nm g) (spans (under p) p s)
          | _ -> None)
      | _ -> None)
    f.requires

(* What [f] requires of a position, the sum of parameters [xs] and [k],
   past which it takes the rest of a window whose bytes the parameter [s]
   counts: that the window holds it, [x + .. + k <= s], stated on the last
   of them bound. *)
let entry_reaches env (f : Ir.fn) (v : Ir.var) n =
  let index = Entry.index f in
  let nm (u : Ir.var) = if u.id = v.id then n else name env u in
  let extent (w : Ir.var) =
    List.find_map
      (function Ir.Spans (w', s) when w'.id = w.id -> Some s | _ -> None)
      f.requires
  in
  let last first l =
    List.fold_left (fun a u -> if index u > index a then u else a) first l
  in
  List.filter_map
    (function
      | Ir.Reaches (w, x :: xs, k) -> (
          match extent w with
          | Some s when (last s (x :: xs)).id = v.id ->
              let sum = String.concat " + " (List.map nm (x :: xs)) in
              if k = 0 then Fmt.kstr Option.some "%s <= %s" sum (nm s)
              else Fmt.kstr Option.some "%s + %d <= %s" sum k (nm s)
          | _ -> None)
      | _ -> None)
    f.requires

(* The sums over its parameters [f] requires not to be negative, each
   stated on the last parameter it reads. *)
let entry_nats env (f : Ir.fn) (v : Ir.var) =
  let index = Entry.index f in
  List.filter_map
    (function
      | Ir.Nat e
        when Entry.over_params f e
             && List.fold_left (fun a x -> max a (index x)) (-1) (Entry.read e)
                = index v ->
          Some ("0 <= " ^ math env e)
      | _ -> None)
    f.requires

(* On OxCaml a position is an [int64]: the parameter a window is opened at
   is not negative, as the caller that computed it established. *)
let entry_position env (f : Ir.fn) (v : Ir.var) n =
  if
    env.ox && v.ty = Rep Int
    && List.exists (fun (_, (p : Ir.var)) -> p.id = v.id) (Entry.opened f)
  then [ Fmt.str "0 <= %s" n ]
  else []

(* The carrier the int [v] is wrapped in, where [f] wraps it, or its
   conversion, in one: what [v]'s binder states, which the caller that
   computed it establishes, as a function cut out of a walk takes it. *)
let carrier_of (f : Ir.fn) (v : Ir.var) =
  let rec go acc (e : Ir.t) =
    let acc =
      match e with
      | Wrap (c, (Var u | Conv { e = Var u; _ })) when u.id = v.id -> c :: acc
      | _ -> acc
    in
    List.fold_left go acc (children e)
  in
  match List.sort_uniq compare (go [] f.body) with
  | [ ((U8 | U16 | U32 | U63 | S8 | S16 | S32) as c) ] -> Some c
  | _ -> None

(* The bound below which an [int64] wrapped in the carrier [c] lies. *)
let carrier_bound : Ir.carrier -> string option = function
  | U8 -> Some "256"
  | U16 -> Some "65536"
  | U32 -> Some "4294967296"
  | U63 -> Some "4611686018427387904"
  | _ -> None

let value_binder env (f : Ir.fn) (v : Ir.var) =
  let n = bind env v in
  let carrier = carrier_of f v in
  let t =
    match (v.ty, carrier) with
    | Rep Int, Some c -> ty env (Carrier c)
    | _ -> ty env v.ty
  in
  let bound =
    match (v.ty, Option.bind carrier carrier_bound) with
    | Rep U64, Some b -> [ Fmt.str "%s < %s" n b ]
    | _ -> []
  in
  let entry =
    match entry_requires env f v n @ entry_spans env f v n with
    | [] -> entry_position env f v n
    | rs -> rs
  in
  let entry = entry @ entry_reaches env f v n @ entry_nats env f v in
  match
    List.filter_map (refinement env f v n) f.requires
    @ view_requires env f v @ entry @ bound
  with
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

(* {2 Invalid_argument}

   A raise of Invalid_argument is a misuse of the API the function's caller
   must avoid: the function requires the condition under which it raises
   none, read off its tree, and F* proves the raise unreachable under it. *)

(* The condition, a [bool] tree, under which [e] raises no Invalid_argument;
   [None] where it never does. *)
let rec safe env (e : Ir.t) : Ir.t option =
  let raises = raises env in
  let or_true x = Option.value ~default:(Ir.Bool true) (safe env x) in
  if not (raises e) then None
  else
    match e with
    | Invalid_arg _ -> Some (Bool false)
    | Rt (r, _) when List.mem r raisers -> Some (Bool false)
    | Rt ("Errors.check_unsigned", [ (_, Int (_, bits)); (_, x) ])
      when not (raises x) ->
        (* Raises unless [x] holds in [bits] bits. *)
        Some
          (And
             ( Cmp (Int, Signed, Ge, x, Int (Int, 0L)),
               Cmp
                 ( Int,
                   Signed,
                   Lt,
                   x,
                   Int (Int, Int64.shift_left 1L (Int64.to_int bits)) ) ))
    | Rt
        ( "UInt63.check_encode",
          [
            (_, Int (_, size));
            (_, ((Var _ | Rt ("UInt63.unsafe_of_int", [ (_, Var _) ])) as v));
          ] )
      when size >= 1L && size <= 7L ->
        (* Raises unless the carrier's value holds in [size] bytes: a test
           of the carrier, which is no [int] where an [int] is narrower, or
           of the [int] it is made of. *)
        let bound : Ir.t =
          Int (Int, Int64.shift_left 1L (8 * Int64.to_int size))
        in
        Some
          (match v with
          | Rt (_, [ (_, x) ]) ->
              And
                ( Cmp (Int, Signed, Ge, x, Int (Int, 0L)),
                  Cmp (Int, Signed, Lt, x, bound) )
          | x -> Rt ("UInt63.below", [ (Pos, x); (Pos, bound) ]))
    | Call (g, args) when not (List.exists (fun (_, a) -> raises a) args) ->
        if always_raises env g then Some (Bool false)
        else Some (Call (g ^ "_pre", args))
    | Make (_, xs) | Tuple xs -> Entry.strict (List.map (safe env) xs)
    | Op (_, _, a, b) | Cmp (_, _, _, a, b) ->
        Entry.strict [ safe env a; safe env b ]
    | Not a | Wrap (_, a) | Unwrap (_, a) | Conv { e = a; _ } | Get (a, _) ->
        safe env a
    | Rt ("Errors.check_unsigned", _) ->
        Refusal.refuse ~detail:"Errors.check_unsigned of no literal width" Rt
    | Rt ("UInt63.check_encode", _) ->
        Refusal.refuse
          ~detail:"UInt63.check_encode of no literal size from 1 to 7 bytes" Rt
    | Call (_, args) | Rt (_, args) ->
        Entry.strict (List.map (fun (_, a) -> safe env a) args)
    | If (c, a, b) when not (raises c) -> Some (If (c, or_true a, or_true b))
    | Let (v, x, b) when not (raises x) ->
        Option.map (fun b -> Ir.Let (v, x, b)) (safe env b)
    | Guard g when not (raises g.fails || raises g.at || raises g.len) ->
        Some (Guard { g with ok = or_true g.ok; fail = or_true g.fail })
    | Within w when not (raises w.at) ->
        Option.map (fun b -> Ir.Within { w with in_ = b }) (safe env w.in_)
    | Switch (x, cases, d) when not (raises x) ->
        Some
          (Switch (x, List.map (fun (n, c) -> (n, or_true c)) cases, or_true d))
    | Match (x, cases) when not (raises x) ->
        Some (Match (x, List.map (fun (c, vs, b) -> (c, vs, or_true b)) cases))
    | Seq es ->
        (* Each statement's condition holds before it runs; one after a
           statement that assigns reads what it assigned, as the store of
           a buffer is a value. *)
        let rec go = function
          | [] -> Ir.Bool true
          | s :: rest when not (List.exists raises (s :: rest)) ->
              ignore s;
              Bool true
          | s :: rest -> (
              let rest' = go rest in
              let assigns = assigned_in env s <> [] in
              match safe env s with
              | None -> if assigns then Seq [ s; rest' ] else rest'
              | Some c when assigns -> If (c, Seq [ s; rest' ], Bool false)
              | Some c -> And (c, rest'))
        in
        Some (go es)
    | _ -> Refusal.refuse ~detail:"in a test or a bound value" Invalid_arg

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

let print_fn ~ox sc (f : Ir.fn) =
  (* A local named after a function the body calls would hide it. *)
  let env ~ox sc =
    let env = env ~ox sc in
    env.sub <- Hashtbl.find_opt sc.sowners f.name;
    List.iter (fun g -> Hashtbl.replace env.used (ident g) ()) (callees f);
    env
  in
  let pre =
    let env = env ~ox sc in
    let bs = binders env f in
    match safe env f.body with
    | None -> None
    | Some cond ->
        let root = root_view env f in
        let args =
          List.filter_map
            (fun (_, (v : Ir.var)) ->
              if is_fun v then None else Some (name env v))
            f.params
        in
        let text = root ^ term env ~tail:false cond in
        Hashtbl.replace sc.sfns (f.name ^ "_pre")
          { f with name = f.name ^ "_pre"; ret = Bool; body = cond };
        Some
          ( Fmt.str "%s\n%s\n" (header_of (f.name ^ "_pre") bs "bool") text,
            Fmt.str "%s_pre %s" (ident f.name) (String.concat " " args) )
  in
  let env = env ~ox sc in
  env.measures <- measures f;
  env.kept <- Entry.kept f;
  let spec = Slots.of_fn ~ox ~binders:(binders_of ~ox sc) sc.sfns f in
  env.spec <- spec;
  let bs = binders env f in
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
  let ret = Slots.answer spec ~pre:(Option.map snd pre) ret in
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
