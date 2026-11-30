open Wire.Private
open Layout
module T = Types
open Planner
open Decision
open Dispatch_tree
open Lines

(* {1 The emitter}

   One walk over the plan writes every function that checks a record: the
   boolean ones, the decoders, the folds and the one that finds the codec's
   error. It writes each node once: after optional fields the code joins in a
   local function the compiler turns into a jump, and the outputs under more
   than [slot_depth] of them are mutable locals that only the fields present
   assign, so the code for [n] optional fields grows with [n], nested or
   not. *)

include Num

type num = Num.t = Tagged | Boxed | Unboxed | Fstar | Fstar64 | Fstar_u

(* The buffer the generated code reads: its type, its unchecked accessors, its
   length, the module of its bounds-checked loads and string copies, the
   runtime module that names a buffer of that type, and the parameter that binds it. *)
type src = {
  typ : string;
  u : string;
  len : string;
  checked : string;
  brand : string;
  buf : string;
  unboxed : bool;
      (* Its 32-bit and 64-bit loads give [int32_u] and [int64_u], as on
         OxCaml, where a boxed one would allocate across a module boundary. *)
}

(* The modules of the 32-bit and 64-bit values [src] loads. *)
let i32 src = if src.unboxed then "Int32_u" else "Int32"
let i64 src = if src.unboxed then "Int64_u" else "Int64"
let rt = "Wire_runtime"
let errors = rt ^ ".Errors"
let error = rt ^ ".Error"

(* The word [x] of a field of 64 bits as an [int64]. Code that holds
   integers as [num] holds the word as its buffer loads it: an [int64], or an
   [int64_u] where it holds integers unboxed or reads its buffer so. *)
let word64 ?(num = Tagged) ~src x =
  match num with
  | Unboxed -> Fmt.str "(U.to_int64 %s)" x
  | Tagged when src.unboxed -> Fmt.str "(Int64_u.to_int64 %s)" x
  | _ -> x

let bytes_src =
  {
    typ = "bytes";
    u = rt ^ ".Unchecked";
    len = "Bytes.length";
    checked = "Bytes";
    brand = rt ^ ".Buf";
    buf = "buf";
    unboxed = false;
  }

(* An F* walk reads a sequence of bytes through the primitives of [P]. *)
let fstar_src =
  {
    typ = "P.buf";
    u = "P";
    len = "P.length";
    checked = "P";
    brand = "P";
    buf = "buf";
    unboxed = false;
  }

(* On OxCaml a function that reads or writes [buf] without keeping it takes it
   [local], so a caller may pass a buffer on its stack. *)
let local_bytes_src =
  {
    bytes_src with
    u = rt ^ ".Target.Local";
    checked = rt ^ ".Target.Local";
    buf = "(buf @ local)";
    unboxed = true;
  }

(* Where a walk failed: a bound, a field's check, or a where clause. *)
type failure = Bounds | Check of field * check | Where
type pos = Decision.pos = { var : string option; at : int }

(* What an F* walk states of the code it writes, in bytes of the buffer:
   a binding and, when it reads bytes, the value it holds, or a fact a test
   relies on and the value it is about. Each value is written out down to
   the positions it reads at. *)
type note =
  | Let of { var : string; value : string; holds : string option }
  | Holds of { fact : string; about : string }

(* The [n] bytes at [k] from [o], read big-endian, as F* states them. *)
let window_bytes ~o ~k n =
  if k = 0 then Fmt.str "be buf %s %d" o n
  else Fmt.str "be buf (%s + %d) %d" o k n

type mode = {
  num : num;
  src : src;
  ox : bool;
      (* A 16-bit field is read through a 32-bit load: flambda2 keeps the
         [int32] unboxed, where the stock compiler would box it. *)
  raw32 : bool; (* A 32-bit field is bound as its [int32] too. *)
  ranged : bool;
      (* Whether two bitfields of a word may be tested as one range of the
         word. Only a walk that names no failed field may. *)
  live : Sset.t; (* The variables the walk binds. *)
  exported : Sset.t; (* The outputs the walk hands out. *)
  slots : Sset.t; (* Those of them that are slots. *)
  ahead : Sset.t;
      (* The variables of fields the caller loaded before the walk, which the
         walk reads instead of loading them. *)
  fail : failure -> string;
  decide : Decision.t -> unit;
  note : note -> unit;
}

type cuts = {
  prefix : string;
  defs : Buffer.t;
  taken : (string, unit) Hashtbl.t;
  reserve : int;
  trace : bool -> bool;
      (* Each choice to cut or not, in the order the walk makes them: an F*
         walk, whose text is longer, takes those of the OCaml walk. *)
}

(* The text written so far in the current function, on all its paths: what
   merlint measures its length and its complexity by. *)
type fn = { mutable chars : int; mutable decisions : int }

type w = {
  m : mode;
  ppf : Format.formatter;
  fresh : string -> string;
  ranges : (int * int) Smap.t;
  facts : facts;
  views : (string * int T.expr) list;
      (* A bitfield as an expression over its word. *)
  words : (string * int) list; (* A bitfield word and its mask. *)
  raws : (string * (string * int)) list;
      (* A big-endian field as the variable holding its bytes read
         little-endian, and its width in bits. *)
  defs : (string * string) list ref;
      (* In an F* walk, the value of each binding in scope, written out. *)
  deferred : (string * (string * bool)) list ref;
      (* A field bound where code first reads it, its value and whether that
         loads from the buffer: a test of its raw bytes reads it in neither
         branch, and the branch where it holds binds the constant. *)
  bounded : (string * string * string * string) list;
      (* The spans already checked before a dispatch, as [span_bound] keys. *)
  sums : (string * sum) list;
      (* The end of each span, by its variable, as a sum over the plan's
         variables. *)
  ints : Sset.t;
      (* With [Boxed], the variables that hold an [int]: the window's length
         and the positions and sizes the walk binds. An expression over values
         reads them through [Int64.of_int]. *)
  base : string;
  disp : int;
      (* The window starts at [disp] bytes from [base] in the buffer: a
         region whose start is a variable plus a constant takes the constant
         in its loads. *)
  limit : string; (* The length of the current window. *)
  known : int; (* Bytes known to be in the window after the position. *)
  tail : bool;
      (* The code after the current walk is short and holds no optional
         field, so a dispatch may copy it into its branches. *)
  copies : int; (* How many copies of that code the path already makes. *)
  cuts : cuts option;
  fn : fn;
  depth : int; (* The conditions open around the position in its function. *)
  scope : (string * string option) list;
  settled : (string * bool) list;
      (* The outputs known here to be present, or absent. *)
  pinned : bool;
  section : string; (* The case being written, which names its functions. *)
  held : int list;
      (* With [Boxed], the words already loaded at constant offsets of the
         window, by offset. Later prefixes at constant offsets read them. *)
}

(* [s] written in the current function, after the binding of each deferred
   field it reads. *)
let rec write w s =
  let lines = String.split_on_char '\n' s in
  let read, kept =
    List.partition (fun (x, _) -> List.exists (reads x) lines) !(w.deferred)
  in
  w.deferred := kept;
  List.iter (fun (x, (v, _)) -> bind_deferred w x v) read;
  w.fn.chars <- w.fn.chars + String.length s;
  w.fn.decisions <- w.fn.decisions + decisions s;
  Format.pp_print_string w.ppf s

(* The binding of the deferred field [x] to [v], which an F* walk notes. *)
and bind_deferred w x v =
  write w (Fmt.str "let %s = %s in\n" x v);
  if is_fstar w.m.num then begin
    let value = substitute !(w.defs) v in
    w.defs := (x, value) :: !(w.defs);
    w.m.note (Let { var = x; value; holds = None })
  end

let pf w fmt = Fmt.kstr (write w) fmt

(* The deferred loads written here, before a local function that may read
   them: one that loaded them itself would close over the buffer, which may be
   [local], and could not be called in tail position. *)
let flush w =
  let loads, kept = List.partition (fun (_, (_, l)) -> l) !(w.deferred) in
  w.deferred := kept;
  List.iter (fun (x, (v, _)) -> bind_deferred w x v) (List.rev loads)

(* [f ()] with the deferred bindings as they are now, which the code it writes
   binds in a scope of its own; they are deferred again after it. *)
let scoped w f =
  let saved = !(w.deferred) and defs = !(w.defs) in
  let r = f () in
  w.deferred := saved;
  w.defs := defs;
  r

(* {2 Slots}

   An output under more than [slot_depth] optional fields is a slot: a
   mutable local bound once to its absent value where the walk starts,
   assigned where its field is present and read after the joins. Any other
   output is an immutable binding, which a join takes as a parameter and an
   absent field binds to its absent value. The generated code only reads and
   assigns a slot in place, in the walk or in a join, and only applies a join
   in tail position: the compiler then makes the slot a mutable variable and
   the join a jump. A slot captured by any other function would be a heap
   block, and a join applied elsewhere a closure. *)

let is_slot m id = Sset.mem id m.slots

(* An output the walk hands out as an immutable binding. *)
let immutable m (o : output) = Sset.mem o.id m.exported && not (is_slot m o.id)

(* On OxCaml an [int64_u] has no [ref]: its slot is a [Target.cell]. *)
let cell num ~is_bool = num = Unboxed && not is_bool

let slot_read num ~is_bool id =
  if cell num ~is_bool then id ^ ".B.cell" else "!" ^ id

(* The assignment of [v] to the slot [id], where a binding goes. *)
let slot_assign num ~is_bool id v =
  if cell num ~is_bool then Fmt.str "let () = %s.B.cell <- %s in" id v
  else Fmt.str "let () = %s := %s in" id v

(* The slots of [outputs], each bound to its absent value. *)
let pp_slots m ppf outputs =
  List.iter
    (fun (o : output) ->
      if is_slot m o.id then
        Fmt.pf ppf "let %s = %s in@\n" o.id
          (if o.is_bool then "ref false"
           else if cell m.num ~is_bool:false then "{ B.cell = #0L }"
           else if m.num = Boxed then "ref 0L"
           else "ref 0"))
    outputs

(* An output's value where the walk ends. *)
let output_value m (o : output) =
  if is_slot m o.id then slot_read m.num ~is_bool:o.is_bool o.id else o.id

(* The variable [v] of a field of 64 bits as an [int64]: the walk holds it
   as the buffer loads it, an [int64], or an [int64_u] on OxCaml. *)
let boxed w v =
  if is_fstar w.m.num then
    fail_unsupported "the F* rendering of a field of 64 bits";
  match List.assoc_opt v w.settled with
  | Some _ -> "0L"
  | None ->
      let v = if is_slot w.m v then slot_read w.m.num ~is_bool:false v else v in
      word64 ~num:w.m.num ~src:w.m.src v

(* [e] as OCaml over the variables bound so far. A comparison of an integer
   expression that can leave the native int ([past_native]) compares the two
   sides on 64 bits, unsigned ([wide]), and so does one of the 64 bits of a
   field ([wide64]); any other arithmetic stays inside the native int. An
   integer that reads a field of 64 bits is computed on 64 bits and then
   held as the walk holds integers: the codec accepts one only where 3D
   proves it below [2^32]. *)
let rec expr : type a. w -> a T.expr -> string =
 fun w e ->
  match as_int e with
  | Some x when reads_word w.ranges x -> (
      let v = wide w x in
      match w.m.num with
      | Tagged -> Fmt.str "(Int64.to_int %s)" v
      | Unboxed -> Fmt.str "(U.of_int64 %s)" v
      | _ -> v)
  | _ -> narrow_expr w e

and narrow_expr : type a. w -> a T.expr -> string =
 fun w e ->
  let p : type b. b T.expr -> string = fun x -> expr w x in
  let num = w.m.num in
  let arith_op sym a b = binop num sym (p a) (p b) in
  (* A division or a remainder: by a divisor the ranges prove positive as
     written, and by any other only where it is not zero. The codec refuses a
     divisor that can be zero when its checks run in order, so the zero is
     that of bytes changed after their check, and the quotient is then 0. *)
  let divide sym a (b : int T.expr) =
    if fst (range w.ranges b) > 0 then arith_op sym a b
    else
      Fmt.str "(let d' = %s in if %s then %s else %s)" (p b)
        (relation num "=" "d'" (lit num 0))
        (lit num 0)
        (binop num sym (p a) "d'")
  in
  (* A shift's distance is an [int]. With [Boxed], a literal is written as
     is. *)
  let distance (b : int T.expr) =
    match (num, b) with
    | (Boxed | Fstar64), T.Int n -> string_of_int n
    | _ -> Fmt.str "(%s.to_int %s)" (i64_ops num) (p b)
  in
  let cmp : type b. string -> b T.expr -> b T.expr -> string =
   fun op a b ->
    let is_bool : type c. c T.expr -> bool = function
      | T.Bool _ | T.Eq _ | T.Ne _ | T.Lt _ | T.Le _ | T.Gt _ | T.Ge _ | T.And _
      | T.Or _ | T.Not _ ->
          true
      | _ -> false
    in
    if is_bool a then
      if is_fstar num then Fmt.str "(%s %s %s)" (p a) op (p b)
      else Fmt.str "((%s : bool) %s %s)" (p a) op (p b)
    else
      match (as_int a, as_int b, as_int64 a, as_int64 b) with
      | Some x, Some y, _, _
        when past_native w.ranges x || past_native w.ranges y ->
          Fmt.str "(Int64.unsigned_compare %s %s %s 0)" (wide w x) (wide w y) op
      | _, _, Some x, Some y ->
          Fmt.str "(Int64.unsigned_compare %s %s %s 0)" (wide64 w x)
            (wide64 w y) op
      | _ -> relation num op (p a) (p b)
  in
  match e with
  | T.Int n -> lit num n
  | T.Bool b -> string_of_bool b
  | T.Ref (T.I, v) -> (
      match List.assoc_opt v w.settled with
      | Some _ -> lit num 0
      | None when is_slot w.m v -> slot_read num ~is_bool:false v
      | None when rep num = Boxed && Sset.mem v w.ints -> widen_int num v
      | None -> v)
  | T.Add (a, b) -> arith_op "+" a b
  | T.Sub (a, b) -> arith_op "-" a b
  | T.Mul (a, b) -> arith_op "*" a b
  | T.Div (a, b) -> divide "/" a b
  | T.Mod (a, b) -> divide "mod" a b
  | (T.Lor _ | T.Lxor _ | T.Cast _) when is_fstar num ->
      fail_unsupported "the F* rendering of %a" T.pp_expr e
  | T.Land (a, b) -> binop num "land" (p a) (p b)
  | T.Lor (a, b) -> binop num "lor" (p a) (p b)
  | T.Lxor (a, b) -> binop num "lxor" (p a) (p b)
  | T.Lnot a -> (
      match num with
      | Tagged -> Fmt.str "(lnot %s)" (p a)
      | Fstar | Fstar64 | Fstar_u -> fail_unsupported "the F* rendering of lnot"
      | Boxed | Unboxed -> Fmt.str "(%s.lognot %s)" (i64_ops num) (p a))
  | T.Lsl (a, b) -> (
      match num with
      | Tagged -> Fmt.str "(%s lsl %s)" (p a) (p b)
      | Fstar -> binop num "lsl" (p a) (p b)
      | Boxed | Unboxed | Fstar64 | Fstar_u ->
          let v =
            Fmt.str "(%s.shift_left %s %s)" (i64_ops num) (p a) (distance b)
          in
          if fst (range w.ranges e) >= 0 then v else normalise63 num v)
  | T.Lsr (a, b) -> (
      match num with
      | Tagged -> Fmt.str "(%s lsr %s)" (p a) (p b)
      | Fstar -> binop num "lsr" (p a) (p b)
      | Boxed | Unboxed | Fstar64 | Fstar_u ->
          let u = i64_ops num in
          let nonnegative = fst (range w.ranges a) >= 0 in
          let input =
            if nonnegative then p a
            else binop num "land" (p a) (lit64 num "0x7fffffffffffffff")
          in
          let v =
            Fmt.str "(%s.shift_right_logical %s %s)" u input (distance b)
          in
          let lo, hi = range w.ranges b in
          if nonnegative || (lo > 0 && hi < 64) then v else normalise63 num v)
  | T.Eq (a, b) -> cmp "=" a b
  | T.Ne (a, b) -> cmp "<>" a b
  | T.Lt (a, b) -> cmp "<" a b
  | T.Le (a, b) -> cmp "<=" a b
  | T.Gt (a, b) -> cmp ">" a b
  | T.Ge (a, b) -> cmp ">=" a b
  | T.And (a, b) -> Fmt.str "(%s && %s)" (p a) (p b)
  | T.Or (a, b) -> Fmt.str "(%s || %s)" (p a) (p b)
  | T.Not a -> Fmt.str "(not %s)" (p a)
  | T.Cast (`U8, a) -> binop num "land" (p a) (lit num 0xff)
  | T.Cast (`U16, a) -> binop num "land" (p a) (lit num 0xffff)
  | T.Cast (`U32, a) -> binop num "land" (p a) (lit num ((1 lsl 32) - 1))
  | T.Cast (`U64, a) -> p a
  | T.If_then_else (c, a, b) ->
      Fmt.str "(if %s then %s else %s)" (p c) (p a) (p b)
  | _ -> fail_unsupported "expression %a" T.pp_expr e

(* [e] as an [int64] holding its value as an unsigned integer, which 3D proves
   stays below [2^64]: its variables are below [2^32], so [Int64]'s operations
   compute it exactly. *)
and wide w (e : int T.expr) =
  if is_fstar w.m.num then
    fail_unsupported "the F* rendering of arithmetic past the native int";
  let r = wide w in
  let op f a b = Fmt.str "(Int64.%s %s %s)" f (r a) (r b) in
  let divide f a (b : int T.expr) =
    if fst (range w.ranges b) > 0 then op f a b
    else
      Fmt.str
        "(let d' = %s in if Int64.equal d' 0L then 0L else Int64.%s %s d')"
        (r b) f (r a)
  in
  let distance (b : int T.expr) =
    match (w.m.num, b) with
    | _, T.Int n -> string_of_int n
    | (Tagged | Fstar), _ -> expr w b
    | (Boxed | Unboxed | Fstar64 | Fstar_u), _ ->
        Fmt.str "(%s.to_int %s)" (i64_ops w.m.num) (expr w b)
  in
  match e with
  | T.Int n -> if n < 0 then Fmt.str "(%dL)" n else Fmt.str "%dL" n
  | T.Ref (T.I, v) when holds_word w.ranges v -> boxed w v
  | T.Ref _ -> (
      match w.m.num with
      | Tagged | Fstar -> Fmt.str "(Int64.of_int %s)" (expr w e)
      | Boxed | Fstar64 -> expr w e
      | Unboxed | Fstar_u -> Fmt.str "(U.to_int64 %s)" (expr w e))
  | T.Add (a, b) -> op "add" a b
  | T.Sub (a, b) -> op "sub" a b
  | T.Mul (a, b) -> op "mul" a b
  | T.Div (a, b) -> divide "unsigned_div" a b
  | T.Mod (a, b) -> divide "unsigned_rem" a b
  | T.Land (a, b) -> op "logand" a b
  | T.Lor (a, b) -> op "logor" a b
  | T.Lxor (a, b) -> op "logxor" a b
  | T.Lnot a -> Fmt.str "(Int64.lognot %s)" (r a)
  | T.Lsl (a, b) -> Fmt.str "(Int64.shift_left %s %s)" (r a) (distance b)
  | T.Lsr (a, b) ->
      Fmt.str "(Int64.shift_right_logical %s %s)" (r a) (distance b)
  | T.Cast (`U8, a) -> Fmt.str "(Int64.logand %s 0xffL)" (r a)
  | T.Cast (`U16, a) -> Fmt.str "(Int64.logand %s 0xffffL)" (r a)
  | T.Cast (`U32, a) -> Fmt.str "(Int64.logand %s 0xffffffffL)" (r a)
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (c, a, b) ->
      Fmt.str "(if %s then %s else %s)" (expr w c) (r a) (r b)
  | _ -> fail_unsupported "expression %a" T.pp_expr e

(* [e], an expression over the 64 bits of fields, as an [int64]. *)
and wide64 w (e : int64 T.expr) =
  match e with
  | T.Int64 n -> if n < 0L then Fmt.str "(%LdL)" n else Fmt.str "%LdL" n
  | T.Ref (T.I64, v) -> wide w (T.Ref (T.I, v))
  | T.Land64 (a, b) -> Fmt.str "(Int64.logand %s %s)" (wide64 w a) (wide64 w b)
  | T.Lsr64 (a, T.Int n) ->
      Fmt.str "(Int64.shift_right_logical %s %d)" (wide64 w a) n
  | _ -> fail_unsupported "expression %a" T.pp_expr e

(* {2 Loads} *)

let endian_suffix = function T.Big -> "be" | T.Little -> "le"
let bit_endian = function T.U8 -> T.Big | T.U16 e | T.U32 e -> e

(* The address [o + k]. *)
let addr num o k =
  if k = 0 then o
  else
    match num with
    | Tagged | Boxed -> Fmt.str "(%s + %d)" o k
    | Unboxed -> Fmt.str "(U.add %s #%dL)" o k
    | Fstar | Fstar64 -> binop Fstar "+" o (string_of_int k)
    | Fstar_u -> binop Fstar_u "+" o (lit Fstar_u k)

(* A load at [o + k]. An [int64_u] position is the offset of the wider loads
   as it is: the address is the buffer plus the position, with the distance
   [k] in the load itself, so a block's loads share one addition. A byte is
   read at the position narrowed to an [int]. *)
let load m ~o ~k ~bytes ~endian =
  let e = endian_suffix endian in
  match (m.num, bytes) with
  | Tagged, (2 | 4 | 8) when m.src.unboxed && m.src.typ = "bytes" -> (
      (* An OxCaml record read untags its offset once and puts the field's
         distance in the load, as the scanner's reads do. *)
      let at =
        if k = 0 then Fmt.str "(Int64_u.of_int %s)" o
        else Fmt.str "(Int64_u.add (Int64_u.of_int %s) #%dL)" o k
      in
      match bytes with
      | 2 -> Fmt.str "(%s.u16%s_at buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s_at buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s_at buf %s)" m.src.u e at)
  | (Fstar | Fstar64), (2 | 4) when endian = T.Little ->
      fail_unsupported "the F* rendering of a little-endian load"
  | (Tagged | Boxed | Fstar | Fstar64), _ | (Unboxed | Fstar_u), 1 -> (
      let at =
        match m.num with
        | Tagged | Boxed -> addr Tagged o k
        | Fstar | Fstar64 -> addr Fstar o k
        | Unboxed when k = 0 -> Fmt.str "(B.offset %s)" o
        | Unboxed -> Fmt.str "(B.offset %s + %d)" o k
        | Fstar_u when k = 0 -> Fmt.str "(P.offset %s)" o
        | Fstar_u ->
            binop Fstar "+" (Fmt.str "(P.offset %s)" o) (string_of_int k)
      in
      match bytes with
      | 1 -> Fmt.str "(%s.u8 buf %s)" m.src.u at
      | 2 -> Fmt.str "(%s.u16%s buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s buf %s)" m.src.u e at)
  | (Unboxed | Fstar_u), _ -> (
      let at = addr m.num o k in
      match bytes with
      | 2 -> Fmt.str "(%s.u16%s_at buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s_at buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s_at buf %s)" m.src.u e at)

(* A 16-bit field read through the 32-bit load that ends or starts on it, when
   that load stays in a prefix of [size] bytes: one load and one byte swap,
   with none of the 16-bit sign and zero extensions a 16-bit swap costs. Only
   OxCaml reads so, into an [int] of 63 bits or an [int64_u]. The high half of
   a [raw] [int] read is shifted on the [int], where the caller's mask makes
   the [int32]'s sign irrelevant, so the word needs no zero extension first;
   otherwise the shift is on the [int32], which zero-extends and needs no
   mask. *)
let u16_in_word m ~lo ~size ~raw ~o ~k ~endian =
  let i32 = i32 m.src in
  let low, high =
    match m.num with
    | Tagged | Boxed | Fstar | Fstar64 ->
        let mask v =
          if raw then Fmt.str "(%s)" v else Fmt.str "(%s land 0xffff)" v
        in
        ( (fun i -> Fmt.kstr mask "%s.to_int %s" i32 i),
          fun i ->
            if raw then Fmt.str "(%s.to_int %s lsr 16)" i32 i
            else
              Fmt.str "(%s.to_int (%s.shift_right_logical %s 16) land 0xffff)"
                i32 i32 i )
    | Unboxed | Fstar_u ->
        let mask v =
          if raw then v else binop m.num "land" v (lit64 m.num "0xffff")
        in
        let of_int32 = int64_of m.num "int32" and u = i64_ops m.num in
        ( (fun i -> Fmt.kstr mask "(%s %s)" of_int32 i),
          fun i ->
            Fmt.kstr mask "(%s.shift_right_logical (%s %s) 16)" u of_int32 i )
  in
  let at k = load m ~o ~k ~bytes:4 ~endian in
  match (m.ox || rep m.num = Unboxed, size, endian) with
  | false, _, _ | _, None, _ -> None
  | _, Some _, T.Big when k >= lo + 2 -> Some (low (at (k - 2)))
  | _, Some size, T.Big when k + 4 <= size -> Some (high (at k))
  | _, Some size, T.Little when k + 4 <= size -> Some (low (at k))
  | _, Some _, T.Little when k >= lo + 2 -> Some (high (at (k - 2)))
  | _ -> None

(* An unsigned value of [bytes] bytes at [k] from [o], from a word when one
   holds it; [size] bounds the bytes a wider load may read and [lo] is the
   first byte a narrower one may. With [raw], the
   value may keep whatever its [int] holds above its [bytes], for a caller that
   masks below them: that mask would cost an instruction the compiler does not
   remove. *)
(* {!unsigned} with integers held as [int64_u], from [word] when a shared
   word holds the value. *)
let unsigned_u m ?size ~lo ~raw ~o ~words ~k ~bytes ~endian word =
  match word with
  | Some a when bytes > 1 && endian = T.Big ->
      let u = i64_ops m.num in
      let shift = 8 * (a + 8 - k - bytes) in
      let shifted =
        if shift = 0 then Fmt.str "w%d" a
        else Fmt.str "(%s.shift_right_logical w%d %d)" u a shift
      in
      if a = k then shifted
      else if shift = 0 then
        binop m.num "land" shifted
          (lit64 m.num
             (Int64.to_string (Int64.pred (Int64.shift_left 1L (8 * bytes)))))
      else
        (* A field inside the word: two shifts, where a shift and a mask may
           cost the compiler a register to hold the mask. *)
        Fmt.str "(%s.shift_right_logical (%s.shift_left w%d %d) %d)" u u a
          (8 * (k - a))
          (64 - (8 * bytes))
  | _ when bytes = 1 && List.mem k words ->
      (* The top byte of a word loaded anyway: one shift. *)
      Fmt.str "(%s.shift_right_logical w%d 56)" (i64_ops m.num) k
  | _ when bytes = 1 ->
      (* A byte from the 16-bit load that ends on it, or else the one that
         starts on it, inside the prefix: no swap, and not at the address of
         a word, which the compiler would share instead of putting the
         distance in the load. *)
      let of_int = int64_of m.num "int" in
      let le16 k =
        Fmt.str "(%s %s)" of_int (load m ~o ~k ~bytes:2 ~endian:T.Little)
      in
      let starts = match size with Some s -> k + 2 <= s | None -> false in
      let ends = Option.is_some size && k >= lo + 1 in
      if ends && not (starts && List.mem (k - 1) words) then
        Fmt.str "(%s.shift_right_logical %s 8)" (i64_ops m.num) (le16 (k - 1))
      else if starts then binop m.num "land" (le16 k) (lit64 m.num "255")
      else Fmt.str "(%s %s)" of_int (load m ~o ~k ~bytes ~endian)
  | _ when bytes = 4 && raw ->
      Fmt.str "(%s %s)" (int64_of m.num "int32") (load m ~o ~k ~bytes ~endian)
  | _ when bytes = 4 ->
      binop m.num "land"
        (Fmt.str "(%s %s)" (int64_of m.num "int32")
           (load m ~o ~k ~bytes ~endian))
        (lit64 m.num "0xffffffff")
  | _ when bytes = 2 -> (
      match u16_in_word m ~lo ~size ~raw ~o ~k ~endian with
      | Some v -> v
      | None ->
          Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)
      )
  | _ -> Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)

let unsigned m ?size ?(lo = 0) ?(raw = false) ~o ~words ~k ~bytes ~endian () =
  let mask32 v = if raw then v else Fmt.str "(%s land mask32)" v in
  let word = List.find_opt (fun a -> a <= k && k + bytes <= a + 8) words in
  match (m.num, word) with
  | Fstar, Some a when bytes = 1 || endian = T.Big ->
      let shift = 8 * (a + 8 - k - bytes) in
      let v =
        if shift = 0 then Fmt.str "(P.to_int w%d)" a
        else Fmt.str "(P.to_int (P.shift_right_logical w%d %d))" a shift
      in
      if a = k || raw then v
      else if bytes = 4 then binop Fstar "land" v "mask32"
      else binop Fstar "land" v (Fmt.str "0x%x" ((1 lsl (8 * bytes)) - 1))
  | Fstar, _ when bytes = 4 ->
      let v = Fmt.str "(P.int32_to_int %s)" (load m ~o ~k ~bytes ~endian) in
      if raw then v else binop Fstar "land" v "mask32"
  | Fstar, _ -> load m ~o ~k ~bytes ~endian
  | Tagged, Some a when bytes = 1 || endian = T.Big ->
      let i64 = i64 m.src and shift = 8 * (a + 8 - k - bytes) in
      let v =
        if shift = 0 then Fmt.str "%s.to_int w%d" i64 a
        else Fmt.str "%s.to_int (%s.shift_right_logical w%d %d)" i64 i64 a shift
      in
      if a = k || raw then Fmt.str "(%s)" v
      else if bytes = 4 then mask32 v
      else Fmt.str "(%s land 0x%x)" v ((1 lsl (8 * bytes)) - 1)
  | (Unboxed | Fstar_u), _ ->
      unsigned_u m ?size ~lo ~raw ~o ~words ~k ~bytes ~endian word
  | (Boxed | Fstar64), Some a when bytes = 1 || endian = T.Big ->
      let shift = 8 * (a + 8 - k - bytes) in
      let shifted =
        if shift = 0 then Fmt.str "w%d" a
        else Fmt.str "(%s.shift_right_logical w%d %d)" (i64_ops m.num) a shift
      in
      if a = k || raw then shifted
      else
        binop m.num "land" shifted
          (lit64 m.num
             (Int64.to_string (Int64.pred (Int64.shift_left 1L (8 * bytes)))))
  | (Boxed | Fstar64), _ when bytes = 4 ->
      let v =
        Fmt.str "(%s %s)" (int64_of m.num "int32") (load m ~o ~k ~bytes ~endian)
      in
      if raw then v else binop m.num "land" v (lit64 m.num "0xffffffff")
  | (Boxed | Fstar64), _ ->
      Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)
  | Tagged, _ when bytes = 4 ->
      Fmt.kstr mask32 "%s.to_int %s" (i32 m.src) (load m ~o ~k ~bytes ~endian)
  | Tagged, _ when bytes = 2 -> (
      match u16_in_word m ~lo ~size ~raw ~o ~k ~endian with
      | Some v -> v
      | None -> load m ~o ~k ~bytes ~endian)
  | Tagged, _ -> load m ~o ~k ~bytes ~endian

(* The unsigned integer of [bytes] bytes at [k] from [o], 1 to 7 of them, as
   the loads of 4, 2 and 1 bytes that make it. *)
let uint m ~o ~k ~bytes ~endian =
  let piece (at, n, shift) =
    let v = unsigned m ~o ~words:[] ~k:(k + at) ~bytes:n ~endian () in
    if shift = 0 then v
    else
      match rep m.num with
      | Tagged -> Fmt.str "(%s lsl %d)" v shift
      | _ -> Fmt.str "(%s.shift_left %s %d)" (i64_ops m.num) v shift
  in
  match List.map piece (uint_chunks ~bytes ~endian) with
  | [] -> lit m.num 0
  | v :: vs -> List.fold_left (fun acc v -> binop m.num "lor" acc v) v vs

(* A field's plain value, at [k] from [o]: from the variable [bitword] of a
   bitfield's word when it has one. A field of 64 bits is the word its load
   gives, an [int64], or an [int64_u] on OxCaml. *)
let value m ?size ?lo ?bitword ~o ~words ~k f =
  let sign v width =
    match m.num with
    | Fstar | Fstar64 | Fstar_u ->
        fail_unsupported "the F* rendering of a signed field"
    | Tagged ->
        Fmt.str "((%s lsl (Sys.int_size - %d)) asr (Sys.int_size - %d))" v width
          width
    | Boxed | Unboxed ->
        let u = i64_ops m.num in
        Fmt.str "(%s.shift_right (%s.shift_left %s %d) %d)" u u v (64 - width)
          (64 - width)
  in
  match f.store with
  | Bits { base; shift; width } -> (
      let whole = shift + width = 8 * Bitfield.byte_size base in
      let word =
        match bitword with
        | Some v -> v
        | None ->
            unsigned m ?size ?lo ~raw:(not whole) ~o ~words ~k:(k + f.offset)
              ~bytes:(Bitfield.byte_size base) ~endian:(bit_endian base) ()
      in
      match m.num with
      | Tagged ->
          let v =
            if shift = 0 then word else Fmt.str "(%s lsr %d)" word shift
          in
          if whole then v else Fmt.str "(%s land %s)" v (mask width)
      | Fstar ->
          let v =
            if shift = 0 then word
            else binop Fstar "lsr" word (string_of_int shift)
          in
          let mask =
            if width <= 30 then mask width
            else binop Fstar "lsr" "mask32" (string_of_int (32 - width))
          in
          if whole then v else binop Fstar "land" v mask
      | Boxed | Unboxed | Fstar64 | Fstar_u ->
          let u = i64_ops m.num in
          let v =
            if shift = 0 then word
            else Fmt.str "(%s.shift_right_logical %s %d)" u word shift
          in
          if whole then v
          else
            binop m.num "land" v
              (lit64 m.num
                 (Int64.to_string (Int64.pred (Int64.shift_left 1L width)))))
  | Int { width = 32; signed = true; endian } when m.num = Tagged ->
      Fmt.str "(%s.to_int %s)" (i32 m.src)
        (load m ~o ~k:(k + f.offset) ~bytes:4 ~endian)
  | Int { width; signed; endian } ->
      (* The sign extension drops what an [int64] holds above the field. *)
      let raw = signed && rep m.num = Boxed in
      let v =
        unsigned m ?size ?lo ~raw ~o ~words ~k:(k + f.offset) ~bytes:(width / 8)
          ~endian ()
      in
      if signed then sign v width else v
  | Num _ when is_fstar m.num ->
      fail_unsupported
        "the F* rendering of a 64-bit integer, a float or a uint field"
  | Num { bytes = 8; endian; _ } -> load m ~o ~k:(k + f.offset) ~bytes:8 ~endian
  | Num { bytes; endian; _ } -> uint m ~o ~k:(k + f.offset) ~bytes ~endian
  | Bytes _ when is_fstar m.num ->
      fail_unsupported "the F* rendering of a byte string"
  | Bytes n ->
      Fmt.str "(%s.sub_string buf %s %d)" m.src.checked
        (addr Tagged o (k + f.offset))
        n

(* {2 Walking the plan} *)

let pos_expr num p =
  let num = pos_num num in
  match p.var with
  | None -> lit num p.at
  | Some v -> if p.at = 0 then v else binop num "+" v (lit num p.at)

(* A check that runs [fail] when [cond] is false. The code after it is one
   condition deeper. *)
let check w failure (cond : bool T.expr) =
  pf w "if not %s then %s else@\n" (expr w cond) (w.m.fail failure);
  { w with depth = w.depth + 1 }

(* {3 Scope}

   The variables bound so far in the function being written, each with the
   type a function cut out of it writes for it, when inference needs one. *)

let num_type w =
  match w.m.num with
  | Unboxed -> Some "int64_u"
  | Fstar -> Some "P.int"
  | Fstar64 | Fstar_u -> Some "P.int64"
  | Tagged | Boxed -> None

let bind ?ty w v = { w with scope = (v, ty) :: w.scope }
let bind_num w v = bind ?ty:(num_type w) w v

(* [rhs] written out down to the positions it reads at. *)
let written_out w rhs = substitute !(w.defs) rhs

(* [let var = rhs in], noted with the value it [holds] in bytes. *)
let write_let ?holds w var rhs =
  pf w "let %s = %s in@\n" var rhs;
  if is_fstar w.m.num then begin
    let value = written_out w rhs in
    let holds = Option.map (written_out w) holds in
    w.defs := (var, value) :: !(w.defs);
    w.m.note (Let { var; value; holds })
  end

(* The text of the value of [o]: its literal where it is settled. An integer
   output is only ever settled absent. *)
let output_text w (o : output) =
  match List.assoc_opt o.id w.settled with
  | Some present when o.is_bool -> string_of_bool present
  | Some _ -> lit w.m.num 0
  | None -> output_value w.m o

(* {3 Cuts}

   A walk is written as small functions: where the function being written
   holds as many conditions, branches or lines as merlint allows one, the
   rest of the walk becomes a function of its own, defined before the
   functions that call it, which takes the variables it reads as labelled
   arguments. Each is [[@inline always]], so the compiled walk is the one
   function it would be without the cuts. A cut is refused where the rest
   jumps to a join outside it, which must stay in the function that defines
   it, and in a walk with slots, which a function would capture. An F* walk
   writes the body in place: F* checks a function on its own, without the
   tests on the path to its call, which its loads and its arithmetic need. *)

let max_depth = 4
let max_decisions = 9

(* The characters of walk a function holds before merlint finds it longer
   than 50 lines: unformatted, a line of walk is some 35 characters. Each
   function also keeps room for its parameters and for the call that ends a
   walk, [reserve] characters long, whose lines ocamlformat fills more. *)
let max_chars = 1600
let room c = max_chars - 200 - (c.reserve * 4 / 5)

let can_cut w =
  Option.is_some w.cuts && (not w.pinned) && Sset.is_empty w.m.slots

(* Whether the code from here, which opens [opens] conditions, belongs in a
   function of its own. *)
let over w opens =
  match w.cuts with
  | Some c when can_cut w ->
      c.trace
        (w.fn.chars > 0
        && (w.depth + opens > max_depth
           || w.fn.decisions + opens > max_decisions
           || w.fn.chars > room c))
  | _ -> false

(* [body] written as the function [label], and a call of it in its place;
   in place in an F* walk. *)
let cut w ~label body =
  match w.cuts with
  | Some _ when can_cut w && is_fstar w.m.num ->
      scoped w (fun () -> body { w with fn = { chars = 0; decisions = 0 } })
  | Some c when can_cut w ->
      let b = Buffer.create 4096 in
      let ppf = Format.formatter_of_buffer b in
      scoped w (fun () ->
          body { w with ppf; fn = { chars = 0; decisions = 0 }; depth = 0 });
      Format.pp_print_flush ppf ();
      let lines = prune (String.split_on_char '\n' (Buffer.contents b)) in
      let seen = Hashtbl.create 16 in
      let params =
        List.filter
          (fun (v, _) ->
            (not (Hashtbl.mem seen v))
            && begin
              Hashtbl.replace seen v ();
              free v lines
            end)
          w.scope
        |> List.rev
      in
      let name = function_name ~prefix:c.prefix ~taken:c.taken label in
      w.m.decide (Cut { name; window = w.limit; known = w.known });
      let param (v, ty) =
        match ty with None -> "~" ^ v | Some t -> Fmt.str "~(%s : %s)" v t
      in
      let formal, actual =
        if params = [] then ("()", "()")
        else
          ( String.concat " " (List.map param params),
            String.concat " " (List.map (fun (v, _) -> "~" ^ v) params) )
      in
      Fmt.pf (Fmt.with_buffer c.defs) "let[@inline always] %s %s =\n%s\n\n%!"
        name formal (String.concat "\n" lines);
      pf w "%s %s@\n" name actual
  | _ -> body w

(* The ranges and facts passed checks establish, for the code after them. *)
let refine w conditions =
  let ranges, facts = refined w.ranges w.facts conditions in
  { w with ranges; facts }

let nonnegative w e = nonnegative_in w.ranges w.facts e

(* The variable [x] as a value. With [Boxed], an [int] variable is widened. *)
let widen w x =
  if rep w.m.num = Boxed && Sset.mem x w.ints then widen_int w.m.num x else x

(* The bytes of the window after the variable part of [p], and how that
   expression holds integers. With [Boxed], a window whose length is a span's
   size is measured as an [int64]. *)
let room w p =
  let num =
    if rep w.m.num = Boxed && not (Sset.mem w.limit w.ints) then w.m.num
    else pos_num w.m.num
  in
  let room =
    match p.var with
    | None -> w.limit
    | Some v -> binop num "-" w.limit (if rep num = Boxed then widen w v else v)
  in
  (num, room)

(* The window has [need] bytes from [p]. An end at [Planner.beyond] always
   fails the check, so the code after it is unreachable and checks nothing. *)
let bound w p need =
  w.m.decide
    (Prefix_bound
       { at = p; window = w.limit; bytes = need; tested = w.known < need });
  if w.known >= need then w
  else begin
    let num, room = room w p in
    let ends = extent p.at need in
    pf w "if %s then %s else@\n"
      (relation num "<" room (lit num ends))
      (w.m.fail Bounds);
    let known = if ends >= beyond then beyond else need in
    { w with known; depth = w.depth + 1 }
  end

(* The offset in the buffer of the prefix at [p], as a variable and a
   constant to add. *)
let address w p =
  match p.var with
  | None -> (w, w.base, w.disp + p.at)
  | Some v ->
      let o = w.fresh "o" in
      pf w "let %s = %s in@\n" o (binop (pos_num w.m.num) "+" w.base v);
      (bind_num w o, o, w.disp + p.at)

(* A gate's condition, simplified by the facts, its bitfields read through
   their words. *)
let lower w cond =
  let c = T.subst_expr w.views (simplify w.facts cond) in
  simplify w.facts (Bit_tests.bit_predicate w.words c)

(* The variable [v] holding the word of the bitfields at [base], whose range
   and mask the views of those bitfields read. *)
let bind_bitword w ((_, base), v) =
  let w = bind_num w v in
  let width = 8 * Bitfield.byte_size base in
  if width < Sys.int_size then
    {
      w with
      ranges = Smap.add v (0, (1 lsl width) - 1) w.ranges;
      words = (v, (1 lsl width) - 1) :: w.words;
    }
  else w

(* The words [loads] {!Wide_loads.shared_words} chose for the [fields] of a prefix at
   [k], between [lo] and [hi], as a decision. *)
let shared w ~k ~constant ~lo ~hi ~held fields loads =
  let fields =
    List.filter_map
      (fun f ->
        if Wide_loads.in_word ~unboxed:false f then
          Some (f.offset, width_bytes f.store)
        else None)
      fields
  in
  Shared_words
    { at = k; constant; lo; hi; window = w.limit; fields; held; loads }

(* The words of [fields] whose two bitfields a prefix tests as one range of
   the word, each with that range. *)
let ranged_words w fields =
  let rec pairs = function
    | f :: (g :: rest' as rest) -> (
        match Planner.word_range f g with
        | Some r -> r :: pairs rest'
        | None -> pairs rest)
    | _ -> []
  in
  if w.m.ranged then pairs fields else []

(* The big-endian 16-bit bitfield words of [fields] whose [live] fields all
   lie in their first byte, which is the high byte of the word: read as the
   16-bit little-endian load that ends on that byte, one load and no swap,
   whose low byte, the byte before the word, no field reads. A word tested
   as one range is read whole. *)
let high_byte_words w fields live =
  let ranged = List.map (fun (at, _, _) -> at) (ranged_words w fields) in
  if rep w.m.num <> Unboxed then []
  else
    List.filter_map
      (fun f ->
        match f.store with
        | Bits { base = T.U16 T.Big as base; _ } ->
            let at = (f.offset, base) in
            let high g =
              match g.store with
              | Bits { base = base'; shift; _ } ->
                  base' <> base || g.offset <> f.offset || shift >= 8
              | _ -> true
            in
            if List.for_all high live && not (List.mem at ranged) then Some at
            else None
        | _ -> None)
      live

(* The word of each live bitfield of a prefix at [o + k] of [size] bytes, by
   its offset and base: from the 64-bit [words] that hold it or, for one of
   the [high] words, by the 16-bit load that ends on its high byte. *)
let load_bitwords w ~o ~k ~size ~words ~high live =
  List.filter_map
    (fun f ->
      match f.store with Bits { base; _ } -> Some (f.offset, base) | _ -> None)
    live
  |> List.sort_uniq compare
  |> List.map (fun (at, base) ->
      let v = w.fresh "bw" in
      let bytes = Bitfield.byte_size base in
      if List.mem (at, base) high && k + at - 1 >= w.disp then
        write_let w v
          (Fmt.str "(%s %s)" (int64_of w.m.num "int")
             (load w.m ~o ~k:(k + at - 1) ~bytes:2 ~endian:T.Little))
      else
        write_let w v
          ~holds:(window_bytes ~o ~k:(k + at) bytes)
          (unsigned w.m ~size:(k + size) ~lo:w.disp ~o ~words ~k:(k + at) ~bytes
             ~endian:(bit_endian base) ());
      ((at, base), v))

(* The words a prefix at [o + k] of [size] bytes loads once: the 64-bit ones
   two or more live fields share, then each word of a live bitfield, which
   the bitfields' views read. With [Boxed], the words are [shared_words]
   between [lo] and [hi]. A prefix at a constant offset of the window
   ([constant]) reads the words loaded before it and keeps its own for the
   prefixes after it. *)
let load_words w ~o ~k ~size ~constant ~lo ~hi ~later ~fields live =
  let m = w.m in
  (* A 32-bit field bound as its [int32] is one load of its own. *)
  let worded =
    List.filter
      (fun f ->
        match f.store with Int { width = 32; _ } -> not m.raw32 | _ -> true)
      live
  in
  let held = if constant then w.held else [] in
  let high = high_byte_words w fields live in
  let fresh =
    match m.num with
    | Boxed | Fstar64 ->
        let at f = { f with offset = extent k f.offset } in
        let fields = List.map at worded in
        let fresh = Wide_loads.shared_words ~held ~lo ~hi ~later fields in
        m.decide (shared w ~k ~constant ~lo ~hi ~held fields fresh);
        fresh
    | Tagged | Unboxed | Fstar | Fstar_u ->
        List.map
          (fun a -> k + a)
          (Wide_loads.words ~unboxed:(rep m.num = Unboxed) ~size worded)
  in
  let w =
    List.fold_left
      (fun w a ->
        let name = Fmt.str "w%d" a in
        write_let w name (load m ~o ~k:a ~bytes:8 ~endian:T.Big);
        if is_fstar m.num then bind ~ty:"P.int64" w name else bind_num w name)
      w fresh
  in
  let words = held @ fresh in
  let w =
    if constant && rep m.num = Boxed then { w with held = words } else w
  in
  let bitwords = load_bitwords w ~o ~k ~size ~words ~high live in
  (List.fold_left bind_bitword w bitwords, words, bitwords)

(* The checks of the field [f], and what they establish after them. *)
let checks w f =
  let w =
    List.fold_left (fun w c -> check w (Check (f, c)) c.cond) w f.checks
  in
  refine w (List.map (fun c -> c.cond) f.checks)

(* An unsigned big-endian field of [width] bits at [k] from [o], with
   integers held unboxed, as the variable [id_le] holding its bytes read
   little-endian: a test against a constant swaps the constant instead. *)
let raw_le m ~o ~k id width =
  let v =
    match width with
    | 16 ->
        Fmt.str "(%s %s)" (int64_of m.num "int")
          (load m ~o ~k ~bytes:2 ~endian:T.Little)
    | _ ->
        Fmt.str "(%s %s)" (int64_of m.num "int32")
          (load m ~o ~k ~bytes:4 ~endian:T.Little)
  in
  (id ^ "_le", v)

(* The variable {!field} binds for [f], at [k] from a frame start in a prefix
   known to hold [size] bytes, and its value at the start [o], when a caller
   may load it before the walk instead: a byte, or an unsigned big-endian field
   of 16 or 32 bits held unboxed. *)
let read_ahead m ~size ~k f =
  match f.store with
  | Int { width = (16 | 32) as width; signed = false; endian = T.Big }
    when rep m.num = Unboxed ->
      Some (f.id ^ "_le", fun o -> snd (raw_le m ~o ~k f.id width))
  | Int { width = 8; _ } ->
      Some (f.id, fun o -> value m ~size ~o ~words:[] ~k:0 { f with offset = k })
  | _ -> None

(* A field of a prefix at [o + k]: bound when live, then checked. *)
let field ?(checked = true) w ~o ~k ~size ~words ~bitwords f =
  let m = w.m in
  let is_live = Sset.mem f.id m.live in
  let shifted = { f with offset = k + f.offset } in
  let typed = match f.store with Bytes _ -> None | _ -> num_type w in
  (* What the field's value is in bytes of the window, for an F* walk. *)
  let holds =
    match f.store with
    | Int { width; signed = false; _ } ->
        Some (window_bytes ~o ~k:shifted.offset (width / 8))
    | Bits { base; shift; width } ->
        Option.map
          (fun v -> Fmt.str "%s %s %d %d" (bits_of m.num) v shift width)
          (List.assoc_opt (f.offset, base) bitwords)
    | Int _ | Bytes _ | Num _ -> None
  in
  let bind_field w v =
    if is_slot m f.id then begin
      pf w "%s@\n" (slot_assign m.num ~is_bool:false f.id v);
      w
    end
    else begin
      if not (Sset.mem f.id m.ahead) then write_let ?holds w f.id v;
      bind ?ty:typed w f.id
    end
  in
  let w =
    match f.store with
    | Int { width = 32; signed; endian } when m.raw32 ->
        pf w "let %s_raw = %s in@\n" f.id
          (load m ~o ~k:(k + f.offset) ~bytes:4 ~endian);
        let w = bind w (f.id ^ "_raw") in
        if is_live then begin
          pf w "let %s = (%s.to_int %s_raw%s) in@\n" f.id (i32 w.m.src) f.id
            (if signed then "" else " land mask32");
          bind w f.id
        end
        else w
    | _ when not is_live -> w
    | Bits { base; _ } ->
        let bitword = List.assoc (f.offset, base) bitwords in
        bind_field w (value m ~bitword ~o ~words ~k:0 shifted)
    | Int { width = (16 | 32) as width; signed = false; endian = T.Big }
      when rep m.num = Unboxed ->
        let v = value m ~size:(k + size) ~lo:w.disp ~o ~words ~k:0 shifted in
        let w =
          if is_slot m f.id then bind_field w v
          else begin
            w.deferred := (f.id, (v, true)) :: !(w.deferred);
            bind ?ty:typed w f.id
          end
        in
        let raw, v = raw_le m ~o ~k:shifted.offset f.id width in
        if not (Sset.mem raw m.ahead) then write_let w raw v;
        { (bind_num w raw) with raws = (f.id, (raw, width)) :: w.raws }
    | _ ->
        bind_field w
          (value m ~size:(k + size) ~lo:w.disp ~o ~words ~k:0 shifted)
  in
  let w = if checked then checks w f else w in
  match f.store with
  | Bits { base; shift; width }
    when is_live && 8 * Bitfield.byte_size base < Sys.int_size ->
      let word = List.assoc (f.offset, base) bitwords in
      let view =
        T.Land
          (T.Lsr (T.Ref (T.I, word), T.Int shift), T.Int ((1 lsl width) - 1))
      in
      { w with views = (f.id, view) :: w.views }
  | _ -> w

(* The name of the function cut out before the field [f]: its own name. *)
let field_label w f =
  let own = if f.name = "" then f.label else label f.name in
  if w.section = "" then own else w.section ^ "_" ^ own

(* That the test [test] of a word fails exactly when the [conditions] on the
   bitfields [fields] of the word do not all hold, each bitfield read as
   [P.bits] of the word. *)
let range_fact w bitwords fields test conditions =
  let views =
    List.filter_map
      (fun f ->
        match f.store with
        | Bits { base; shift; width } ->
            Option.map
              (fun v ->
                let bits = bits_of w.m.num in
                (f.id, T.Ref (T.I, Fmt.str "(%s %s %d %d)" bits v shift width)))
              (List.assoc_opt (f.offset, base) bitwords)
        | _ -> None)
      fields
  in
  let conds = List.map (fun c -> expr w (T.subst_expr views c)) conditions in
  Fmt.str "((%s) <==> not (%s))" test
    (if conds = [] then "true" else String.concat " && " conds)

(* The checks of the bitfields [f] and [g] as one test that their word
   lies between [lo] and [hi]. *)
let range_check w bitwords f g (word, lo, hi) =
  let num = w.m.num in
  let test = outside_range num word ~lo ~hi in
  pf w "if %s then %s else@\n" test (w.m.fail Bounds);
  let conditions = List.map (fun c -> c.cond) (f.checks @ g.checks) in
  if is_fstar num then begin
    let fact = written_out w (range_fact w bitwords [ f; g ] test conditions) in
    w.m.note (Holds { fact; about = written_out w word })
  end;
  refine { w with depth = w.depth + 1 } conditions

(* [Planner.word_range f g] over the variable that holds the shared word,
   when the walk is [ranged]. *)
let word_range w bitwords f g =
  if not w.m.ranged then None
  else
    Option.bind (Planner.word_range f g) (fun (at, lo, hi) ->
        Option.map (fun word -> (word, lo, hi)) (List.assoc_opt at bitwords))

(* The checks of the bitfields [f] and [g] of the prefix at [p], tested as
   one range [lo, hi] of their word, as a decision. *)
let word_range_decision w p f g lo hi =
  Word_range { at = p; window = w.limit; first = f.id; second = g.id; lo; hi }

(* The bytes known to be in the window after a prefix of [size] bytes; a
   count past any buffer stays there. *)
let known_after w size =
  if w.known >= beyond then beyond else max 0 (w.known - size)

(* A prefix, then [k] with the state and position after it, [after] the
   nodes that follow it. The fields after one that would make the function
   too deep or too long go in a function of their own. *)
let prefix w fields size p ~need ~after k =
  let w = bound w p need in
  let w, o, at = address w p in
  let live = List.filter (fun f -> Sset.mem f.id w.m.live) fields in
  (* The bytes known to be in the window start at 0 for a prefix at a
     constant offset, and at the prefix otherwise. *)
  let constant = Option.is_none p.var in
  let lo = if constant then w.disp else at and hi = extent at w.known in
  (* A word that holds a field of this prefix ends within 8 bytes of it. *)
  let ends = extent at size in
  let later =
    if constant then
      Wide_loads.following w.m.live ~until:(extent ends 8) ends after
    else []
  in
  let w, words, bitwords =
    load_words w ~o ~k:at ~size ~constant ~lo ~hi ~later ~fields live
  in
  let field ?checked w f = field ?checked w ~o ~k:at ~size ~words ~bitwords f in
  let rec go w = function
    | [] ->
        k { w with known = known_after w size } { p with at = extent p.at size }
    | f :: rest as fields ->
        let range =
          match rest with g :: _ -> word_range w bitwords f g | [] -> None
        in
        if over w (List.length f.checks) then
          cut w ~label:(field_label w f) (fun w -> go w fields)
        else
          begin match (range, rest) with
          | Some ((_, lo, hi) as range), g :: rest ->
              w.m.decide (word_range_decision w p f g lo hi);
              let w = field ~checked:false (field ~checked:false w f) g in
              go (range_check w bitwords f g range) rest
          | _ -> go (field w f) rest
          end
  in
  go w fields

(* The key a checked span is remembered under. It names the window as well as
   the size and position, because positions restart at 0 in a region: a
   remembered bound is valid only in the window it was checked against. *)
let span_bound w size p = (w.base, w.limit, key size, pos_expr w.m.num p)

(* The position [p] as a sum. With [expand], the position's variable is
   replaced by its own sum when one is known. *)
let pos_sum w ~expand p =
  let var =
    match p.var with
    | None -> sum_int 0
    | Some v -> (
        match List.assoc_opt v w.sums with
        | Some s when expand -> s
        | _ -> sum_atom (T.Ref (T.I, v)))
  in
  sum_add var (sum_int p.at)

(* The sides [lhs > rhs] of the test that [size] bytes at [p] overflow the
   window, with the terms shared by the position and the size cancelled.
   [None] when cancelling does not shorten the test, or when the result needs
   checked arithmetic. *)
let cancelled w size p =
  let used expand =
    match (pos_sum w ~expand p, sum_of size) with
    | Some pos, Some n -> sum_add pos n
    | _ -> None
  in
  let plain =
    Option.fold ~none:0 ~some:sum_size (sum_of size)
    + (if p.var = None then 0 else 1)
    + if p.at = 0 then 0 else 1
  in
  let room u = sum_sub (sum_atom (T.Ref (T.I, w.limit))) u in
  match
    List.filter_map
      (fun expand -> Option.bind (used expand) room)
      [ false; true ]
    |> List.sort (fun a b -> compare (sum_size a) (sum_size b))
  with
  | d :: _ when sum_size d - 1 < plain -> (
      match sum_fails d with
      | None -> None
      | Some (lhs, rhs) ->
          if past_native w.ranges lhs || past_native w.ranges rhs then None
          else Some (lhs, rhs))
  | _ -> None

(* The test that a span of [n] bytes at [p] ends past the window, as
   [Checked] says. *)
let outside w ~negative ~cancelled p n =
  let num, room = room w p in
  (* An [int64] size is compared as one. *)
  let num, room =
    if rep w.m.num = Boxed && rep num <> Boxed then
      (w.m.num, widen_int w.m.num room)
    else (num, room)
  in
  let room = if p.at = 0 then room else binop num "-" room (lit num p.at) in
  let upper =
    match cancelled with
    | Some (lhs, rhs) -> relation w.m.num ">" (expr w lhs) (expr w rhs)
    | None -> relation num ">" n room
  in
  if not negative then upper
  else Fmt.str "%s || %s" (relation num "<" n (lit num 0)) upper

(* The range of the end of a span at [p] whose size is in [n_range], or
   [None] when the end may overflow the native int. *)
let end_range w n_range p =
  let pos =
    match p.var with
    | None -> Some (p.at, p.at)
    | Some v ->
        corners T.checked_add
          (Option.value ~default:(min_int, max_int) (Smap.find_opt v w.ranges))
          (p.at, p.at)
  in
  Option.bind pos (fun r -> corners T.checked_add r n_range)

(* [w] after binding the size [n] and the end [e] of a span at [p]. It records
   their ranges and the end as a sum. An end that was checked is not
   negative. *)
let bind_span w ~implied ~n_range ~ends size p n e =
  let w = bind_num (bind_num w n) e in
  let e_range =
    match ends with
    | Some r when implied -> r
    | Some (lo, hi) -> (max 0 lo, hi)
    | None -> (0, max_int)
  in
  let sum =
    Option.bind (pos_sum w ~expand:true p) (fun pos ->
        Option.bind (sum_of size) (sum_add pos))
  in
  {
    w with
    ranges = Smap.add e e_range (Smap.add n n_range w.ranges);
    sums = (match sum with Some s -> (e, s) :: w.sums | None -> w.sums);
    ints = Sset.add e w.ints;
  }

(* A span of [size] bytes at [p]: its size, bound to a variable, and where it
   ends. With [implied], the next check covers this span too, so the span's
   own check is dropped when ranges prove its size not negative and its end
   inside the native int. This is bounds-check elimination decided on the
   plan; compilers do it on code, as Go's [prove] pass and ABCD (Bodik, Gupta
   and Sarkar, PLDI 2000). *)
let span ?(implied = false) w size p =
  let num = pos_num w.m.num in
  let n = w.fresh "n" in
  pf w "let %s = %s in@\n" n (expr w size);
  let nonnegative = nonnegative w size in
  let lo, hi = range w.ranges size in
  let n_range = (max 0 lo, max 0 hi) in
  let ends = end_range w n_range p in
  let implied = implied && nonnegative && Option.is_some ends in
  let bound =
    if implied then Next
    else if List.mem (span_bound w size p) w.bounded then Hoisted
    else Checked { negative = not nonnegative; cancelled = cancelled w size p }
  in
  w.m.decide
    (Span_bound { size; at = p; window = w.limit; size_var = n; bound });
  (match bound with
  | Checked { negative; cancelled } ->
      pf w "if %s then %s else@\n"
        (outside w ~negative ~cancelled p n)
        (w.m.fail Bounds)
  | Next | Hoisted -> ());
  let e = w.fresh "e" in
  (* With [Boxed], the end is a position, so an [int]. *)
  let n_int =
    if rep w.m.num = Boxed then Fmt.str "(%s.to_int %s)" (i64_ops w.m.num) n
    else n
  in
  pf w "let %s = %s in@\n" e (binop num "+" (pos_expr num p) n_int);
  let w = bind_span w ~implied ~n_range ~ends size p n e in
  ({ w with known = 0; depth = w.depth + 1 }, n, { var = Some e; at = 0 })

(* A field that takes the rest of its window from [p], [kind] saying which
   bytes: its size, bound to [v], and where it ends. No bound is left to a
   tail ({!checks_next}), so [p] lies in the window, and the tail takes no
   more than the window has left, so its end needs no check. [All] reads
   nothing, [Zeros] rejects a byte that is not zero and [Nul] a window with
   no zero byte left. *)
let tail w kind v p =
  if is_fstar w.m.num then
    fail_unsupported
      "the F* rendering of a field that takes the rest of its bytes";
  let num = pos_num w.m.num in
  let unboxed = rep num = Unboxed in
  let int x = if unboxed then Fmt.str "(U.to_int %s)" x else x in
  let room =
    let held, room = room w p in
    let room = if p.at = 0 then room else binop held "-" room (lit held p.at) in
    (* A size is held as a position is: an [int] with [Boxed]. *)
    if rep held = Boxed then Fmt.str "(%s.to_int %s)" (i64_ops held) room
    else room
  in
  (* The scan [f] of the [n] bytes at [p]. *)
  let scan w f n =
    let w, o, at = address w p in
    let first =
      if not unboxed then addr Tagged o at
      else if at = 0 then Fmt.str "(B.offset %s)" o
      else Fmt.str "(B.offset %s + %d)" o at
    in
    (w, Fmt.str "(%s.%s buf %s %s)" w.m.src.u f first (int n))
  in
  let reject w test =
    pf w "if %s then %s else@\n" test (w.m.fail Bounds);
    { w with depth = w.depth + 1 }
  in
  let w =
    match kind with
    | All ->
        pf w "let %s = %s in@\n" v room;
        w
    | Zeros ->
        pf w "let %s = %s in@\n" v room;
        let w, zeros = scan w "zeros" v in
        reject w ("not " ^ zeros)
    | Nul ->
        let w, n = scan w "nul_end" room in
        pf w "let %s = %s in@\n" v
          (if unboxed then Fmt.str "(U.of_int %s)" n else n);
        reject w (relation num "<" v (lit num 0))
  in
  let e = w.fresh "e" in
  pf w "let %s = %s in@\n" e (binop num "+" (pos_expr num p) v);
  let n_range = (0, beyond) in
  let ends = end_range w n_range p in
  let w = bind_span w ~implied:false ~n_range ~ends (T.Ref (T.I, v)) p v e in
  ({ w with known = 0; ints = Sset.add v w.ints }, { var = Some e; at = 0 })

(* The bytes a run of prefixes and tests from here needs, checked at once. *)
let rec ahead = function
  | Prefix (_, n) :: rest -> extent n (ahead rest)
  | Test _ :: rest -> ahead rest
  | _ -> 0

(* {3 Optional fields}

   A run of optional fields is one dispatch over its decision tree
   ({!Dispatch_tree}). *)

(* A jump to the join [j] from the case [fired] of [gates], or from none:
   the outputs of the case that ran, absent ones for the others. *)
let jump w ~j ~exported gates ~fired p =
  let num = w.m.num in
  let args =
    List.concat_map
      (fun (i, (_, (present : output), children, _)) ->
        List.filter_map
          (fun (o : output) ->
            if not (exported o) then None
            else if Some i = fired then
              Some (if o == present then "true" else output_text w o)
            else if o.is_bool then Some "false"
            else Some (lit num 0))
          (present :: children))
      gates
  in
  (* On OxCaml the join closes over a buffer that may be [local], which only
     a call that is not a tail call may apply: the compiler still makes the
     join a jump. *)
  pf w "%s %a %s%s@\n" j pp_list args (pos_expr num p)
    (match num with
    | Unboxed -> " [@nontail]"
    | Tagged | Boxed | Fstar | Fstar64 | Fstar_u -> "")

(* The outputs of [gates] a copied continuation reads: those of the case
   [fired], or of none, are absent. A walk cut into functions writes them as
   literals, which no function then takes as arguments; any other binds
   them. *)
let bind_absent w ~exported gates ~fired =
  List.fold_left
    (fun w (i, (_, (present : output), children, _)) ->
      List.fold_left
        (fun w (o : output) ->
          let value =
            if not (exported o) then None
            else if Some i = fired then if o == present then Some true else None
            else Some false
          in
          match value with
          | None -> w
          | Some v when Option.is_some w.cuts ->
              { w with settled = (o.id, v) :: w.settled }
          | Some v ->
              pf w "let %s = %s in@\n" o.id
                (if o.is_bool then string_of_bool v else lit w.m.num 0);
              w)
        w (present :: children))
    w gates

(* The parameters of the join after [gates]: their outputs. *)
let joined ~exported gates =
  List.concat_map
    (fun (_, (present : output), children, _) ->
      List.filter (fun (o : output) -> exported o) (present :: children))
    gates

(* The nodes a continuation may be copied over: a few, none optional. *)
let rec copyable budget = function
  | [] -> budget >= 0
  | Gate _ :: _ -> false
  | Prefix (fields, _) :: rest -> copyable (budget - List.length fields) rest
  | (Span _ | Test _ | Tail _) :: rest -> copyable (budget - 1) rest
  | Region (_, _, body) :: rest ->
      copyable (budget - 1) body && copyable (budget - 1) rest

let copyable = copyable 8

(* The most copies of one continuation the dispatches on a path make. *)
let max_copies = 16

(* The atom [id = c] on an [int64_u] variable [id], which is [c] where it
   holds; on a field held by its little-endian bytes too, the atom as a test of
   those bytes against [c] swapped, which needs no swap of the load. *)
let literal_test w atom =
  let raw id c =
    match List.assoc_opt id w.raws with
    | Some (raw, width) when c >= 0 && c < 1 lsl width ->
        let swapped =
          List.fold_left
            (fun acc i ->
              acc lor (((c lsr (8 * i)) land 0xff) lsl (width - 8 - (8 * i))))
            0
            (List.init (width / 8) Fun.id)
        in
        (* A 32-bit load is sign-extended. *)
        let swapped =
          if width = 32 && swapped land 0x8000_0000 <> 0 then
            swapped - (1 lsl 32)
          else swapped
        in
        Some (relation w.m.num "=" raw (lit w.m.num swapped))
    | _ -> None
  in
  match atom with
  | (T.Eq (T.Ref (T.I, id), T.Int c) | T.Eq (T.Int c, T.Ref (T.I, id)))
    when rep w.m.num = Unboxed
         && List.mem_assoc id w.scope
         && (not (is_slot w.m id))
         && not (List.mem_assoc id w.settled) ->
      Some (id, c, raw id c)
  | _ -> None

(* The test [atom], then [yes] where it holds and [no] where it does not. An
   atom on a variable that it fixes makes the variable that constant under
   [yes]. *)
let pp_branch w atom ~yes ~no =
  let literal = literal_test w atom in
  let s = match literal with Some (_, _, Some s) -> s | _ -> expr w atom in
  begin
    pf w "if %s then (@\n" s;
    (match literal with
    | Some (id, c, _) ->
        scoped w (fun () ->
            w.deferred :=
              (id, (lit w.m.num c, false)) :: List.remove_assoc id !(w.deferred);
            yes ())
    | _ -> yes ());
    pf w ") else (@\n";
    no ();
    pf w ")@\n"
  end

(* [tree], each shared subtree written once in a local function after the
   ones it reaches; [leaf] writes a leaf. *)
let pp_tree w ~j ~shared ~leaf tree =
  let rec emit w t =
    match t.node with
    | Leaf i -> leaf w i
    | Branch (atom, yes, no) ->
        let inner = { w with depth = w.depth + 1 } in
        let branch t =
          scoped w (fun () ->
              if shared t then pf w "d%d_%s ()@\n" t.tid j else emit inner t)
        in
        pp_branch w atom ~yes:(fun () -> branch yes) ~no:(fun () -> branch no)
  in
  let defined = Hashtbl.create 16 in
  let rec define t =
    if not (Hashtbl.mem defined t.tid) then begin
      Hashtbl.replace defined t.tid ();
      match t.node with
      | Leaf _ -> ()
      | Branch (_, a, b) ->
          define a;
          define b;
          if shared t then begin
            flush w;
            pf w "let[@local] d%d_%s () =@\n" t.tid j;
            scoped w (fun () -> emit { w with depth = w.depth + 1 } t);
            pf w "in@\n"
          end
    end
  in
  define tree;
  if shared tree then pf w "d%d_%s ()@\n" tree.tid j else emit w tree

(* The name of the function a case of [o] is cut into: its presence
   without the prefix that numbers it. *)
let case_label (o : output) =
  match String.index_opt o.id '_' with
  | Some i when i > 1 && o.id.[0] = 'p' ->
      String.sub o.id (i + 1) (String.length o.id - i - 1)
  | _ -> label o.name

let node_label w = function
  | Prefix (f :: _, _) -> field_label w f
  | Prefix ([], _) -> "prefix"
  | Span _ -> "span"
  | Tail _ -> "tail"
  | Test _ -> "where"
  | Region _ -> "region"
  | Gate (_, o, _, _) -> case_label o ^ "_cases"

(* The conditions a node opens in the function that writes it; a dispatch
   counts its own. *)
let opens = function
  | Prefix _ | Span _ | Test _ | Region _ | Tail _ -> 1
  | Gate _ -> 0

(* The join [j] after [gates], whose body is [k], and the jump to it from a
   case that ran, or from none. *)
let define_join w ~j ~exported indexed gates k =
  let e = w.fresh "e" in
  let outputs = joined ~exported gates in
  flush w;
  pf w "let[@local] %s %a %s =@\n" j pp_list
    (List.map (fun (o : output) -> o.id) outputs)
    e;
  let inner =
    List.fold_left
      (fun w (o : output) ->
        if o.is_bool then bind ~ty:"bool" w o.id else bind_num w o.id)
      { w with known = 0; depth = w.depth + 1 }
      outputs
  in
  let inner = { (bind_num inner e) with ints = Sset.add e inner.ints } in
  scoped w (fun () -> k inner { var = Some e; at = 0 });
  pf w "in@\n";
  fun ~fired w' p -> jump w' ~j ~exported indexed ~fired p

(* The run of gates at the head of [nodes], the nodes after it, and its
   decision tree. *)
let dispatch_tree w nodes =
  let gates, rest = gate_run ~lower:(lower w) w.facts nodes in
  let tree = decide w.facts (List.mapi (fun i (c, _, _, _) -> (i, c)) gates) in
  (gates, rest, tree)

(* The bound of the span every case of [gates] starts with, at [p], checked
   once before the dispatch when a case always runs: the branch on the tag
   then waits on no length, and the cases skip the check. *)
let hoist_bound w gates tree p =
  match hoisted gates tree with
  | Some size when not (List.mem (span_bound w size p) w.bounded) ->
      let w', _, _ = span w size p in
      { w with depth = w'.depth; bounded = span_bound w size p :: w.bounded }
  | _ -> w

(* Whether the code after a span checks the bytes right after it before any
   read. A prefix, a span, a region and a dispatch that hoists its cases'
   bound do. Such a check covers the span too when its size is not negative. *)
let checks_next w = function
  | Prefix _ :: _ as nodes -> ahead nodes > 0
  | (Span _ | Region _) :: _ -> true
  | Gate _ :: _ as nodes ->
      let gates, _, tree = dispatch_tree w nodes in
      Option.is_some (hoisted gates tree)
  | (Test _ | Tail _) :: _ | [] -> false

(* Where a region at [p] starts: a variable from the window's offset, and the
   distance from it. A start that is one term plus a positive constant, such
   as the end of a span of [ihl * 4 - 20] bytes at 34, is the term and the
   constant, which the region's loads take as their displacement: the term
   reaches the loads by one addition. *)
let region_start w p =
  let num = pos_num w.m.num in
  let whole = (pos_expr w.m.num p, w.disp) in
  match p.var with
  | None -> whole
  | Some v -> (
      match Option.bind (List.assoc_opt v w.sums) sum_offset with
      | Some (e, c) when c + p.at > 0 ->
          if past_native w.ranges e then whole
          else
            let s = expr w e in
            let s =
              if rep w.m.num = Boxed && rep num <> Boxed then
                Fmt.str "(%s.to_int %s)" (i64_ops w.m.num) s
              else s
            in
            (s, w.disp + c + p.at)
      | _ -> whole)

(* [true] when the walk of [nodes] loads no byte: its prefixes hold no field
   it binds. *)
let reads_nothing m nodes =
  List.for_all
    (function
      | Prefix (fields, _) ->
          List.for_all (fun f -> not (Sset.mem f.id m.live)) fields
      | Test _ -> true
      | Span _ | Gate _ | Region _ | Tail _ -> false)
    nodes

(* Rejects a region whose contents, walked by [w''] up to [cp], did not end
   on its size [n], unless the region is [at_most] or the range [lo, hi] of
   [n] proves the end. [w] is the walk outside the region. *)
let close_region w ~at_most ~lo ~hi n w'' cp =
  if at_most || (cp.var = None && lo = cp.at && hi = cp.at) then w''
  else begin
    pf w'' "if %s then %s else@\n"
      (let at = pos_expr w.m.num cp in
       if rep w.m.num = Boxed then
         relation w.m.num "<>" (widen_int w.m.num at) n
       else relation w.m.num "<>" at n)
      (w.m.fail Bounds);
    { w'' with depth = w''.depth + 1 }
  end

let rec walk w nodes p k =
  match nodes with
  | [] -> k w p
  | node :: _ when over w (opens node) ->
      cut w ~label:(node_label w node) (fun w -> step w nodes p k)
  | _ -> step w nodes p k

and step w nodes p k =
  match nodes with
  | [] -> k w p
  | Prefix (fields, size) :: rest ->
      prefix w fields size p ~need:(ahead nodes) ~after:rest (fun w p ->
          walk w rest p k)
  | Span size :: rest ->
      let w, _, p = span ~implied:(checks_next w rest) w size p in
      walk w rest p k
  | Test cond :: rest ->
      let w = check w Where cond in
      walk (refine w [ cond ]) rest p k
  | Tail (kind, v) :: rest ->
      let w, p = tail w kind v p in
      walk w rest p k
  | Region (size, at_most, body) :: rest ->
      let w', n, stop =
        span ~implied:(reads_nothing w.m body && checks_next w rest) w size p
      in
      (* The window holds at least the bytes the range of its size proves. *)
      let lo, hi =
        Option.value ~default:(0, max_int) (Smap.find_opt n w'.ranges)
      in
      let b = w.fresh "b" in
      let start, disp = region_start w p in
      pf w' "let %s = %s in@\n" b (binop (pos_num w.m.num) "+" w.base start);
      let w' = bind_num w' b in
      walk
        {
          w' with
          base = b;
          disp;
          limit = n;
          known = lo;
          tail = w.tail && copyable rest;
          held = [];
        }
        body { var = None; at = 0 }
        (fun w'' cp ->
          let w'' = close_region w ~at_most ~lo ~hi n w'' cp in
          walk
            {
              w'' with
              base = w.base;
              disp = w.disp;
              limit = w.limit;
              known = 0;
              tail = w.tail;
              held = w.held;
            }
            rest stop k)
  | Gate _ :: _ ->
      let gates, rest, tree = dispatch_tree w nodes in
      dispatch w gates tree p
        ~copy:(w.tail && copyable rest)
        (fun w p -> walk w rest p k)

(* A run of gates, and the code after it: written once in a join, or, when
   it is short and holds no optional field, copied into each branch, which
   keeps what the branch established. The outputs that are not slots reach
   it as bindings or as the join's parameters; a case that runs assigns its
   presence when a slot, and the slots of the others keep their absent
   value. Each case a branch copies the code after the run into is a
   function of its own. *)
and dispatch w gates tree p ~copy k =
  let exported = immutable w.m in
  let indexed = List.mapi (fun i g -> (i, g)) gates in
  let w = hoist_bound w gates tree p in
  let shared, case_shared, leaves = reach tree in
  if over w (tree_depth shared tree) then
    let _, (present : output), _, _ = List.hd gates in
    cut w
      ~label:(case_label present ^ "_cases")
      (fun w -> dispatch w gates tree p ~copy k)
  else
    let copy = copy && w.copies * leaves <= max_copies in
    w.m.decide
      (Dispatch
         {
           at = p;
           window = w.limit;
           cases = List.length gates;
           conditions = List.map (fun (c, _, _, _) -> c) gates;
           choice = choice tree;
           join = (if copy then Copied else Joined);
           hoisted = hoisted gates tree;
         });
    let j = w.fresh "j" in
    let finish =
      if copy then fun ~fired w' p ->
        let w' = bind_absent w' ~exported indexed ~fired in
        k { w' with known = 0; tail = w.tail; copies = w.copies } p
      else define_join w ~j ~exported indexed gates k
    in
    let case w i =
      let copies = if copy then w.copies * leaves else 1 in
      dispatch_case w ~copy ~copies (List.nth gates i) p
        (finish ~fired:(Some i))
    in
    List.iter
      (fun (i, _) ->
        if case_shared i then begin
          flush w;
          pf w "let[@local] c%d_%s () =@\n" i j;
          scoped w (fun () -> case { w with depth = w.depth + 1 } i);
          pf w "in@\n"
        end)
      indexed;
    pp_tree w ~j ~shared tree ~leaf:(fun w -> function
      | None -> finish ~fired:None w p
      | Some i -> if case_shared i then pf w "c%d_%s ()@\n" i j else case w i)

(* The case [gate] of a dispatch, then [finish]: a function of its own when
   the branch copies the code after the dispatch. *)
and dispatch_case w ~copy ~copies (cond, (present : output), _, body) p finish =
  let go w =
    walk
      {
        (refine w [ cond ]) with
        tail = true;
        copies;
        pinned = w.pinned || not copy;
        section = case_label present;
      }
      body p
      (fun w' p ->
        if is_slot w.m present.id then
          pf w' "%s@\n" (slot_assign w.m.num ~is_bool:true present.id "true");
        finish w' p)
  in
  if copy then cut w ~label:(case_label present) go else go w

(* The state of a walk of a record at [base], in a window that ends at
   [limit] and is known to hold [known] bytes. *)
let initial ?cuts ?(scope = []) ~m ~ppf ~ranges ~base ~limit ~known () =
  let n = ref 0 in
  let fresh s =
    incr n;
    Fmt.str "%s%d" s !n
  in
  {
    m;
    ppf;
    fresh;
    ranges = Smap.add limit (0, max_int) ranges;
    facts = no_facts;
    views = [];
    words = [];
    raws = [];
    defs = ref [];
    deferred = ref [];
    bounded = [];
    sums = [];
    ints = Sset.singleton limit;
    base;
    disp = 0;
    limit;
    known;
    tail = true;
    copies = 1;
    cuts;
    fn = { chars = 0; decisions = 0 };
    depth = 0;
    scope;
    settled = [];
    pinned = false;
    section = "";
    held = [];
  }

let start ?cuts ?scope ?first ?name ~m ~ppf ~ranges ~base ~limit ~known nodes k
    =
  Option.iter
    (fun name -> m.decide (Walk { name; values = values m.num; known }))
    name;
  let w = initial ?cuts ?scope ~m ~ppf ~ranges ~base ~limit ~known () in
  let p = { var = None; at = 0 } in
  match first with
  | Some label -> cut w ~label (fun w -> walk w nodes p k)
  | None -> walk w nodes p k

(* The variables a walk binds: those it reads, those it hands out and, for a
   cold walk, each checked field, whose value its error carries. *)
let live ?(cold = false) (plan : plan) ~outputs =
  Sset.of_list
    (references plan.nodes @ outputs
    @ List.filter_map
        (fun f -> if cold && f.checks <> [] then Some f.id else None)
        (fields_of plan.nodes))

(* An expression read outside a walk, over variables the caller binds. *)
let outside m ranges =
  initial ~m ~ppf:Format.str_formatter ~ranges ~base:"" ~limit:"" ~known:0 ()

let expr_text m ~ranges e = expr (outside m ranges) e
let wide_text m ~ranges e = wide (outside m ranges) e
