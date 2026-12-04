open Wire.Private
open Layout
module T = Types
module Smap = Map.Make (String)
module Sset = Set.Make (String)

exception Unsupported of string

let fail_unsupported fmt = Fmt.kstr (fun s -> raise (Unsupported s)) fmt

(* One past the longest [bytes]: no offset or size reaches it. *)
let beyond = Sys.max_string_length + 1

(* {1 Extents}

   An extent is a constant offset or size of the codec. Extents are added
   with saturating arithmetic (Rust's [saturating_add]), capped at [beyond],
   one past the longest [bytes]. Their sums never wrap, and a bound check
   against [beyond] always fails. *)

let extent a b =
  if a < 0 || b < 0 then invalid_arg "Plan.extent: a negative extent"
  else if a >= beyond || b >= beyond || a > beyond - b then beyond
  else a + b

(* {1 Ranges}

   The values an integer expression may take, from the ranges of the
   variables it reads. An expression whose values all fit the native int is
   written as plain arithmetic; one that can leave it is computed on 64 bits,
   unsigned, as 3D computes it at the type that holds it ([past_native]). *)

let full = (min_int, max_int)

(* A field of 64 bits holds values no [int] does: its range is [full], which
   no other variable of a plan has, and nothing narrows it. An expression
   that reads one is computed on 64 bits ([past_native]). *)
let store_range = function
  | Int { width; signed = true; _ } ->
      let n = 1 lsl (width - 1) in
      (-n, n - 1)
  | Int { width; _ } | Bits { width; _ } -> (0, (1 lsl width) - 1)
  | Num { bytes; _ } when bytes < 8 -> (0, (1 lsl (8 * bytes)) - 1)
  | Num _ | Bytes _ -> full

(* Whether [v] holds a field of 64 bits. *)
let holds_word ranges v = Smap.find_opt v ranges = Some full

let corners op (lo, hi) (lo', hi') =
  let apply a b =
    match op a b with
    | v -> Some v
    | exception exn when Types.is_parse_error exn -> None
  in
  let ends = [ apply lo lo'; apply lo hi'; apply hi lo'; apply hi hi' ] in
  if List.mem None ends then None
  else
    let ends = List.filter_map Fun.id ends in
    Some (List.fold_left min max_int ends, List.fold_left max min_int ends)

let rec bits n = if n = 0 then 0 else 1 + bits (n lsr 1)

let rec range ranges (e : int T.expr) =
  let r = range ranges in
  let arith op a b = Option.value ~default:full (corners op (r a) (r b)) in
  match e with
  | T.Int n -> (n, n)
  | T.Ref (T.I, v) -> Option.value ~default:full (Smap.find_opt v ranges)
  | T.Add (a, b) -> arith T.checked_add a b
  | T.Sub (a, b) -> arith T.checked_sub a b
  | T.Mul (a, b) -> arith T.checked_mul a b
  | T.Div (a, b) -> (
      (* A divisor that can be zero gives 0, as the code computes it. *)
      match (r a, r b) with
      | (lo, hi), (lo', hi') when lo >= 0 && lo' > 0 -> (lo / hi', hi / lo')
      | (lo, hi), (lo', _) when lo >= 0 && lo' >= 0 -> (0, hi)
      | _ -> full)
  | T.Mod (a, b) -> (
      match (r a, r b) with
      | (lo, hi), (lo', hi') when lo >= 0 && lo' > 0 -> (0, min hi (hi' - 1))
      | (lo, hi), (lo', _) when lo >= 0 && lo' >= 0 -> (0, hi)
      | _ -> full)
  | T.Land (a, b) -> (
      match (r a, r b) with
      | (lo, hi), (lo', hi') when lo >= 0 && lo' >= 0 -> (0, min hi hi')
      | (lo, hi), _ when lo >= 0 -> (0, hi)
      | _, (lo, hi) when lo >= 0 -> (0, hi)
      | _ -> full)
  | T.Lor (a, b) | T.Lxor (a, b) -> (
      match (r a, r b) with
      | (lo, hi), (lo', hi') when lo >= 0 && lo' >= 0 ->
          let n = bits (max hi hi') in
          if n >= Sys.int_size - 1 then (0, max_int) else (0, (1 lsl n) - 1)
      | _ -> full)
  | T.Lnot a ->
      let lo, hi = r a in
      (lnot hi, lnot lo)
  | T.Lsl (a, T.Int n) when n >= 0 && n < Sys.int_size - 1 ->
      let lo, hi = r a in
      if lo >= 0 && hi <= max_int asr n then (lo lsl n, hi lsl n) else full
  | T.Lsr (a, T.Int 0) -> r a
  | T.Lsr (a, T.Int n) when n > 0 && n < Sys.int_size ->
      let lo, hi = r a in
      if lo >= 0 then (lo lsr n, hi lsr n) else (0, max_int lsr (n - 1))
  | T.Cast (`U8, _) -> (0, 0xff)
  | T.Cast (`U16, _) -> (0, 0xffff)
  | T.Cast (`U32, _) -> (0, (1 lsl 32) - 1)
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (_, a, b) ->
      let lo, hi = r a and lo', hi' = r b in
      (min lo lo', max hi hi')
  | _ -> full

(* Whether [op a b] cannot overflow the native int, so is written as plain
   arithmetic. *)
let fits ranges op a b =
  Option.is_some (corners op (range ranges a) (range ranges b))

(* Whether [e] or a subexpression can take a value past the native int, or
   shifts by its width or more. *)
let rec past_native ranges (e : int T.expr) =
  let p = past_native ranges in
  let shift (b : int T.expr) = snd (range ranges b) in
  match e with
  | T.Add (a, b) -> (not (fits ranges T.checked_add a b)) || p a || p b
  | T.Sub (a, b) -> (not (fits ranges T.checked_sub a b)) || p a || p b
  | T.Mul (a, b) -> (not (fits ranges T.checked_mul a b)) || p a || p b
  | T.Div (a, b) | T.Mod (a, b) -> p a || p b
  | T.Lsl (a, b) ->
      let k = shift b and lo, hi = range ranges a in
      k < 0
      || k >= Sys.int_size - 1
      || lo < 0
      || hi > max_int asr k
      || p a || p b
  | T.Lsr (a, b) -> shift b >= Sys.int_size || p a || p b
  | T.Land (a, b) | T.Lor (a, b) | T.Lxor (a, b) -> p a || p b
  | T.Lnot a | T.Cast (_, a) -> p a
  | T.If_then_else (_, a, b) -> p a || p b
  | T.Ref (T.I, v) -> holds_word ranges v
  | _ -> false

(* [e] as an [int] expression when it is one. *)
let as_int : type a. a T.expr -> int T.expr option = function
  | T.Int _ as e -> Some e
  | T.Ref (T.I, _) as e -> Some e
  | T.Add _ as e -> Some e
  | T.Sub _ as e -> Some e
  | T.Mul _ as e -> Some e
  | T.Div _ as e -> Some e
  | T.Mod _ as e -> Some e
  | T.Land _ as e -> Some e
  | T.Lor _ as e -> Some e
  | T.Lxor _ as e -> Some e
  | T.Lnot _ as e -> Some e
  | T.Lsl _ as e -> Some e
  | T.Lsr _ as e -> Some e
  | T.Cast _ as e -> Some e
  | T.If_then_else _ as e -> Some e
  | _ -> None

(* [e] as an expression over the 64 bits of a field when it is one. *)
let as_int64 : type a. a T.expr -> int64 T.expr option = function
  | T.Int64 _ as e -> Some e
  | T.Ref (T.I64, _) as e -> Some e
  | T.Land64 _ as e -> Some e
  | T.Lsr64 _ as e -> Some e
  | _ -> None

(* Whether the integer [e] reads a field of 64 bits, so that the codec
   computes it on 64 bits ([Expr_compiler.wide_of]). *)
let rec reads_word ranges (e : int T.expr) =
  let r = reads_word ranges in
  match e with
  | T.Ref (T.I, v) -> holds_word ranges v
  | T.Add (a, b) | T.Sub (a, b) | T.Mul (a, b) -> r a || r b
  | T.Div (a, b) | T.Mod (a, b) -> r a || r b
  | T.Land (a, b) | T.Lor (a, b) | T.Lxor (a, b) -> r a || r b
  | T.Lsl (a, b) | T.Lsr (a, b) -> r a || r b
  | T.Lnot a | T.Cast (_, a) -> r a
  | T.If_then_else (_, a, b) -> r a || r b
  | _ -> false

(* {1 Facts}

   What a branch has established about the variables, which hold immutable
   values: the truth of the predicates tested on the way, and the integers an
   equality fixed. A fact holds only on the branch that established it. *)

type facts = { truths : (string * bool) list; integers : (string * int) list }

let no_facts = { truths = []; integers = [] }

(* A predicate's identity: its text, over the plan's variables. *)
let rec key : type a. a T.expr -> string =
 fun e ->
  let op o a b = Fmt.str "(%s %s %s)" (key a) o (key b) in
  match e with
  | T.Int n -> string_of_int n
  | T.Bool b -> string_of_bool b
  | T.Ref (T.I, v) -> v
  | T.Int64 n -> Fmt.str "%LdL" n
  | T.Ref (T.I64, v) -> Fmt.str "(i64 %s)" v
  | T.Land64 (a, b) -> op "land64" a b
  | T.Lsr64 (a, b) -> op "lsr64" a b
  | T.Add (a, b) -> op "+" a b
  | T.Sub (a, b) -> op "-" a b
  | T.Mul (a, b) -> op "*" a b
  | T.Div (a, b) -> op "/" a b
  | T.Mod (a, b) -> op "mod" a b
  | T.Land (a, b) -> op "land" a b
  | T.Lor (a, b) -> op "lor" a b
  | T.Lxor (a, b) -> op "lxor" a b
  | T.Lsl (a, b) -> op "lsl" a b
  | T.Lsr (a, b) -> op "lsr" a b
  | T.Lnot a -> Fmt.str "(lnot %s)" (key a)
  | T.Eq (a, b) -> op "=" a b
  | T.Ne (a, b) -> op "<>" a b
  | T.Lt (a, b) -> op "<" a b
  | T.Le (a, b) -> op "<=" a b
  | T.Gt (a, b) -> op ">" a b
  | T.Ge (a, b) -> op ">=" a b
  | T.And (a, b) -> op "&&" a b
  | T.Or (a, b) -> op "||" a b
  | T.Not a -> Fmt.str "(not %s)" (key a)
  | T.Cast (`U8, a) -> Fmt.str "(u8 %s)" (key a)
  | T.Cast (`U16, a) -> Fmt.str "(u16 %s)" (key a)
  | T.Cast (`U32, a) -> Fmt.str "(u32 %s)" (key a)
  | T.Cast (`U64, a) -> Fmt.str "(u64 %s)" (key a)
  | T.If_then_else (c, a, b) ->
      Fmt.str "(if %s then %s else %s)" (key c) (key a) (key b)
  | _ -> fail_unsupported "expression %a" T.pp_expr e

let rec assume facts (e : bool T.expr) truth =
  let facts = { facts with truths = (key e, truth) :: facts.truths } in
  match (e, truth) with
  | T.Not a, b -> assume facts a (not b)
  | T.And (a, b), true | T.Or (a, b), false ->
      assume (assume facts a truth) b truth
  | T.Eq (T.Ref (T.I, n), T.Int v), true
  | T.Eq (T.Int v, T.Ref (T.I, n)), true
  | T.Ne (T.Ref (T.I, n), T.Int v), false
  | T.Ne (T.Int v, T.Ref (T.I, n)), false ->
      { facts with integers = (n, v) :: facts.integers }
  | _ -> facts

(* [e] with what [facts] decides folded away. The code evaluates what is left
   from left to right, as the codec does. *)
let rec simplify facts (e : bool T.expr) : bool T.expr =
  match List.assoc_opt (key e) facts.truths with
  | Some b -> T.Bool b
  | None -> (
      let each = simplify facts in
      match e with
      | T.Not a -> (
          match each a with T.Bool b -> T.Bool (not b) | a -> T.Not a)
      | T.And (a, b) -> (
          match (each a, each b) with
          | T.Bool false, _ -> T.Bool false
          | _, T.Bool false -> T.Bool false
          | T.Bool true, b -> b
          | a, T.Bool true -> a
          | a, b -> T.And (a, b))
      | T.Or (a, b) -> (
          match (each a, each b) with
          | T.Bool true, _ -> T.Bool true
          | _, T.Bool true -> T.Bool true
          | T.Bool false, b -> b
          | a, T.Bool false -> a
          | a, b -> T.Or (a, b))
      | T.Eq (T.Ref (T.I, n), T.Int v) | T.Eq (T.Int v, T.Ref (T.I, n)) -> (
          match List.assoc_opt n facts.integers with
          | Some x -> T.Bool (x = v)
          | None -> e)
      | T.Ne (T.Ref (T.I, n), T.Int v) | T.Ne (T.Int v, T.Ref (T.I, n)) -> (
          match List.assoc_opt n facts.integers with
          | Some x -> T.Bool (x <> v)
          | None -> e)
      | _ -> e)

(* [e] with the integers [facts] fixed written in, the comparisons of two
   constants and the conditionals on a constant decided, then simplified. No
   arithmetic is folded, so the code computes what is left as before. *)
let specialise facts (e : bool T.expr) =
  let env =
    List.map (fun (n, v) -> (n, (T.Int v : int T.expr))) facts.integers
  in
  let compare : type a.
      (int -> int -> bool) ->
      (a T.expr -> a T.expr -> bool T.expr) ->
      a T.expr ->
      a T.expr ->
      bool T.expr =
   fun op mk a b ->
    match (as_int a, as_int b) with
    | Some (T.Int x), Some (T.Int y) -> T.Bool (op x y)
    | _ -> mk a b
  in
  let rec fold : type a. a T.expr -> a T.expr = function
    | T.If_then_else (c, a, b) -> (
        match fold c with
        | T.Bool true -> fold a
        | T.Bool false -> fold b
        | c -> T.If_then_else (c, fold a, fold b))
    | T.Eq (a, b) -> compare ( = ) (fun a b -> T.Eq (a, b)) (fold a) (fold b)
    | T.Ne (a, b) -> compare ( <> ) (fun a b -> T.Ne (a, b)) (fold a) (fold b)
    | T.Lt (a, b) -> compare ( < ) (fun a b -> T.Lt (a, b)) (fold a) (fold b)
    | T.Le (a, b) -> compare ( <= ) (fun a b -> T.Le (a, b)) (fold a) (fold b)
    | T.Gt (a, b) -> compare ( > ) (fun a b -> T.Gt (a, b)) (fold a) (fold b)
    | T.Ge (a, b) -> compare ( >= ) (fun a b -> T.Ge (a, b)) (fold a) (fold b)
    | T.And (a, b) -> T.And (fold a, fold b)
    | T.Or (a, b) -> T.Or (fold a, fold b)
    | T.Not a -> T.Not (fold a)
    | e -> e
  in
  simplify facts (fold (T.subst_expr env e))

(* The ranges and facts passed checks establish, for the code after them. *)
let refined ranges facts conditions =
  let restrict ranges n lower upper =
    match Smap.find_opt n ranges with
    | None -> ranges
    | Some r when r = full -> ranges
    | Some (lo, hi) -> Smap.add n (max lo lower, min hi upper) ranges
  in
  let rec go ranges : bool T.expr -> _ = function
    | T.And (a, b) -> go (go ranges a) b
    | T.Ge (T.Ref (T.I, n), T.Int v) | T.Le (T.Int v, T.Ref (T.I, n)) ->
        restrict ranges n v max_int
    | T.Le (T.Ref (T.I, n), T.Int v) | T.Ge (T.Int v, T.Ref (T.I, n)) ->
        restrict ranges n min_int v
    | T.Eq (T.Ref (T.I, n), T.Int v) | T.Eq (T.Int v, T.Ref (T.I, n)) ->
        restrict ranges n v v
    | _ -> ranges
  in
  ( List.fold_left go ranges conditions,
    List.fold_left (fun f e -> assume f e true) facts conditions )

(* Whether [e] is known not to be negative. *)
let nonnegative_in ranges facts (e : int T.expr) =
  let known e =
    match simplify facts e with T.Bool true -> true | _ -> false
  in
  fst (range ranges e) >= 0
  ||
  match e with
  | T.Sub (a, b) ->
      known (T.Ge (a, b))
      || known (T.Le (b, a))
      || known (T.Gt (a, b))
      || known (T.Lt (b, a))
  | _ -> false

(* {1 Sums}

   An integer expression in linear form: a constant plus terms, each a
   coefficient times an expression that is not a sum, a difference or a
   literal. Two offsets that share a term compare without it. *)

type sum = { terms : (string * (int * int T.expr)) list; const : int }

let sum_int n = { terms = []; const = n }

let sum_offset s =
  match s.terms with [ (_, (1, e)) ] -> Some (e, s.const) | _ -> None

let sum_atom e = { terms = [ (key e, (1, e)) ]; const = 0 }

(* [None] when a coefficient or the constant overflows. Both are computed
   inside the [match], so its handler catches the overflow. *)
let sum_add a b =
  match
    let const = T.checked_add a.const b.const in
    let terms =
      List.fold_left
        (fun terms (k, (c, e)) ->
          match List.assoc_opt k terms with
          | None -> terms @ [ (k, (c, e)) ]
          | Some (c', _) ->
              let c = T.checked_add c c' in
              if c = 0 then List.remove_assoc k terms
              else
                List.map
                  (fun (k', t) -> if k' = k then (k, (c, e)) else (k', t))
                  terms)
        a.terms b.terms
    in
    { terms; const }
  with
  | s -> Some s
  | exception exn when Types.is_parse_error exn -> None

let sum_neg s =
  match
    {
      terms = List.map (fun (k, (c, e)) -> (k, (T.checked_sub 0 c, e))) s.terms;
      const = T.checked_sub 0 s.const;
    }
  with
  | s -> Some s
  | exception exn when Types.is_parse_error exn -> None

let sum_sub a b = Option.bind (sum_neg b) (sum_add a)

let rec sum_of (e : int T.expr) =
  match e with
  | T.Int n -> Some (sum_int n)
  | T.Add (a, b) -> (
      match (sum_of a, sum_of b) with
      | Some a, Some b -> sum_add a b
      | _ -> None)
  | T.Sub (a, b) -> (
      match (sum_of a, sum_of b) with
      | Some a, Some b -> sum_sub a b
      | _ -> None)
  | e -> Some (sum_atom e)

(* The number of terms of [s], counting a constant that is not zero. *)
let sum_size s = List.length s.terms + if s.const = 0 then 0 else 1

(* [d >= 0] as [not (lhs > rhs)], with every coefficient positive. The
   constant is subtracted on one side and never added, so a side that holds a
   window's length cannot overflow. [None] when negating a coefficient
   overflows. *)
let sum_fails d =
  match
    let int n : int T.expr = T.Int n in
    let side terms =
      List.fold_left
        (fun acc (c, e) ->
          let t = if c = 1 then e else T.Mul (int c, e) in
          match acc with None -> Some t | Some a -> Some (T.Add (a, t)))
        None terms
    in
    let pos, neg =
      List.partition (fun (c, _) -> c > 0) (List.map snd d.terms)
    in
    let neg = List.map (fun (c, e) -> (T.checked_sub 0 c, e)) neg in
    let minus side n =
      match side with
      | None -> int (T.checked_sub 0 n)
      | Some s -> if n = 0 then s else T.Sub (s, int n)
    in
    let lhs = side neg and rhs = side pos in
    if d.const >= 0 then (minus lhs d.const, Option.value rhs ~default:(int 0))
    else (Option.value lhs ~default:(int 0), minus rhs (T.checked_sub 0 d.const))
  with
  | sides -> Some sides
  | exception exn when Types.is_parse_error exn -> None
