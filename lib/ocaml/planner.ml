open Wire.Private
open Layout
module T = Types
module Smap = Map.Make (String)
module Sset = Set.Make (String)

exception Unsupported of string

let fail_unsupported fmt = Fmt.kstr (fun s -> raise (Unsupported s)) fmt

type target = [ `OCaml | `OxCaml ]
type typ = Typ : 'a Wire.typ -> typ

(* The OCaml path of each map a caller names, found by the map value itself. *)
type maps = { find : 'a. 'a T.typ -> string option }

let no_maps = { find = (fun _ -> None) }

let maps_of named =
  {
    find =
      (fun typ ->
        List.find_map
          (fun (path, Typ t) ->
            let id = Gen.map_id typ in
            if Option.is_some id && Gen.map_id t = id then Some path else None)
          named);
  }

(* A field's label: lower-cased, made an identifier, and escaped when a
   keyword of OCaml or of OxCaml, whatever the target, so the code written for
   the default target compiles on an OxCaml compiler too. *)
let label name = Names.ocaml_label name
let pp_list = Fmt.(list ~sep:(any " ") string)

(* The generated code is compiled for its target, whose [int] may have 31 bits
   (wasm_of_ocaml) or 32 (js_of_ocaml), so no literal it holds needs more than
   31 bits: a wider integer is written through [int64], and the mask of 32 bits
   is [mask32], bound by the module. *)
let max31 = (1 lsl 30) - 1
let narrow (lo, hi) = lo >= -max31 - 1 && hi <= max31

let int_lit n =
  if n > max31 || n < -max31 - 1 then
    Fmt.str "(Int64.to_int %LdL)" (Int64.of_int n)
  else if n < 0 then Fmt.str "(%d)" n
  else string_of_int n

(* The mask of the [width] low bits, [width] at most 32. *)
let mask width =
  if width <= 30 then Fmt.str "0x%x" ((1 lsl width) - 1)
  else Fmt.str "(mask32 lsr %d)" (32 - width)

(* {1 The plan}

   A codec is read as a list of nodes, in the order the codec checks them. A
   [Prefix] is a run of fields at constant offsets, checked to fit with one
   bound check; a [Span] skips the number of bytes an expression gives; a
   [Gate] runs its nodes when its condition holds, as an optional field does; a
   [Region] runs its nodes in a sized window of their own, as a field with a
   size does; a [Test] is a where clause; a [Tail] takes the rest of the
   window, or its bytes up to the first that is zero; [Elems] are the
   elements of an array or a repeat, each the same nodes. Expressions refer to
   the variables the fields are bound to, unique across the plan, so a nested
   codec's field never stands for an outer field of the same name. *)

(* What a failed check raises, as the codec does: a violated constraint
   (carrying the field's value), a value no case of a closed enum has, an
   index past the cases of a lookup, or the record's where clause, which
   {!where_placed} makes a check of the last field it reads. *)
type kind = Constraint | Enum of int list | Tag | Where
type check = { cond : bool T.expr; kind : kind }

type output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : num option;
}

(* A field of a prefix: its variable, its codec name and the OCaml label its
   functions derive from, its offset in the prefix (for a bitfield, its
   word's), how it is stored, its checks in the order the codec runs them,
   the closed enum the encoder checks it against, the map it goes through,
   whether it is a [bit], whose value is [true] where its plain value is not
   zero, the plain value it takes where it is absent, the default of an
   optional field with one, the condition that chooses between its value and
   that default, with the presence the walks compute for it, where the record
   decides it, and, for a named scalar, the output it is. *)
type field = {
  id : string;
  name : string;
  label : string;
  offset : int;
  store : store;
  checks : check list;
  enum : (string * int list) option;
  map : string option;
  bit : bool;
  default : int64 option;
  chosen : (bool T.expr * output) option;
  output : output option;
}

(* The bytes a field takes of what its window has left: all of them, all of
   them when each is zero, those up to the first that is zero, that one
   included, or all of them when each passes a condition over the variable
   that holds it. *)
type tail = All | Zeros | Nul | Each of string * bool T.expr

(* A record held by a field, kept as a span of its size where a plan keeps
   records apart: [var] stands for that size. *)
type sub = {
  var : string;
  path : string list option;
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}

type node =
  | Prefix of field list * int
  | Span of int T.expr
  | Gate of bool T.expr * output * output list * node list
  | Region of int T.expr * bool * node list
  | Test of bool T.expr
  | Tail of tail * string
  | Elems of elems
  | Act of act

(* The elements of an array or a repeat: [size] bytes of elements of [stride]
   bytes each. An element is [body], its fields at offsets from its start and
   its where clauses, and, in a plan that keeps records apart, the record it
   is. *)
and elems = {
  size : int T.expr;
  stride : int;
  body : node list;
  elem : sub option;
}

(* The action of the field [field], run once the field is checked: [back]
   bytes from the field's start to the end of the prefix it ends, the output
   parameters it binds, and its statements, over the plan's variables. An
   output parameter and a local of the action are variables that a statement
   binds again, so the code shadows them; a local is read in the action
   only. *)
and act = { field : field; back : int; sets : string list; body : stmt list }

(* A statement of an action: [Bind] binds a variable again, [Return] ends the
   action, which fails where its condition does not hold, [Abort] fails it,
   and [Cond] runs one of two lists of statements, then those after it. *)
and stmt =
  | Bind of string * int T.expr
  | Return of bool T.expr
  | Abort
  | Cond of bool T.expr * stmt list * stmt list

(* A casetype or a union: one gate per case, mutually exclusive, the first
   gate of the case [tag] selects (the default where [tag] is [None]) at the
   position of the body. [on] is the tag's value, over the plan's variables;
   [own] the tag field a casetype reads just before its body, a union reading
   [on] from earlier fields. *)
type arm = {
  ctor : string;
  tag : int option;
  presence : output;
  span : bool option;
}

type switch = {
  path : string list option;
  on : int T.expr;
  tag : field;
  own : bool;
  arms : arm list;
}

type plan = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
}

(* {2 Ranges}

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

(* Whether [e] holds a value, or shifts by an amount, that only an [int] of 63
   bits gets right. *)
let rec wide_expr : type a. (int * int) Smap.t -> a T.expr -> bool =
 fun ranges e ->
  let w : type b. b T.expr -> bool = fun x -> wide_expr ranges x in
  let int (x : int T.expr) = not (narrow (range ranges x)) in
  let shift (s : int T.expr) =
    match s with T.Int n -> n < 0 || n > 30 | _ -> true
  in
  match e with
  | T.Int n -> not (narrow (n, n))
  | T.Bool _ -> false
  | T.Ref (T.I, _) -> int e
  | T.Add (a, b) -> int e || w a || w b
  | T.Sub (a, b) -> int e || w a || w b
  | T.Mul (a, b) -> int e || w a || w b
  | T.Div (a, b) -> int e || w a || w b
  | T.Mod (a, b) -> int e || w a || w b
  | T.Land (a, b) -> int e || w a || w b
  | T.Lor (a, b) -> int e || w a || w b
  | T.Lxor (a, b) -> int e || w a || w b
  | T.Lnot a -> int e || w a
  | T.Lsl (a, b) -> shift b || int e || w a
  | T.Lsr (a, b) -> shift b || int e || w a
  | T.Eq (a, b) -> w a || w b
  | T.Ne (a, b) -> w a || w b
  | T.Lt (a, b) -> w a || w b
  | T.Le (a, b) -> w a || w b
  | T.Gt (a, b) -> w a || w b
  | T.Ge (a, b) -> w a || w b
  | T.And (a, b) -> w a || w b
  | T.Or (a, b) -> w a || w b
  | T.Not a -> w a
  | T.Cast ((`U8 | `U16), a) -> w a
  | T.Cast ((`U32 | `U64), a) -> int e || w a
  | T.If_then_else (c, a, b) -> w c || w a || w b
  | _ -> false

(* The expressions the generated code can write, once {!resolved}. The codec
   refuses a divisor that can be zero where its checks run in order, and the
   code divides by zero nowhere: a division or a remainder whose divisor is
   zero, which only bytes changed after their check give, is 0. *)
let rec supported : type a. a T.expr -> unit =
 fun e ->
  let both : type b. b T.expr -> b T.expr -> unit =
   fun a b ->
    supported a;
    supported b
  in
  match e with
  | T.Int _ | T.Bool _ | T.Ref (T.I, _) -> ()
  | T.Int64 _ | T.Ref (T.I64, _) -> ()
  | T.Land64 (a, b) -> both a b
  | T.Lsr64 (a, T.Int n) when n >= 0 && n < 64 -> supported a
  | T.Add (a, b) | T.Sub (a, b) | T.Mul (a, b) -> both a b
  | T.Div (a, b) | T.Mod (a, b) -> both a b
  | T.Land (a, b) | T.Lor (a, b) | T.Lxor (a, b) -> both a b
  | T.Lsl (a, b) | T.Lsr (a, b) -> both a b
  | T.Lnot a -> supported a
  | T.Eq (a, b) -> both a b
  | T.Ne (a, b) -> both a b
  | T.Lt (a, b) -> both a b
  | T.Le (a, b) -> both a b
  | T.Gt (a, b) -> both a b
  | T.Ge (a, b) -> both a b
  | T.And (a, b) | T.Or (a, b) -> both a b
  | T.Not a -> supported a
  | T.Cast (_, a) -> supported a
  | T.If_then_else (c, a, b) ->
      supported c;
      both a b
  | _ -> fail_unsupported "expression %a" T.pp_expr e

(* {2 Building the plan} *)

(* A field's store, and the conditions its type adds on its value, which a
   field's own constraint refers to by the field's name: the outermost first,
   as the codec checks them. *)
let rec classify : type a.
    a T.typ -> store * (string -> (bool T.expr * kind) list) =
 fun typ ->
  let none _ = [] in
  match typ with
  | T.Where { cond; inner } ->
      let s, t = classify inner in
      (s, fun self -> (cond, Constraint) :: t self)
  | T.Enum
      {
        cases;
        base = T.Map { inner; index_bound; kind = T.Functions; _ };
        closed;
        _;
      } ->
      (* An enum of the values of a map ~maps does not name, a lookup's: read
         as its value on the wire, which the map bounds and the enum's cases
         name, as the codec checks them. *)
      let s, t = classify inner in
      let bound self =
        match index_bound with
        | Some n -> [ (T.(Lt (Ref (I, self), Int n)), Tag) ]
        | None -> []
      in
      let member self =
        if not closed then []
        else
          let eqs =
            List.map (fun (_, v) -> T.(Eq (Ref (I, self), Int v))) cases
          in
          match eqs with
          | [] -> [ ((T.Bool false : bool T.expr), Enum []) ]
          | e :: rest ->
              [
                ( List.fold_left (fun a e -> T.Or (a, e)) e rest,
                  Enum (List.map snd cases) );
              ]
      in
      (s, fun self -> t self @ bound self @ member self)
  | T.Enum { cases; base; closed = true; _ } ->
      let s, t = classify base in
      let member self =
        List.fold_left
          (fun acc (_, v) ->
            let eq = T.(Eq (Ref (I, self), Int v)) in
            match acc with None -> Some eq | Some a -> Some T.(Or (a, eq)))
          None cases
        |> Option.value ~default:(T.Bool false : bool T.expr)
      in
      let valid = List.map snd cases in
      (s, fun self -> (member self, Enum valid) :: t self)
  | T.Enum { base; closed = false; _ } -> classify base
  | T.Map _ -> fail_unsupported "a map inside its type"
  | typ -> (
      match leaf typ with
      | Some s -> (s, none)
      | None -> fail_unsupported "its type, %a" T.pp_typ typ)

let rec enum_of : type a. a T.typ -> (string * int list) option = function
  | T.Enum { name; cases; closed = true; _ } -> Some (name, List.map snd cases)
  | T.Where { inner; _ } -> enum_of inner
  | T.Map { inner; _ } -> enum_of inner
  | _ -> None

(* A type read at a constant offset, in a prefix. *)
let rec is_leaf : type a. a T.typ -> bool = function
  | T.Bits _ -> true
  | T.Byte_slice { size = T.Int n } -> n >= 0
  | T.Where { inner; _ } -> is_leaf inner
  | T.Enum { base; _ } -> is_leaf base
  | T.Map { inner; _ } -> is_leaf inner
  | t -> Option.is_some (leaf t)

(* One past the longest [bytes]: no offset or size reaches it. *)
let beyond = Sys.max_string_length + 1

type st = {
  maps : maps;
  mutable count : int;
  mutable outs : output list;
  mutable ranges : (int * int) Smap.t;
  mutable subs : sub list option;
  mutable spans : (string list * node) list;
  mutable this : int;
  mutable switches : switch list;
  mutable params : (string * string) list;
  mutable inputs : field list;
  mutable results : field list;
  mutable rooted : bool;
}

let fresh st prefix name =
  st.count <- st.count + 1;
  Fmt.str "%s%d_%s" prefix st.count name

(* An output's name is its path, its labels joined by ['_']. A field under an
   anonymous one has no path: it is checked, but not handed out. *)
let output st path ~id ~is_bool store =
  let name = String.concat "_" (Option.value ~default:[] path) in
  let wire_width, signed =
    match store with
    | None -> (1, false)
    | Some (Int { width; signed; _ }) -> (width, signed)
    | Some (Bits { width; _ }) -> (width, false)
    | Some (Bytes n) -> (8 * n, false)
    | Some (Num { bytes; kind; _ }) -> (8 * bytes, kind = Sint64)
  in
  let num =
    match store with Some (Num { kind; _ }) -> Some kind | _ -> None
  in
  let o = { id; name; is_bool; wire_width; signed; num } in
  if Option.is_some path then st.outs <- o :: st.outs;
  o

(* The constant 3D gives [sizeof (this)] in the struct [s], as the codec
   computes it: the bytes of its fields before the first one of variable
   size, a bitfield counting its whole word. *)
let sizeof_this (s : T.struct_) =
  let rec typ : type a. _ -> _ -> _ -> a T.typ -> _ =
   fun word off rest t ->
    match t with
    | T.Bits { width; base; bit_order } ->
        let w, _, next = place_bits ~off ~word ~base ~order:bit_order ~width in
        go (Some { w with used = w.used + width }) next rest
    | T.Map { inner; _ } -> typ word off rest inner
    | t -> (
        match T.field_wire_size t with
        | Some n -> go None (off + n) rest
        | None -> off)
  and go word off = function
    | [] -> off
    | T.Field f :: rest -> typ word off rest f.field_typ
  in
  go None 0 s.fields

(* [e] with each [sizeof] as the constant it is, [this] for [sizeof (this)],
   each field read at its 64 bits under the name [rename] gives it and, with
   [param], each parameter as the variable [param] names. *)
let rec resolved : type a.
    ?rename:(string -> string) ->
    ?param:(string -> string) ->
    int ->
    a T.expr ->
    a T.expr =
 fun ?(rename = Fun.id) ?param this e ->
  let r : type b. b T.expr -> b T.expr =
   fun e -> resolved ~rename ?param this e
  in
  match e with
  | T.Ref (T.I64, n) -> T.Ref (T.I64, rename n)
  | T.Sizeof t -> T.Int (Option.value ~default:0 (T.field_wire_size t))
  | T.Sizeof_this -> T.Int this
  | T.Add (a, b) -> T.Add (r a, r b)
  | T.Sub (a, b) -> T.Sub (r a, r b)
  | T.Mul (a, b) -> T.Mul (r a, r b)
  | T.Div (a, b) -> T.Div (r a, r b)
  | T.Mod (a, b) -> T.Mod (r a, r b)
  | T.Land (a, b) -> T.Land (r a, r b)
  | T.Lor (a, b) -> T.Lor (r a, r b)
  | T.Lxor (a, b) -> T.Lxor (r a, r b)
  | T.Lnot a -> T.Lnot (r a)
  | T.Lsl (a, b) -> T.Lsl (r a, r b)
  | T.Lsr (a, b) -> T.Lsr (r a, r b)
  | T.Land64 (a, b) -> T.Land64 (r a, r b)
  | T.Lsr64 (a, b) -> T.Lsr64 (r a, r b)
  | T.Eq (a, b) -> T.Eq (r a, r b)
  | T.Ne (a, b) -> T.Ne (r a, r b)
  | T.Lt (a, b) -> T.Lt (r a, r b)
  | T.Le (a, b) -> T.Le (r a, r b)
  | T.Gt (a, b) -> T.Gt (r a, r b)
  | T.Ge (a, b) -> T.Ge (r a, r b)
  | T.And (a, b) -> T.And (r a, r b)
  | T.Or (a, b) -> T.Or (r a, r b)
  | T.Not a -> T.Not (r a)
  | T.Cast (w, a) -> T.Cast (w, r a)
  | T.If_then_else (c, a, b) -> T.If_then_else (r c, r a, r b)
  | T.Param_ref p -> (
      match param with Some f -> T.Ref (T.I, f p.name) | None -> e)
  | T.Int _ | T.Int64 _ | T.Bool _ | T.Ref (T.I, _) | T.Field_pos -> e
  | T.Previous (first, a) -> T.Previous (r first, r a)

(* [e] over the variables of [env], the scalars bound so far, in the struct
   [st] is reading, and of the parameters of the codec. *)
let bind st env e =
  let rename n =
    match List.assoc_opt n env with
    | Some v -> v
    | None -> fail_unsupported "a reference to %s" n
  in
  let param n =
    match List.assoc_opt n st.params with
    | Some v -> v
    | None -> fail_unsupported "the parameter %s of another record" n
  in
  let e = resolved ~rename st.this e in
  let e = T.subst_expr (List.map (fun (n, v) -> (n, T.Ref (T.I, v))) env) e in
  let e = resolved ~param st.this e in
  supported e;
  List.iter
    (fun r ->
      if
        not
          (List.exists (fun (_, v) -> String.equal v r) env
          || List.exists (fun (_, v) -> String.equal v r) st.params)
      then fail_unsupported "a reference to %s" r)
    (T.collect_refs e);
  e

(* The layout of a field under a map, whose functions take an [int], which
   no number of a carrier of its own is. *)
let mappable ((_, store, _, _, _, _) as placed) =
  match store with
  | Num _ ->
      fail_unsupported
        "a map of a 64-bit integer, a float or a uint, whose functions take no \
         int"
  | Int _ | Bits _ | Bytes _ -> placed

(* How a field of type [typ] is placed at [off], after the bitfield [word]:
   its offset, its store, its refinements of [self], its enum, the word after
   it and its end. *)
let layout : type b. off:int -> word:word option -> self:string -> b T.typ -> _
    =
 fun ~off ~word ~self typ ->
  match typ with
  | T.Bits { width; base; bit_order } ->
      let w, shift, next =
        place_bits ~off ~word ~base ~order:bit_order ~width
      in
      ( w.at,
        Bits { base; shift; width },
        [],
        None,
        Some { w with used = w.used + width },
        next )
  | T.Byte_slice { size = T.Int n } -> (off, Bytes n, [], None, None, off + n)
  | typ ->
      let store, refine = classify typ in
      (off, store, refine self, enum_of typ, None, off + width_bytes store)

(* A map [~maps] names is called by its path. Any other is read as its value
   on the wire, but a [bit], which is [bool]: its functions are the caller's
   code, which no generated module calls. The map's path, whether it is a
   bit, the bound of a lookup and the field's layout. *)
let mapped : type b.
    st -> off:int -> word:word option -> self:string -> b T.typ -> _ =
 fun st ~off ~word ~self typ ->
  match typ with
  | T.Enum { base = T.Map _ as m; _ } when Option.is_some (st.maps.find m) ->
      fail_unsupported "an enum of the values of a map ~maps names"
  | T.Map { inner; index_bound; kind; _ } as m ->
      let path = st.maps.find m in
      let placed = layout ~off ~word ~self inner in
      let _, store, _, _, _, _ = placed in
      let bound =
        match (index_bound, store) with
        | None, _ -> []
        | Some _, Num _ ->
            fail_unsupported
              "a lookup of a 64-bit integer or a uint, whose index no int holds"
        | Some n, _ -> [ (T.(Lt (Ref (I, self), Int n)), Tag) ]
      in
      let bit = match kind with T.Bit -> Option.is_none path | _ -> false in
      let placed = if Option.is_some path then mappable placed else placed in
      (path, bit, bound, placed)
  | typ -> (None, false, [], layout ~off ~word ~self typ)

(* One field of a prefix at [off], its value under its map when it has one,
   and the scope after it: a scalar is bound under its name. *)
let place st ~path ~env ~word ~off ~name ~own typ =
  let lbl =
    match path with Some (_ :: _ as p) -> String.concat "_" p | _ -> "anon"
  in
  let id = fresh st "f" lbl in
  let self = Option.value name ~default:id in
  let map, bit, extra, (offset, store, refine, enum, word, next) =
    mapped st ~off ~word ~self typ
  in
  let scalar = match store with Bytes _ -> false | _ -> true in
  let env = if scalar then (self, id) :: env else env in
  let checks =
    List.map
      (fun (cond, kind) -> { cond = bind st env cond; kind })
      (refine @ extra @ List.map (fun e -> (e, Constraint)) own)
  in
  if (not scalar) && checks <> [] then
    fail_unsupported "a constraint on a byte array";
  if scalar then st.ranges <- Smap.add id (store_range store) st.ranges;
  let output =
    match (name, scalar) with
    | Some _, true -> Some (output st path ~id ~is_bool:false (Some store))
    | _ -> None
  in
  let name = Option.value name ~default:"" in
  ( {
      id;
      name;
      label = lbl;
      offset;
      store;
      checks;
      enum;
      map;
      bit;
      default = None;
      chosen = None;
      output;
    },
    word,
    next,
    env )

(* Whether the presence [p] is the condition that chooses the value of a
   field of [nodes], the presence of a gate that holds nothing. *)
let rec chooses nodes (p : output) =
  List.exists
    (function
      | Prefix (fields, _) ->
          List.exists
            (fun f ->
              match f.chosen with Some (_, q) -> q.id = p.id | None -> false)
            fields
      | Gate (_, _, _, body) | Region (_, _, body) -> chooses body p
      | Span _ | Test _ | Tail _ | Elems _ | Act _ -> false)
    nodes

let defaulted = function
  | [ Prefix ([ { default = Some _; _ } ], _) ] -> true
  | _ -> false

let flush off prefix acc =
  if prefix = [] then acc else acc @ [ Prefix (List.rev prefix, off) ]

(* The node of a field that takes the rest of its window, [kind] saying which
   bytes: the variable of its size, which no window is too short for, and, in
   a plan that keeps records apart, the node by the field's path. *)
let tail st path ~name kind =
  let var = fresh st "t" (Option.fold ~none:"anon" ~some:label name) in
  st.ranges <- Smap.add var (0, beyond) st.ranges;
  let node = Tail (kind, var) in
  (match (st.subs, path) with
  | Some _, Some p -> st.spans <- (p, node) :: st.spans
  | _ -> ());
  node

(* The plain value of [v] of the scalar type [t], as a field of that type
   holds it: the bits of a float, the wire value under a map but a [bit]'s
   0 or 1. *)
let rec plain_of : type a. a T.typ -> a -> int64 option =
 fun t v ->
  match t with
  | T.Uint64 _ -> Some (Wire.UInt64.to_int64 v)
  | T.Int64 _ -> Some v
  | T.Float32 _ ->
      Some (Int64.logand (Int64.of_int32 (Wire.Float32.to_bits v)) 0xFFFF_FFFFL)
  | T.Float64 _ -> Some (Int64.bits_of_float v)
  | T.Where { inner; _ } -> plain_of inner v
  | T.Enum { base; _ } -> plain_of base v
  | T.Map { kind = T.Bit; _ } -> Some (if v then 1L else 0L)
  | T.Map { inner; encode; _ } -> plain_of inner (encode v)
  | t when is_leaf t && T.is_int_representable t ->
      Option.map Int64.of_int (T.int_of t v)
  | _ -> None

(* Whether [nodes] hold bytes that each pass a condition. *)
let rec holds_each nodes =
  List.exists
    (function
      | Tail (Each _, _) -> true
      | Gate (_, _, _, body) | Region (_, _, body) -> holds_each body
      | Prefix _ | Span _ | Test _ | Tail _ | Elems _ | Act _ -> false)
    nodes

(* The disjunction of [conds], [false] when there is none. *)
let any_of (conds : bool T.expr list) : bool T.expr =
  match conds with
  | [] -> T.Bool false
  | c :: rest -> List.fold_left (fun a c -> T.Or (a, c)) c rest

(* The names of the cases of the enum a tag of type [t] is, by value. *)
let rec enum_names : type k. k T.typ -> (int * string) list = function
  | T.Enum { cases; _ } -> List.map (fun (n, v) -> (v, n)) cases
  | T.Where { inner; _ } -> enum_names inner
  | T.Map { inner; _ } -> enum_names inner
  | _ -> []

(* The tag [k] of a case as the plain value of its tag field of type [tag]. *)
let case_tag : type k. k T.typ -> k -> int =
 fun tag k ->
  match plain_of tag k with
  | Some v when Int64.(equal (of_int (to_int v)) v) -> Int64.to_int v
  | _ -> fail_unsupported "a case tag no int holds"

(* The constructor of the case of tag [k], [None] for the default: the
   enum's name for it in [names], or [Case_<k>]. *)
let case_ctor names = function
  | None -> "Default"
  | Some k -> (
      match List.assoc_opt k names with
      | Some n -> String.capitalize_ascii (Names.ocaml_label n)
      | None -> if k < 0 then Fmt.str "Case_m%d" (-k) else Fmt.str "Case_%d" k)

(* [c] made distinct from the constructors [taken], as {!Names.escape}
   escapes a keyword. *)
let rec unique taken c = if List.mem c taken then unique taken (c ^ "_") else c

(* The condition of the case of tag [k] of the tag [on], after the cases of
   the tags [claimed]: the default's is that none of them holds. *)
let case_cond on claimed : int option -> bool T.expr = function
  | Some k -> T.(Eq (on, Int k))
  | None -> (
      match claimed with
      | [] -> T.Bool true
      | _ -> T.Not (any_of (List.map (fun k -> T.(Eq (on, Int k))) claimed)))

(* The parameters of the record a plan starts from, each a variable of the
   plan: an input ranges over its type, and an output, which starts at 0 as
   [Codec.env] sets it, over the values its actions assign. *)
let params st (s : T.struct_) =
  List.iter
    (fun (p : T.param) ->
      let (T.Pack_typ typ) = p.param_typ in
      let store =
        match classify typ with
        | (Int { width; _ } as store), _ when width <= 32 -> store
        | _ | (exception Unsupported _) ->
            fail_unsupported
              "the parameter %s, which is not an integer of at most 32 bits"
              p.param_name
      in
      if
        (not p.mutable_)
        && List.mem (label p.param_name) [ "buf"; "off"; "len"; "r" ]
      then
        fail_unsupported
          "the input parameter %s, whose name the module's functions take for \
           an argument of their own"
          p.param_name;
      let id =
        fresh st (if p.mutable_ then "o" else "i") (label p.param_name)
      in
      st.ranges <-
        Smap.add id (if p.mutable_ then (0, 0) else store_range store) st.ranges;
      st.params <- (p.param_name, id) :: st.params;
      let f =
        {
          id;
          name = p.param_name;
          label = label p.param_name;
          offset = 0;
          store;
          checks = [];
          enum = None;
          map = None;
          bit = false;
          default = None;
          chosen = None;
          output = None;
        }
      in
      if p.mutable_ then st.results <- st.results @ [ f ]
      else st.inputs <- st.inputs @ [ f ])
    s.params

(* The range [v] takes once bound to [e] too. A value computed from an
   output or a local, which an action may bind again, ranges over the native
   int but its least value: that whole range is a field of 64 bits'. *)
let widen_range st ~again v e =
  let r =
    if List.exists (fun x -> List.mem x again) (T.collect_refs e) then
      (min_int + 1, max_int)
    else range st.ranges e
  in
  let lo, hi = Option.value ~default:r (Smap.find_opt v st.ranges) in
  st.ranges <- Smap.add v (min lo (fst r), max hi (snd r)) st.ranges

(* The statements of an action on a field, over the plan's variables: an
   output parameter is its variable, and a local of the action a variable of
   its own, bound to 0 where the action starts, as the codec's slot is.
   [env] is the scope at the field. *)
let action st env (a : T.action) =
  let stmts = match a with T.Success l | T.Act l -> l in
  let rec locals acc = function
    | [] -> acc
    | T.Var (n, _) :: rest ->
        locals (if List.mem_assoc n acc then acc else (n, ()) :: acc) rest
    | T.If (_, t, e) :: rest ->
        locals (locals (locals acc t) (Option.value ~default:[] e)) rest
    | _ :: rest -> locals acc rest
  in
  let locals =
    List.rev_map (fun (n, ()) -> (n, fresh st "l" (label n))) (locals [] stmts)
  in
  List.iter (fun (_, v) -> st.ranges <- Smap.add v (0, 0) st.ranges) locals;
  let env = locals @ env in
  let again =
    List.map snd locals @ List.map (fun (f : field) -> f.id) st.results
  in
  let sets = ref [] in
  let set ?(output = false) v e =
    widen_range st ~again v e;
    if output && not (List.mem v !sets) then sets := v :: !sets;
    Bind (v, e)
  in
  let rec go = function
    | [] -> []
    | T.Assign (p, e) :: rest ->
        let v =
          match List.assoc_opt p.name st.params with
          | Some v -> v
          | None -> fail_unsupported "the parameter %s of another record" p.name
        in
        let e = bind st env e in
        set ~output:true v e :: go rest
    | T.Var (n, e) :: rest ->
        let e = bind st env e in
        set (List.assoc n locals) e :: go rest
    | T.Return c :: rest -> Return (bind st env c) :: go rest
    | T.Abort :: rest -> Abort :: go rest
    | T.If (c, t, e) :: rest ->
        let c = bind st env c in
        let t = go t in
        let e = go (Option.value ~default:[] e) in
        Cond (c, t, e) :: go rest
    | (T.Field_assign _ | T.Extern_call _) :: rest ->
        (* The codec runs neither: they are 3D's own. *)
        go rest
    | T.Field_pos_32 _ :: _ -> fail_unsupported "the position of a field"
  in
  let body = List.map (fun (_, v) -> Bind (v, T.Int 0)) locals @ go stmts in
  (List.rev !sets, body)

let rec record st path (s : T.struct_) =
  if s.params <> [] && st.rooted then
    fail_unsupported
      "a record with parameters inside another, which would need their values";
  st.rooted <- true;
  let outer = st.this in
  st.this <- sizeof_this s;
  let rec go env word off prefix acc = function
    | [] -> (
        let acc = flush off prefix acc in
        match s.where with
        | None -> acc
        | Some e -> acc @ [ Test (bind st env e) ])
    | (T.Field f as fd) :: rest -> (
        let path =
          Option.bind path (fun p ->
              Option.map (fun n -> p @ [ label n ]) f.field_name)
        in
        let step = field_step st path env word off fd in
        match step with
        | `Leaf (fld, word, next, env) ->
            go env word next (fld :: prefix) acc rest
        | `Acted (fld, next, env, act) ->
            (* The action runs once its field is checked, before the next
               field's bytes: the prefix ends with the field. *)
            go env None 0 [] (flush next (fld :: prefix) acc @ [ Act act ]) rest
        | `Nodes nodes -> go env None 0 [] (flush off prefix acc @ nodes) rest)
  in
  let nodes = go [] None 0 [] [] s.fields in
  st.this <- outer;
  nodes

(* A field of a record: a leaf of the prefix, a leaf whose action ends the
   prefix, or the nodes of a composite field. *)
and field_step st path env word off (T.Field f) =
  try
    let own = Option.to_list f.constraint_ in
    if is_leaf f.field_typ then
      let fld, word, next, env =
        place st ~path ~env ~word ~off ~name:f.field_name ~own f.field_typ
      in
      match f.action with
      | None -> `Leaf (fld, word, next, env)
      | Some _ when Option.is_some word ->
          fail_unsupported
            "an action on a bitfield whose word holds the next field"
      | Some a ->
          let sets, body = action st env a in
          let act = { field = fld; back = next - fld.offset; sets; body } in
          `Acted (fld, next, env, act)
    else begin
      if own <> [] then fail_unsupported "a constraint on a composite field";
      if Option.is_some f.action then
        fail_unsupported "an action on a field of variable offset";
      `Nodes (composite st path ~name:f.field_name env f.field_typ)
    end
  with Unsupported why ->
    fail_unsupported "field %s: %s"
      (Option.value f.field_name ~default:"(anonymous)")
      why

and composite : type a.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    a T.typ ->
    node list =
 fun st path ~name env t ->
  match t with
  | T.Codec { codec_struct; codec_id; codec_name; codec_fixed_size; _ } -> (
      match st.subs with
      | None -> record st path codec_struct
      | Some subs ->
          let var = fresh st "s" (Option.fold ~none:"anon" ~some:label name) in
          st.ranges <- Smap.add var (0, beyond) st.ranges;
          st.subs <-
            Some
              ({
                 var;
                 path;
                 codec_id;
                 codec_name;
                 fixed_size = codec_fixed_size;
                 codec = codec_struct;
               }
              :: subs);
          [ Span (T.Ref (T.I, var)) ])
  | T.Single_elem { size; elem; at_most } ->
      let size = bind st env size in
      [ Region (size, at_most, element st path ~name env elem) ]
  | T.Optional { present; inner } ->
      let present = bind st env present in
      let p =
        output st
          (Option.map (fun p -> p @ [ "present" ]) path)
          ~id:(fresh st "p" (Option.fold ~none:"anon" ~some:label name))
          ~is_bool:true None
      in
      let before = st.outs in
      let body = element st path ~name env inner in
      let rec added acc = function
        | l when l == before -> acc
        | o :: l -> added (o :: acc) l
        | [] -> acc
      in
      [ Gate (present, p, added [] st.outs, body) ]
  | T.Byte_slice { size } | T.Byte_array { size } | T.Uint_var { size; _ } ->
      let span = Span (bind st env size) in
      (* A plan that keeps records apart names the span of each field. *)
      (match (st.subs, path) with
      | Some _, Some p -> st.spans <- (p, span) :: st.spans
      | _ -> ());
      [ span ]
  | T.Byte_array_where { size; elt_var; cond; _ } ->
      (* The bytes of a region of [size], each of which passes [cond]: a
         tail of the region, its byte bound to a variable of its own. *)
      let size = bind st env size in
      let b = fresh st "b" (Option.fold ~none:"anon" ~some:label name) in
      st.ranges <- Smap.add b (0, 255) st.ranges;
      let cond = T.subst_expr [ (elt_var, T.Ref (T.I, b)) ] cond in
      [ Region (size, false, [ tail st path ~name (Each (b, cond)) ]) ]
  | T.All_bytes -> [ tail st path ~name All ]
  | T.All_zeros -> [ tail st path ~name Zeros ]
  | T.Zeroterm -> [ tail st path ~name Nul ]
  | T.Zeroterm_at_most { size } ->
      (* The bytes up to the first zero of a window of [size] bytes, which
         may hold more after it: 3D's [zeroterm-byte-size-at-most]. *)
      let size = bind st env size in
      [ Region (size, true, [ tail st path ~name Nul ]) ]
  | T.Unit -> []
  | T.Optional_or { present; inner; default } ->
      optional_or st path ~name env present inner default
  | T.Array { len = T.Int n; elem; _ } ->
      [ items st path (fun stride -> T.Int (n * stride)) elem ]
  | T.Array _ -> fail_unsupported "an array whose length is not a literal"
  | T.Repeat { size; elem; _ } ->
      let size = bind st env size in
      [ items st path (fun _ -> size) elem ]
  | T.Casetype { tag; cases; _ } -> casetype st path ~name env tag cases
  | T.Union { tag; on; cases; _ } ->
      union st path ~name env tag (bind st env on) cases
  | t -> fail_unsupported "its type, %a" T.pp_typ t

(* A casetype: its tag, a field of its own read first, then the body of the
   case it selects. With no default, a tag no case has fails the check of
   the tag field, an [Invalid_tag] at its offset, after the tag's own checks,
   as the codec reads the tag and then dispatches. *)
and casetype : type a k.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    k T.typ ->
    (a, k) T.case_branch list ->
    node list =
 fun st path ~name env tag cases ->
  if not (is_leaf tag) then
    fail_unsupported "a casetype tag of type %a" T.pp_typ tag;
  let f, _, next, _ =
    place st ~path:None ~env ~word:None ~off:0 ~name:None ~own:[] tag
  in
  (* Its errors name the casetype's field, which hands out no tag. *)
  let f = { f with name = Option.value name ~default:"" } in
  let on = T.Ref (T.I, f.id) in
  let arms, gates = case_arms st path ~name env tag on cases in
  let f =
    if List.exists (fun (a : arm) -> Option.is_none a.tag) arms then f
    else
      let known =
        List.filter_map
          (fun (a : arm) -> Option.map (fun k -> T.(Eq (on, Int k))) a.tag)
          arms
      in
      { f with checks = f.checks @ [ { cond = any_of known; kind = Tag } ] }
  in
  st.switches <- { path; on; tag = f; own = true; arms } :: st.switches;
  Prefix ([ f ], next) :: gates

(* A union: the body of the case the value of [on], over earlier fields,
   selects. Its default takes every tag no case claims wherever it is listed,
   as the codec's does. A union with no default is refused: its
   [Invalid_tag] is the codec's at the field it reads, which no check placed
   at the union names. *)
and union : type a k.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    k T.typ ->
    int T.expr ->
    (a, k) T.case_branch list ->
    node list =
 fun st path ~name env tag on cases ->
  let explicit, default =
    List.partition
      (fun (T.Case_branch { cb_tag; _ }) -> Option.is_some cb_tag)
      cases
  in
  let cases = explicit @ match default with d :: _ -> [ d ] | [] -> [] in
  let arms, gates = case_arms st path ~name env tag on cases in
  if default = [] then fail_unsupported "a union with no default case";
  if not (is_leaf tag) then
    fail_unsupported "a union tag of type %a" T.pp_typ tag;
  let f, _, _, _ =
    place st ~path:None ~env:[] ~word:None ~off:0 ~name:None ~own:[] tag
  in
  st.switches <- { path; on; tag = f; own = false; arms } :: st.switches;
  gates

(* The arms of [cases] and their gates, in the order the codec tries them: a
   case whose tag an earlier one claims, or after the default, is never
   selected and has none. *)
and case_arms : type a k.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    k T.typ ->
    int T.expr ->
    (a, k) T.case_branch list ->
    arm list * node list =
 fun st path ~name env tag on cases ->
  let names = enum_names tag in
  let rec go claimed taken acc = function
    | [] -> List.rev acc
    | T.Case_branch { cb_tag; cb_inner; _ } :: rest -> (
        let k = Option.map (case_tag tag) cb_tag in
        match k with
        | Some k when List.mem k claimed -> go claimed taken acc rest
        | _ ->
            let ctor = unique taken (case_ctor names k) in
            let arm, gate =
              case_gate st path ~name env ~ctor ~k (case_cond on claimed k)
                cb_inner
            in
            let acc = (arm, gate) :: acc in
            if Option.is_none k then List.rev acc
            else go (Option.get k :: claimed) (ctor :: taken) acc rest)
  in
  List.split (go [] [] [] cases)

(* The arm of the case [ctor] of tag [k] and its gate, of condition [cond],
   whose body is [inner] under the path of the field and the constructor,
   lower-cased. *)
and case_gate : type w.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    ctor:string ->
    k:int option ->
    bool T.expr ->
    w T.typ ->
    arm * node =
 fun st path ~name env ~ctor ~k cond inner ->
  let lbl = String.lowercase_ascii ctor in
  let p =
    output st
      (Option.map (fun p -> p @ [ lbl; "present" ]) path)
      ~id:(fresh st "c" (Option.fold ~none:"anon" ~some:label name ^ "_" ^ lbl))
      ~is_bool:true None
  in
  let before = st.outs in
  let body =
    element st (Option.map (fun p -> p @ [ lbl ]) path) ~name env inner
  in
  let rec added acc = function
    | l when l == before -> acc
    | o :: l -> added (o :: acc) l
    | [] -> acc
  in
  let rec span : type w. w T.typ -> bool option = function
    | T.Byte_array _ -> Some false
    | T.Byte_slice _ -> Some true
    | T.Where { cond = T.Bool true; inner } -> span inner
    | _ -> None
  in
  ( { ctor; tag = k; presence = p; span = span inner },
    Gate (cond, p, added [] st.outs, body) )

and optional_or : type a.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    bool T.expr ->
    a T.typ ->
    a ->
    node list =
 fun st path ~name env present inner default ->
  (* An optional field whose value is its default where it is absent:
     the field of its gate takes the default's plain value, which its
     accessor, its fold and its record answer there. *)
  let plain =
    match plain_of inner default with
    | Some d -> d
    | None ->
        fail_unsupported
          "an optional field with a default other than an integer, a float or \
           a bit"
  in
  let present = bind st env present in
  let p =
    output st
      (Option.map (fun p -> p @ [ "present" ]) path)
      ~id:(fresh st "p" (Option.fold ~none:"anon" ~some:label name))
      ~is_bool:true None
  in
  let before = st.outs in
  let rec added acc = function
    | l when l == before -> acc
    | o :: l -> added (o :: acc) l
    | [] -> acc
  in
  match (present, element st path ~name env inner) with
  | T.Bool _, [ Prefix ([ f ], n) ] ->
      let body = [ Prefix ([ { f with default = Some plain } ], n) ] in
      [ Gate (present, p, added [] st.outs, body) ]
  | _, [ Prefix ([ f ], n) ] ->
      (* Where the record decides its presence, its bytes are on the wire
         either way, as the codec and 3D read them: the field is read
         whatever its condition says, which only chooses between its value
         and the default. The walks compute that condition as the presence
         of a gate that holds nothing. *)
      let f = { f with default = Some plain; chosen = Some (present, p) } in
      [ Prefix ([ f ], n); Gate (present, p, [], []) ]
  | _ ->
      fail_unsupported
        "an optional field with a default other than an integer, a float or a \
         bit"

(* The node of the elements of an array or a repeat of [elem], whose bytes
   [size] gives from the bytes of one element. An element reads no field
   outside it and names no output, and its record, when it is one, is planned
   inline, as a run of fields at constant offsets; a plan that keeps records
   apart also keeps that record, and the node by the field's path. *)
and items : type a.
    st -> string list option -> (int -> int T.expr) -> a T.typ -> node =
 fun st path size elem ->
  let subs = st.subs in
  st.subs <- None;
  let body =
    Fun.protect
      ~finally:(fun () -> st.subs <- subs)
      (fun () -> element st None ~name:None [] elem)
  in
  (* Its fields, one run at constant offsets from its start, then its where
     clauses. *)
  let fields, tests, stride =
    List.fold_left
      (fun (fields, tests, n) -> function
        | Prefix (fs, k) ->
            ( fields @ List.map (fun f -> { f with offset = f.offset + n }) fs,
              tests,
              n + k )
        | Test _ as t -> (fields, tests @ [ t ], n)
        | Region (_, _, nodes) when holds_each nodes ->
            fail_unsupported
              "an element that holds a byte_array_where, whose bytes are a \
               loop of their own where an element is fields at constant \
               offsets"
        | _ -> fail_unsupported "an element of variable size")
      ([], [], 0) body
  in
  if stride <= 0 then fail_unsupported "an element of no byte";
  let body = Prefix (fields, stride) :: tests in
  let elem =
    match (subs, elem) with
    | Some held, T.Codec { codec_struct; codec_id; codec_name; _ } ->
        let var = fresh st "s" "elem" in
        let sub =
          {
            var;
            path = None;
            codec_id;
            codec_name;
            fixed_size = Some stride;
            codec = codec_struct;
          }
        in
        st.subs <- Some (sub :: held);
        Some sub
    | _ -> None
  in
  let node = Elems { size = size stride; stride; body; elem } in
  (match (st.subs, path) with
  | Some _, Some p -> st.spans <- (p, node) :: st.spans
  | _ -> ());
  node

and element : type a.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    a T.typ ->
    node list =
 fun st path ~name env t ->
  if is_leaf t then
    let f, _, next, _ = place st ~path ~env ~word:None ~off:0 ~name ~own:[] t in
    [ Prefix ([ f ], next) ]
  else composite st path ~name env t

(* {2 Extents}

   An extent is a constant offset or size of the codec. Extents are added
   with saturating arithmetic (Rust's [saturating_add]), capped at [beyond],
   one past the longest [bytes]. Their sums never wrap, and a bound check
   against [beyond] always fails. *)

let extent a b =
  if a < 0 || b < 0 then invalid_arg "Planner.extent: a negative extent"
  else if a >= beyond || b >= beyond || a > beyond - b then beyond
  else a + b

(* Adjacent prefixes are one, so one bound check covers both. They stay
   separate when their sum would reach [beyond], which no codec Wire accepts
   does: its fixed bytes fit in a buffer. *)
let rec fuse = function
  | Prefix (a, n) :: Prefix (b, m) :: rest when extent n m < beyond ->
      let b = List.map (fun f -> { f with offset = f.offset + n }) b in
      fuse (Prefix (a @ b, n + m) :: rest)
  | Gate (c, p, o, body) :: rest -> Gate (c, p, o, fuse body) :: fuse rest
  | Region (s, a, body) :: rest -> Region (s, a, fuse body) :: fuse rest
  | n :: rest -> n :: fuse rest
  | [] -> []

(* Whether the statements of an action hold a value only an [int] of 63
   bits holds. *)
let rec stmts_wide ranges stmts =
  List.exists
    (function
      | Bind (_, e) -> wide_expr ranges e
      | Return c -> wide_expr ranges c
      | Abort -> false
      | Cond (c, t, e) ->
          wide_expr ranges c || stmts_wide ranges t || stmts_wide ranges e)
    stmts

(* Whether the code holds a value only an [int] of 63 bits holds: a 32-bit
   field, or an expression [wide_expr] finds. *)
let rec plan_wide ranges nodes =
  List.exists
    (function
      | Prefix (fields, _) ->
          List.exists
            (fun f ->
              (match f.store with
                | Int { width = 32; _ } | Bits { base = T.U32 _; _ } -> true
                | Num { bytes; _ } -> bytes >= 4 && bytes < 8
                | Int _ | Bits _ | Bytes _ -> false)
              || List.exists (fun c -> wide_expr ranges c.cond) f.checks)
            fields
      | Span e -> wide_expr ranges e
      | Test e -> wide_expr ranges e
      | Tail _ -> false
      | Gate (e, _, _, body) -> wide_expr ranges e || plan_wide ranges body
      | Region (e, _, body) -> wide_expr ranges e || plan_wide ranges body
      | Elems e -> wide_expr ranges e.size || plan_wide ranges e.body
      | Act a -> stmts_wide ranges a.body)
    nodes

let plan_with ?(maps = no_maps) ~subs (s : T.struct_) =
  let st =
    {
      maps;
      count = 0;
      outs = [];
      ranges = Smap.empty;
      subs;
      spans = [];
      this = 0;
      switches = [];
      params = [];
      inputs = [];
      results = [];
      rooted = false;
    }
  in
  params st s;
  let nodes = fuse (record st (Some []) s) in
  let outputs = List.rev st.outs in
  ( {
      record = s.name;
      nodes;
      outputs;
      ranges = st.ranges;
      wide = plan_wide st.ranges nodes;
      switches = List.rev st.switches;
      inputs = st.inputs;
      results = st.results;
    },
    List.rev (Option.value ~default:[] st.subs),
    List.rev st.spans )

let switch_of (plan : plan) (p : output) =
  List.find_opt
    (fun c -> List.exists (fun (a : arm) -> a.presence.id = p.id) c.arms)
    plan.switches

let plan_of ?maps s =
  let plan, _, _ = plan_with ?maps ~subs:None s in
  plan

let plan_apart s = plan_with ~subs:(Some []) s

let rec fields_of nodes =
  List.concat_map
    (function
      | Prefix (fs, _) -> fs
      | Gate (_, _, _, b) | Region (_, _, b) -> fields_of b
      | Span _ | Test _ | Tail _ | Elems _ | Act _ -> [])
    nodes

(* Realistic codecs nest optional fields at most this deep, and up to it
   immutable bindings are faster on OCaml without flambda. *)
let slot_depth = 4

(* The outputs under more than [slot_depth] optional fields, the presence of
   the innermost included. *)
let slots nodes =
  let rec go depth nodes =
    List.concat_map
      (function
        | Gate (_, present, under, body) ->
            if depth >= slot_depth then present :: under
            else go (depth + 1) body
        | Region (_, _, body) -> go depth body
        | Prefix _ | Span _ | Test _ | Tail _ | Elems _ | Act _ -> [])
      nodes
  in
  go 0 nodes

(* The nodes as 3D checks them: a where clause is the refinement of the last
   field it reads, checked after that field's own checks and before the next
   field's, even one of the same word; a clause that reads no field is checked
   first. *)
let where_placed nodes =
  let attach e before =
    let refs = T.collect_refs e in
    let rec go = function
      | [] -> None
      | Prefix (fields, n) :: rest -> (
          match
            List.find_opt (fun f -> List.mem f.id refs) (List.rev fields)
          with
          | Some target ->
              let fields =
                List.map
                  (fun f ->
                    if f == target then
                      {
                        f with
                        checks = f.checks @ [ { cond = e; kind = Where } ];
                      }
                    else f)
                  fields
              in
              Some (Prefix (fields, n) :: rest)
          | None ->
              Option.map (fun rest -> Prefix (fields, n) :: rest) (go rest))
      | node :: rest -> Option.map (fun rest -> node :: rest) (go rest)
    in
    go before
  in
  let rec placed before = function
    | [] -> List.rev before
    | Test e :: rest -> (
        match attach e before with
        | Some before -> placed before rest
        | None -> Test e :: placed before rest)
    | Gate (c, o, os, body) :: rest ->
        placed (Gate (c, o, os, placed [] body) :: before) rest
    | Region (n, at_most, body) :: rest ->
        placed (Region (n, at_most, placed [] body) :: before) rest
    | ((Prefix _ | Span _ | Tail _ | Elems _ | Act _) as node) :: rest ->
        placed (node :: before) rest
  in
  placed [] nodes

(* Whether a field has checks of its own, the record's where clause aside. *)
let checked f = List.exists (fun c -> c.kind <> Where) f.checks

(* Whether an element of [e] has a check: one of a field, or a where
   clause. *)
let elems_checked e =
  List.exists
    (function
      | Prefix (fields, _) -> List.exists (fun f -> f.checks <> []) fields
      | Test _ -> true
      | _ -> false)
    e.body

(* Whether the bytes of [e] are a whole number of elements whatever the
   input: a constant that is, or elements of one byte. *)
let elems_whole e =
  match e.size with T.Int k -> k mod e.stride = 0 | _ -> e.stride = 1

(* The variables the statements [stmts] read. *)
let rec stmt_refs stmts =
  List.concat_map
    (function
      | Bind (_, e) -> T.collect_refs e
      | Return c -> T.collect_refs c
      | Abort -> []
      | Cond (c, t, e) -> T.collect_refs c @ stmt_refs t @ stmt_refs e)
    stmts

(* The variables the checks, sizes, conditions and actions read. *)
let rec references nodes =
  List.concat_map
    (function
      | Prefix (fields, _) ->
          List.concat_map
            (fun f -> List.concat_map (fun c -> T.collect_refs c.cond) f.checks)
            fields
      | Span e -> T.collect_refs e
      | Test e -> T.collect_refs e
      | Tail _ -> []
      | Gate (e, _, _, body) -> T.collect_refs e @ references body
      | Region (e, _, body) -> T.collect_refs e @ references body
      | Elems e -> T.collect_refs e.size @ references e.body
      | Act a -> stmt_refs a.body)
    nodes

(* [nodes] without their actions, physically [nodes] where they have none. *)
let rec without_acts nodes =
  let acts = ref false in
  let strip = function
    | Act _ ->
        acts := true;
        []
    | Gate (c, p, o, body) ->
        let b = without_acts body in
        if b != body then acts := true;
        [ Gate (c, p, o, b) ]
    | Region (n, a, body) ->
        let b = without_acts body in
        if b != body then acts := true;
        [ Region (n, a, b) ]
    | node -> [ node ]
  in
  let stripped = List.concat_map strip nodes in
  if !acts then stripped else nodes

(* {2 Actions}

   An action is written as expressions, which need no local function and
   bind no variable: one that holds where the action succeeds, and one for
   the value each output it sets has where it ends. Each copies the
   statements after a [Cond] into both branches, and reads a variable the
   action binds as the expression it was last bound to on that path. *)

type syntax = {
  test : bool T.expr -> string;
  value : int T.expr -> string;
  ite : string -> string -> string -> string;
}

let act_text sx ~leaf stmts =
  let refs e = Sset.of_list (T.collect_refs e) in
  let branch c (a, ua) (b, ub) =
    if String.equal a b then (a, Sset.union ua ub)
    else (sx.ite (sx.test c) a b, Sset.union (Sset.union ua ub) (refs c))
  in
  let rec go env = function
    | [] -> leaf env true
    | Bind (v, e) :: rest -> go ((v, T.subst_expr env e) :: env) rest
    | Return (T.Bool b) :: _ -> leaf env b
    | Return c :: _ ->
        branch (T.subst_expr env c) (leaf env true) (leaf env false)
    | Abort :: _ -> leaf env false
    | Cond (c, t, e) :: rest -> (
        match T.subst_expr env c with
        | T.Bool b -> go env ((if b then t else e) @ rest)
        | c -> branch c (go env (t @ rest)) (go env (e @ rest)))
  in
  go [] stmts

let act_ok sx stmts =
  fst (act_text sx ~leaf:(fun _ ok -> (string_of_bool ok, Sset.empty)) stmts)

let act_value sx v stmts =
  act_text sx
    ~leaf:(fun env _ ->
      let e =
        match List.assoc_opt v env with Some e -> e | None -> T.Ref (T.I, v)
      in
      (sx.value e, Sset.of_list (T.collect_refs e)))
    stmts

(* {2 Facts}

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

(* {2 Bitfields tested together} *)

(* The word [f] and [g] share, when [f] is its top bits and [g] the bits
   right below, with the shift of each from the low bit and its width. *)
let stacked f g =
  match (f.store, g.store) with
  | ( Bits { base; shift; width },
      Bits { base = base'; shift = shift'; width = width' } )
    when base = base' && f.offset = g.offset && shift' + width' = shift ->
      let bits = 8 * Bitfield.byte_size base in
      if shift + width = bits && bits < Sys.int_size - 1 then
        Some ((f.offset, base), shift, width, shift', width')
      else None
  | _ -> None

let word_range f g =
  match (stacked f g, f.checks, g.checks) with
  | ( Some (at, shift, width, shift', width'),
      [ { cond = T.Eq (T.Ref (T.I, x), T.Int c); _ } ],
      [ { cond = T.Ge (T.Ref (T.I, y), T.Int d); _ } ] )
    when x = f.id && y = g.id && 0 <= c
         && c < 1 lsl width
         && 0 <= d
         && d < 1 lsl width' ->
      Some (at, (c lsl shift) lor (d lsl shift'), ((c + 1) lsl shift) - 1)
  | _ -> None

(* {2 Sums}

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
