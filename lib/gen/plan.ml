open Wire.Private
open Layout
module T = Types
include Ranges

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
            let id = Gen.map_id (of_typ typ) in
            if Option.is_some id && Gen.map_id t = id then Some path else None)
          named);
  }

(* A field's label: lower-cased, made an identifier, and escaped when a
   keyword of OCaml or of OxCaml, whatever the target, so the code written for
   the default target compiles on an OxCaml compiler too. *)
let label name = Names.ocaml_label name

(* The labels of the fields of [s], in order, kept apart as {!Names.labels}
   keeps them: [None] for an anonymous field. *)
let labels (s : T.struct_) =
  Names.labels (List.map (fun (T.Field f) -> f.field_name) s.fields)

(* The label [s] gives its first field named [name]. *)
let field_label (s : T.struct_) name =
  let rec go fields labels =
    match (fields, labels) with
    | T.Field { field_name = Some n; _ } :: _, Some l :: _ when n = name -> l
    | _ :: fields, _ :: labels -> go fields labels
    | _ -> label name
  in
  go s.fields (labels s)

(* The generated code is compiled for its target, whose [int] may have 31 bits
   (wasm_of_ocaml) or 32 (js_of_ocaml): a plan with a value wider than 31 bits
   is [wide]. *)
let max31 = (1 lsl 30) - 1
let narrow (lo, hi) = lo >= -max31 - 1 && hi <= max31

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
  path : string list;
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
  names : string list;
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
  tag : int64 option;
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

(* A record a field holds, planned inline: the field's [path], the
   [min_size] bytes the codec frames it with, whether that is its [fixed]
   size, and where its nodes start: the body of the gate of the optional
   field it is, or the first of them. *)
type frame_at = Body of string | First of node
type frame = { path : string list; min_size : int; fixed : bool; at : frame_at }

type t = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
  tails : string list Smap.t;
  frames : frame list;
}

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

let rec is_leaf : type a. a T.typ -> bool = function
  | T.Bits _ -> true
  | T.Byte_slice { size = T.Int n } -> n >= 0
  | T.Where { inner; _ } -> is_leaf inner
  | T.Enum { base; _ } -> is_leaf base
  | T.Map { inner; _ } -> is_leaf inner
  | t -> Option.is_some (leaf t)

type st = {
  maps : maps;
  mutable count : int;
  mutable outs : output list;
  mutable ranges : (int * int) Smap.t;
  mutable subs : sub list option;
  mutable spans : (string list * node) list;
  mutable tails : string list Smap.t;
  mutable this : int;
  mutable switches : switch list;
  mutable params : (string * string) list;
  mutable inputs : field list;
  mutable results : field list;
  mutable rooted : bool;
  mutable frames : frame list;
  mutable trail : string list;
      (* The names of the fields that hold the record being planned, from the
         outermost, as the codec's errors name them. *)
}

let fresh st prefix name =
  st.count <- st.count + 1;
  Fmt.str "%s%d_%s" prefix st.count name

let output_of ~id ~name ~is_bool store =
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
  { id; name; is_bool; wire_width; signed; num }

(* An output's name is its path, its labels joined by ['_']. A field under an
   anonymous one has no path: it is checked, but not handed out. *)
let output st path ~id ~is_bool store =
  let name = String.concat "_" (Option.value ~default:[] path) in
  let o = output_of ~id ~name ~is_bool store in
  if Option.is_some path then st.outs <- o :: st.outs;
  o

let value_of (f : field) =
  output_of ~id:f.id ~name:f.name ~is_bool:false (Some f.store)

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
  | T.Int _ | T.Int64 _ | T.Bool _
  | T.Ref (T.I, _)
  | T.Field_pos | T.Accumulator _ ->
      e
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
      path = (st.trail @ if name = "" then [] else [ name ]);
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
  st.tails <- Smap.add var st.trail st.tails;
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

(* The nodes of an element, planned as [body], and its size: its runs of
   fields at constant offsets, the regions of constant size of its
   byte_array_wheres and the elements of its arrays of constant size, in
   codec order, the fields between two of them one run, then its where
   clauses. *)
let element_runs body =
  let runs, tests, stride =
    List.fold_left
      (fun (runs, tests, n) -> function
        | Prefix (fs, k) -> (
            match runs with
            | Prefix (gs, m) :: rest ->
                let fs =
                  List.map (fun f -> { f with offset = f.offset + m }) fs
                in
                (Prefix (gs @ fs, m + k) :: rest, tests, n + k)
            | _ -> (Prefix (fs, k) :: runs, tests, n + k))
        | Test _ as t -> (runs, tests @ [ t ], n)
        | Region (T.Int k, false, nodes) as r when holds_each nodes ->
            (r :: runs, tests, n + k)
        | Elems { size = T.Int k; _ } as r -> (r :: runs, tests, n + k)
        | _ -> fail_unsupported "an element of variable size")
      ([], [], 0) body
  in
  if stride <= 0 then fail_unsupported "an element of no byte";
  (List.rev_append runs tests, stride)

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

(* The tag of a case as its tag field's value on the wire, the label the
   codec compares, {!T.case_label}: a [uint64] as its bits. *)
let case_tag = function
  | T.Label n -> Some (Int64.of_int n)
  | T.Wide w -> Some w
  | T.Default -> None

let rec is_uint64 : type k. k T.typ -> bool = function
  | T.Uint64 _ -> true
  | T.Enum { base; _ } -> is_uint64 base
  | T.Map { inner; _ } -> is_uint64 inner
  | T.Where { inner; _ } -> is_uint64 inner
  | _ -> false

(* The constructor of the case of tag [k] of [tag], [None] for the default:
   the enum's name for it in [names], or [Case_<k>], [Case_m<-k>] for a
   negative tag, a [uint64]'s read unsigned. *)
let case_ctor tag names = function
  | None -> "Default"
  | Some k -> (
      match List.assoc_opt k names with
      | Some n -> String.capitalize_ascii (Names.ocaml_label n)
      | None ->
          if Int64.compare k 0L < 0 && not (is_uint64 tag) then
            Fmt.str "Case_m%Lu" (Int64.neg k)
          else Fmt.str "Case_%Lu" k)

(* [c] made distinct from the constructors [taken], as {!Names.escape}
   escapes a keyword. *)
let rec unique taken c = if List.mem c taken then unique taken (c ^ "_") else c

(* [on] is the tag [k]: an [int] where one holds [k], else the 64 bits of
   the tag field [on] reads. *)
let is_tag (on : int T.expr) k : bool T.expr =
  if Int64.(equal (of_int (to_int k)) k) then T.(Eq (on, Int (Int64.to_int k)))
  else
    match on with
    | T.Ref (T.I, v) -> T.(Eq (Ref (I64, v), Int64 k))
    | _ -> fail_unsupported "a case tag no int holds of a tag that is no field"

(* The condition of the case of tag [k] of the tag [on], after the cases of
   the tags [claimed]: the default's is that none of them holds. *)
let case_cond on claimed : int64 option -> bool T.expr = function
  | Some k -> is_tag on k
  | None -> (
      match claimed with
      | [] -> T.Bool true
      | _ -> T.Not (any_of (List.map (is_tag on) claimed)))

let case_labels : type a k.
    k T.typ ->
    (a, k) T.case_branch list ->
    (string * int64 option * T.packed_typ) list =
 fun tag cases ->
  let names = List.map (fun (v, n) -> (Int64.of_int v, n)) (enum_names tag) in
  let rec go claimed taken acc = function
    | [] -> List.rev acc
    | T.Case_branch { cb_label; cb_inner; _ } :: rest -> (
        let k = case_tag cb_label in
        match k with
        | Some k when List.mem k claimed -> go claimed taken acc rest
        | _ -> (
            let ctor = unique taken (case_ctor tag names k) in
            let acc = (ctor, k, T.Pack_typ cb_inner) :: acc in
            match k with
            | None -> List.rev acc
            | Some k -> go (k :: claimed) (ctor :: taken) acc rest))
  in
  go [] [] [] cases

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
          path = [ p.param_name ];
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
    | T.Extern_call _ :: rest ->
        (* The codec runs none: it is 3D's own. *)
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
    | ((T.Field _ as fd), l) :: rest -> (
        let path =
          Option.bind path (fun p -> Option.map (fun l -> p @ [ l ]) l)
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
  let nodes = go [] None 0 [] [] (List.combine s.fields (labels s)) in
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
      (* The scalar an optional field holds is the field: it carries its
         name, under the record that holds the optional field. *)
      let nests =
        match f.field_typ with
        | T.Optional { inner; _ } -> not (is_leaf inner)
        | T.Optional_or { inner; _ } -> not (is_leaf inner)
        | _ -> true
      in
      let trail = st.trail in
      if nests then st.trail <- trail @ Option.to_list f.field_name;
      let nodes =
        Fun.protect
          ~finally:(fun () -> st.trail <- trail)
          (fun () -> composite st path ~name:f.field_name env f.field_typ)
      in
      `Nodes nodes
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
      | None -> inline st path t
      | Some subs ->
          let var = fresh st "s" (Option.fold ~none:"anon" ~some:label name) in
          st.ranges <- Smap.add var (0, beyond) st.ranges;
          st.subs <-
            Some
              ({
                 var;
                 path;
                 names = st.trail;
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
      let frames = st.frames in
      let body = element st path ~name env inner in
      let rec added acc = function
        | l when l == before -> acc
        | o :: l -> added (o :: acc) l
        | [] -> acc
      in
      (* The record an optional field holds is framed as the gate's body. *)
      (match (inner, st.frames) with
      | T.Codec _, (fr :: rest as now) when now != frames ->
          st.frames <- { fr with at = Body p.id } :: rest
      | _ -> ());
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
  | T.Array { len; elem; _ } ->
      let len = bind st env len in
      [ items st path (fun stride -> T.Mul (len, T.Int stride)) elem ]
  | T.Repeat { size; elem; _ } ->
      let size = bind st env size in
      [ items st path (fun _ -> size) elem ]
  | T.Casetype { tag; cases; _ } -> casetype st path ~name env tag cases
  | T.Union { tag; on; cases; _ } ->
      union st path ~name env tag (bind st env on) cases
  | t -> fail_unsupported "its type, %a" T.pp_typ t

(* The nodes of the record of type [t] a field holds, planned inline, its
   frame recorded where they start. *)
and inline : type a. st -> string list option -> a T.typ -> node list =
 fun st path t ->
  match t with
  | T.Codec { codec_struct; codec_min_size = min_size; codec_fixed_size; _ } ->
      let nodes = record st path codec_struct in
      let fixed = Option.is_some codec_fixed_size in
      (match nodes with
      | first :: _ when min_size > 0 ->
          st.frames <-
            { path = st.trail; min_size; fixed; at = First first } :: st.frames
      | _ -> ());
      nodes
  | _ -> invalid_arg "Plan.inline: a type that is not a record"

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
        List.filter_map (fun (a : arm) -> Option.map (is_tag on) a.tag) arms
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
  let rec go claimed = function
    | [] -> []
    | (ctor, k, T.Pack_typ inner) :: rest ->
        let arm =
          case_gate st path ~name env ~ctor ~k (case_cond on claimed k) inner
        in
        let claimed =
          Option.fold ~none:claimed ~some:(fun k -> k :: claimed) k
        in
        arm :: go claimed rest
  in
  List.split (go [] (case_labels tag cases))

(* The arm of the case [ctor] of tag [k] and its gate, of condition [cond],
   whose body is [inner] under the path of the field and the constructor,
   lower-cased. *)
and case_gate : type w.
    st ->
    string list option ->
    name:string option ->
    (string * string) list ->
    ctor:string ->
    k:int64 option ->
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
  (* The scalar a case holds is the field, as the tag of a casetype is: an
     error names it by the field's path. *)
  let body =
    match
      element st (Option.map (fun p -> p @ [ lbl ]) path) ~name env inner
    with
    | [ Prefix ([ f ], n) ] when is_leaf inner ->
        [ Prefix ([ { f with path = st.trail } ], n) ]
    | body -> body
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
   inline, as runs of fields at constant offsets between the regions of its
   byte_array_wheres and the elements of its arrays; a plan that keeps records
   apart also keeps that record, and the node by the field's path. *)
and items : type a.
    st -> string list option -> (int -> int T.expr) -> a T.typ -> node =
 fun st path size elem ->
  let subs = st.subs and frames = st.frames in
  st.subs <- None;
  (* An element's bytes are measured whole before it is read: the record it
     is has no frame of its own to name. *)
  let body =
    Fun.protect
      ~finally:(fun () ->
        st.subs <- subs;
        st.frames <- frames)
      (fun () -> element st None ~name:None [] elem)
  in
  let body, stride = element_runs body in
  let elem =
    match (subs, elem) with
    | Some held, T.Codec { codec_struct; codec_id; codec_name; _ } ->
        let var = fresh st "s" "elem" in
        let sub =
          {
            var;
            path = None;
            names = st.trail;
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
let rec wide_nodes ranges nodes =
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
      | Gate (e, _, _, body) -> wide_expr ranges e || wide_nodes ranges body
      | Region (e, _, body) -> wide_expr ranges e || wide_nodes ranges body
      | Elems e -> wide_expr ranges e.size || wide_nodes ranges e.body
      | Act a -> stmts_wide ranges a.body)
    nodes

let with_subs ?(maps = no_maps) ~subs (s : T.struct_) =
  let st =
    {
      maps;
      count = 0;
      outs = [];
      ranges = Smap.empty;
      subs;
      spans = [];
      tails = Smap.empty;
      this = 0;
      switches = [];
      params = [];
      inputs = [];
      results = [];
      rooted = false;
      frames = [];
      trail = [];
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
      wide = wide_nodes st.ranges nodes;
      switches = List.rev st.switches;
      inputs = st.inputs;
      results = st.results;
      tails = st.tails;
      frames = List.rev st.frames;
    },
    List.rev (Option.value ~default:[] st.subs),
    List.rev st.spans )

let switch_of (plan : t) (p : output) =
  List.find_opt
    (fun c -> List.exists (fun (a : arm) -> a.presence.id = p.id) c.arms)
    plan.switches

let whole ?maps s =
  let plan, _, _ = with_subs ?maps ~subs:None s in
  plan

(* A shape no backend covers is [Unsupported] inside the plan, so that a
   field adds its name to the reason, and [Invalid_argument] from the
   functions that plan a codec. *)
let refusing f = try f () with Unsupported why -> invalid_arg why

let make ?maps c =
  refusing (fun () ->
      if Sys.int_size < 63 then
        fail_unsupported "a generator running with ints of fewer than 63 bits";
      whole ?maps (Gen.to_struct c))

let of_struct ?maps s = refusing (fun () -> whole ?maps s)
let apart ?maps s = refusing (fun () -> with_subs ?maps ~subs:(Some []) s)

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

(* Whether the bytes of [e] are a whole number of elements whatever the
   input: a constant that is, or elements of one byte. *)
let elems_whole e =
  match e.size with T.Int k -> k mod e.stride = 0 | _ -> e.stride = 1

(* Whether an element of [e] has a check: one of a field, a byte that
   passes a condition, a where clause, or one of an array it holds, whose
   bytes may not be a whole number of its elements. *)
let rec elems_checked e =
  List.exists
    (function
      | Prefix (fields, _) -> List.exists (fun f -> f.checks <> []) fields
      | Test _ -> true
      | Region (_, _, nodes) -> holds_each nodes
      | Elems e -> elems_checked e || not (elems_whole e)
      | _ -> false)
    e.body

let rec stmt_refs stmts =
  List.concat_map
    (function
      | Bind (_, e) -> T.collect_refs e
      | Return c -> T.collect_refs c
      | Abort -> []
      | Cond (c, t, e) -> T.collect_refs c @ stmt_refs t @ stmt_refs e)
    stmts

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

(* {1 Queries} *)

let conditions f = List.map (fun c -> c.cond) f.checks

let select (plan : t) names =
  refusing (fun () ->
      match names with
      | None -> plan.outputs
      | Some wanted ->
          List.iter
            (fun name ->
              if
                not
                  (List.exists (fun (o : output) -> o.name = name) plan.outputs)
              then fail_unsupported "unknown output %S" name)
            wanted;
          List.filter (fun (o : output) -> List.mem o.name wanted) plan.outputs)

let live (plan : t) outputs =
  let live =
    Sset.of_list
      (references plan.nodes @ List.map (fun (o : output) -> o.id) outputs)
  in
  fun v -> Sset.mem v live

let pp_kind ppf = function
  | Constraint -> Fmt.string ppf "constraint"
  | Enum cases -> Fmt.pf ppf "enum %a" Fmt.(list ~sep:(any ",") int) cases
  | Tag -> Fmt.string ppf "tag"
  | Where -> Fmt.string ppf "where"

let pp_check ppf c = Fmt.pf ppf "@,%a %a" pp_kind c.kind T.pp_expr c.cond

let pp_field ppf (f : field) =
  Fmt.pf ppf "@,@[<v 2>%s %s at %d%a@]" f.id f.name f.offset
    Fmt.(list ~sep:nop pp_check)
    f.checks

let pp_tail ppf = function
  | All -> Fmt.string ppf "all"
  | Zeros -> Fmt.string ppf "zeros"
  | Nul -> Fmt.string ppf "nul"
  | Each (v, c) -> Fmt.pf ppf "each %s %a" v T.pp_expr c

let rec pp_node ppf = function
  | Prefix (fields, size) ->
      Fmt.pf ppf "@[<v 2>prefix %d%a@]" size Fmt.(list ~sep:nop pp_field) fields
  | Span e -> Fmt.pf ppf "span %a" T.pp_expr e
  | Gate (c, p, _, body) ->
      Fmt.pf ppf "@[<v 2>gate %s %a%a@]" p.id T.pp_expr c pp_body body
  | Region (e, _, body) ->
      Fmt.pf ppf "@[<v 2>region %a%a@]" T.pp_expr e pp_body body
  | Test e -> Fmt.pf ppf "test %a" T.pp_expr e
  | Tail (k, v) -> Fmt.pf ppf "tail %a %s" pp_tail k v
  | Elems e ->
      Fmt.pf ppf "@[<v 2>elems %a of %d%a@]" T.pp_expr e.size e.stride pp_body
        e.body
  | Act a -> Fmt.pf ppf "act %s" a.field.id

and pp_body ppf nodes = Fmt.(list ~sep:nop (cut ++ pp_node)) ppf nodes

let pp ppf t = Fmt.pf ppf "@[<v>%a@]" Fmt.(list ~sep:cut pp_node) t.nodes

(* {1 Optional fields}

   A run of optional fields whose conditions exclude each other, such as the
   cases of a tag, is one dispatch: a decision tree over the atoms of their
   conditions, each tested at most once on a path, whose leaves run one case
   or none. A subtree reached from two paths is one value. *)

type tree = { tid : int; node : tnode }
and tnode = Leaf of int option | Branch of bool T.expr * tree * tree

let decide facts conds =
  let memo = Hashtbl.create 16 in
  let count = ref 0 in
  let mk key node =
    match Hashtbl.find_opt memo key with
    | Some t -> t
    | None ->
        incr count;
        let t = { tid = !count; node = node () } in
        Hashtbl.replace memo key t;
        t
  in
  let leaf i = mk (Fmt.str "leaf %a" Fmt.(option int) i) (fun () -> Leaf i) in
  let rec choose facts c yes no =
    match simplify facts c with
    | T.Bool true -> yes facts
    | T.Bool false -> no facts
    | T.And (a, b) -> choose facts a (fun f -> choose f b yes no) no
    | T.Or (a, b) -> choose facts a yes (fun f -> choose f b yes no)
    | T.Not a -> choose facts a no yes
    | atom ->
        let y = yes (assume facts atom true) in
        let n = no (assume facts atom false) in
        incr count;
        { tid = !count; node = Branch (atom, y, n) }
  in
  let rec among facts conds =
    let residual =
      List.filter_map
        (fun (i, c) ->
          match simplify facts c with T.Bool false -> None | c -> Some (i, c))
        conds
    in
    let k =
      String.concat ";"
        (List.map (fun (i, c) -> Fmt.str "%d:%s" i (key c)) residual)
    in
    match residual with
    | [] -> leaf None
    | (i, c) :: rest ->
        mk k (fun () ->
            (choose facts c (fun _ -> leaf (Some i)) (fun f -> among f rest))
              .node)
  in
  among facts conds

(* Whether the conditions [a] and [b], [b] after [a], exclude each other, so
   [b] need not be evaluated where [a] holds. *)
let exclusive facts a b =
  simplify (assume facts a true) b = T.Bool false
  || simplify (assume facts b true) a = T.Bool false

(* The optional fields at the head of [nodes] whose conditions, as [lower]
   writes them, exclude each other, and the nodes after them. *)
let gates ?lower facts nodes =
  let lower = Option.value lower ~default:(simplify facts) in
  let rec go acc = function
    | Gate (c, p, o, body) :: rest
      when let c = lower c in
           List.for_all (fun (c', _, _, _) -> exclusive facts c' c) acc ->
        go ((lower c, p, o, body) :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  go [] nodes

(* Whether a subtree of [tree] is reached more than once, and a case. *)
let shared tree =
  let refs = Hashtbl.create 16 and cases = Hashtbl.create 16 in
  let rec count t =
    let n = Option.value ~default:0 (Hashtbl.find_opt refs t.tid) in
    Hashtbl.replace refs t.tid (n + 1);
    match t.node with
    | Leaf (Some i) ->
        Hashtbl.replace cases i
          (1 + Option.value ~default:0 (Hashtbl.find_opt cases i))
    | Leaf None -> ()
    | Branch (_, a, b) ->
        if n = 0 then begin
          count a;
          count b
        end
  in
  count tree;
  let shared t =
    match t.node with
    | Branch _ -> Hashtbl.find refs t.tid > 1
    | Leaf _ -> false
  in
  (shared, fun i -> Option.value ~default:0 (Hashtbl.find_opt cases i) > 1)
