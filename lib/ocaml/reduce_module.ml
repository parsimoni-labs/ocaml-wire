open Wire.Private
module T = Types
module R = Reduce
open Planner
open Record_module

(* {1 The reductions of a module}

   A reduction is written over the walks of a fold of its own, which hands
   [f] the fields its expressions read as [int]s: [f] combines them into one
   accumulator per leaf of the reduction, held in a [ref], and keeps the
   values of the [previous] nodes for the next record. The fold's [_back]
   loop reads records back to back, its [_frames] loop slots. *)

type packed = R : 'a Reduce.t -> packed
type t = { name : string; reduction : packed }

let pp ppf t =
  match t.reduction with R r -> Fmt.pf ppf "@[%s =@ %a@]" t.name R.pp r

let v ~name r = { name; reduction = R r }

(* The fields at the top of [plan] that hand out a value, by codec name: a
   field of a record the codec holds is named after its path. *)
let rec top = function
  | [] -> []
  | Prefix (fields, _) :: rest ->
      List.filter_map
        (fun (f : field) ->
          match f.output with
          | Some (o : output) when o.name = label f.name -> Some (f.name, (f, o))
          | _ -> None)
        fields
      @ top rest
  | _ :: rest -> top rest

let check ~codec (s : T.struct_) plan t =
  let (R r) = t.reduction in
  let ranges = Reduce.fields s in
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  (try Reduce.check ~field:(fun n -> List.assoc_opt n ranges) r
   with Invalid_argument why -> refuse "the reduction %s: %s" t.name why);
  let top = top plan.nodes in
  List.map
    (fun n ->
      match List.assoc_opt n top with
      | Some (f, o) -> (n, (f, o))
      | None ->
          refuse "the reduction %s reads %S, which no walk hands out" t.name n)
    (Reduce.reads r)

(* The fold whose walks a reduction runs on: each field it reads as an
   [int], labelled by its OCaml label. *)
let fold t fields =
  let args =
    List.map
      (fun (_, ((f : field), o)) ->
        {
          Scan_module.label = f.label;
          value = o;
          typed = Fun.id;
          word = false;
          bit = false;
          own = None;
          default = None;
          layered = false;
          layer = None;
        })
      fields
  in
  {
    Scan_module.name = t.name;
    selected = List.map (fun (_, (_, o)) -> o) fields;
    args;
  }

(* {2 Expressions as OCaml over [int]s} *)

(* [e] as OCaml, each field [var n], the [k]-th [previous] node [prev k],
   numbered in the order {!Reduce.previous} lists them. *)
let rec int_ ~var ~prev k (e : int T.expr) =
  let r = int_ ~var ~prev k in
  let bin op a b =
    let a = r a in
    let b = r b in
    Fmt.str "(%s %s %s)" a op b
  in
  match e with
  | T.Int n -> if n < 0 then Fmt.str "(%d)" n else string_of_int n
  | T.Ref (T.I, n) -> var n
  | T.Add (a, b) -> bin "+" a b
  | T.Sub (a, b) -> bin "-" a b
  | T.Mul (a, b) -> bin "*" a b
  | T.Div (a, b) | T.Mod (a, b) ->
      let op = match e with T.Div _ -> "/" | _ -> "mod" in
      let a = r a in
      let b = r b in
      Fmt.str "(let d = %s in if d = 0 then 0 else %s %s d)" b a op
  | T.Land (a, b) -> bin "land" a b
  | T.Lor (a, b) -> bin "lor" a b
  | T.Lxor (a, b) -> bin "lxor" a b
  | T.Lsl (a, b) -> bin "lsl" a b
  | T.Lsr (a, b) -> bin "lsr" a b
  | T.Cast (`U8, a) -> Fmt.str "(%s land 0xFF)" (r a)
  | T.Cast (`U16, a) -> Fmt.str "(%s land 0xFFFF)" (r a)
  | T.Cast (`U32, a) -> Fmt.str "(%s land 0xFFFF_FFFF)" (r a)
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (c, a, b) ->
      let c = bool_ ~var ~prev k c in
      let a = r a in
      let b = r b in
      Fmt.str "(if %s then %s else %s)" c a b
  | T.Previous _ ->
      let i = !k in
      incr k;
      prev i
  | _ -> Fmt.invalid_arg "Wire_ocaml: the reduction reads %a" T.pp_expr e

and bool_ ~var ~prev k (e : bool T.expr) =
  let b = bool_ ~var ~prev k and r = int_ ~var ~prev k in
  let cmp : type a. string -> a T.expr -> a T.expr -> string =
   fun op x y ->
    match (R.as_int x, R.as_int y, R.as_bool x, R.as_bool y) with
    | Some x, Some y, _, _ ->
        let x = r x in
        let y = r y in
        Fmt.str "((%s : int) %s %s)" x op y
    | _, _, Some x, Some y ->
        let x = b x in
        let y = b y in
        Fmt.str "((%s : bool) %s %s)" x op y
    | _ -> assert false
  in
  match e with
  | T.Bool v -> string_of_bool v
  | T.Eq (x, y) -> cmp "=" x y
  | T.Ne (x, y) -> cmp "<>" x y
  | T.Lt (x, y) -> cmp "<" x y
  | T.Le (x, y) -> cmp "<=" x y
  | T.Gt (x, y) -> cmp ">" x y
  | T.Ge (x, y) -> cmp ">=" x y
  | T.And (x, y) ->
      let x = b x in
      let y = b y in
      Fmt.str "(%s && %s)" x y
  | T.Or (x, y) ->
      let x = b x in
      let y = b y in
      Fmt.str "(%s || %s)" x y
  | T.Not x -> Fmt.str "(not %s)" (b x)
  | T.Ref _ -> .

(* {2 The leaves of a reduction} *)

type leaf =
  | Leaf : {
      kind : [ `Sum | `Min | `Max | `Count | `Any | `All ];
      int : int T.expr option;
      cond : bool T.expr option;
    }
      -> leaf

let rec leaves : type a. a Reduce.t -> leaf list = function
  | Reduce.Sum e -> [ Leaf { kind = `Sum; int = Some e; cond = None } ]
  | Reduce.Min e -> [ Leaf { kind = `Min; int = Some e; cond = None } ]
  | Reduce.Max e -> [ Leaf { kind = `Max; int = Some e; cond = None } ]
  | Reduce.Count e -> [ Leaf { kind = `Count; int = None; cond = Some e } ]
  | Reduce.Any e -> [ Leaf { kind = `Any; int = None; cond = Some e } ]
  | Reduce.All e -> [ Leaf { kind = `All; int = None; cond = Some e } ]
  | Reduce.Pair (a, b) -> leaves a @ leaves b

let rec ocaml_type : type a. a Reduce.t -> string = function
  | Reduce.Sum _ | Reduce.Min _ | Reduce.Max _ | Reduce.Count _ -> "int"
  | Reduce.Any _ | Reduce.All _ -> "bool"
  | Reduce.Pair (a, b) -> Fmt.str "(%s * %s)" (ocaml_type a) (ocaml_type b)

(* The value of [r] from its leaves' accumulators, numbered from [k]. *)
let rec result : type a. a Reduce.t -> int ref -> string =
 fun r k ->
  match r with
  | Reduce.Pair (a, b) ->
      let a = result a k in
      let b = result b k in
      Fmt.str "(%s, %s)" a b
  | _ ->
      let i = !k in
      incr k;
      Fmt.str "!r%d" i

let identity = function
  | `Sum | `Count -> "0"
  | `Min -> "max_int"
  | `Max -> "min_int"
  | `Any -> "false"
  | `All -> "true"

(* {2 Lanes}

   On OxCaml for arm64 or amd64, with [~simd:true], a reduction over records
   that every record of [min_size] bytes passes, whose fields each sit in a
   byte of the first four, reads four records per SIMD register: the first
   four bytes of each, one 32-bit lane each ([Vec.gather]). Each expression
   becomes lane operations, each value a lane, each condition a lane of all
   bits set or none, which the leaf accumulates in lanes, combined once per
   block of records. Every value stays below [2{^31}], so a lane's signed
   comparisons are the OCaml ones. The records left are reduced one at a
   time. *)

exception No_lanes

type lanes = {
  out : Buffer.t;  (** The let-bindings of a group's body. *)
  consts : (int, string) Hashtbl.t;  (** The constants, bound once. *)
  fresh : int ref;
  field : string -> int * int;  (** A field's shift and width in its lane. *)
  range : int T.expr -> int * int;
  lag : int ref;  (** The next [Previous] node. *)
  updates : (int * string) list ref;  (** Each carry's next value. *)
  taken : (string, string) Hashtbl.t;  (** Each field, taken out once. *)
}

let const l n =
  match Hashtbl.find_opt l.consts n with
  | Some v -> v
  | None ->
      let v = Fmt.str "c%d" (Hashtbl.length l.consts) in
      Hashtbl.add l.consts n v;
      v

let bind l e =
  incr l.fresh;
  let v = Fmt.str "t%d" !(l.fresh) in
  Buffer.add_string l.out ("let " ^ v ^ " = " ^ e ^ " in\n");
  v

let rec lane_int l (e : int T.expr) =
  let lo, hi = l.range e in
  if lo < 0 || hi > 0x7FFF_FFFF then raise No_lanes;
  let r = lane_int l in
  let bin f a b =
    let a = r a in
    let b = r b in
    bind l (Fmt.str "V.%s %s %s" f a b)
  in
  match e with
  | T.Int n -> const l n
  | T.Ref (T.I, n) -> (
      match Hashtbl.find_opt l.taken n with
      | Some v -> v
      | None ->
          let shift, width = l.field n in
          let w =
            if shift = 0 then "w"
            else bind l (Fmt.str "V.shift_right_logical %d w" shift)
          in
          let v =
            if shift + width = 32 then w
            else
              bind l (Fmt.str "V.logand %s %s" w (const l ((1 lsl width) - 1)))
          in
          Hashtbl.add l.taken n v;
          v)
  | T.Add (a, b) -> bin "add" a b
  | T.Sub (a, b) -> bin "sub" a b
  | T.Land (a, b) -> bin "logand" a b
  | T.Lor (a, b) -> bin "logor" a b
  | T.Lxor (a, b) -> bin "logxor" a b
  | T.Lsl (a, T.Int k) -> bind l (Fmt.str "V.shift_left %d %s" k (r a))
  | T.Lsr (a, T.Int k) -> bind l (Fmt.str "V.shift_right_logical %d %s" k (r a))
  | T.Cast (`U64, a) -> r a
  | T.Cast (w, a) ->
      let m = match w with `U8 -> 0xFF | `U16 -> 0xFFFF | _ -> 0xFFFF_FFFF in
      let a' = r a in
      if snd (l.range a) <= m then a'
      else bind l (Fmt.str "V.logand %s %s" a' (const l m))
  | T.If_then_else (c, a, b) ->
      let c = lane_bool l c in
      let a = r a in
      let b = r b in
      let a = bind l (Fmt.str "V.logand %s %s" c a) in
      let nc = bind l (Fmt.str "V.lognot %s" c) in
      let b = bind l (Fmt.str "V.logand %s %s" nc b) in
      bind l (Fmt.str "V.logor %s %s" a b)
  | T.Previous (_, inner) ->
      let k = !(l.lag) in
      incr l.lag;
      let v = r inner in
      l.updates := (k, v) :: !(l.updates);
      bind l (Fmt.str "V.before !l%d %s" k v)
  | _ -> raise No_lanes

and lane_bool l (e : bool T.expr) =
  let b = lane_bool l and i = lane_int l in
  let ints : type a. a T.expr -> a T.expr -> string * string =
   fun x y ->
    match (R.as_int x, R.as_int y, R.as_bool x, R.as_bool y) with
    | Some x, Some y, _, _ ->
        let x = i x in
        (x, i y)
    | _, _, Some x, Some y ->
        let x = b x in
        (x, b y)
    | _ -> assert false
  in
  let op f (x, y) = bind l (Fmt.str "V.%s %s %s" f x y) in
  let neg v = bind l (Fmt.str "V.lognot %s" v) in
  match e with
  | T.Bool true -> const l (-1)
  | T.Bool false -> const l 0
  | T.Eq (x, y) -> op "equal" (ints x y)
  | T.Ne (x, y) -> neg (op "equal" (ints x y))
  | T.Gt (x, y) -> op "greater" (ints x y)
  | T.Lt (x, y) ->
      let x, y = ints x y in
      op "greater" (y, x)
  | T.Le (x, y) -> neg (op "greater" (ints x y))
  | T.Ge (x, y) ->
      let x, y = ints x y in
      neg (op "greater" (y, x))
  | T.And (x, y) ->
      let x = b x in
      op "logand" (x, b y)
  | T.Or (x, y) ->
      let x = b x in
      op "logor" (x, b y)
  | T.Not x -> neg (b x)
  | T.Ref _ -> .

(* A condition, or its negation where that saves the complement: the lanes
   of [e] or of [not e], and which. *)
let lane_cond l (e : bool T.expr) =
  match e with
  | T.Ne (x, y) -> (lane_bool l (T.Eq (x, y)), true)
  | T.Not x -> (lane_bool l x, true)
  | _ -> (lane_bool l e, false)

(* The records of a block, at most [2{^28}] groups, and fewer for a sum,
   whose lanes may not pass [2{^31}]. *)
let block l leaves =
  List.fold_left
    (fun b (Leaf x) ->
      match (x.kind, x.int) with
      | `Sum, Some e ->
          Stdlib.min b (Stdlib.max 1 (0x7FFF_FFFF / (snd (l.range e) + 1) / 4))
      | _ -> b)
    (1 lsl 28) leaves

(* The leaves of [r] in lanes: each one's index, combiner, lane value or
   condition, and whether the condition is negated. *)
let lane_leaves l r =
  List.mapi
    (fun i (Leaf x) ->
      match (x.kind, x.int, x.cond) with
      | `Sum, Some e, _ -> (i, `Sum, lane_int l e, false)
      | `Min, Some e, _ -> (i, `Min, lane_int l e, false)
      | `Max, Some e, _ -> (i, `Max, lane_int l e, false)
      | k, _, Some c ->
          let m, neg = lane_cond l c in
          (i, k, m, neg)
      | _ -> assert false)
    (leaves r)

(* A group's body: its four records loaded, reduced into the accumulators,
   and the carries moved on. *)
let lane_body l accs =
  let body = Buffer.create 1024 in
  let bf fmt = Fmt.kstr (fun s -> Buffer.add_string body s) fmt in
  bf "let w = V.gather buf !off stride in\n%s" (Buffer.contents l.out);
  List.iter
    (fun (i, k, v, neg) ->
      match (k, neg) with
      | `Sum, _ -> bf "a%d := V.add !a%d %s;\n" i i v
      | `Min, _ -> bf "a%d := V.min !a%d %s;\n" i i v
      | `Max, _ -> bf "a%d := V.max !a%d %s;\n" i i v
      | `Count, _ -> bf "a%d := V.sub !a%d %s;\n" i i v
      (* [any e]: some lane of [e]; [all e]: no lane of [not e]. *)
      | `Any, false | `All, true -> bf "a%d := V.logor !a%d %s;\n" i i v
      | `Any, true | `All, false ->
          bf "a%d := V.logor !a%d (V.lognot %s);\n" i i v)
    accs;
  List.iter (fun (k, v) -> bf "l%d := %s;\n" k v) (List.rev !(l.updates));
  bf "off := !off + step;\n";
  Buffer.contents body

(* Each accumulator of a block combined into its leaf's. *)
let pp_lane_combine b accs =
  let pf fmt = Fmt.kstr (fun s -> Buffer.add_string b s) fmt in
  if List.exists (fun (_, k, _, neg) -> k = `Count && neg) accs then
    pf "let records = 4 * (stop - start) in\n";
  let lanes f i =
    Fmt.str
      "%s (%s (V.get !a%d 0) (V.get !a%d 1)) (%s (V.get !a%d 2) (V.get !a%d 3))"
      f f i i f i i
  in
  List.iter
    (fun (i, k, _, neg) ->
      match (k, neg) with
      | `Sum, _ | `Count, false -> pf "r%d := !r%d + V.sum !a%d;\n" i i i
      | `Count, true -> pf "r%d := !r%d + records - V.sum !a%d;\n" i i i
      | `Min, _ ->
          pf "r%d := Stdlib.min !r%d (%s);\n" i i (lanes "Stdlib.min" i)
      | `Max, _ ->
          pf "r%d := Stdlib.max !r%d (%s);\n" i i (lanes "Stdlib.max" i)
      | `Any, _ -> pf "if not (V.is_all_zero !a%d) then r%d := true;\n" i i
      | `All, _ -> pf "if not (V.is_all_zero !a%d) then r%d := false;\n" i i)
    accs

(* The function [lanes ~stride n] of the reduction [r] of [t], which
   reduces the first [n / 4 * 4] of the [n] slots of [stride] bytes from
   offset 0 of [buf], into its accumulators and carries, and answers how
   many; or [None] where the reduction has no lanes. *)
let lanes_ml t fields ~lane ~range =
  let (R r) = t.reduction in
  let field n =
    match lane (fst (List.assoc n fields)) with
    | Some (s, w) when s + w <= 32 -> (s, w)
    | _ -> raise No_lanes
  in
  let l =
    {
      out = Buffer.create 1024;
      consts = Hashtbl.create 8;
      fresh = ref 0;
      field;
      range;
      lag = ref 0;
      updates = ref [];
      taken = Hashtbl.create 8;
    }
  in
  match lane_leaves l r with
  | exception No_lanes -> None
  | accs ->
      let b = Buffer.create 2048 in
      let pf fmt = Fmt.kstr (fun s -> Buffer.add_string b s) fmt in
      let lags = Reduce.previous r in
      pf "let[@inline] lanes ~stride n =\nlet module V = Wire_runtime.Vec in\n";
      Hashtbl.iter (fun n v -> pf "let %s = V.v %d in\n" v n) l.consts;
      List.iteri (fun k _ -> pf "let l%d = ref (V.v !p%d) in\n" k k) lags;
      pf
        "let groups = n / 4 in\n\
         let g = ref 0 and off = ref 0 and step = 4 * stride in\n\
         while !g < groups do\n\
         let start = !g in\n\
         let stop = Stdlib.min groups (start + %d) in\n"
        (block l (leaves r));
      List.iter
        (fun (i, k, _, _) ->
          pf "let a%d = ref (V.v %s) in\n" i
            (if k = `Min then "0x7FFF_FFFF" else "0"))
        accs;
      let body = lane_body l accs in
      (* Two groups a turn, so the loop tests its bound and polls once per
         eight records. *)
      pf "while !g + 2 <= stop do\n%s%sg := !g + 2\ndone;\n" body body;
      pf "if !g < stop then begin\n%sincr g\nend;\n" body;
      pp_lane_combine b accs;
      pf "done;\n";
      List.iteri
        (fun k _ -> pf "if groups > 0 then p%d := V.get !l%d 3;\n" k k)
        lags;
      pf "groups * 4\nin\n";
      Some (Buffer.contents b)

(* {2 The function} *)

let step_of name = name ^ "_step"

(* What [f] does with a record: each leaf combined. *)
let scalar_stmts r ~var ~prev =
  let k = ref 0 in
  List.mapi
    (fun i (Leaf l) ->
      match (l.kind, l.int, l.cond) with
      | `Sum, Some e, _ -> Fmt.str "r%d := !r%d + %s" i i (int_ ~var ~prev k e)
      | `Min, Some e, _ ->
          Fmt.str "(let v = %s in if v < !r%d then r%d := v)"
            (int_ ~var ~prev k e) i i
      | `Max, Some e, _ ->
          Fmt.str "(let v = %s in if v > !r%d then r%d := v)"
            (int_ ~var ~prev k e) i i
      | `Count, _, Some c ->
          Fmt.str "if %s then incr r%d" (bool_ ~var ~prev k c) i
      | `Any, _, Some c ->
          Fmt.str "if %s then r%d := true" (bool_ ~var ~prev k c) i
      | `All, _, Some c ->
          Fmt.str "if not %s then r%d := false" (bool_ ~var ~prev k c) i
      | _ -> assert false)
    (leaves r)

(* The head of the function: its accumulators and carries, [f] and
   [answer]. *)
let pp_head ppf t fields =
  let (R r) = t.reduction in
  let label n = (fst (List.assoc n fields)).label in
  let var n = label n in
  let prev i = Fmt.str "!p%d" i in
  let lags = Reduce.previous r in
  Fmt.pf ppf
    "let[@inline] %s ?stride ?offs ?lens buf : (%s, Wire_runtime.Error.t * %s) \
     result =@\n\
     let exception Refused of unit in@\n\
     let stop () = raise_notrace (Refused ()) in@\n\
     let init = () in@\n"
    t.name (ocaml_type r) (ocaml_type r);
  List.iteri
    (fun i (Leaf l) -> Fmt.pf ppf "let r%d = ref %s in@\n" i (identity l.kind))
    (leaves r);
  List.iteri
    (fun i (first, _) ->
      Fmt.pf ppf "let p%d = ref %s in@\n" i
        (int_ ~var:(fun _ -> assert false) ~prev (ref 0) first))
    lags;
  Fmt.pf ppf "let[@inline always] f () %s =@\n%s;@\n"
    (String.concat " " (List.map (fun (n, _) -> "~" ^ label n) fields))
    (String.concat ";\n" (scalar_stmts r ~var ~prev));
  List.iteri
    (fun i (_, e) ->
      Fmt.pf ppf "let n%d = %s in@\n" i (int_ ~var ~prev (ref 0) e))
    lags;
  List.iteri (fun i _ -> Fmt.pf ppf "p%d := n%d;@\n" i i) lags;
  Fmt.pf ppf
    "()@\n\
     in@\n\
     let answer = function@\n\
     | Ok () -> Ok %s@\n\
     | Error (e, ()) -> Error (e, %s)@\n\
     in@\n"
    (result r (ref 0))
    (result r (ref 0))

(* The records back to back and in slots through the lanes [text] of
   records of [size] bytes: every slot of [size] bytes or more holds a
   record that passes its check, so the lanes take the first and the walk
   the rest. *)
let through_lanes ppf ~step ~text ~size ~back =
  Fmt.pf ppf "%s" text;
  let rest stride =
    Fmt.str
      "(let n = Bytes.length buf / %s in@\n\
       let first = lanes ~stride:%s n in@\n\
       match %s_frames buf (first * %s) ((n - first) * %s) ~stride:%s ~init ~f \
       ~invalid:stop with@\n\
       | () -> Ok ()@\n\
       | exception Refused () -> Error (slot_error buf ~stride:%s, ()))"
      stride stride step stride stride stride stride
  in
  ( Fmt.str
      "if Bytes.length buf < %d then (%s)@\n\
       else@\n\
       match %s with@\n\
       | Error _ as e -> e@\n\
       | Ok () ->@\n\
       let length = Bytes.length buf in@\n\
       let whole = length / %d * %d in@\n\
       if whole = length then Ok ()@\n\
       else Error (window_error buf whole (length - whole), ())"
      (4 * size) back
      (rest (string_of_int size))
      size size,
    Fmt.str
      "if stride < %d then@\n\
       answer (@\n\
       match %s_frames buf 0 (Bytes.length buf / stride * stride) ~stride \
       ~init ~f ~invalid:stop with@\n\
       | () -> Ok ()@\n\
       | exception Refused () -> Error (slot_error buf ~stride, ()))@\n\
       else answer %s"
      size step (rest "stride") )

let pp_ml ?lanes ppf ~module_name ~size t fields =
  pp_head ppf t fields;
  let fold = module_name ^ "." ^ t.name in
  let step = step_of t.name in
  let lanes =
    match (lanes, size) with
    | Some (lane, range), Some size when size >= 4 ->
        Option.map (fun text -> (text, size)) (lanes_ml t fields ~lane ~range)
    | _ -> None
  in
  let back, slots =
    match lanes with
    | None ->
        ( Scan_module.fold_back ~fold ~step ~size,
          Fmt.str
            "let len = Bytes.length buf / stride * stride in@\n\
             answer (@\n\
             match %s_frames buf 0 len ~stride ~init ~f ~invalid:stop with@\n\
             | () -> Ok ()@\n\
             | exception Refused () -> Error (slot_error buf ~stride, ()))"
            step )
    | Some (text, size) ->
        (* Fewer than four records go through the fold's own loop. *)
        through_lanes ppf ~step ~text ~size
          ~back:(Scan_module.fold_back ~fold ~step ~size:(Some size))
  in
  Fmt.pf ppf
    "match (stride, offs, lens) with@\n\
     | None, None, None -> answer (%s)@\n\
     | Some stride, None, None ->@\n\
     if stride <= 0 then invalid_arg \"%s: ~stride is not positive\";@\n\
     %s@\n\
     | None, Some offs, Some lens ->@\n\
     answer (@\n\
     match %s_index buf ~offs ~lens ~init ~f ~invalid:stop with@\n\
     | () -> Ok ()@\n\
     | exception Refused () -> Error (frame_error buf ~offs ~lens, ()))@\n\
     | Some _, Some _, _ | Some _, _, Some _ ->@\n\
     invalid_arg \"%s: ~stride with ~offs and ~lens\"@\n\
     | None, Some _, None | None, None, Some _ ->@\n\
     invalid_arg \"%s: ~offs without ~lens\"@\n\
     @\n"
    back fold slots step fold fold

let pp_mli ppf t =
  let (R r) = t.reduction in
  let ty = ocaml_type r in
  Fmt.pf ppf
    "val %s :@\n\
    \  ?stride:int -> ?offs:int array -> ?lens:int array -> bytes ->@\n\
    \  (%s, Wire_runtime.Error.t * %s) result@\n\
     (** [%s buf] is {!Wire.View.reduce} of the module's codec and of the \
     reduction [%s] was generated from: the records lie back to back from \
     offset [0], in the whole slots of [stride] bytes, or in the frames of \
     [lens.(i)] bytes at [offs.(i)]; a refused record stops it with [Error (e, \
     acc)]. Raises [Invalid_argument] as {!Wire.View.reduce} does. *)@\n\
     @\n"
    t.name ty ty t.name t.name
