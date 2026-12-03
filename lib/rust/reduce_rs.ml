open Wire.Private
module T = Types
module R = Reduce
module P = Wire_ocaml.Plan
open Walk

(* {1 The reductions of a module}

   A reduction is a plain loop over the records, each checked by a frame
   function of its own that answers the fields it reads as [i64]s; the loop
   combines them into one accumulator per leaf and keeps the values of the
   [previous] nodes for the next record. A minimum's identity is OCaml's
   [max_int], a maximum's [min_int], and a sum wraps at 63 bits, as OCaml's
   [int] does, so the answers are [View.reduce]'s. *)

let max_int_rs = "4611686018427387903i64"
let min_int_rs = "(-4611686018427387904i64)"

(* The fields at the top of [plan] that hand out a value, by codec name: a
   field of a record the codec holds is named after its path. *)
let rec top = function
  | [] -> []
  | P.Prefix (fields, _) :: rest ->
      List.filter_map
        (fun (f : P.field) ->
          match f.output with
          | Some (o : P.output)
            when o.name = Wire.Private.Names.ocaml_label f.name ->
              Some (f.name, (f, o))
          | _ -> None)
        fields
      @ top rest
  | _ :: rest -> top rest

(* {2 Expressions as Rust over [i64]s} *)

let rec int_ ~var ~prev k (e : int T.expr) =
  let r = int_ ~var ~prev k in
  let bin op a b =
    let a = r a in
    let b = r b in
    Fmt.str "(%s %s %s)" a op b
  in
  match e with
  | T.Int n -> Fmt.str "(%di64)" n
  | T.Ref (T.I, n) -> var n
  | T.Add (a, b) -> bin "+" a b
  | T.Sub (a, b) -> bin "-" a b
  | T.Mul (a, b) -> bin "*" a b
  | T.Div (a, b) | T.Mod (a, b) ->
      let op = match e with T.Div _ -> "/" | _ -> "%" in
      let a = r a in
      let b = r b in
      Fmt.str "{ let d: i64 = %s; if d == 0 { 0 } else { %s %s d } }" b a op
  | T.Land (a, b) -> bin "&" a b
  | T.Lor (a, b) -> bin "|" a b
  | T.Lxor (a, b) -> bin "^" a b
  | T.Lsl (a, b) -> bin "<<" a b
  | T.Lsr (a, b) -> bin ">>" a b
  | T.Cast (`U8, a) -> Fmt.str "(%s & 0xFF)" (r a)
  | T.Cast (`U16, a) -> Fmt.str "(%s & 0xFFFF)" (r a)
  | T.Cast (`U32, a) -> Fmt.str "(%s & 0xFFFF_FFFF)" (r a)
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (c, a, b) ->
      let c = bool_ ~var ~prev k c in
      let a = r a in
      let b = r b in
      Fmt.str "(if %s { %s } else { %s })" c a b
  | T.Previous _ ->
      let i = !k in
      incr k;
      prev i
  | _ -> fail_unsupported "the reduction reads %a" T.pp_expr e

and bool_ ~var ~prev k (e : bool T.expr) =
  let b = bool_ ~var ~prev k and r = int_ ~var ~prev k in
  let cmp : type a. string -> a T.expr -> a T.expr -> string =
   fun op x y ->
    match (R.as_int x, R.as_int y, R.as_bool x, R.as_bool y) with
    | Some x, Some y, _, _ ->
        let x = r x in
        let y = r y in
        Fmt.str "(%s %s %s)" x op y
    | _, _, Some x, Some y ->
        let x = b x in
        let y = b y in
        Fmt.str "(%s %s %s)" x op y
    | _ -> assert false
  in
  match e with
  | T.Bool v -> string_of_bool v
  | T.Eq (x, y) -> cmp "==" x y
  | T.Ne (x, y) -> cmp "!=" x y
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
  | T.Not x -> Fmt.str "!%s" (b x)
  | T.Ref _ -> .

(* {2 The leaves} *)

type leaf =
  | Int_leaf of [ `Sum | `Min | `Max ] * int T.expr
  | Bool_leaf of [ `Count | `Any | `All ] * bool T.expr

let rec leaves : type a. a R.t -> leaf list = function
  | R.Sum e -> [ Int_leaf (`Sum, e) ]
  | R.Min e -> [ Int_leaf (`Min, e) ]
  | R.Max e -> [ Int_leaf (`Max, e) ]
  | R.Count e -> [ Bool_leaf (`Count, e) ]
  | R.Any e -> [ Bool_leaf (`Any, e) ]
  | R.All e -> [ Bool_leaf (`All, e) ]
  | R.Pair (a, b) -> leaves a @ leaves b

let rec rust_type : type a. a R.t -> string = function
  | R.Sum _ | R.Min _ | R.Max _ | R.Count _ -> "i64"
  | R.Any _ | R.All _ -> "bool"
  | R.Pair (a, b) -> Fmt.str "(%s, %s)" (rust_type a) (rust_type b)

let rec result : type a. a R.t -> int ref -> string =
 fun r k ->
  match r with
  | R.Pair (a, b) ->
      let a = result a k in
      let b = result b k in
      Fmt.str "(%s, %s)" a b
  | _ ->
      let i = !k in
      incr k;
      Fmt.str "r%d" i

let identity = function
  | Int_leaf (`Sum, _) | Bool_leaf (`Count, _) -> ("i64", "0")
  | Int_leaf (`Min, _) -> ("i64", max_int_rs)
  | Int_leaf (`Max, _) -> ("i64", min_int_rs)
  | Bool_leaf (`Any, _) -> ("bool", "false")
  | Bool_leaf (`All, _) -> ("bool", "true")

(* {2 The function} *)

let fields ~codec ~name plan r =
  let top = top (P.nodes plan) in
  List.map
    (fun n ->
      match List.assoc_opt n top with
      | Some (_, o) -> (n, o)
      | None ->
          Fmt.kstr (refuse ~codec)
            "the reduction %s reads %S, which no walk hands out" name n)
    (R.reads r)

let tuple = function
  | [] -> "()"
  | [ x ] -> Fmt.str "(%s,)" x
  | xs -> Fmt.str "(%s)" (String.concat ", " xs)

let indent = "                        "

(* [<name>_frame], which checks a record and answers the [fields] it reads
   as [i64]s. *)
let pp_frame ppf ~name plan fields =
  let outputs = List.map snd fields in
  let value (o : P.output) =
    if o.is_bool then Fmt.str "(%s as i64)" o.id
    else Fmt.str "((%s) as i64)" (output_value o)
  in
  let code, _ =
    body ~depth:1 plan outputs ~frame:"frame" ~finish:(fun _ ->
        [ Fmt.str "Some(%s)" (tuple (List.map value outputs)) ])
  in
  Fmt.pf ppf
    "#[inline(always)]\nfn %s_frame(frame: &[u8]) -> Option<%s> {\n%s}\n\n" name
    (tuple (List.map (fun _ -> "i64") fields))
    code

(* The body of the loop for a record the frame function answers as [t]:
   each leaf combined, then each carry moved on. *)
let record r ~var ~prev fields =
  let k = ref 0 in
  let stmts =
    List.mapi
      (fun i -> function
        | Int_leaf (`Sum, e) ->
            Fmt.str "r%d = (r%d.wrapping_add(%s) << 1) >> 1;" i i
              (int_ ~var ~prev k e)
        | Int_leaf (`Min, e) ->
            Fmt.str "r%d = r%d.min(%s);" i i (int_ ~var ~prev k e)
        | Int_leaf (`Max, e) ->
            Fmt.str "r%d = r%d.max(%s);" i i (int_ ~var ~prev k e)
        | Bool_leaf (`Count, c) ->
            Fmt.str "if %s { r%d += 1; }" (bool_ ~var ~prev k c) i
        | Bool_leaf (`Any, c) ->
            Fmt.str "if %s { r%d = true; }" (bool_ ~var ~prev k c) i
        | Bool_leaf (`All, c) ->
            Fmt.str "if !%s { r%d = false; }" (bool_ ~var ~prev k c) i)
      (leaves r)
  in
  let lags = R.previous r in
  let updates =
    List.mapi
      (fun i (_, e) ->
        Fmt.str "let n%d: i64 = %s;" i (int_ ~var ~prev (ref 0) e))
      lags
    @ List.mapi (fun i _ -> Fmt.str "p%d = n%d;" i i) lags
  in
  String.concat ("\n" ^ indent)
    (Fmt.str "let %s = t;"
       (tuple (List.mapi (fun i _ -> Fmt.str "x%d" i) fields))
     :: stmts
    @ updates)

(* The loop over records back to back, of [size] bytes or measured by
   [end_at]. *)
let back ~size ~frame ~record ~result =
  match size with
  | Some 0 ->
      "            panic!(\"reduce: records of no bytes back to back\");\n"
  | Some n ->
      Fmt.str
        "            let mut records = buf.chunks_exact(%d);\n\
        \            for (i, frame) in (&mut records).enumerate() {\n\
        \                match %s(frame) {\n\
        \                    Some(t) => {\n\
         %s%s\n\
        \                    }\n\
        \                    None => return Err((window_error(buf, i * %d, \
         buf.len() - i * %d), %s)),\n\
        \                }\n\
        \            }\n\
        \            let rest = records.remainder().len();\n\
        \            if rest > 0 {\n\
        \                let off = buf.len() - rest;\n\
        \                return Err((window_error(buf, off, rest), %s));\n\
        \            }\n\
        \            Ok(%s)\n"
        n frame indent record n n result result result
  | None ->
      Fmt.str
        "            let mut off = 0usize;\n\
        \            while off < buf.len() {\n\
        \                match %s(&buf[off..]) {\n\
        \                    Some(t) => {\n\
         %s%s\n\
        \                    }\n\
        \                    None => return Err((window_error(buf, off, \
         buf.len() - off), %s)),\n\
        \                }\n\
        \                match end_at(buf, off as i64).and_then(|e| \
         usize::try_from(e).ok()) {\n\
        \                    Some(next) if next > off => off = next,\n\
        \                    _ => return Ok(%s),\n\
        \                }\n\
        \            }\n\
        \            Ok(%s)\n"
        frame indent record result result result

(* The head of [name]: its documentation, its signature and the
   accumulators and carries of [r], at their first values. *)
let pp_head ppf ~name ~prev r =
  let ty = rust_type r in
  Fmt.pf ppf
    "/// The reduction `%s` of the records of `buf`, each checked as\n\
     /// [`check`] does, where `records` places them; a record in a slot or a\n\
     /// frame is checked in its window alone. A refused record stops it with\n\
     /// `Err((e, acc))`, `e` the error [`validate`] answers on its window and\n\
     /// `acc` the reduction of the records before it.\n\
     ///\n\
     /// # Panics\n\
     ///\n\
     /// If the stride of [`Records::Slots`] is 0, and if the slices of\n\
     /// [`Records::Frames`] differ in length.\n\
     #[inline]\n\
     #[allow(unused_mut, unused_variables, unused_parens)]\n\
     pub fn %s(buf: &[u8], records: Records<'_>) -> Result<%s, (Error, %s)> {\n"
    name name ty ty;
  List.iteri
    (fun i l ->
      let t, v = identity l in
      Fmt.pf ppf "    let mut r%d: %s = %s;\n" i t v)
    (leaves r);
  List.iteri
    (fun i (first, _) ->
      Fmt.pf ppf "    let mut p%d: i64 = %s;\n" i
        (int_ ~var:(fun _ -> assert false) ~prev (ref 0) first))
    (R.previous r)

(* The loops over slots and frames, each record handled by [record]. *)
let pp_places ppf ~name ~frame ~record ~result ~back =
  Fmt.pf ppf
    "    match records {\n\
    \        Records::BackToBack => {\n\
     %s        }\n\
    \        Records::Slots(stride) => {\n\
    \            assert!(stride > 0, \"%s: a stride of 0\");\n\
    \            for (i, frame) in buf.chunks_exact(stride).enumerate() {\n\
    \                match %s(frame) {\n\
    \                    Some(t) => {\n\
     %s%s\n\
    \                    }\n\
    \                    None => return Err((window_error(buf, i * stride, \
     stride), %s)),\n\
    \                }\n\
    \            }\n\
    \            Ok(%s)\n\
    \        }\n\
    \        Records::Frames(offs, lens) => {\n\
    \            assert!(offs.len() == lens.len(), \"%s: offs and lens differ \
     in length\");\n\
    \            for (&off, &len) in offs.iter().zip(lens) {\n\
    \                match off.checked_add(len).and_then(|end| \
     buf.get(off..end)).and_then(%s) {\n\
    \                    Some(t) => {\n\
     %s%s\n\
    \                    }\n\
    \                    None => return Err((window_error(buf, off, len), %s)),\n\
    \                }\n\
    \            }\n\
    \            Ok(%s)\n\
    \        }\n\
    \    }\n\
     }\n\n"
    back name frame indent record result result name frame indent record result
    result

let pp ppf ~codec ~size plan (name, Wire_ocaml.R r) =
  let fields = fields ~codec ~name plan r in
  let var n =
    let rec index i = function
      | [] -> assert false
      | (m, _) :: rest -> if m = n then i else index (i + 1) rest
    in
    Fmt.str "x%d" (index 0 fields)
  in
  let prev i = Fmt.str "p%d" i in
  pp_frame ppf ~name plan fields;
  let frame = name ^ "_frame" in
  let record = record r ~var ~prev fields in
  let result = result r (ref 0) in
  pp_head ppf ~name ~prev r;
  pp_places ppf ~name ~frame ~record ~result
    ~back:(back ~size ~frame ~record ~result)
