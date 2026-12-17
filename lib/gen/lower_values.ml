(* The values of a record of variable size as code: the record it decodes
   to, the variants of its casetypes and unions, [of_view], which reads them
   through the views' accessors, and the walks that measure and write a
   record, with [decode] and [encode] over them. *)

open Wire.Private
open Layout
module T = Types
open Plan
open Lower_fields
module R = Records
module W = Lower_walk
module C = Lower_check

(* {1 The values}

   A record of variable size decodes to the record of its values: an
   optional field is an option, bytes a string or a slice, an array or a
   repeat a list, a casetype or a union the variant of its module's values, a
   record a field holds its module's. [encode_at ~write] walks the record's
   plan from a position with the plain value of every scalar bound first,
   writing where [write] holds; [size] is the walk that writes nothing, so
   measuring and writing cannot disagree on where a field goes. A size, a
   presence or a where clause the values break is refused, as the codec's
   encoder refuses bytes its decoder would. *)

let named (s : T.struct_) =
  List.filter_map
    (fun (fld, l) -> Option.map (fun l -> (l, fld)) l)
    (List.combine s.fields (Plan.labels s))

let member (r : R.record) p = List.find_opt p r.members

let label_of_presence (o : output) =
  let suffix = "_present" in
  let n = String.length o.name - String.length suffix in
  if n > 0 && String.ends_with ~suffix o.name then Some (String.sub o.name 0 n)
  else None

let choice_of r l =
  member r (function
    | R.Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some l
    | _ -> false)

let scalar_of r l =
  member r (function R.Scalar { field; _ } -> field.label = l | _ -> false)

let bytes_of r l = member r (function R.Bytes b -> b.label = l | _ -> false)

let elements_of r l =
  member r (function R.Elements e -> e.label = l | _ -> false)

let sub_of r l =
  member r (function R.Sub { sub; _ } -> sub.path = Some [ l ] | _ -> false)

let some x = Ir.Make ("Some", [ x ])
let none = Ir.Make ("None", [])
let lt a b = Ir.Cmp (Int, Signed, Lt, a, b)
let ne a b = Ir.Cmp (Int, Signed, Ne, a, b)
let add a b = Ir.Op (Int, Add, a, b)
let sub a b = Ir.Op (Int, Sub, a, b)

(* The module of the record of codec [id]. *)
let module_of_id (all : R.t) id =
  match List.find_opt (fun (r : R.record) -> r.id = id) all.records with
  | Some { module_name = Some m; _ } -> m
  | _ -> fail "the record of codec %d" id

let md_of_sub all (s : sub) =
  match (R.record_of_sub all s).module_name with
  | Some m -> m
  | None -> fail "the root, held by a field"

(* What the values of [r] read: its views' accessors, by name, and the type
   of the values of each map [~maps] names, by its path. *)
type vals = {
  target : Target.t;
  maps : (string * string) list;
  all : R.t;
  r : R.record;
  accessors : Ir.fn list;
}

(* The accessor [of_view] reads the member [m] through: a record a field
   holds through its view, [sub_<field>], which the accessor of the record
   copies. *)
let accessor_name = function
  | R.Sub { name; _ } -> R.sub_name name
  | m -> R.member_name m

let accessor_ty vc m =
  let n = accessor_name m in
  match List.find_opt (fun (f : Ir.fn) -> f.name = n) vc.accessors with
  | Some f -> f.ret
  | None -> fail "the accessor %s" n

(* [e] where it is [Some x]: [x], else the [None] of the function. *)
let got e ty =
  let x = Ir.var "x" ty in
  Ir.Match (e, [ ("Some", [ x ], Var x); ("None", [], Return none) ])

(* The record the view [s] of the module [md] holds. *)
let record_of md s =
  got (Call (md ^ ".of_view", [ (Pos, s) ])) (Named (md ^ ".record"))

(* The type of the field [l] of type [typ] and its value from the view [v]. *)
let rec value : type a. vals -> Ir.t -> string -> a T.typ -> Ir.ty * Ir.t =
 fun vc v l typ ->
  let acc m = Ir.Call (accessor_name m, [ (Pos, v) ]) in
  match choice_of vc.r l with
  | Some (R.Choice { module_name = md; switch = sw; arms; _ } as m) ->
      let arm (a, body) =
        let _, tys =
          Lower_views.case_types ~target:vc.target ~maps:vc.maps vc.all sw `View
            (a, body)
        in
        let xs = List.map (Ir.var "c") tys in
        let vs = List.map (fun x -> Ir.Var x) xs in
        let vs =
          match (body, List.rev vs) with
          | R.Held s, last :: rest ->
              List.rev (record_of (md_of_sub vc.all s) last :: rest)
          | _ -> vs
        in
        (md ^ ".t." ^ a.ctor, xs, Ir.Make (md ^ ".record." ^ a.ctor, vs))
      in
      let c = Ir.var "c" (Named (md ^ ".t")) in
      ( Named (md ^ ".record"),
        Match
          ( acc m,
            [
              ("Some", [ c ], Match (Var c, List.map arm arms));
              ("None", [], Return none);
            ] ) )
  | _ -> value_of vc v l typ

and value_of : type a. vals -> Ir.t -> string -> a T.typ -> Ir.ty * Ir.t =
 fun vc v l typ ->
  let missing () = fail "no accessor for %s" l in
  let acc m = Ir.Call (accessor_name m, [ (Pos, v) ]) in
  let read m = (accessor_ty vc m, acc m) in
  match typ with
  | T.Optional { inner; _ } -> (
      match sub_of vc.r l with
      | Some (R.Sub { sub = s; _ } as m) ->
          let md = md_of_sub vc.all s in
          let x = Ir.var "s" (Named (md ^ ".t")) in
          ( Option (Named (md ^ ".record")),
            Match
              ( acc m,
                [
                  ("Some", [ x ], some (record_of md (Var x)));
                  ("None", [], none);
                ] ) )
      | _ -> (
          (* Its accessor answers the option. *)
          match value vc v l inner with
          | (Option _, _) as r -> r
          | _ -> missing ()))
  | T.Single_elem { elem; _ } -> value vc v l elem
  | T.Where { inner; _ } -> value vc v l inner
  | T.Enum { base; _ } -> value vc v l base
  | T.Map { inner; _ } -> value vc v l inner
  | T.Optional_or { inner; _ } -> value vc v l inner
  | T.Unit -> (Unit, Seq [])
  | T.Codec { codec_id; _ } -> (
      match sub_of vc.r l with
      | Some m ->
          let md = module_of_id vc.all codec_id in
          let x = Ir.var "s" (Named (md ^ ".t")) in
          ( Named (md ^ ".record"),
            Match
              ( acc m,
                [
                  ("Some", [ x ], record_of md (Var x));
                  ("None", [], Return none);
                ] ) )
      | None -> missing ())
  | T.Array _ | T.Repeat _ -> (
      match elements_of vc.r l with
      | Some
          (R.Elements { node = Elems { elem = Some s; _ }; presence; _ } as m)
        -> (
          let md = md_of_sub vc.all s in
          let x = Ir.var "e" (Named (md ^ ".t")) in
          let records xs : Ir.t =
            Each
              {
                vars = [ x ];
                over = Items xs;
                body = record_of md (Var x);
                collect = true;
              }
          in
          let ty = Ir.List (Named (md ^ ".record")) in
          let xs =
            Ir.var "xs" (match accessor_ty vc m with Option t | t -> t)
          in
          match presence with
          | None -> (ty, Let (xs, acc m, records xs))
          | Some _ ->
              ( Option ty,
                Match
                  ( acc m,
                    [ ("Some", [ xs ], some (records xs)); ("None", [], none) ]
                  ) ))
      | Some m -> read m
      | None -> missing ())
  | _ -> (
      match (scalar_of vc.r l, bytes_of vc.r l) with
      | None, Some (R.Bytes { slice = false; _ } as m) -> (
          (* A byte array's value is a copy of its bytes, which a Rust
             accessor lends. *)
          match read m with
          | Fixed (n, Slice), x -> (Fixed (n, String), x)
          | Option (Fixed (n, Slice)), x -> (Option (Fixed (n, String)), x)
          | r -> r)
      | Some m, _ | None, Some m -> read m
      | None, None -> missing ())

(* The type of the values of [r] and its [of_view]. *)
let record_values vc =
  let v = Ir.var "v" (Named "t") in
  let fields =
    List.map
      (fun (l, T.Field f) -> (l, value vc (Var v) l f.field_typ))
      (named vc.r.struct_)
  in
  if fields = [] then fail "a record of no named field";
  let xs = List.map (fun (l, (ty, _)) -> Ir.var l ty) fields in
  let body =
    List.fold_right2
      (fun x (_, (_, e)) b -> Ir.Let (x, e, b))
      xs fields
      (some (Make ("record", List.map (fun x -> Ir.Var x) xs)))
  in
  ( Ir.Record
      {
        name = "record";
        fields = List.map (fun (l, (ty, _)) -> (l, ty)) fields;
        pp = true;
        abstract = false;
        mutable_ = [];
        same = None;
        doc =
          (if vc.target.rustdoc then
             Fmt.str
               "The records of `%s`, decoded: an optional field is an \
                `Option`, a field of bytes borrows the buffer it was decoded \
                from, a record a field holds is its module's `Record`."
               vc.r.codec_name
           else
             Fmt.str
               "The type for the records of [%s]: an optional field is an \
                option, a field of bytes a slice of the buffer it was decoded \
                from or a string, a record a field holds its module's."
               vc.r.codec_name);
      },
    fn "of_view" [ (Pos, v) ] (Option (Named "record")) body )

(* {2 Encoding} *)

(* The walk that measures a record and, where [write] holds, writes it in
   [buf]: [env] the plain value of each scalar bound, [ins] those an
   expression reads, and [vals] the value of each field the walk writes
   whole, by its label. *)
type enc = {
  vc : vals;
  codec : string;
  buf : Ir.var;
  write : Ir.var;
  env : Ir.t Smap.t;
  ins : field list;
  vals : (string * Ir.t) list;
}

let rust e = e.vc.target.slices

(* What the walk answers where the values break the record: OCaml raises,
   as the codec's encoder does; Rust leaves with the codec's error. *)
let refuse e ~at what : Ir.t =
  if rust e then Fail (Err { at; field = []; error = Constraint (Field, None) })
  else Invalid_arg (e.codec ^ ": " ^ what)

let refuse_if e ~at c what k : Ir.t = If (c, refuse e ~at what, k)

(* [k], refused where the size [n] is negative. *)
let negative e ~at n k =
  match n with
  | Ir.Int (_, n) when n >= 0L -> k
  | n -> refuse_if e ~at (lt n (int 0)) "a negative size" k

(* [k q], [q] bound to [x]. *)
let step x k =
  match x with
  | Ir.Var _ | Int _ -> k x
  | _ ->
      let q = Ir.var "p" (Rep Int) in
      Ir.Let (q, x, k (Ir.Var q))

(* The position the walk [f] of a record answers, from Rust's [Ok]. *)
let call_pos e f args k =
  if rust e then
    let q = Ir.var "p" (Rep Int) and x = Ir.var "e" Err in
    Ir.Match
      ( Call (f, args),
        [ ("Ok", [ q ], k (Ir.Var q)); ("Err", [ x ], Fail (Var x)) ] )
  else step (Call (f, args)) k

(* [k w], the term [w] of the walk that holds the bound values, an
   expression read in it. *)
let in_walk e ~at k =
  let plan = e.vc.r.plan in
  W.run e.vc.target
    { plan with nodes = []; inputs = e.ins; results = [] }
    (Place End) ~inputs:e.env ~win:(Ir.var "w" Window)
    ~limit:(W.int e.vc.target.pos 0) ~known:0
    ~fail:(fun _ _ -> refuse e ~at "an expression of its values fails")
    ~accept:(fun w _ -> k w)

let int_of e ~at (x : int T.expr) k =
  in_walk e ~at (fun w ->
      step (W.conv ~from:(W.values_rep w) ~into:Int (W.term w x)) k)

let cond_of e ~at (c : bool T.expr) k =
  in_walk e ~at (fun w ->
      match W.term w (T.If_then_else (c, T.Int 1, T.Int 0)) with
      | If (c, _, _) -> k c
      | x -> k (Cmp (W.values_rep w, Signed, Ne, x, W.int (W.values_rep w) 0)))

(* [k w] with [w] the [len] bytes at [at] of the buffer, where the walk
   writes. *)
let window e ~at ~len k : Ir.t =
  let w = Ir.var "w" Window and buf = e.buf in
  If
    ( Var e.write,
      Guard
        {
          win = w;
          of_ = Var buf;
          at;
          len;
          fails =
            Or (lt at (int 0), Or (lt len (int 0), lt (sub (Length buf) len) at));
          rest = None;
          ok = k w;
          fail = refuse e ~at "a field leaves the buffer";
        },
      Seq [] )

(* The walk of the record [md]'s module from [p], [x] its value. *)
let sub_walk e md x ~p k =
  call_pos e (md ^ ".encode_at")
    [ (Lab "write", Var e.write); (Pos, x); (Pos, Var e.buf); (Pos, p) ]
    k

(* The [n] bytes of [w] from [at] set to zero, one at a time. *)
let zeros w ~at n : Ir.t =
  let i = Ir.var "i" (Rep Int) and b = Ir.var "b" Window in
  Mut
    ( i,
      int 0,
      While
        ( lt (Var i) n,
          Seq
            [
              Within
                {
                  win = b;
                  of_ = Var w;
                  at = add at (Var i);
                  known = 1;
                  in_ = store b 0 1 Big (int 0);
                };
              Set (i, add (Var i) (int 1));
            ] ) )

(* The [n] bytes of the window [w] holding [v], an [int] of 63 bits, in the
   byte order [endian], as [UInt63.set_be] and [set_le] write it: byte [i]
   of the [n] the bits from [8 * k] of [v], [k] counted from the last byte
   for [Big], 0 from 64. *)
let uint_bytes w ~endian n v : Ir.t =
  let i = Ir.var "i" (Rep Int) and b = Ir.var "b" Window in
  let k = Ir.var "k" (Rep Int) in
  let shift = Ir.Op (Int, Mul, Var k, int 8) in
  let byte =
    Ir.If
      ( Cmp (Int, Signed, Ge, Var k, int 8),
        int 0,
        Op (Int, And, Op (Int, Shr, v, shift), int 0xff) )
  in
  Mut
    ( i,
      int 0,
      While
        ( lt (Var i) n,
          Seq
            [
              Let
                ( k,
                  (match (endian : T.endian) with
                  | Big -> sub (sub n (int 1)) (Var i)
                  | Little -> Var i),
                  Within
                    {
                      win = b;
                      of_ = Var w;
                      at = Var i;
                      known = 1;
                      in_ = store b 0 1 Big byte;
                    } );
              Set (i, add (Var i) (int 1));
            ] ) )

(* The bytes [x] as a string or a slice, written at [at] of [w]. *)
let blit e w ~at (x : Ir.t) : Ir.t =
  if rust e then Rt ("put", [ (Pos, Var w); (Pos, at); (Pos, x) ])
  else
    let s =
      match x with
      | Var { ty = Slice | Fixed (_, Slice); _ } ->
          Ir.Apply (Extern "Bytesrw.Bytes.Slice.to_string", [ (Pos, x) ])
      | x -> x
    in
    let b = Ir.var "b" Window in
    Within
      {
        win = b;
        of_ = Var w;
        at;
        known = 0;
        in_ = Rt ("Unchecked.blit_string", [ (Pos, s); (Pos, Var b) ]);
      }

(* The tests a value of [f] must pass before it is stored, as the codec's
   writers make them: a bitfield's width, a [uint]'s bytes, the length of
   bytes. *)
let value_checks e ~at (f : field) (x : Ir.t) (bytes : Ir.var option) k =
  let length n v =
    if rust e then
      refuse_if e ~at
        (ne (Length v) (int n))
        "a field of bytes does not have its size" k
    else
      Seq
        [
          Ir.If
            ( ne (Length v) (int n),
              Rt
                ( "Errors.byte_length",
                  [ (Lab "expected", int n); (Lab "actual", Length v) ] ),
              Seq [] );
          k;
        ]
  in
  match (f.store, bytes) with
  | Bytes n, Some v -> length n v
  | Bytes _, None -> k
  | _ when rust e -> (
      match too_wide f x with
      | None -> k
      | Some (_, test) -> If (test, Fail (out_of_range_error ~at f x), k))
  | Bits { width; _ }, _ when not f.bit ->
      Seq
        [
          Rt ("Errors.check_unsigned", [ (Lab "bits", int width); (Pos, x) ]); k;
        ]
  | Num { kind = Uint; bytes; _ }, _ ->
      Seq
        [
          Rt
            ( "UInt63.check_encode",
              [
                (Lab "size", int bytes);
                (Pos, Rt ("UInt63.unsafe_of_int", [ (Pos, x) ]));
              ] );
          k;
        ]
  | _ -> k

(* The value of the bytes of [r] that [here] places: a field of bytes, or the
   body of a case, bound under the field's label and the constructor's. *)
let bytes_value e here =
  List.find_map
    (function
      | R.Bytes { label; at; slice; uint; _ } when here at ->
          Option.map (fun x -> (x, slice, uint)) (List.assoc_opt label e.vals)
      | R.Choice { switch = { path = Some (_ :: _ as sp); _ }; arms; _ } ->
          List.find_map
            (fun ((a : arm), body) ->
              match body with
              | R.Span_bytes { at; slice } when here at ->
                  let l = List.nth sp (List.length sp - 1) in
                  Option.map
                    (fun x -> (x, slice, None))
                    (List.assoc_opt
                       (l ^ "_" ^ String.lowercase_ascii a.ctor)
                       e.vals)
              | _ -> None)
            arms
      | _ -> None)
    e.vc.r.members

let var_of = function Ir.Var v -> Some v | _ -> None

(* The plain value of [f] from its value [x]: what its map encodes [x] to,
   where [~maps] names it. *)
let plain_through t (f : field) x =
  match f.map with None -> plain t f x | Some _ -> map_plain ~target:t f x

(* A prefix of [n] bytes at [p]: each value tested, then stored, integers and
   bitfields merged into words; anonymous bytes are zeros. *)
let prefix e ~p fields n k =
  let plain (f : field) = Smap.find_opt f.id e.env in
  let named (f : field) =
    bytes_value e (function R.Fixed g -> g.id = f.id | Sized _ -> false)
  in
  let merged, alone =
    List.partition
      (fun (f : field) ->
        rep f = Int && match f.store with Int _ | Bits _ -> true | _ -> false)
      fields
  in
  let store w (f : field) =
    match (f.store, plain f, named f) with
    | Bytes _, _, Some (x, _, _) -> blit e w ~at:(int f.offset) x
    | Bytes k, _, None -> zeros w ~at:(int f.offset) (int k)
    | _, Some x, _ -> store_field ~target:e.vc.target w ~at:f.offset f x
    | _, None, _ -> Seq []
  in
  let writes =
    window e ~at:p ~len:(int n) (fun w ->
        Seq
          (stores e.vc.target w
             (parts
                (List.filter_map
                   (fun f -> Option.map (fun x -> (f, x)) (plain f))
                   merged))
          @ List.map (store w) alone))
  in
  let checked =
    List.fold_right
      (fun (f : field) k ->
        let x = Option.value (plain f) ~default:(int 0) in
        let b = Option.bind (named f) (fun (x, _, _) -> var_of x) in
        value_checks e ~at:(plus p f.offset) f x b k)
      fields writes
  in
  Ir.Seq [ checked; step (plus p n) k ]

(* The nodes of the gate of presence [presence] in [nodes]. *)
let rec gate_nodes nodes (presence : output) =
  match nodes with
  | [] -> []
  | Gate (_, q, _, b) :: _ when q.id = presence.id -> b
  | (Gate (_, _, _, b) | Region (_, _, b)) :: rest -> (
      match gate_nodes b presence with [] -> gate_nodes rest presence | r -> r)
  | _ :: rest -> gate_nodes rest presence

(* [e] with the plain value [x] of [f] bound: an input of the walks of its
   expressions, held as an [int], or the [int64] of a field of 8 bytes. *)
let bind e (f : field) (x : Ir.t) k =
  let v = Ir.var f.id (Rep (rep f)) in
  let ins =
    match rep f with
    | Int | I64 -> f :: List.filter (fun (g : field) -> g.id <> f.id) e.ins
    | I32 | U64 -> e.ins
  in
  Ir.Let (v, x, k { e with env = Smap.add f.id (Ir.Var v) e.env; ins })

let elem_label e node =
  List.find_map
    (function
      | R.Elements { label; node = n; _ } when n == node -> Some label
      | _ -> None)
    e.vc.r.members

(* The element [x] of [el] at [at]: measured, or written. *)
let element e ~at (el : elems) x : Ir.t =
  match (el.elem, el.body) with
  | Some s, _ ->
      sub_walk e (md_of_sub e.vc.all s) (Var x) ~p:at (fun _ -> Seq [])
  | None, Prefix ([ f ], _) :: _ ->
      let b = match f.store with Bytes _ -> Some x | _ -> None in
      let plain = plain_through e.vc.target f (Var x) in
      value_checks e ~at f plain b
        (window e ~at ~len:(int el.stride) (fun w ->
             match f.store with
             | Bytes _ -> blit e w ~at:(int 0) (Var x)
             | _ ->
                 store_field ~target:e.vc.target w ~at:0 { f with offset = 0 }
                   plain))
  | None, _ -> fail "an element of more than one field"

(* [k], refused where the value of a union's case [a] is not the one its tag
   field selects; [tag] is the tag a default holds. *)
let union_checks e ~p (sw : switch) (a : arm) tag k =
  if sw.own then k
  else
    int_of e ~at:p sw.on (fun on ->
        match (a.tag, tag) with
        | Some t, _ ->
            refuse_if e ~at:p
              (ne on (int (Int64.to_int t)))
              "the union's case is not the one its tag field selects" k
        | None, Some t ->
            let claimed = List.filter_map (fun (a : arm) -> a.tag) sw.arms in
            refuse_if e ~at:p
              (ne on (plain_through e.vc.target sw.tag (Var t)))
              "the union's default holds a tag other than its tag field's"
              (refuse_if e ~at:p
                 (List.fold_left
                    (fun a t ->
                      Ir.Or (a, Cmp (Int, Signed, Eq, on, int (Int64.to_int t))))
                    (Bool false) claimed)
                 "the union's default holds a tag a case claims" k)
        | None, None -> k)

(* The walk of [nodes] from [p]: [k e q] at [q], where they end. *)
let rec nodes e ~p ns k =
  match ns with
  | [] -> k e p
  | n :: rest -> node e ~p n (fun e q -> nodes e ~p:q rest k)

and node e ~p n k =
  let plan = e.vc.r.plan in
  let sub_of_var v = List.find_opt (fun (s : sub) -> s.var = v) e.vc.r.subs in
  match n with
  | Prefix (fields, size) -> prefix e ~p fields size (k e)
  | Act _ -> k e p
  | Test c ->
      cond_of e ~at:p c (fun c ->
          refuse_if e ~at:p (Not c) "the where clause does not hold" (k e p))
  | Span (T.Ref (T.I, v)) when Option.is_some (sub_of_var v) -> (
      let s = Option.get (sub_of_var v) in
      let md = md_of_sub e.vc.all s in
      match
        Option.bind s.path (fun l ->
            List.assoc_opt (String.concat "_" l) e.vals)
      with
      | None -> fail "a record of no field"
      | Some x -> sub_walk e md x ~p (k e))
  | Span size ->
      int_of e ~at:p size (fun len ->
          negative e ~at:p len (span e ~p n len (k e)))
  | Tail (kind, _) -> tail e ~p n kind (k e)
  | Elems el -> elems e ~p n el (k e)
  | Gate (_, presence, _, _) when Option.is_some (switch_of plan presence) ->
      choice e ~p presence (k e)
  | Gate (c, presence, _, body) -> gate e ~p c presence body (k e)
  | Region (size, at_most, body) ->
      int_of e ~at:p size (fun n ->
          negative e ~at:p n
            (step
               (nodes e ~p body (fun _ q -> q))
               (fun q ->
                 let stop = add p n in
                 refuse_if e ~at:p
                   (if at_most then Cmp (Int, Signed, Gt, q, stop)
                    else ne q stop)
                   "a field does not fill its region"
                   (Seq
                      [
                        window e ~at:q ~len:(sub stop q) (fun w ->
                            zeros w ~at:(int 0) (sub stop q));
                        step stop (k e);
                      ]))))

(* A span of [len] bytes: a named field's, whose length must be [len], or an
   anonymous one, zeros. *)
and span e ~p node len k =
  let here = function R.Sized m -> m == node | R.Fixed _ -> false in
  let write f =
    Ir.Seq [ window e ~at:p ~len (fun w -> f w); step (add p len) k ]
  in
  match bytes_value e here with
  | Some (x, _, Some endian) when rust e ->
      (* As [UInt63.set_be] refuses a value its bytes do not hold. *)
      let v = Ir.var "v" (Rep Int) in
      Let
        ( v,
          Unwrap (U63, x),
          refuse_if e ~at:p
            (Or
               ( lt (Var v) (int 0),
                 And
                   ( lt len (int 8),
                     ne
                       (Op (Int, Shr, Var v, Op (Int, Mul, len, int 8)))
                       (int 0) ) ))
            "a uint_var does not hold its value"
            (write (fun w -> uint_bytes w ~endian len (Var v))) )
  | Some (x, _, Some endian) ->
      let set =
        match endian with Big -> "UInt63.set_be" | Little -> "UInt63.set_le"
      in
      write (fun w -> Rt (set, [ (Pos, Var w); (Lab "size", len); (Pos, x) ]))
  | Some (x, _, None) ->
      let v = Option.get (var_of x) in
      refuse_if e ~at:p (ne (Length v) len)
        "a field of bytes does not have its size"
        (write (fun w -> blit e w ~at:(int 0) x))
  | None -> write (fun w -> zeros w ~at:(int 0) len)

(* A field that takes the rest of its window: the bytes of a named one, all
   zero or with none that is, as its type has them, then the zero byte that
   ends them; an anonymous one is empty. The bytes are tested once written. *)
and tail e ~p node kind k =
  let named =
    List.find_map
      (function
        | R.Bytes { label; at = Sized n; _ } when n == node ->
            List.assoc_opt label e.vals
        | _ -> None)
      e.vc.r.members
  in
  let nul_at at =
    window e ~at ~len:(int 1) (fun w -> store w 0 1 Big (int 0))
  in
  match (kind, named) with
  | (All | Zeros | Each _), None -> k p
  | Nul, None -> Seq [ nul_at p; step (add p (int 1)) k ]
  | _, Some x ->
      let v = Option.get (var_of x) in
      let len = Ir.Length v in
      let test w =
        match kind with
        | All -> Ir.Seq []
        | Zeros ->
            refuse_if e ~at:p
              (Not (Rt ("Unchecked.zeros", [ (Pos, Var w); (Pos, len) ])))
              "a field of zeros holds a byte that is not zero" (Seq [])
        | Nul ->
            refuse_if e ~at:p
              (ne
                 (Rt ("Unchecked.nul_end", [ (Pos, Var w); (Pos, len) ]))
                 (int (-1)))
              "a field that ends at a zero byte holds one" (Seq [])
        | Each (byte, c) ->
            in_walk e ~at:p (fun wk ->
                W.each_byte wk w byte c
                  ~n:(W.conv ~from:Int ~into:(W.values_rep wk) len)
                  ~ok:(Seq [])
                  ~bad:
                    (refuse e ~at:p "a byte of the field breaks its condition"))
      in
      let stop = add p len in
      Seq
        ([
           window e ~at:p ~len (fun w -> Seq [ blit e w ~at:(int 0) x; test w ]);
         ]
        @ (match kind with Nul -> [ nul_at stop ] | _ -> [])
        @ [ step (match kind with Nul -> add stop (int 1) | _ -> stop) k ])

(* The elements of an array or a repeat: as many as fill their bytes, each
   written at its place, a record by its own walk; an anonymous field's bytes
   are zeros. *)
and elems e ~p node (el : elems) k =
  int_of e ~at:p el.size (fun len ->
      negative e ~at:p len
        (let after = step (add p len) k in
         match
           Option.bind (elem_label e node) (fun l -> List.assoc_opt l e.vals)
         with
         | None ->
             Seq
               [ window e ~at:p ~len (fun w -> zeros w ~at:(int 0) len); after ]
         | Some xs ->
             let xs = Option.get (var_of xs) in
             let ety =
               match xs.ty with List t -> t | _ -> fail "elements of no list"
             in
             let i = Ir.var "i" (Rep Int) and x = Ir.var "x" ety in
             let at = add p (Op (Int, Mul, Var i, int el.stride)) in
             let body = element e ~at el x in
             refuse_if e ~at:p
               (ne (Op (Int, Mul, Length xs, int el.stride)) len)
               "its elements do not fill their bytes"
               (Seq
                  [
                    Each
                      {
                        vars = [ i; x ];
                        over = Items xs;
                        body;
                        collect = false;
                      };
                    after;
                  ])))

(* An optional field: its value must be present exactly where its condition
   holds. *)
and gate e ~p c presence body k =
  let plan = e.vc.r.plan in
  cond_of e ~at:p c (fun c ->
      match label_of_presence presence with
      | Some l
        when List.mem_assoc l e.vals
             && (not (defaulted body))
             && not (chooses plan.nodes presence) ->
          let x = List.assoc l e.vals in
          let ty =
            match var_of x with
            | Some { ty = Option t; _ } -> t
            | _ -> fail "an optional field of no option"
          in
          let y = Ir.var l ty in
          let e' = { e with vals = (l, Ir.Var y) :: e.vals } in
          step
            (Match
               ( x,
                 [
                   ( "Some",
                     [ y ],
                     refuse_if e ~at:p (Not c)
                       (l ^ " is present where its condition fails")
                       (nodes e' ~p body (fun _ q -> q)) );
                   ( "None",
                     [],
                     refuse_if e ~at:p c
                       (l ^ " is absent where its condition holds")
                       p );
                 ] ))
            k
      | _ -> step (If (c, nodes e ~p body (fun _ q -> q), p)) k)

(* A casetype or a union, at the gate of its first case: the body of the
   case of its value, written there; at any other gate, nothing. A union's
   value is refused where its case is not the one its tag field selects,
   and its default where a case claims its tag. *)
and choice e ~p presence k =
  let plan = e.vc.r.plan in
  let sw = Option.get (switch_of plan presence) in
  let first = List.hd sw.arms in
  if first.presence.id <> presence.id then k p
  else
    let m =
      List.find_map
        (function
          | R.Choice { switch = s; module_name; arms; _ }
            when (List.hd s.arms).presence.id = first.presence.id ->
              Some (module_name, arms)
          | _ -> None)
        e.vc.r.members
    in
    match (m, sw.path) with
    | Some (md, arms), Some path ->
        let l = List.nth path (List.length path - 1) in
        let x =
          match List.assoc_opt l e.vals with
          | Some x -> x
          | None -> fail "a casetype of no field"
        in
        let case ((a : arm), body) =
          let _, tys =
            Lower_views.case_types ~target:e.vc.target ~maps:e.vc.maps e.vc.all
              sw `Value (a, body)
          in
          let xs = List.map (Ir.var "c") tys in
          let tag =
            match (a.tag, xs) with None, t :: _ -> Some t | _ -> None
          in
          let y =
            match (body, List.rev xs) with
            | R.Nothing, _ -> None
            | _, y :: _ -> Some y
            | _ -> None
          in
          ( md ^ ".record." ^ a.ctor,
            xs,
            union_checks e ~p sw a tag (case_walk e ~p ~l a body y) )
        in
        step (Match (x, List.map case arms)) k
    | _ -> fail "a casetype of no field"

(* The walk of the case [a] of a casetype, its value [y] bound. *)
and case_walk e ~p ~l (a : arm) body y =
  let plan = e.vc.r.plan in
  let walk e = nodes e ~p (gate_nodes plan.nodes a.presence) (fun _ q -> q) in
  match (body, y) with
  | R.Value f, Some y -> bind e f (plain_through e.vc.target f (Var y)) walk
  | (R.Held _ | R.Span_bytes _), Some y ->
      walk
        {
          e with
          vals = (l ^ "_" ^ String.lowercase_ascii a.ctor, Ir.Var y) :: e.vals;
        }
  | _ -> walk e

(* The plain value of [f] from its value [x] of type [typ], through its map
   where [~maps] names it: an absent optional field's is 0. *)
let rec plain_of : type a. Target.t -> field -> Ir.t -> a T.typ -> Ir.t =
 fun t f x typ ->
  match typ with
  | T.Optional { inner; _ } ->
      let ty =
        match x with Ir.Var { ty = Option ty; _ } -> ty | _ -> carrier t f
      in
      let y = Ir.var "y" ty in
      Match
        ( x,
          [
            ("Some", [ y ], plain_of t f (Var y) inner);
            ("None", [], Int (rep f, 0L));
          ] )
  | T.Single_elem { elem; _ } -> plain_of t f x elem
  | T.Where { inner; _ } -> plain_of t f x inner
  | T.Enum { base; _ } -> plain_of t f x base
  | T.Map _ when Option.is_some f.map -> map_plain ~target:t f x
  | T.Map { inner; kind = T.Functions; _ } -> plain_of t f x inner
  | T.Optional_or { inner; _ } -> plain_of t f x inner
  | _ -> plain t f x

(* The walk of [r] from [p] with each value of the record [r] bound: each
   field once, then the plain value of each scalar, a casetype's tag that of
   its value's case, an output parameter 0. *)
(* The casetypes [r] owns, by the id of their tag field: the switch, the
   module of its values, its arms and the label of its value. *)
let own_tags (r : R.record) =
  List.filter_map
    (function
      | R.Choice
          {
            switch = { own = true; tag; path = Some p; _ } as sw;
            module_name;
            arms;
            _;
          } ->
          Some (tag.id, (sw, module_name, arms, List.nth p (List.length p - 1)))
      | _ -> None)
    r.members

(* The ids of the fields that are the whole body of a case of [r]. *)
let case_bodies (r : R.record) =
  List.concat_map
    (function
      | R.Choice { arms; _ } ->
          List.filter_map
            (function _, R.Value (f : field) -> Some f.id | _ -> None)
            arms
      | _ -> [])
    r.members

(* The tag of the case of the value of a casetype, bound in [e]. *)
let tag_of e (sw, md, arms, l) =
  let vc = e.vc in
  let x = List.assoc l e.vals in
  let case ((a : arm), body) =
    let _, tys =
      Lower_views.case_types ~target:vc.target ~maps:vc.maps vc.all sw `Value
        (a, body)
    in
    let xs = List.map (Ir.var "c") tys in
    let v =
      match (a.tag, xs) with
      | Some k, _ -> Ir.Int (rep sw.tag, k)
      | None, t :: _ -> plain_through vc.target sw.tag (Var t)
      | None, [] -> fail "a default with no tag"
    in
    (md ^ ".record." ^ a.ctor, xs, v)
  in
  Ir.Match (x, List.map case arms)

let walk vc ~codec ~buf ~write (rv : Ir.var) ~p ~ins =
  let r = vc.r in
  let e0 =
    { vc; codec; buf; write; env = C.terms ins; ins = r.plan.inputs; vals = [] }
  in
  let tys =
    match record_values vc with Ir.Record { fields; _ }, _ -> fields | _ -> []
  in
  let bind_label (l, ty) k e =
    let x = Ir.var l ty in
    Ir.Let (x, Get (Var rv, l), k { e with vals = (l, Ir.Var x) :: e.vals })
  in
  let tags = own_tags r and bodies = case_bodies r in
  let bind_field (f : field) k e =
    match f.store with
    | Bytes _ -> k e
    | _ when List.mem f.id bodies -> k e
    | _ -> (
        match List.assoc_opt f.id tags with
        | Some c -> bind e f (tag_of e c) k
        | None -> (
            match
              List.find_opt (fun (l, _) -> l = f.label) (named r.struct_)
            with
            | Some (l, T.Field fd) when f.name <> "" ->
                bind e f
                  (plain_of vc.target f (List.assoc l e.vals) fd.field_typ)
                  k
            | _ -> bind e f (Int (rep f, 0L)) k))
  in
  let result (f : field) k e = bind e f (int 0) k in
  let steps =
    List.map bind_label tys
    @ List.map bind_field (fields_of r.plan.nodes)
    @ List.map result r.plan.results
  in
  let ret q = if vc.target.slices then Ir.Make ("Ok", [ q ]) else q in
  List.fold_right
    (fun s k e -> s k e)
    steps
    (fun e -> nodes e ~p r.plan.nodes (fun _ q -> ret q))
    e0

(* A buffer of no bytes, which the walk that only measures is given. *)
let no_bytes (t : Target.t) =
  if t.slices then Ir.Make ("[]", []) else Extern "Bytes.empty"

(* The members of the values of [r]: its record type, then [of_view],
   [encode_at] and [size], the walk of [encode_at] that writes nothing,
   which take the record's parameters. *)
let record_members vc ~codec =
  let ty, of_view = record_values vc in
  let ins () = C.inputs vc.target vc.r.plan in
  let ret : Ir.ty =
    if vc.target.slices then Result (Rep Int, Err) else Rep Int
  in
  let r () = Ir.var "r" (Named "record") in
  let encode_at =
    let r = r () and p = Ir.var "p" (Rep Int) and buf = Ir.var "buf" Window in
    let write = Ir.var "write" Bool and ins = ins () in
    fn "encode_at"
      ([ (Ir.Lab "write", write); (Pos, r); (Pos, buf); (Pos, p) ]
      @ C.formals ins)
      ret
      (walk vc ~codec ~buf ~write r ~p:(Var p) ~ins)
  in
  let size =
    let r = r () and ins = ins () in
    (* A record a field holds has no [encode] of its own. *)
    let held = Option.is_some vc.r.module_name in
    fn
      ~doc:
        (match (vc.target.rustdoc, held) with
        | true, false ->
            "Answers the number of bytes [`encode`] writes for `r`, or the \
             [`Error`] [`encode`] answers where the values of `r` break a \
             size, a presence or a check of the record."
        | true, true ->
            "Answers the number of bytes `r` takes in the record that holds \
             it, or an [`Error`] where the values of `r` break a size, a \
             presence or a check of the record."
        | false, false ->
            "[size r] is the number of bytes {!val-encode} writes for [r]. \
             Raises [Invalid_argument] if the values of [r] break a size, a \
             presence or a check of the record."
        | false, true ->
            "[size r] is the number of bytes [r] takes in the record that \
             holds it. Raises [Invalid_argument] if the values of [r] break a \
             size, a presence or a check of the record.")
      "size"
      (* Labelled, the inputs come first, as [~n r]; positional, after the
         record, as [size(r, n)]. *)
      (if vc.target.labels then C.formals ins @ [ (Ir.Pos, r) ]
       else (Ir.Pos, r) :: C.formals ins)
      ret
      (Ir.Call
         ( "encode_at",
           [
             (Ir.Lab "write", Ir.Bool false);
             (Pos, Var r);
             (Pos, no_bytes vc.target);
             (Pos, int 0);
           ]
           @ C.actuals ins ))
  in
  (ty, [ of_view; encode_at; size ])

(* The [len] the caller gave, or the bytes from [off] to the end of [buf]. *)
let or_rest len_o ~buf ~off =
  let l = Ir.var "l" (Rep Int) in
  Ir.Match
    ( Var len_o,
      [ ("Some", [ l ], Ir.Var l); ("None", [], sub (Length buf) (Var off)) ] )

let decode_doc (t : Target.t) ~size =
  match (t.rustdoc, size) with
  | true, Some _ ->
      "Decodes the record at `off` in the bytes from `off` to the end of \
       `buf`, or answers the [`Error`] [`validate`] answers for them."
  | true, None ->
      "Decodes the record at `off` in the `len` bytes there, or answers the \
       [`Error`] [`validate`] answers for them: it reads no byte after them."
  | false, Some _ ->
      "[decode buf ~off] is the record at [off] in the bytes from [off] to the \
       end of [buf], or the error {!val-check} answers for them."
  | false, None ->
      "[decode ~len buf ~off] is the record at [off] in the [len] bytes there \
       (defaults to the bytes from [off] to the end of [buf]), or the error \
       {!val-check} answers for them: it reads no byte after them."

(* [decode buf ~off]: the view [check] gives, read whole. A record of
   variable [size] is read in the [len] bytes at [off], as [check] checks it:
   [check ?len buf ~off] where windows are not slices; where they are,
   [check] answers no error, so [refused] does, on the window [in_slice]
   cuts. *)
let decode (t : Target.t) (plan : Plan.t) ~min_size ~size =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let len_o = Ir.var "len" (Option (Rep Int))
  and len = Ir.var "len" (Rep Int) in
  let ins = C.inputs t plan in
  let v = Ir.var "v" (Named "t") and x = Ir.var "r" (Named "record") in
  let err = Ir.var "e" Err in
  let error_of e = if t.slices then Ir.Fail e else Make ("Error", [ e ]) in
  let read ~buf ~len =
    let refused = C.call_refused t ~size ~buf ~off:(Var off) ?len ins in
    let len =
      match (size, len) with
      | None, Some l when t.slices -> [ (Ir.Pos, l) ]
      | None, Some l -> [ (Ir.Lab "len", l) ]
      | _ -> []
    in
    Ir.Match
      ( Call
          ( "check",
            [ (Ir.Pos, Ir.Var buf); (Lab "off", Var off) ] @ len @ C.actuals ins
          ),
        [
          ( (if t.slices then "Some" else "Ok"),
            [ v ],
            Match
              ( Call ("of_view", [ (Pos, Var v) ]),
                [
                  ("Some", [ x ], Make ("Ok", [ Var x ]));
                  ("None", [], error_of refused);
                ] ) );
          (if t.slices then ("None", [], error_of refused)
           else ("Error", [ err ], error_of (Var err)));
        ] )
  in
  let params, body =
    match size with
    | Some _ -> ([ (Ir.Pos, buf); (Lab "off", off) ], read ~buf ~len:None)
    | None when t.slices ->
        ( [ (Ir.Pos, buf); (Pos, off); (Pos, len) ],
          C.in_slice t ~min_size ~buf ~off ~len (fun w ->
              read ~buf:w ~len:(Some (sub (Length w) (Var off)))) )
    | None ->
        ( [ (Ir.Opt "len", len_o); (Pos, buf); (Lab "off", off) ],
          Ir.Let
            (len, or_rest len_o ~buf ~off, read ~buf ~len:(Some (Ir.Var len)))
        )
  in
  fn ~doc:(decode_doc t ~size) "decode"
    (params @ C.formals ins)
    (Result (Named "record", Err))
    body

(* [encode r buf ~off]: the record measured first, so that nothing is
   written where it does not fit; then written, then checked. *)
(* The error of [encode] where the [size] bytes it writes at [off] do not
   fit in [buf]. *)
let encode_too_short (t : Target.t) ~codec ~buf ~off size : Ir.t =
  if t.slices then
    Fail
      (Err
         {
           at = Var off;
           field = [];
           error =
             Eof
               {
                 expected = size;
                 got =
                   If
                     ( Ir.Cmp (Int, Signed, Gt, Var off, Length buf),
                       int 0,
                       sub (Length buf) (Var off) );
               };
         })
  else
    Rt
      ( "Errors.encode_too_short",
        [
          (Lab "name", Str codec);
          (Lab "size", size);
          (Lab "len", Length buf);
          (Pos, Var off);
        ] )

(* [k q], [q] the position [f args] ends at; in Rust, its error otherwise. *)
let ends_at (t : Target.t) f args k =
  let q = Ir.var "q" (Rep Int) in
  if t.slices then
    let e = Ir.var "e" Err in
    Ir.Match
      ( Call (f, args),
        [ ("Ok", [ q ], k (Ir.Var q)); ("Err", [ e ], Fail (Var e)) ] )
  else Ir.Let (q, Call (f, args), k (Ir.Var q))

(* The check of the record [encode] wrote from [off] to [stop]: [check'],
   or [check_written'] for a record with actions, which [encode] runs none
   of. *)
let written_check (plan : Plan.t) ~ins ~size ~buf ~off ~stop =
  let acts = without_acts plan.nodes != plan.nodes in
  Ir.Call
    ( (if acts then "check_written'" else "check'"),
      [ (Ir.Pos, Ir.Var buf); (Pos, Length buf); (Lab "off", Var off) ]
      @ (match size with
        | Some _ -> []
        | None -> [ (Ir.Lab "len", sub (Var stop) (Var off)) ])
      @ C.actuals ins )

(* The arguments of [encode_at ~write r buf off], the inputs [ins] after. *)
let encode_at_args ~write r buf off ins =
  [
    (Ir.Lab "write", Ir.Bool write);
    (Pos, Ir.Var r);
    (Pos, Var buf);
    (Pos, Var off);
  ]
  @ C.actuals ins

let encode (t : Target.t) ~codec ~min_size ~size (plan : Plan.t) =
  let ins = C.inputs t plan in
  let r = Ir.var "r" (Named "record") in
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let n = Ir.var "n" (Rep Int) and stop = Ir.var "stop" (Rep Int) in
  let too_short = encode_too_short t ~codec ~buf ~off in
  let at_end = ends_at t in
  let checked = written_check plan ~ins ~size ~buf ~off ~stop in
  let args = [ (Ir.Pos, Ir.Var buf); (Pos, Var off) ] @ C.actuals ins in
  let rejected =
    if t.slices then Ir.Fail (Call ("refused", args))
    else Call ("rejected", args)
  in
  let ok = if t.slices then Ir.Make ("Ok", [ Tuple [] ]) else Seq [] in
  let body =
    Ir.If
      ( lt (Var off) (int 0),
        too_short (int min_size),
        at_end "encode_at" (encode_at_args ~write:false r buf off ins) (fun q ->
            Let
              ( n,
                sub q (Var off),
                If
                  ( Cmp (Int, Signed, Gt, Var off, sub (Length buf) (Var n)),
                    too_short (Var n),
                    at_end "encode_at"
                      (encode_at_args ~write:true r buf off ins) (fun q ->
                        Let (stop, q, If (lt checked (int 0), rejected, ok))) )
              )) )
  in
  (* The buffer is global, as the module's other members take it. *)
  fn
    ~doc:
      (if t.rustdoc then
         "Writes `r` at `off` in `buf`. Answers an [`Error`] if `r` does not \
          fit in `buf` there, or if its values break a size, a presence or a \
          check of the record, as `Wire.Codec.encode` refuses it; the bytes it \
          wrote are then unspecified."
       else
         "[encode r buf ~off] writes [r] at [off] in [buf]. Raises \
          [Invalid_argument] if [off] is negative or [r] does not fit in [buf] \
          there, or if its values break a size, a presence or a check of the \
          record, as [Wire.Codec.encode] does; the bytes it wrote are then \
          unspecified.")
    "encode"
    ([ (Ir.Pos, r); (Pos, buf); (Lab "off", off) ] @ C.formals ins)
    (if t.slices then Result (Unit, Err) else Unit)
    body

let values (target : Target.t) (Decl.T { parts; _ } as d) ~accessors =
  match (parts.record, parts.walk) with
  | Some _, _ | None, None -> None
  | None, Some w ->
      let all = w.views in
      let maps = Decl.map_types d in
      let one (r : R.record) =
        record_members
          { target; maps; all; r; accessors = accessors all r }
          ~codec:parts.codec
      in
      Some
        (List.map (fun (r : R.record) -> (r.module_name, one r)) all.records
        @ [ (None, one all.root) ])
