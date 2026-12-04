open Wire.Private
open Layout
module T = Types
module P = Wire_ocaml.Plan
module V = Wire_gen.Records
open Walk
open Records

(* {1 The codec's error}

   [error_at buf length p path] walks the record at [p] as the codec does and
   answers the first error it finds, as the codec names it: the record's fixed
   bytes, then each field in order, its bytes and then its checks, the where
   clause after the checks of the last field it reads
   ({!Wire_ocaml.Plan.where_placed}). It answers where the record ends when it
   finds none. A record whose fixed bytes do not fit is walked first for a
   check that fails on a field that fits, as 3D checks a struct field by
   field and the codec's fault walk does: the end of input it meets at the
   first field that does not fit, or in a record it holds, gives way to the
   record's own. *)

(* The record of fixed size an optional field holds, and its size: 3D reads
   it as an array of that many bytes, checked to fit before its fields. *)
let framed c = function
  | [ P.Span (T.Ref (T.I, var)) ] -> (
      match sub_of c var with
      | Some ({ fixed_size = Some k; _ } as s) -> Some (s, k)
      | _ -> None)
  | _ -> None

type err = { xc : ctx; xb : Buffer.t; xfresh : string -> string }

(* The label of the array or the repeat [node] of [c]'s record. *)
let elements_label c node =
  List.find_map
    (function
      | V.Elements { label; node = n; _ } when n == node -> Some label
      | _ -> None)
    c.r.members

(* The label of the field a region holds. *)
let rec region_label c nodes =
  List.find_map
    (function
      | P.Prefix (f :: _, _) when f.name <> "" -> Some f.label
      | P.Span (T.Ref (T.I, var)) -> (
          match sub_of c var with
          | Some { path = Some [ l ]; _ } -> Some l
          | _ -> None)
      | (P.Span _ | P.Tail _) as node ->
          List.find_map
            (function
              | V.Bytes { label; at = Sized n; _ } when n == node -> Some label
              | _ -> None)
            c.r.members
      | P.Elems _ as node -> elements_label c node
      | P.Gate (_, _, _, body) | P.Region (_, _, body) -> region_label c body
      | P.Prefix _ | P.Test _ | P.Act _ -> None)
    nodes

(* Writes in [b] the check that answers [Kind::UnexpectedEof] where the
   condition the format gives holds. *)
let eof b ~at ~expected ~got ~field fmt =
  Fmt.kstr
    (fun cond -> pr b "eof_if(%s, %s, %s, %s, %s)?;" cond at expected got field)
    fmt

let pp_error_field ?short x ~p ~path (f : P.field) =
  let at = Fmt.str "(%s + %d)" p f.offset in
  let w = width_bytes f.store in
  let field = path_push path f.name in
  eof x.xb ~at ~expected:(string_of_int w)
    ~got:(Fmt.str "(length - %s)" at)
    ~field:
      (match short with
      | Some region -> region
      | None ->
          let tag =
            List.exists
              (fun (sw : P.switch) -> sw.own && sw.tag.id = f.id)
              x.xc.r.plan.P.switches
          in
          if P.checked f || tag then field else path)
    "%s > length - %d" at w;
  match f.store with
  | Bytes _ -> ()
  | _ ->
      bind_rd x.xb f ~at;
      List.iter
        (fun k ->
          pr x.xb "%s" (fail_check x.xc ~at ~field ~record:("p0", path) f k))
        f.checks

(* The elements of an array or a repeat: their bytes, the field named where
   the window is too short for them; then each element in turn, one its bytes
   do not hold named as the field, then its checks, a record's by its own
   walk, named under the field. *)
let pp_error_elems x ~p ~path node (el : P.elems) =
  let c = x.xc in
  let field =
    path_push path
      (Option.fold ~none:"" ~some:(name_in c.r) (elements_label c node))
  in
  let n = x.xfresh "n" and q = x.xfresh "q" and stop = x.xfresh "stop" in
  pr x.xb "let %s: i64 = %s;" n (size_expr c.scope el.size);
  eof x.xb ~at:p ~expected:n
    ~got:(Fmt.str "(length - %s)" p)
    ~field "%s < 0 || %s > length - %s" n n p;
  (* Bytes that are not a whole number of elements are short before any
     element is read, as the codec finds them. *)
  if not (P.elems_whole el) then
    eof x.xb
      ~at:(Fmt.str "(%s + %s - %s %% %d)" p n n el.stride)
      ~expected:(string_of_int el.stride)
      ~got:(Fmt.str "(%s %% %d)" n el.stride)
      ~field "%s %% %d != 0" n el.stride;
  pr x.xb "let %s: i64 = %s + %s;" stop p n;
  pr x.xb "let mut %s: i64 = %s;" q p;
  pr x.xb "while %s < %s {" q stop;
  eof x.xb ~at:q ~expected:(string_of_int el.stride)
    ~got:(Fmt.str "(%s - %s)" stop q)
    ~field "%s > %s - %d" q stop el.stride;
  (match (el.elem, el.body) with
  | Some s, _ ->
      pr x.xb "%s::error_at(buf, %s, %s, %s)?;" (sub_ref c s.codec_id) stop q
        field
  | None, P.Prefix ([ { store = Bytes _; _ } ], _) :: _ -> ()
  | None, P.Prefix ([ f ], _) :: _ ->
      bind_rd x.xb f ~at:q;
      List.iter
        (fun k ->
          pr x.xb "%s" (fail_check c ~at:q ~field ~record:(q, path) f k))
        f.checks
  | None, _ -> invalid_arg "Rust_module: an element of more than one field");
  pr x.xb "%s += %d;" q el.stride;
  pr x.xb "}";
  Fmt.str "(%s + %s)" p n

(* The codec's error of a field that takes the rest of its window. *)
let pp_error_tail x ~p ~path node kind =
  let text c = Walk.expr x.xc.scope c in
  (* The codec names the field: the first of its bytes that is not zero,
     or its start where no byte is zero. *)
  let label =
    List.find_map
      (function
        | V.Bytes { label; at = Sized n; _ } when n == node -> Some label
        | _ -> None)
      x.xc.r.members
  in
  let field =
    path_push path (Option.fold ~none:"" ~some:(name_in x.xc.r) label)
  in
  let z = x.xfresh "z" in
  match kind with
  | P.All -> "length"
  | P.Zeros ->
      pr x.xb
        "if let Some(%s) = (%s..length).find(|&i| rd::<1>(buf, i)[0] != 0) { \
         return Err(fail(%s, %s, Kind::NonZeroPadding)); }"
        z p z field;
      "length"
  | P.Nul ->
      pr x.xb
        "let Some(%s) = (%s..length).find(|&i| rd::<1>(buf, i)[0] == 0) else { \
         return Err(fail(%s, %s, Kind::MissingTerminator)); };"
        z p p field;
      Fmt.str "(%s + 1)" z
  | P.Each (byte, cond) ->
      (* The codec names the first byte that breaks the condition. *)
      pr x.xb
        "if let Some(%s) = (%s..length).find(|&i| { let %s: i64 = rd::<1>(buf, \
         i)[0] as i64; !(%s) }) { return Err(fail(%s, %s, \
         Kind::ConstraintFailed { which: Predicate::PerByte, value: None })); \
         }"
        z p byte (text cond) z field;
      "length"

let rec pp_errors ?short x ~p ~path nodes =
  List.fold_left
    (fun p node ->
      let next = pp_error ?short x ~p ~path node in
      let q = x.xfresh "q" in
      pr x.xb "let %s: i64 = %s;" q next;
      q)
    p nodes

and pp_error ?short x ~p ~path node =
  let text c = Walk.expr x.xc.scope c in
  match node with
  | P.Prefix (fields, n) ->
      List.iter (pp_error_field ?short x ~p ~path) fields;
      Fmt.str "(%s + %d)" p n
  | P.Act a ->
      (* The codec names the field, where it starts. *)
      let sx = Walk.act_syntax x.xc.scope in
      (match Wire_ocaml.Legacy_planner.act_ok sx a.body with
      | "true" -> ()
      | ok ->
          pr x.xb
            "if !(%s) { return Err(fail(%s - %d, %s, Kind::ConstraintFailed { \
             which: Predicate::Action, value: None })); }"
            ok p a.back
            (path_push path a.field.name));
      act_values x.xb x.xc.scope a;
      p
  | P.Test cond ->
      pr x.xb
        "if !(%s) { return Err(fail(p0, %s, Kind::ConstraintFailed { which: \
         Predicate::Where, value: None })); }"
        (text cond) path;
      p
  | P.Span (T.Ref (T.I, var)) when Option.is_some (sub_of x.xc var) ->
      let s = Option.get (sub_of x.xc var) in
      let name =
        match s.path with Some (l :: _) -> name_in x.xc.r l | _ -> ""
      in
      Fmt.str "%s::error_at(buf, length, %s, %s)?" (sub_ref x.xc s.codec_id) p
        (path_push path name)
  | P.Span size ->
      let n = x.xfresh "n" in
      pr x.xb "let %s: i64 = %s;" n (size_expr x.xc.scope size);
      eof x.xb ~at:p ~expected:n
        ~got:(Fmt.str "(length - %s)" p)
        ~field:path "%s < 0 || %s > length - %s" n n p;
      Fmt.str "(%s + %s)" p n
  | P.Tail (kind, _) -> pp_error_tail x ~p ~path node kind
  | P.Gate (cond, presence, _, body)
    when Option.is_some (P.switch_of x.xc.r.plan presence) ->
      pp_error_switch x ~p ~path
        (Option.get (P.switch_of x.xc.r.plan presence))
        cond body
  | P.Gate (cond, _, _, body) ->
      let g = x.xfresh "g" in
      pr x.xb "let %s: i64 = if %s {" g (text cond);
      Option.iter
        (fun ((s : P.sub), k) ->
          let name =
            match s.path with Some [ l ] -> name_in x.xc.r l | _ -> ""
          in
          eof x.xb ~at:p ~expected:(string_of_int k)
            ~got:(Fmt.str "(length - %s)" p)
            ~field:(path_push path name) "%s > length - %d" p k)
        (framed x.xc body);
      let q = pp_errors x ~p ~path body in
      pr x.xb "%s } else { %s };" q p;
      g
  | P.Region (size, at_most, body) ->
      pp_error_region x ~p ~path size at_most body
  | P.Elems el -> pp_error_elems x ~p ~path node el

(* The codec measures a case's body before it reads it, and names the
   casetype from its tag, or the union, where it does not fit. *)
and pp_error_switch x ~p ~path sw cond body =
  let text c = Walk.expr x.xc.scope c in
  let g = x.xfresh "g" in
  pr x.xb "let %s: i64 = if %s {" g (text cond);
  let size =
    match body with
    | [] -> Some 0
    | [ P.Prefix (_, n) ] -> Some n
    | [ P.Span (T.Ref (T.I, var)) ] ->
        Option.bind (sub_of x.xc var) (fun (s : P.sub) -> s.fixed_size)
    | _ -> None
  in
  let name = match sw.path with Some (l :: _) -> name_in x.xc.r l | _ -> "" in
  let tw = if sw.own then width_bytes sw.tag.store else 0 in
  let at = Fmt.str "(%s - %d)" p tw in
  Option.iter
    (fun k ->
      eof x.xb ~at
        ~expected:(string_of_int (tw + k))
        ~got:(Fmt.str "(length - %s)" at)
        ~field:(path_push path name) "%s > length - %d" p k)
    size;
  let q =
    match body with
    | [ P.Span size ]
      when match size with
           | T.Ref (T.I, var) -> Option.is_none (sub_of x.xc var)
           | _ -> true ->
        (* A span the record sizes: the field measured from its start,
           its tag included, as the codec measures it. *)
        let s = x.xfresh "n" in
        pr x.xb "let %s: i64 = %s;" s (size_expr x.xc.scope size);
        eof x.xb ~at
          ~expected:(Fmt.str "(if %s < 0 { 0 } else { %d + %s })" s tw s)
          ~got:(Fmt.str "(length - %s)" at)
          ~field:(path_push path name) "%s < 0 || %d + %s > length - %s" s tw s
          at;
        Fmt.str "(%s + %s)" p s
    | _ -> pp_errors x ~p ~path body
  in
  pr x.xb "%s } else { %s };" q p;
  g

and pp_error_region x ~p ~path size at_most body =
  let c = x.xc in
  let holds_record =
    match body with
    | [ P.Span (T.Ref (T.I, var)) ] -> Option.is_some (sub_of c var)
    | _ -> false
  in
  let scalar =
    match body with
    | [ P.Prefix ([ { store = Int _ | Bits _ | Num _; _ } ], w) ] -> Some w
    | _ -> None
  in
  let n = x.xfresh "n" in
  let region =
    path_push path
      (Option.fold ~none:"" ~some:(name_in c.r) (region_label c body))
  in
  pr x.xb "let %s: i64 = %s;" n (size_expr c.scope size);
  eof x.xb ~at:p ~expected:n
    ~got:(Fmt.str "(length - %s)" p)
    ~field:(if Option.is_some scalar then path else region)
    "%s < 0 || %s > length - %s" n n p;
  let fill used =
    let exact = if at_most then "" else Fmt.str " || %s != %s" used n in
    eof x.xb
      ~at:(Fmt.str "(%s + %s.min(%s))" p used n)
      ~expected:n ~got:used ~field:path "%s > %s%s" used n exact
  in
  Option.iter (fun w -> fill (string_of_int w ^ "i64")) scalar;
  let window = x.xfresh "window" and used = x.xfresh "used" in
  pr x.xb "let %s: i64 = length.min(%s + %s);" window p n;
  pr x.xb "let %s: i64 = {" used;
  pr x.xb "let length = %s;" window;
  let short = if holds_record then None else Some region in
  let q = pp_errors ?short x ~p ~path body in
  pr x.xb "%s - %s" q p;
  pr x.xb "};";
  fill used;
  Fmt.str "(%s + %s)" p n

let pp_error_at ppf c =
  let b = Buffer.create 1024 in
  let x = { xc = c; xb = b; xfresh = counter () } in
  (* An output parameter starts at 0, as [Codec.env] sets it. *)
  List.iter
    (fun (f : P.field) -> pr b "let %s: i64 = 0;" f.id)
    c.r.plan.P.results;
  let min = min_size c.r in
  let q = pp_errors x ~p:"p0" ~path:"path" (P.where_placed c.r.plan.P.nodes) in
  let frame = Buffer.create 128 in
  eof frame ~at:"p0" ~expected:(string_of_int min) ~got:"(length - p0)"
    ~field:"path" "true";
  let params = input_params c.r.plan and args = input_args c.r.plan in
  Fmt.pf ppf
    "fn error_walk(buf: &[u8], length: i64, p0: i64, path: Path%s) -> \
     Result<i64, Error> {\n\
     %s    Ok(%s)\n\
     }\n\n\
     pub(crate) fn error_at(buf: &[u8], length: i64, p0: i64, path: Path%s) -> \
     Result<i64, Error> {\n\
    \    if p0 > length - %d {\n\
    \        if let Err(e) = error_walk(buf, length, p0, path%s) {\n\
    \            if !matches!(e.kind, Kind::UnexpectedEof { .. }) {\n\
    \                return Err(e);\n\
    \            }\n\
    \        }\n\
     %s    }\n\
    \    error_walk(buf, length, p0, path%s)\n\
     }\n\n"
    params (Buffer.contents b) q params min args (Buffer.contents frame) args
