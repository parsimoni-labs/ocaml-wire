(* The members a module checks records with, from the one walk: [check'],
   [check], [refused], [validate], [decode] and, for each fold, its
   [fold_step] and [fold_step_within]. A member whose plan the walk does not
   cover is left out. *)

open Plan
module W = Lower_walk
module Layout = Wire.Private.Layout

let int = W.int
let var = Ir.var

let fn ?(attrs = []) ?(requires = []) ?doc name params ret body : Ir.fn =
  { name; params; requires; ret; attrs; body; doc }

(* [Some x], [None] where the walk cannot lower [f ()], whose reason [left]
   takes. *)
let lowered ?(left = ignore) f =
  match f () with
  | x -> Some x
  | exception Unsupported why ->
      left why;
      None

let cmp rep c a b = Ir.Cmp (rep, Signed, c, a, b)
let sub a b = Ir.Op (Int, Sub, a, b)

let any = function
  | [] -> Ir.Bool false
  | t :: ts -> List.fold_left (fun a b -> Ir.Or (a, b)) t ts

type input = { id : string; label : string; v : Ir.var; term : Ir.t }

(* The input parameters of [plan], each in its carrier, which its caller
   passes labelled as [Param.input] names it; the walks read its [int]. *)
let inputs t (plan : Plan.t) =
  List.map
    (fun (f : field) ->
      let ty = Lower_fields.carrier t f in
      let v = var f.label ty in
      let term =
        match ty with
        | Carrier c -> Ir.Unwrap (c, Var v)
        | Rep I64 -> W.conv ~from:I64 ~into:Int (Var v)
        | _ -> Var v
      in
      { id = f.id; label = f.label; v; term })
    plan.inputs

let terms ins =
  List.fold_left (fun m i -> Smap.add i.id i.term m) Smap.empty ins

let formals ins = List.map (fun i -> (Ir.Lab i.label, i.v)) ins
let actuals ins = List.map (fun i -> (Ir.Lab i.label, Ir.Var i.v)) ins

(* The error [e] a member answers: [Error e] in OCaml, a return of it where
   windows are slices, as Rust's [Err]. *)
let error_of (t : Target.t) e =
  if t.slices then Ir.Fail e else Ir.Make ("Error", [ e ])

(* What a member answers at a negative offset: OCaml raises, as the codec
   does; a Rust offset is a [usize], which has none. *)
(* Whether the members of a record of [size] take a window of [buf], its
   offset and its length: of variable size, where windows are not slices. *)
let windowed (t : Target.t) ~size = Option.is_none size && not t.slices

let call_refused t ~size ~buf ~off ?len ins =
  let len =
    if windowed t ~size then
      [ (Ir.Lab "len", Option.value len ~default:(sub (Length buf) off)) ]
    else []
  in
  Ir.Call ("refused", [ (Ir.Pos, Ir.Var buf); (Pos, off) ] @ len @ actuals ins)

(* {1 check'} *)

(* The test that [check'] refuses the bytes of the record at [off] on:
   [off] negative where [signed], past the end of the [length] bytes, or a
   negative [len] the walk does not test. *)
let fails (t : Target.t) ~off ~length ~len ~limit ~glen ~signed ~checks_len =
  match len with
  | None when signed && t.pos = U64 ->
      (* Where positions are [int64_u], [off < 0 || off > length - size] as
         one test of a sign, untagged: one branch where the two take two.
         An [off] of 63 bits leaves no overflow there, where an [int]
         wraps. *)
      let p = t.pos in
      let pos x = W.conv ~from:Int ~into:p x in
      let room = Ir.Op (p, Sub, pos (Var length), limit) in
      cmp p Lt
        (Ir.Op (p, Or, pos (Var off), Ir.Op (p, Sub, room, pos (Var off))))
        (int p 0)
  | _ ->
      let past =
        match len with
        | None -> cmp Int Gt (Var off) (sub (Var length) glen)
        | Some l -> cmp Int Gt (Var off) (sub (Var length) (Var l))
      in
      any
        ((if signed then [ cmp Int Lt (Var off) (int Int 0) ] else [])
        @ (match len with
          | Some l when not checks_len -> [ cmp Int Lt (Var l) (int Int 0) ]
          | _ -> [])
        @ [ past ])

(* [check' buf length ~off ~len], or [~off] alone for a codec of constant
   [size]: [off] for a record the walk accepts, [-1] otherwise. A walk that
   loads nothing answers a negative [off] itself where its first check rejects
   a negative length, so needs no test of its sign: whether it loads is asked
   of its tree. *)
let check' (t : Target.t) (plan : Plan.t) ~size =
  let buf = var "buf" Window and length = var "length" (Rep Int) in
  let off = var "off" (Rep Int) and r = var "r" Window in
  let len =
    match size with Some _ -> None | None -> Some (var "len" (Rep Int))
  in
  let limit, glen =
    match (size, len) with
    | Some n, _ -> (int t.pos n, int Int n)
    | None, Some l -> (W.conv ~from:Int ~into:t.pos (Var l), Ir.Var l)
    | None, None -> assert false
  in
  let known = match size with Some n -> n | None -> 0 in
  let ins = inputs t plan in
  let walk =
    W.run ~inputs:(terms ins) t plan Check ~win:r ~limit ~known
      ~fail:(fun _ _ -> int Int (-1))
      ~accept:(fun _ _ -> Ir.Var off)
  in
  let checks_len =
    match plan.nodes with Prefix (_, n) :: _ -> n > 0 | _ -> false
  in
  let fails =
    fails t ~off ~length ~len ~limit ~glen
      ~signed:(W.loads walk || not checks_len)
      ~checks_len
  in
  let body =
    Ir.Guard
      {
        win = r;
        of_ = Var buf;
        at = Var off;
        len = glen;
        fails;
        rest = None;
        ok = walk;
        fail = int Int (-1);
      }
  in
  (* The walk answers an [int] and allocates nothing, which [Zero_alloc] has
     OxCaml check. *)
  fn "check'"
    ~attrs:[ Inline_always; Zero_alloc; Local buf ]
    ~requires:[ Is (length, Length buf) ]
    ([ (Ir.Pos, buf); (Pos, length); (Lab "off", off) ]
    @ (match len with Some l -> [ (Ir.Lab "len", l) ] | None -> [])
    @ formals ins)
    (Rep Int) body

(* {1 The error} *)

let eof ~at ~expected ~got =
  Ir.Err { at; field = []; error = Eof { expected; got } }

(* The error the walk of the record at [off] answers at a failure: where
   [frame] is given, it at every end of input, the record's own. *)
let error ~off ?frame (w : W.w) (f : W.failure) =
  let at k = W.in_buffer w ~off:(Var off) (W.field_at w k) in
  let value (fd : field) = W.value w fd.id in
  match (f, frame) with
  | (Bounds | Error { error = Eof _; _ }), Some frame -> frame
  | Bounds, None -> W.unsupported "an end of input the walk does not name"
  | Error { at; field; error }, _ ->
      Ir.Err { at = W.in_buffer w ~off:(Var off) at; field; error }
  | Check (fd, c), _ -> (
      let err error =
        Ir.Err
          {
            at = at fd.offset;
            field = (match fd.path with [] -> [ fd.name ] | p -> p);
            error;
          }
      in
      (* A field of 8 bytes is held as its word: an enum names it where an
         [int] holds it, out of range otherwise, and a tag names it. *)
      let v = value fd in
      let word = Layout.is_word fd.store in
      let rep =
        match W.values_rep w with Ir.Int when word -> Ir.I64 | r -> r
      in
      let fits =
        Ir.Cmp (rep, Unsigned, Le, v, Ir.Int (rep, Int64.of_int max_int))
      in
      let int = W.conv ~from:rep ~into:Int v in
      match c.kind with
      | Constraint -> err (Constraint (Field, Some v))
      | Enum valid when word ->
          Ir.If (fits, err (Enum (int, valid)), err (Range v))
      | Enum valid -> err (Enum (v, valid))
      | Tag -> err (Tag v)
      | Where -> err (Constraint (Where, None)))
  | Where, _ -> W.unsupported "a where clause in the walk that finds the error"
  | Action _, _ -> W.unsupported "an action in the walk that finds the error"
  | Found x, None -> x
  | Found x, Some frame -> Ir.If (Rt ("Errors.is_eof", [ (Pos, x) ]), frame, x)

(* The walk of the record at [off] that finds its first error in the window
   [win] the buffer holds it in: of [size] bytes, or the [rest] of the
   buffer where [size] is [None], naming each end of input as the codec
   does. *)
let whole t ~ins ~subs ?refuse plan ~buf ~off ~frame ~none ~win ~rest =
  let origin = (buf, Ir.Var off) in
  function
  | Some size ->
      W.run ~subs ?refuse ~origin ~inputs:(terms ins) t plan Refused ~win
        ~limit:(int t.pos size) ~known:size ~fail:(error ~off ~frame)
        ~accept:(fun _ _ -> none)
  | None ->
      W.run ~eofs:true ~subs ?refuse ~origin ~inputs:(terms ins) t plan Refused
        ~win ~limit:rest ~known:0 ~fail:(error ~off) ~accept:(fun _ _ -> none)

(* The body of [refused]: [checked] with [length] the end of the record's
   bytes, the end of input where [off] lies outside [buf]. Where [window],
   the end of the [len] bytes at [off] that [buf] holds: [View.check]'s
   [min (length - off) (max 0 len)] bytes. *)
let refused_body ~buf ~off ~len ~length ~min_size ~window checked =
  let nothing =
    eof ~at:(Var off) ~expected:(int Int min_size) ~got:(int Int 0)
  in
  let negative = cmp Int Lt (Var off) (int Int 0) in
  if window then
    let all = var "all" (Rep Int) in
    let stop =
      Ir.If
        ( cmp Int Lt (Var len) (int Int 0),
          Var off,
          Ir.If
            ( cmp Int Gt (Var len) (sub (Var all) (Var off)),
              Var all,
              Ir.Op (Int, Add, Var off, Var len) ) )
    in
    Ir.Let
      ( all,
        Length buf,
        Ir.If
          ( Ir.Or (negative, cmp Int Gt (Var off) (Var all)),
            nothing,
            Ir.Let (length, stop, checked) ) )
  else Ir.Let (length, Length buf, Ir.If (negative, nothing, checked))

(* The error of a window shorter than [min_size], walked in [win], which
   [within] opens: a walk whose every exit is the frame's end of input
   [frame] is that end of input. The walk's sink rebuilds the terms it
   leaves, so its exits are compared with [frame] by structure. *)
let short t ~subs ?refuse ~ins plan ~buf ~off ~frame ~win ~rest ~min_size
    ~within =
  let walk =
    W.run ~short:true ~subs ?refuse ~origin:(buf, Ir.Var off)
      ~inputs:(terms ins) ~below:min_size t plan Refused ~win ~limit:rest
      ~known:0 ~fail:(error ~off ~frame) ~accept:(fun _ _ -> frame)
  in
  let is_frame e = try e = frame with Invalid_argument _ -> false in
  match W.answer walk with
  | Some e when is_frame e -> frame
  | answer -> within (Option.value ~default:walk answer)

(* [ok] in the window [win] of the [room] bytes at [off] of [buf], which
   leave it where [fails], the end of input [frame] otherwise: a window that
   spans them, so that a cut of a walk in it requires them. *)
let room_window ~buf ~off ~room ~frame win ~fails ok =
  Ir.Guard
    {
      win;
      of_ = Var buf;
      at = Var off;
      len = Var room;
      fails;
      rest = None;
      ok;
      fail = frame;
    }

(* [refused buf off]: the end of input where [off] is negative; where the
   buffer cuts the [min_size] bytes every record takes, the first field that
   fails inside the bytes it holds, else the end of input of the record; else
   the first field that fails. [subs] are the records the plan keeps apart. *)
let refused_of (t : Target.t) ~codec ~subs ?held (plan : Plan.t) ~size ~min_size
    =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let refuse = Option.map (fun call -> call ~buf ~off) held in
  let length = var "length" (Rep Int) and len = var "len" (Rep Int) in
  let window = windowed t ~size in
  let r = var "r" Window and s = var "s" Window in
  let none =
    Ir.Invalid_arg (codec ^ ": the generated code found no error to report")
  in
  let frame =
    eof ~at:(Var off) ~expected:(int Int min_size)
      ~got:(Ir.Op (Int, Max, int Int 0, sub (Var length) (Var off)))
  in
  let ins = inputs t plan in
  (* The walks read the [room] bytes from [off] to [length]: [off] is not
     negative, so they leave [buf] where [off] is past [length]. *)
  let room = var "room" (Rep Int) in
  let rest = W.conv ~from:Int ~into:t.pos (Var room) in
  let spanned = room_window ~buf ~off ~room ~frame in
  let cut = cmp Int Gt (Var off) (sub (Var length) (int Int min_size)) in
  let whole =
    whole t ~ins ~subs ?refuse plan ~buf ~off ~frame ~none ~win:r ~rest size
  in
  (* A record that starts past the end of the buffer holds no field. *)
  let short =
    short t ~subs ?refuse ~ins plan ~buf ~off ~frame ~win:s ~rest ~min_size
      ~within:(spanned s ~fails:(cmp Int Gt (Var off) (Var length)))
  in
  let checked =
    match size with
    | Some size ->
        Ir.Guard
          {
            win = r;
            of_ = Var buf;
            at = Var off;
            len = int Int size;
            fails = cut;
            rest = None;
            ok = whole;
            fail = short;
          }
    | None ->
        (* Past the cut, the [min_size] bytes at [off] lie in [buf]. *)
        Ir.If (cut, short, spanned r ~fails:(Bool false) whole)
  in
  let checked = Ir.Let (room, sub (Var length) (Var off), checked) in
  let lens = if window then [ (Ir.Lab "len", len) ] else [] in
  fn "refused"
    ~attrs:[ Inline_never; Local buf ]
    ([ (Ir.Pos, buf); (Pos, off) ] @ lens @ formals ins)
    Err
    (refused_body ~buf ~off ~len ~length ~min_size ~window checked)

(* {2 The records a field holds}

   The module of each record a field holds has a member [refused buf off
   room], which the walk of the record that holds it calls where the record
   starts. *)

let error_ctor (t : Target.t) = if t.slices then "Err" else "Error"

(* The error [x] found in a record named through the fields [path]. *)
let within path x =
  List.fold_right
    (fun n e -> Ir.Rt ("Errors.within", [ (Pos, Ir.Str n); (Pos, e) ]))
    path x

(* The call of the member [refused] of the module of [s], from the walk of
   a record at [off] in [buf]. *)
let call_held (t : Target.t) (views : Records.t) ~buf ~off : W.refuse =
 fun s ~at ~room ~ok ~error ->
  let m = Option.get (Records.record_of_sub views s).module_name in
  let q = var "q" (Rep Int) and x = var "x" Err in
  Ir.Match
    ( Call
        ( m ^ ".refused",
          [ (Pos, Var buf); (Pos, Ir.Op (Int, Add, Var off, at)); (Pos, room) ]
        ),
      [
        ("Ok", [ q ], ok (sub (Var q) (Var off)));
        (error_ctor t, [ x ], error (within s.names (Var x)));
      ] )

let struct_min_size s =
  Wire.Private.struct_min_size (Wire.Private.validator_of_struct s)

(* [body], an answer of the member [refused] of a record of [min_size]
   bytes at [off], with the end of input of the record's own where the
   [room] bytes after [off] are fewer. *)
let framed ~off ~room ~min_size body =
  if min_size = 0 then body
  else
    let res = var "res" (Result (Rep Int, Err)) in
    Ir.Let
      ( res,
        body,
        Rt
          ( "Errors.framed",
            [
              (Lab "at", Var off);
              (Lab "expected", int Int min_size);
              (Lab "got", Var room);
              (Pos, Var res);
            ] ) )

(* [walk], an answer of the member [refused] of a record of [min_size]
   bytes, in the window [w] of the [room] bytes at [off] of [buf] that the
   member requires. *)
let record_window (t : Target.t) ~buf ~off ~room ~min_size w walk =
  if t.slices then
    (* A slice is as long as its window: a guard cuts the record's. *)
    let frame =
      eof ~at:(Var off) ~expected:(int Int min_size) ~got:(Var room)
    in
    framed ~off ~room ~min_size
      (Ir.Guard
         {
           win = w;
           of_ = Var buf;
           at = Var off;
           len = Var room;
           fails = Bool false;
           rest = None;
           ok = walk;
           fail = Ir.Make (error_ctor t, [ frame ]);
         })
  else
    Ir.Within
      {
        win = w;
        of_ = Var buf;
        at = Var off;
        known = 0;
        in_ = framed ~off ~room ~min_size walk;
      }

(* The member [refused] of the module of the record [r]: where the record at
   [off] in [buf] ends in the [room] bytes after it, or the codec's first
   error in it, an end of input the record's own where it does not fit. It
   requires the window of those bytes, which its caller's own holds, and
   ensures that the end lies in [buf] and in those bytes, so that its caller
   may add to it and count the bytes past it. *)
let held (t : Target.t) views (r : Records.record) =
  if r.plan.inputs <> [] then
    W.unsupported "the error of %s, a record with parameters" r.codec_name;
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let room = var "room" (Rep Int) and w = var "r" Window in
  let min_size = struct_min_size r.struct_ in
  let fail e = Ir.Make (error_ctor t, [ e ]) in
  let walk =
    W.run ~eofs:true ~subs:r.subs
      ~refuse:(call_held t views ~buf ~off)
      ~origin:(buf, Ir.Var off) t r.plan Refused ~win:w
      ~limit:(W.conv ~from:Int ~into:t.pos (Var room))
      ~known:0
      ~fail:(fun wk f -> fail (error ~off wk f))
      ~accept:(fun wk p ->
        let at = W.conv ~from:t.pos ~into:Int (W.position wk p) in
        Ir.Make ("Ok", [ Ir.Op (Int, Add, Var off, at) ]))
  in
  fn "refused"
    ~attrs:[ Inline_never; Local buf ]
    ~requires:
      [
        Spans (w, room);
        Ensures (int Int 0, Length buf);
        Ensures (Var off, Op (Int, Add, Var off, Var room));
      ]
    [ (Pos, buf); (Pos, off); (Pos, room) ]
    (Result (Rep Int, Err))
    (record_window t ~buf ~off ~room ~min_size w walk)

(* The members [refused] of the modules of the records [root] reaches,
   each by the name of its module. *)
let helds t (views : Records.t) (root : Ir.fn) =
  let by_module =
    List.filter_map
      (fun (r : Records.record) -> Option.map (fun m -> (m, r)) r.module_name)
      views.records
  in
  let built = Hashtbl.create 8 in
  let rec reach (f : Ir.fn) =
    List.iter
      (fun callee ->
        match String.split_on_char '.' callee with
        | [ m; "refused" ] when not (Hashtbl.mem built m) -> (
            match List.assoc_opt m by_module with
            | Some r ->
                let g = held t views r in
                Hashtbl.replace built m g;
                reach g
            | None -> ())
        | _ -> ())
      (W.callees f.body)
  in
  reach root;
  List.filter_map
    (fun (m, _) -> Option.map (fun g -> (m, g)) (Hashtbl.find_opt built m))
    by_module

(* The walks run only on a refused record and allocate the error they
   answer, so they hold positions as [int] on every target. *)
let refused (t : Target.t) ~codec ?views (plan : Plan.t) ~size ~min_size =
  let t = { t with pos = Int } in
  let inline () = (refused_of t ~codec ~subs:[] plan ~size ~min_size, []) in
  match views with
  | Some (v : Records.t) when v.root.subs <> [] -> (
      match
        let root =
          refused_of t ~codec ~subs:v.root.subs ~held:(call_held t v)
            v.root.plan ~size ~min_size
        in
        (root, helds t v root)
      with
      | r -> r
      | exception Unsupported _ -> inline ())
  | _ -> inline ()

(* {1 validate, check, decode} *)

(* The call of [check'] on the record at [off] in [buf], over the rest of
   [buf] for a record of variable size. *)
let call_check ~buf ~off ~size ins =
  Ir.Call
    ( "check'",
      [ (Ir.Pos, Ir.Var buf); (Pos, Length buf); (Lab "off", Var off) ]
      @ (match size with
        | Some _ -> []
        | None -> [ (Ir.Lab "len", sub (Length buf) (Var off)) ])
      @ actuals ins )

(* A record only its frame refuses: fields at constant offsets, none with a
   check, an enum or a map. *)
let frame_only (plan : Plan.t) =
  let plain (f : field) = f.checks = [] && f.enum = None && f.map = None in
  plan.inputs = []
  &&
  match plan.nodes with
  | [] -> true
  | [ Prefix (fields, _) ] -> List.for_all plain fields
  | _ -> false

(* The end of input of a record of [size] bytes at [off] that [buf] does
   not hold, as [View.check] names it: [length - off] bytes there, none
   where [off] lies outside [buf]. *)
let frame_error ~buf ~off ~size =
  let length = Ir.Length buf in
  eof ~at:off ~expected:(int Int size)
    ~got:
      (Ir.If
         ( Ir.Or (cmp Int Lt off (int Int 0), cmp Int Gt off length),
           int Int 0,
           sub length off ))

(* The error of the record at [off] in [buf]: built in place for a record
   of constant size only its frame refuses, else [refused]'s. *)
let error_at t (plan : Plan.t) ~size ~buf ~off ins =
  match size with
  | Some size when frame_only plan -> frame_error ~buf ~off ~size
  | _ -> call_refused t ~size ~buf ~off ins

(* A record of constant size is checked and decoded from a buffer its
   caller may hold [local]; one of variable size from a global one, which
   its encoder writes to. *)
let fixed_local size buf = if Option.is_some size then [ Ir.Local buf ] else []

(* The end of input of a window [buf] does not hold, at [off]:
   [length - off] bytes there, none where [off] is negative. *)
let window_eof ~buf ~off ~min_size =
  let rest = sub (Length buf) (Var off) in
  eof ~at:(Var off) ~expected:(int Int min_size)
    ~got:
      (Ir.If
         ( cmp Int Lt (Var off) (int Int 0),
           int Int 0,
           Ir.Op (Int, Max, int Int 0, rest) ))

(* Whether the record at [off] in [buf] passes its check: [Ok ()], or the
   codec's error. *)
let validated (t : Target.t) plan ~size ~buf ~off ins =
  let error = error_at t plan ~size ~buf ~off:(Var off) ins in
  let accepted =
    match size with
    | Some n when frame_only plan ->
        Ir.Not
          (Ir.Or
             ( cmp Int Lt (Var off) (int Int 0),
               cmp Int Gt (Var off) (sub (Length buf) (int Int n)) ))
    | _ -> cmp Int Ge (call_check ~buf ~off ~size ins) (int Int 0)
  in
  Ir.If (accepted, Ir.Make ("Ok", [ Seq [] ]), error_of t error)

let in_slice t ~min_size ~buf ~off ~len k =
  let w = var "w" Window in
  let eof = error_of t (window_eof ~buf ~off ~min_size) in
  Ir.If
    ( any
        [
          cmp Int Lt (Var off) (int Int 0);
          cmp Int Lt (Var len) (int Int 0);
          cmp Int Gt (Var len) (sub (Length buf) (Var off));
        ],
      eof,
      Ir.Guard
        {
          win = w;
          of_ = Var buf;
          at = int Int 0;
          len = Ir.Op (Int, Add, Var off, Var len);
          fails = Bool false;
          rest = None;
          ok = k w;
          fail = eof;
        } )

(* Where windows are slices, the record of variable size in the [len] bytes
   at [off], as [check buf off len] checks it. *)
let validate_window t plan ~min_size ~buf ~off ins =
  let len = var "len" (Rep Int) in
  let body =
    in_slice t ~min_size ~buf ~off ~len (fun w ->
        validated t plan ~size:None ~buf:w ~off ins)
  in
  fn "validate"
    ~doc:
      "Answers `Ok(())` where [`check`] accepts the record at `off` in the \
       `len` bytes there, and otherwise the [`Error`] `Wire.View.check` \
       answers for those bytes, which a [`Check`] does not hold: the end of \
       input where `buf` does not hold them."
    ([ (Ir.Pos, buf); (Pos, off); (Pos, len) ] @ formals ins)
    (Result (Unit, Err))
    body

(* In Rust, whose [Check] holds no error, [validate] is public and takes the
   arguments [check] takes. In OCaml [check] answers the error, so [validate]
   is the fold's own, which finds the error of a refused window off its hot
   path. *)
let validate (t : Target.t) plan ~size ~min_size =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let ins = inputs t plan in
  match size with
  | None when t.slices -> validate_window t plan ~min_size ~buf ~off ins
  | _ ->
      let doc =
        if t.slices then
          Some
            "Answers `Ok(())` where [`check`] accepts the record at `off` in \
             `buf`, and otherwise the [`Error`] `Wire.View.check` answers for \
             the same bytes, which a [`Check`] does not hold."
        else None
      in
      fn "validate" ~attrs:(fixed_local size buf) ?doc
        ([ (Ir.Pos, buf); (Lab "off", off) ] @ formals ins)
        (Result (Unit, Err))
        (validated t plan ~size ~buf ~off ins)

(* [check buf ~off]: the view, or the error. A record only its frame refuses
   is one test, [off lor (length - size) lor (length - size - off) < 0], and
   its end of input built in place; any other is [check'], then [refused] out
   of line. *)
let one_test t ~buf ~off ~size view =
  let length = var "length" (Rep Int) in
  let room = sub (Var length) (int Int size) in
  let test =
    cmp Int Lt
      (Ir.Op (Int, Or, Ir.Op (Int, Or, Var off, room), sub room (Var off)))
      (int Int 0)
  in
  let got =
    Ir.If
      ( Ir.Or
          (cmp Int Lt (Var off) (int Int 0), cmp Int Gt (Var off) (Var length)),
        int Int 0,
        sub (Var length) (Var off) )
  in
  let error = eof ~at:(Var off) ~expected:(int Int size) ~got in
  Ir.Let (length, Length buf, Ir.If (test, error_of t error, view (Ir.Var off)))

let walked t ~buf ~off ~size ~ins view =
  let c = var "c" (Rep Int) in
  let refused = call_refused t ~size ~buf ~off:(Var off) ins in
  Ir.Let
    ( c,
      call_check ~buf ~off ~size ins,
      Ir.If (cmp Int Ge (Var c) (int Int 0), view (Ir.Var c), error_of t refused)
    )

(* [check ?len buf ~off] of a record of variable size, where windows are not
   slices: one guard of the [len] bytes at [off] (the rest of [buf] by
   default), whose failure is the end of input at [off]; in it, [check'] on
   the window, the view holding its end where [stop], or [refused] on the
   window, as [View.check] makes them. *)
let in_window ~min_size ~size ~buf ~off ~stop ~ins t view =
  let len_o = var "len" (Option (Rep Int)) and len = var "len" (Rep Int) in
  let l = var "l" (Rep Int) and c = var "c" (Rep Int) in
  let w = var "w" Window in
  let rest = sub (Length buf) (Var off) in
  let negative = cmp Int Lt (Var off) (int Int 0) in
  let checked =
    Ir.Let
      ( c,
        Ir.Call
          ( "check'",
            [
              (Ir.Pos, Ir.Var buf);
              (Pos, Length buf);
              (Lab "off", Var off);
              (Lab "len", Var len);
            ]
            @ actuals ins ),
        Ir.If
          ( cmp Int Ge (Var c) (int Int 0),
            view (Ir.Var c)
              (if stop then Some (Ir.Op (Int, Add, Var off, Var len)) else None),
            Ir.Make
              ( "Error",
                [ call_refused t ~size ~buf ~off:(Var off) ~len:(Var len) ins ]
              ) ) )
  in
  let body =
    Ir.Let
      ( len,
        Ir.Match (Var len_o, [ ("Some", [ l ], Ir.Var l); ("None", [], rest) ]),
        Ir.Guard
          {
            win = w;
            of_ = Var buf;
            at = Var off;
            len = Var len;
            fails =
              any
                [
                  negative;
                  cmp Int Lt (Var len) (int Int 0);
                  cmp Int Gt (Var len) rest;
                ];
            rest = None;
            ok = checked;
            fail = Ir.Make ("Error", [ window_eof ~buf ~off ~min_size ]);
          } )
  in
  ([ (Ir.Opt "len", len_o); (Pos, buf); (Lab "off", off) ] @ formals ins, body)

(* Where windows are slices, [check buf off] of a record of constant size
   and [check buf off len] of any other answer the view or [None], with no
   error: [validate] answers it. The view holds the end of the [len] bytes
   where [stop]. *)
let answer ~buf ~off ~size ~stop ~ins view =
  let c = var "c" (Rep Int) and len = var "len" (Rep Int) in
  let some at stop_at =
    match view at stop_at with
    | Ir.Make ("Ok", [ v ]) -> Ir.Make ("Some", [ v ])
    | _ -> assert false
  in
  let call, stop_at, params =
    match size with
    | Some _ ->
        ( Ir.Call
            ( "check'",
              [ (Ir.Pos, Ir.Var buf); (Pos, Length buf); (Lab "off", Var off) ]
              @ actuals ins ),
          Ir.Length buf,
          [] )
    | None ->
        ( Ir.Call
            ( "check'",
              [
                (Ir.Pos, Ir.Var buf);
                (Pos, Length buf);
                (Lab "off", Var off);
                (Lab "len", Var len);
              ]
              @ actuals ins ),
          Ir.Op (Int, Add, Var off, Var len),
          [ (Ir.Pos, len) ] )
  in
  ( [ (Ir.Pos, buf); (Lab "off", off) ] @ params @ formals ins,
    Ir.Let
      ( c,
        call,
        Ir.If
          ( cmp Int Ge (Var c) (int Int 0),
            some (Ir.Var c) (if stop then Some stop_at else None),
            Ir.Make ("None", []) ) ) )

let answer_doc ~size =
  match size with
  | Some n ->
      Fmt.str
        "Checks the record at `off` in `buf`, whose %d bytes must lie in \
         `buf`, as `Wire.View.check` checks it: the [`Check`] holds the \
         record's view where it passes, and none where it does not; \
         [`validate`] answers its error."
        n
  | None ->
      "Checks the record at `off` in the `len` bytes there, as \
       `Wire.View.check` checks it: the [`Check`] holds the record's view \
       where it passes, and none where it does not or `buf` does not hold the \
       bytes; [`validate`] answers its error."

let check (t : Target.t) (plan : Plan.t) ~min_size ~size ~stop =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let windowed = windowed t ~size in
  let doc =
    if windowed then
      "[check ~len buf ~off] is the view of the record at [off] in the [len] \
       bytes there (defaults to the bytes from [off] to the end of [buf]), or \
       the error [Wire.View.check] answers for those bytes. It never raises: a \
       negative [off] or a window [buf] does not hold is an \
       {!Wire_runtime.Error.constructor-Unexpected_eof} at [off]."
    else
      Fmt.str
        "[check buf ~off] is the view of the record at [off] in [buf], whose \
         %s must lie in [buf], or the error [Wire.View.check] answers for the \
         same bytes. It never raises: a negative [off] or a record [buf] does \
         not hold is an {!Wire_runtime.Error.constructor-Unexpected_eof} at \
         [off]."
        (match size with
        | Some n -> Fmt.str "%d bytes" n
        | None -> "bytes, up to the end of [buf],")
  in
  let ins = inputs t plan in
  let view at stop_at =
    Ir.Make
      ( "Ok",
        [
          Make
            ( "t",
              [ Ir.Var buf; at ] @ Option.to_list stop_at
              @ List.map (fun i -> i.term) ins );
        ] )
  in
  let whole at = view at (if stop then Some (Ir.Length buf) else None) in
  let params, body =
    match size with
    | _ when t.slices -> answer ~buf ~off ~size ~stop ~ins view
    | Some size when frame_only plan ->
        ( [ (Ir.Pos, buf); (Lab "off", off) ] @ formals ins,
          one_test t ~buf ~off ~size whole )
    | _ when windowed -> in_window ~min_size ~size ~buf ~off ~stop ~ins t view
    | _ ->
        ( [ (Ir.Pos, buf); (Lab "off", off) ] @ formals ins,
          walked t ~buf ~off ~size ~ins whole )
  in
  let doc = if t.slices then answer_doc ~size else doc in
  let ret : Ir.ty =
    if t.slices then Option (Named "t") else Result (Named "t", Err)
  in
  fn "check" ~attrs:[ Inline ] ~doc params ret body

(* The value of a field in its carrier, from [x] held as [rep]: a field of 8
   bytes as the walk holds its word. *)
let carried t rep (f : field) x =
  if f.bit then cmp rep Ne x (int rep 0)
  else
    match Lower_fields.carrier t f with
    | Carrier ((U64 | F32 | F64) as c) -> Ir.Wrap (c, x)
    | Carrier c -> Ir.Wrap (c, W.conv ~from:rep ~into:Int x)
    | Rep I64 -> W.as_rep I64 x
    | Fixed _ -> W.unsupported "a field of bytes"
    | _ -> W.conv ~from:rep ~into:Int x

(* How the walk [w] holds the value of [f]. *)
let held (w : W.w) (f : field) =
  let vr = W.values_rep w in
  if Layout.is_word f.store then if vr = Ir.Int then Ir.I64 else vr else vr

(* Where in the record each field under a map or of bytes of [fields] lies,
   which a map's [dec] takes and the bytes are read from: its constant
   offset, in a plan of prefixes only. *)
let offsets (plan : Plan.t) fields =
  let rec go base = function
    | Prefix (fs, size) :: rest ->
        List.map (fun (f : field) -> (f.id, base + f.offset)) fs
        @ go (base + size) rest
    | [] -> []
    | _ :: _ ->
        W.unsupported
          "a field under a map or of bytes in a record of variable shape"
  in
  let placed (f : field) =
    Option.is_some f.map || match f.store with Bytes _ -> true | _ -> false
  in
  let offsets = if List.exists placed fields then go 0 plan.nodes else [] in
  fun (f : field) -> List.assoc f.id offsets

(* The bytes of the field [f] of [n] bytes, at [at] of the window [r]: a
   copy in OCaml, the slice of the buffer where windows are slices. *)
let bytes_of (t : Target.t) r ~at n =
  let b = var "b" Window in
  if t.slices then
    (* The slice borrows the buffer, which a copy of the window would not;
       the guard around the record holds its bytes. *)
    Ir.Guard
      {
        win = b;
        of_ = Var r;
        at = int Int at;
        len = int Int n;
        fails = Bool false;
        rest = None;
        ok = Var b;
        fail = Make ("[]", []);
      }
  else
    Ir.Within
      {
        win = b;
        of_ = Var r;
        at = int Int at;
        known = n;
        in_ = Rt ("Unchecked.sub_string", [ (Pos, Var b); (Pos, int Int n) ]);
      }

(* The value of [f] the walk [w] decodes from the window [r] of the record
   at [off], [at] the offset of each field in it. *)
let decoded t ~off ~r ~at w (f : field) =
  match (f.map, f.store) with
  | Some _, _ ->
      Lower_fields.map_dec ~target:t f
        ~at:(Ir.Op (Int, Add, Var off, int Int (at f)))
        (W.conv ~from:(held w f) ~into:Int (W.value w f.id))
  | None, Bytes n -> bytes_of t r ~at:(at f) n
  | None, _ -> carried t (held w f) f (W.value w f.id)

let decode (t : Target.t) (plan : Plan.t) ~size =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let r = var "r" Window in
  let ins = inputs t plan in
  let error =
    error_of t (error_at t plan ~size:(Some size) ~buf ~off:(Var off) ins)
  in
  (* A record plan has no anonymous field: a field named [""] is [f_]. *)
  let fields = fields_of plan.nodes in
  let value = decoded t ~off ~r ~at:(offsets plan fields) in
  let walk =
    W.run ~inputs:(terms ins) t plan Decode ~win:r ~limit:(int t.pos size)
      ~known:size
      ~fail:(fun _ _ -> error)
      ~accept:(fun w _ ->
        Ir.Make ("Ok", [ Make ("record", List.map (value w) fields) ]))
  in
  let negative = cmp Int Lt (Var off) (int Int 0) in
  let short = cmp Int Gt (Var off) (sub (Length buf) (int Int size)) in
  let guard fails =
    Ir.Guard
      {
        win = r;
        of_ = Var buf;
        at = Var off;
        len = int Int size;
        fails;
        rest = None;
        ok = walk;
        fail = error;
      }
  in
  (* A negative [off] is the end of input, as [check] answers it. *)
  let body =
    if t.slices then Ir.If (negative, error, guard short)
    else guard (Ir.Or (negative, short))
  in
  fn "decode" ~attrs:[ Local buf ]
    ~doc:
      (if t.rustdoc then
         "Decodes the record at `off` in `buf`, or answers the [`Error`] \
          [`validate`] answers for the same bytes."
       else
         "[decode buf ~off] is the record at [off] in [buf], or the error \
          {!val-check} answers for the same bytes.")
    ([ (Ir.Pos, buf); (Lab "off", off) ] @ formals ins)
    (Result (Named "record", Err))
    body

(* {1 The steps of a fold} *)

let opt present v =
  match present with
  | Ir.Bool true -> Ir.Make ("Some", [ v ])
  | Ir.Bool false -> Ir.Make ("None", [])
  | p -> Ir.If (p, Make ("Some", [ v ]), Make ("None", []))

(* The value of [f] the walk [w] holds as [x], in its accessor's type: the
   check has tested the bound of a lookup, so its map places no error, and
   [at] is the record's offset. *)
let handed t (w : W.w) rep (f : field) x =
  match f.map with
  | None -> carried t rep f x
  | Some _ ->
      let at =
        match W.origin w with
        | Some (_, off) -> off
        | None -> W.unsupported "a field under a map, in a walk of no origin"
      in
      Lower_fields.map_dec ~target:t f ~at (W.conv ~from:rep ~into:Int x)

(* The [n] bytes at [at] of [buf], which the record's check covered: the
   slice of the buffer where windows are slices, else a slice or a copy. *)
let case_bytes (t : Target.t) ~buf ~at ~n ~slice =
  let g = var "g" Window in
  let guard ~fails ~ok ~fail =
    Ir.Guard
      { win = g; of_ = Var buf; at; len = n; fails; rest = None; ok; fail }
  in
  if t.slices then guard ~fails:(Bool false) ~ok:(Var g) ~fail:(Make ("[]", []))
  else if slice then
    Ir.Apply
      ( Extern "Bytesrw.Bytes.Slice.make_or_eod",
        [ (Pos, Var buf); (Lab "first", at); (Lab "length", n) ] )
  else
    guard
      ~fails:(Or (cmp Int Lt n (int Int 0), cmp Int Lt (sub (Length buf) n) at))
      ~ok:(Rt ("Unchecked.sub_string", [ (Pos, Var g); (Pos, n) ]))
      ~fail:(Str "")

(* {2 The views a fold hands out again}

   On OxCaml a fold makes, once, one view for the cases of a casetype whose
   body is a record, the constructor of each such case around it, and hands
   [f] the constructor of the case each record selects, the view's offset
   set to its body: [f] takes it [local], so it keeps none, and the walk
   allocates nothing per record. The views of those cases are of one type,
   their modules' [t] equal to the first's. *)

type shared = {
  cases : Parts.cases;
  view : Ir.var;
  bodies : Ir.var;  (** The constructors, those of record bodies in order. *)
}

(* The modules of the record bodies of [c]. *)
let case_views (c : Parts.cases) =
  List.filter_map
    (fun (k : Parts.case) ->
      match k.body with
      | View { module_name; _ } -> Some (k.ctor, module_name)
      | _ -> None)
    c.arms

let shares (t : Target.t) c = t.local && case_views c <> []

(* The views each fold of [folds] hands out again: their modules, in the
   order of the folds. *)
let handed_modules (t : Target.t) (folds : Parts.resolved list) =
  List.concat_map
    (fun (f : Parts.resolved) ->
      List.concat_map
        (function
          | Parts.Cases { cases; _ } when shares t cases ->
              List.map snd (case_views cases)
          | _ -> [])
        f.args)
    folds

let shared (t : Target.t) (f : Parts.resolved) =
  List.filter_map
    (function
      | Parts.Cases { cases; _ } when shares t cases ->
          let m = snd (List.hd (case_views cases)) in
          Some
            {
              cases;
              view = var "view" (Named (m ^ ".t"));
              bodies = var "bodies" (Array (Named (cases.variant ^ ".t")));
            }
      | _ -> None)
    f.args

(* [k] with the view and the constructors of [h], made once on [buf]. *)
let with_views ~buf h k =
  let views = case_views h.cases in
  let m = snd (List.hd views) in
  Ir.Let
    ( h.view,
      Make (m ^ ".t", [ Var buf; int Int 0 ]),
      Let
        ( h.bodies,
          Make
            ( "[||]",
              List.map
                (fun (ctor, _) ->
                  Ir.Make (h.cases.variant ^ ".t." ^ ctor, [ Var h.view ]))
                views ),
          k ) )

(* The type of the [f] a walk takes: the caller's, with the views it hands
   out again. *)
let walk_fty fty views : Ir.ty =
  match views with
  | [] -> fty
  | hs -> Tuple (fty :: List.concat_map (fun h -> [ h.view.ty; h.bodies.ty ]) hs)

(* [f] as a walk passes it on, from the caller's. *)
let walk_f f views : Ir.t =
  match views with
  | [] -> Var f
  | hs ->
      Tuple
        (Var f :: List.concat_map (fun h -> [ Ir.Var h.view; Var h.bodies ]) hs)

(* The call of the caller's [f] in the walk's [f], on the arguments [args]
   makes of the views, bound apart at each call. *)
let apply_f ~f views args : Ir.t =
  match views with
  | [] -> Apply (Var f, args [])
  | hs ->
      let f' = var "f" (match f.ty with Tuple (t :: _) -> t | t -> t) in
      let hs =
        List.map
          (fun h ->
            {
              h with
              view = var "view" h.view.ty;
              bodies = var "bodies" h.bodies.ty;
            })
          hs
      in
      Let_tuple
        ( f' :: List.concat_map (fun h -> [ h.view; h.bodies ]) hs,
          Var f,
          Apply (Var f', args hs) )

(* Where the body of a case of [c] starts in the buffer [w]'s window lies in:
   [at] bytes from the start of the record, or, for [None], where the walk
   reached the dispatch of its cases, which all start there. *)
let case_start (w : W.w) (c : Parts.cases) at =
  let buf, off =
    match W.origin w with
    | Some origin -> origin
    | None ->
        W.unsupported
          "a case whose body is a record or bytes, in a walk of no origin"
  in
  let at =
    match at with
    | Some at -> int Int at
    | None -> (
        match
          List.find_map
            (fun (k : Parts.case) -> W.case_start w k.present)
            c.arms
        with
        | Some at -> at
        | None ->
            W.unsupported
              "a case whose body is a record or bytes, which no dispatch \
               reaches")
  in
  (buf, Ir.Op (Int, Add, off, at))

(* The body of a case of [c] the walk [w] hands out, a record's view or bytes
   at their offset from the start of the record, where [w]'s window starts in
   its buffer. *)
let case_body (t : Target.t) (w : W.w) c (body : Parts.body) =
  let from = case_start w c in
  match body with
  | No_body -> []
  | Scalar s -> [ handed t w (held w s.field) s.field (W.output_value w s.out) ]
  | View { module_name; at; _ } ->
      let buf, at = from at in
      [ Ir.Make (module_name ^ ".t", [ Var buf; at ]) ]
  | Bytes_at { slice; at; size } ->
      let buf, at = from at in
      let n = W.conv ~from:(W.values_rep w) ~into:Int (W.term w size) in
      [ case_bytes t ~buf ~at ~n ~slice ]

(* The case of [c] the walk [w] selects, a constructor of the variant of
   the views of its cases: the first case whose presence holds, the
   presences the walk settled tested no more; one case holds where the
   record passed its check, so the last one left needs no test. The default
   case carries its tag first. *)
let case_value (t : Target.t) ?shared (w : W.w) (c : Parts.cases) =
  let scalar (s : Parts.scalar) =
    handed t w (held w s.field) s.field (W.output_value w s.out)
  in
  let views = case_views c in
  let ctor (k : Parts.case) =
    match (shared, k.body) with
    | Some h, View { at; _ } ->
        let rec index i = function
          | (c, _) :: _ when c = k.ctor -> i
          | _ :: rest -> index (i + 1) rest
          | [] -> invalid_arg "Lower_check.case_value: no view"
        in
        let _, at = case_start w c at in
        Ir.Seq
          [
            Set_field (Var h.view, "off", at);
            Index (h.bodies, int Int (index 0 views));
          ]
    | _ ->
        let body = case_body t w c k.body in
        let tag =
          match (k.default_case, c.tag) with
          | true, Some s -> [ scalar s ]
          | _ -> []
        in
        Ir.Make (c.variant ^ ".t." ^ k.ctor, tag @ body)
  in
  let rec go : Parts.case list -> Ir.t = function
    | [] -> invalid_arg "Lower_check.case_value: no case"
    | [ k ] -> ctor k
    | k :: rest -> (
        match W.output_value w k.present with
        | Ir.Bool false -> go rest
        | Ir.Bool true -> ctor k
        | p -> Ir.If (p, ctor k, go rest))
  in
  go c.arms

let arg (t : Target.t) ?(views = []) (w : W.w) (a : Parts.arg) =
  match a with
  | Cases { label; cases; _ } ->
      let shared = List.find_opt (fun h -> h.cases == cases) views in
      ((if t.labels then Ir.Lab label else Pos), case_value t ?shared w cases)
  | Value { label; field; value; own; default; layered; layer } ->
      let rep = held w field in
      let v = handed t w rep field (W.output_value w value) in
      let v =
        match (own, default) with
        | Some p, true -> (
            let d =
              match field.default with
              | Some d when field.bit -> Ir.Bool (not (Int64.equal d 0L))
              | Some d -> handed t w rep field (Ir.Int (rep, d))
              | None -> handed t w rep field (int rep 0)
            in
            match W.output_value w p with
            | Ir.Bool true -> v
            | Ir.Bool false -> d
            | p -> Ir.If (p, v, d))
        | Some p, false -> opt (W.output_value w p) v
        | None, _ -> v
      in
      let v =
        if layered then
          opt
            (match layer with
            | Some p -> W.output_value w p
            | None -> Bool true)
            v
        else v
      in
      ((if t.labels then Ir.Lab label else Pos), v)

let arg_ty (t : Target.t) ~maps (a : Parts.arg) : Ir.label * Ir.ty =
  match a with
  | Cases { label; cases = c; _ } ->
      let ty : Ir.ty = Named (c.variant ^ ".t") in
      ( (if t.labels then Lab label else Pos),
        if shares t c then Local ty else ty )
  | Value { label; field; own; default; layered; _ } ->
      let ty = Lower_fields.value_ty t ~maps field in
      let ty = if Option.is_some own && not default then Ir.Option ty else ty in
      let ty = if layered then Ir.Option ty else ty in
      ((if t.labels then Lab label else Pos), ty)

let consumer fty =
  let init = var "init" (Poly "a") and f = var "f" fty in
  let invalid = var "invalid" (Fun ([ (Pos, Poly "a") ], Poly "a")) in
  ( init,
    f,
    invalid,
    [ (Ir.Lab "init", init); (Lab "f", f); (Lab "invalid", invalid) ] )

(* [<step> buf off len ~init ~f ~invalid], [within] on the whole of [buf]. *)
let step_fn ~step ~within fty =
  let buf = var "buf" Window and off = var "off" (Rep Int) in
  let len = var "len" (Rep Int) in
  let _, _, _, consumer = consumer fty in
  let pass (l, (x : Ir.var)) = (l, Ir.Var x) in
  fn step ~attrs:[ Inline_always ]
    ([ (Ir.Pos, buf); (Pos, off); (Pos, len) ] @ consumer)
    (Poly "a")
    (Ir.Call
       ( within,
         [
           (Ir.Pos, Ir.Var buf);
           (Lab "length", Length buf);
           (Pos, Var off);
           (Pos, Var len);
         ]
         @ List.map pass consumer ))

let fold_steps (t : Target.t) ~maps (plan : Plan.t) (f : Parts.resolved) =
  let step = Parts.step_of f.name in
  let within = step ^ "_within" in
  let buf = var "buf" Window and length = var "length" (Rep Int) in
  let off = var "off" (Rep Int) and len = var "len" (Rep Int) in
  let r = var "r" Window in
  let views = shared t f in
  let fty =
    walk_fty
      (Ir.Fun ((Pos, Poly "a") :: List.map (arg_ty t ~maps) f.args, Poly "a"))
      views
  in
  let init, fv, invalid, consumer = consumer fty in
  let reject = Ir.Apply (Var invalid, [ (Pos, Var init) ]) in
  let walk =
    W.run ~origin:(buf, Var off) t plan (Fold f.selected) ~win:r
      ~limit:(W.conv ~from:Int ~into:t.pos (Var len))
      ~known:0
      ~fail:(fun _ _ -> reject)
      ~accept:(fun w _ ->
        apply_f ~f:fv views (fun views ->
            (Ir.Pos, Ir.Var init) :: List.map (arg t ~views w) f.args))
  in
  let checks_len =
    match plan.nodes with Prefix (_, n) :: _ -> n > 0 | _ -> false
  in
  let fails =
    any
      ([ cmp Int Lt (Var off) (int Int 0) ]
      @ (if checks_len then [] else [ cmp Int Lt (Var len) (int Int 0) ])
      @ [ cmp Int Gt (Var len) (sub (Var length) (Var off)) ])
  in
  let body =
    Ir.Guard
      {
        win = r;
        of_ = Var buf;
        at = Var off;
        len = Var len;
        fails;
        rest = None;
        ok = walk;
        fail = reject;
      }
  in
  [
    fn within ~attrs:[ Inline_always ]
      ~requires:[ Is (length, Length buf) ]
      ([ (Ir.Pos, buf); (Lab "length", length); (Pos, off); (Pos, len) ]
      @ consumer)
      (Poly "a") body;
    step_fn ~step ~within fty;
  ]
