(* The accessors of a view that are not one load from it: a field placed
   again, a record a field holds, bytes, elements, a case and an output
   parameter, each read by the placing walk of the record's plan
   ([Lower_walk.Place]). The walk runs from the view's offset to the end of
   its buffer, or of its window where the view holds it, and makes none of
   the record's checks, which the check that gave the view made. Where the
   bytes written since the check move the member out of the buffer, it is
   absent: 0, [false], an empty string or list, and [None] for an optional
   field, a record or a case. *)

open Wire.Private
open Layout
module T = Types
open Plan
open Lower_fields
module W = Lower_walk
module R = Records

let pos_int (t : Target.t) e = W.conv ~from:t.pos ~into:Int e
let to_pos (t : Target.t) e = W.conv ~from:Int ~into:t.pos e
let add a b : Ir.t = Op (Int, Add, a, b)
let sub a b : Ir.t = Op (Int, Sub, a, b)
let lt a b : Ir.t = Cmp (Int, Signed, Lt, a, b)
let some x : Ir.t = Make ("Some", [ x ])
let none : Ir.t = Make ("None", [])

(* {1 The view}

   What a member's body reads: the view [v], its buffer and offset, the
   bytes of its window from that offset ([limit]) and the window [w] over
   them. *)

type view = {
  target : Target.t;
  all : R.t;
  r : R.record;
  v : Ir.t;
  buf : Ir.var;
  off : Ir.t;
  limit : Ir.var;
  w : Ir.var;
}

(* The window [w] of the [len] bytes at [at] of [buf], for [body]: in OCaml
   one that holds the [known] bytes a test outside proved; where windows are
   slices, the slice of those [len] bytes, [absent] where [buf] does not hold
   them. *)
let window (t : Target.t) ~w ~buf ~at ~len ~known ~absent body : Ir.t =
  if t.slices then
    Guard
      {
        win = w;
        of_ = Var buf;
        at;
        len;
        fails =
          Or (lt at (int 0), Or (lt len (int 0), lt (sub (Length buf) len) at));
        rest = None;
        ok = body;
        fail = absent;
      }
  else Within { win = w; of_ = Var buf; at; known; in_ = body }

(* The function [name] of a view of [r] whose body places its member again
   from the view [vw]. *)
let placing ~(target : Target.t) all (r : R.record) ?(attrs = []) ~ret ~doc
    ~absent name body =
  let v = Ir.var "v" (Named "t") and buf = Ir.var "buf" Window in
  let limit = Ir.var "limit" (Rep Int) and w = Ir.var "w" Window in
  let off = Ir.Get (Var v, "off") in
  let vw = { target; all; r; v = Var v; buf; off; limit; w } in
  let stop =
    if R.carries_stop all r then sub (Get (Var v, "stop")) off
    else sub (Length buf) off
  in
  Ir.Fn
    {
      name;
      params = [ (Pos, v) ];
      requires = [];
      ret;
      attrs = attrs @ [ Ir.Local v; Method ];
      body =
        Let
          ( buf,
            Get (Var v, "buf"),
            Let
              ( limit,
                stop,
                window target ~w ~buf ~at:off ~len:(Var limit) ~known:r.fixed
                  ~absent (body vw) ) );
      doc = Some doc;
    }

(* The module of the views of the record [s] holds. *)
let module_of all (s : sub) =
  match (R.record_of_sub all s).module_name with
  | Some m -> m
  | None -> invalid_arg "Lower_views: the root held by a field"

(* Where the record [s] holds, of variable size, ends from [at] in [vw]'s
   window, ending at [limit]: its module's [end_at], from the view's buffer,
   or a negative position. *)
let ends vw (s : sub) ~at ~limit : Ir.t =
  let t = vw.target in
  let e = Ir.var "e" (Rep Int) in
  Let
    ( e,
      Call
        ( module_of vw.all s ^ ".end_at",
          [
            (Pos, Var vw.buf);
            (Pos, add vw.off (pos_int t at));
            (Pos, add vw.off (pos_int t limit));
          ] ),
      If (lt (Var e) (int 0), W.int t.pos (-1), to_pos t (sub (Var e) vw.off))
    )

(* The placing walk of [tg] in [vw]: [accept] at [tg], [absent] where it is
   absent or leaves the window. *)
let place vw tg ~absent ~accept =
  let r = vw.r and t = vw.target in
  let inputs =
    List.fold_left
      (fun m (f : field) -> Smap.add f.id (Ir.Get (vw.v, f.id)) m)
      Smap.empty r.plan.inputs
  in
  W.run t r.plan (W.Place tg) ~subs:r.subs ~ends:(ends vw) ~inputs ~win:vw.w
    ~limit:(to_pos t (Var vw.limit))
    ~known:(if t.slices then 0 else r.fixed)
    ~fail:(fun _ _ -> absent)
    ~accept

(* [k g] with [g] the window of the [n] bytes at [pos] of [vw]'s, [absent]
   where they leave it. *)
let bytes_at vw ~pos ~n ~absent k : Ir.t =
  let g = Ir.var "s" Window in
  Guard
    {
      win = g;
      of_ = Var vw.w;
      at = pos;
      len = n;
      fails = Or (lt n (int 0), lt (sub (Var vw.limit) n) pos);
      rest = None;
      ok = k g;
      fail = absent;
    }

(* {1 Scalars} *)

let scalar_attrs f =
  Ir.Inline_always :: (if boxed f then [] else [ Ir.Zero_alloc ])

(* What an accessor answers: [ty], or its option for an optional field, of
   presence [presence]; [absent] where the field is absent and [value v]
   where it reads [v]. An option is no [[@zero_alloc]]: its [Some] is a block
   where the accessor is not inlined, and none where flambda2 inlines it into
   a caller that matches it at once. *)
type answer = { ret : Ir.ty; absent : Ir.t; value : Ir.t -> Ir.t }

let answer (presence : output option) ty ~absent =
  match presence with
  | None -> { ret = ty; absent; value = Fun.id }
  | Some _ -> { ret = Option ty; absent = none; value = some }

(* The doc of the accessor [name] of [f]: [None] where an optional field is
   absent, as [View.get] answers; 0, or [false], where bytes written since
   the check move it out of the buffer. *)
let placed_doc (target : Target.t) ~name ~optional (f : field) =
  let zero, through =
    match f.map with
    | Some path ->
        let path = Doc.code target path in
        (Fmt.str "what %s decodes [0] to" path, ", read through " ^ path)
    | None -> ((if f.bit then "[false]" else "[0]"), "")
  in
  match (optional, target.rustdoc) with
  | true, true ->
      Fmt.str
        "The optional field `%s` of the record, `None` where it is absent."
        f.name
  | false, true -> Fmt.str "The field `%s` of the record." f.name
  | true, false ->
      Fmt.str
        "[%s v] is the optional field [%s] of the record [v]%s, [None] where \
         it is absent or where bytes written in its buffer since the check \
         turn it off or move it out of the buffer."
        name name through
  | false, false ->
      Fmt.str
        "[%s v] is the field [%s] of the record [v]%s, or %s where bytes \
         written in its buffer since the check move it out of the buffer."
        name name through zero

(* The accessor of [f], placed again. A field under a map reads through it
   the value at its place, or the zero of its wire type where it is absent,
   as [View.get] does. *)
let placed ~target ~maps all (r : R.record) ~name ~presence (f : field) =
  let n = width_bytes f.store in
  let a =
    match f.map with
    | None -> answer presence (carrier target f) ~absent:(absent target f)
    | Some _ ->
        let zero = map_dec ~target f ~at:(int 0) (Int (Int, 0L)) in
        answer presence (value_ty target ~maps f) ~absent:zero
  in
  let read vw wk p g d =
    let f' = { f with offset = d } in
    match f.map with
    | None -> typed target f (raw g f')
    | Some _ ->
        let at = add vw.off (pos_int target (W.position wk p)) in
        Ir.Apply
          ( Get (map_of f, "dec"),
            [ (Lab "at", at); (Pos, map_raw ~target g f') ] )
  in
  let attrs =
    if Option.is_some presence then [ Ir.Inline_always ] else scalar_attrs f
  in
  placing ~target all r ~ret:a.ret ~attrs
    ~doc:(placed_doc target ~name ~optional:(Option.is_some presence) f)
    ~absent:a.absent name
    (fun vw ->
      place vw (Field f.id) ~absent:a.absent ~accept:(fun wk p ->
          W.guard wk p n (fun _ g d -> a.value (read vw wk p g d))))

(* The output parameter [f], from the actions run again over the fields
   they read and the inputs the view holds: the view holds no output. Where
   an action fails on the bytes written since the check, it is 0. *)
let result ~target all (r : R.record) ~name (f : field) =
  let absent = typed target f (Int (rep f, 0L)) in
  placing ~target all r ~ret:(carrier target f) ~attrs:(scalar_attrs f)
    ~doc:
      (if target.rustdoc then
         Fmt.str
           "The output parameter `%s` of the record, which its actions compute \
            again."
           f.name
       else
         Fmt.str "[%s v] is the output parameter [%s] of the record [v]." name
           name)
    ~absent name
    (fun vw ->
      place vw (Assigned f.id) ~absent ~accept:(fun wk _ ->
          typed target f
            (W.conv ~from:(W.values_rep wk) ~into:(rep f) (W.value wk f.id))))

(* {1 Records} *)

(* The view of the record [s] at [pos] of [vw]'s window, [room] bytes left
   there: [None] where its fixed bytes do not fit. A view of a record that
   holds its window's end ends where [vw]'s window does, or the region
   around the record. *)
let held vw (s : sub) ~pos ~room ~some =
  let sr = R.record_of_sub vw.all s in
  let at = add vw.off pos in
  let stop = if R.carries_stop vw.all sr then [ add at room ] else [] in
  let view =
    Ir.Make (module_of vw.all s ^ ".t", [ Ir.Var vw.buf; at ] @ stop)
  in
  if sr.fixed = 0 then some view
  else Ir.If (lt room (int sr.fixed), none, some view)

(* [sub_<name>], the accessor of the view of the record [s] a field holds,
   [None] where it is absent. *)
let held_view ~(target : Target.t) all (r : R.record) ~name (s : sub) =
  let md = module_of all s in
  placing ~target all r
    ~ret:(Option (Named (md ^ ".t")))
    ~attrs:[ Inline_always ]
    ~doc:
      (if target.rustdoc then
         Fmt.str
           "The check of the record the field `%s` holds, in its module: it \
            passes iff the record is present and its fixed bytes lie in the \
            buffer."
           name
       else
         Fmt.str
           "[%s v] is the view of the record the field [%s] of the record [v] \
            holds, [None] where it is absent."
           (R.sub_name name) name)
    ~absent:none (R.sub_name name)
    (fun vw ->
      place vw (Sub s.var) ~absent:none ~accept:(fun wk p ->
          held vw s
            ~pos:(pos_int target (W.position wk p))
            ~room:(pos_int target (W.room wk p))
            ~some))

(* [<name>], the accessor of the record [s] a field holds, copied: its
   module's [of_view] of the view [sub_<name>] answers. *)
let held_record ~(target : Target.t) all ~name (s : sub) =
  let md = module_of all s in
  let v = Ir.var "v" (Named "t") and x = Ir.var "s" (Named (md ^ ".t")) in
  Ir.Fn
    {
      name;
      params = [ (Pos, v) ];
      requires = [];
      ret = Option (Named (md ^ ".record"));
      attrs = [ Method ];
      body =
        Match
          ( Call (R.sub_name name, [ (Pos, Var v) ]),
            [
              ("Some", [ x ], Call (md ^ ".of_view", [ (Pos, Var x) ]));
              ("None", [], none);
            ] );
      doc =
        Some
          (if target.rustdoc then
             Fmt.str
               "The record the field `%s` holds, decoded from the view \
                [`Self::%s`] answers: `None` where it is absent, or where \
                bytes written in its buffer since the check move a part of it \
                out of the buffer."
               name (R.sub_name name)
           else
             Fmt.str
               "[%s v] is the record the field [%s] of the record [v] holds, \
                copied from the view {!val-%s} answers: [None] where it is \
                absent, or where bytes written in its buffer since the check \
                move a part of it out of the buffer."
               name name (R.sub_name name));
    }

(* {1 Bytes} *)

(* What an accessor of bytes answers: a slice of the buffer, a copy of the
   bytes, or the integer they hold, and the value where they are absent. *)
type bytes_kind = Copy | Slice | Uint of T.endian

let bytes_ty (t : Target.t) = function
  | Uint _ -> Ir.Carrier U63
  | _ when t.slices -> Slice
  | Copy -> String
  | Slice -> Slice

let bytes_absent (t : Target.t) = function
  | Uint _ -> Ir.Wrap (U63, int 0)
  | _ when t.slices -> Make ("[]", [])
  | Copy -> Str ""
  | Slice -> Extern "Bytesrw.Bytes.Slice.eod"

(* The low 63 bits of the integer the [n] bytes of [g] hold in the byte
   order [e], as the codec reads it: a loop over the bytes where windows are
   slices. *)
let uint_of (t : Target.t) (e : T.endian) g n : Ir.t =
  if not t.slices then
    Rt
      ( (match e with Big -> "UInt63.be" | Little -> "UInt63.le"),
        [ (Pos, Var g); (Lab "size", n) ] )
  else
    let acc = Ir.var "acc" (Rep Int) and i = Ir.var "i" (Rep Int) in
    let b = Ir.var "b" Window in
    let at =
      match e with Big -> Ir.Var i | Little -> sub (sub n (int 1)) (Var i)
    in
    let byte : Ir.t =
      Within
        {
          win = b;
          of_ = Var g;
          at;
          known = 1;
          in_ =
            Load
              {
                win = b;
                at = 0;
                width = W8;
                endian = Big;
                sign = Unsigned;
                into = Int;
              };
        }
    in
    Mut
      ( acc,
        int 0,
        Mut
          ( i,
            int 0,
            Seq
              [
                While
                  ( lt (Var i) n,
                    Seq
                      [
                        Set
                          ( acc,
                            Op (Int, Or, Op (Int, Shl, Var acc, int 8), byte) );
                        Set (i, add (Var i) (int 1));
                      ] );
                (* Its low 63 bits, as the codec's [UInt63]. *)
                Wrap
                  ( U63,
                    Conv
                      { from = Int; into = U64; sign = Unsigned; e = Var acc }
                  );
              ] ) )

(* The value of the [n] bytes of the window [g], at [pos] of [vw]'s. *)
let bytes_value vw kind ~pos g n : Ir.t =
  match kind with
  | Uint e -> uint_of vw.target e g n
  | _ when vw.target.slices -> Var g
  | Copy -> Rt ("Unchecked.sub_string", [ (Pos, Var g); (Pos, n) ])
  | Slice ->
      Apply
        ( Extern "Bytesrw.Bytes.Slice.make_or_eod",
          [
            (Pos, Var vw.buf); (Lab "first", add vw.off pos); (Lab "length", n);
          ] )

(* The bytes of a field that takes the rest of its window from [pos],
   [room] of them, as the codec reads them again: [absent] where one that
   must be zero is not, where none is, or where one breaks the condition on
   each. *)
let tail vw wk kind ~pos ~room ~absent ~value =
  let t = vw.target in
  let g = Ir.var "t" Window in
  let n = Ir.var "n" (Rep Int) in
  let each byte cond ~ok =
    W.each_byte wk g byte cond ~n:(to_pos t room) ~ok ~bad:absent
  in
  let body : Ir.t =
    match kind with
    | All -> value g room
    | Zeros ->
        If
          ( Rt ("Unchecked.zeros", [ (Pos, Var g); (Pos, room) ]),
            value g room,
            absent )
    | Nul ->
        (* The bytes before the first zero byte, which ends the field. *)
        let s = Ir.var "s" Window in
        let len = sub (Var n) (int 1) in
        Let
          ( n,
            Rt ("Unchecked.nul_end", [ (Pos, Var g); (Pos, room) ]),
            Guard
              {
                win = s;
                of_ = Var g;
                at = int 0;
                len;
                fails = lt (Var n) (int 1);
                rest = None;
                ok = value s len;
                fail = absent;
              } )
    | Each (byte, cond) -> each byte cond ~ok:(value g room)
  in
  Ir.Guard
    {
      win = g;
      of_ = Var vw.w;
      at = pos;
      len = room;
      fails = Or (lt room (int 0), lt (sub (Var vw.limit) room) pos);
      rest = None;
      ok = body;
      fail = absent;
    }

(* The value of the bytes [at] places from [p] of the walk [wk]. *)
let placed_bytes vw wk p ~absent ~value (at : R.bytes_at) =
  let t = vw.target in
  let pos = pos_int t (W.position wk p) in
  match at with
  | Fixed f ->
      let pos = add pos (int f.offset) in
      let n = int (width_bytes f.store) in
      bytes_at vw ~pos ~n ~absent (fun g -> value ~pos g n)
  | Sized (Span size) ->
      let n = W.conv ~from:(W.values_rep wk) ~into:Int (W.term wk size) in
      bytes_at vw ~pos ~n ~absent (fun g -> value ~pos g n)
  | Sized _ -> invalid_arg "Lower_views.placed_bytes: not a span"

let bytes_kind ~slice ~uint =
  match uint with Some e -> Uint e | None -> if slice then Slice else Copy

(* The doc of the accessor [name] of a field of bytes, with the value it
   reads where the field is absent, which [bytes_absent] gives, or [None]
   for an optional field. *)
let bytes_doc (target : Target.t) ~name ~optional kind =
  if target.rustdoc then
    let what =
      match kind with
      | Uint _ ->
          Fmt.str "The unsigned integer the bytes of the field `%s` hold" name
      | Copy | Slice ->
          Fmt.str "The bytes of the field `%s`, from the buffer" name
    in
    if optional then what ^ ", `None` where the field is absent."
    else what ^ "."
  else
    let what =
      match kind with
      | Uint _ ->
          Fmt.str
            "[%s v] is the unsigned integer the bytes of the field [%s] of the \
             record [v] hold"
            name name
      | Copy | Slice ->
          Fmt.str "[%s v] is the bytes of the field [%s] of the record [v]" name
            name
    in
    let absent =
      match kind with
      | _ when optional -> "[None]"
      | Uint _ -> "[0]"
      | Copy -> "[\"\"]"
      | Slice -> "{!Bytesrw.Bytes.Slice.eod}"
    in
    if optional then
      Fmt.str
        "%s, or %s where it is absent or where bytes written in its buffer \
         since the check turn it off or move them out of the buffer."
        what absent
    else
      Fmt.str
        "%s, or %s where bytes written in its buffer since the check move them \
         out of the buffer."
        what absent

(* The accessor of a field of bytes. *)
let bytes ~target all (r : R.record) ~name ~at ~slice ~uint ~presence =
  let kind = bytes_kind ~slice ~uint in
  let ty : Ir.ty =
    match (kind, (at : R.bytes_at)) with
    | (Copy | Slice), Fixed f ->
        Fixed (width_bytes f.store, bytes_ty target kind)
    | _ -> bytes_ty target kind
  in
  let a = answer presence ty ~absent:(bytes_absent target kind) in
  let absent = a.absent in
  let value vw ~pos g n = a.value (bytes_value vw kind ~pos g n) in
  placing ~target all r ~ret:a.ret ~attrs:[ Inline ]
    ~doc:(bytes_doc target ~name ~optional:(Option.is_some presence) kind)
    ~absent name
    (fun vw ->
      match (at : R.bytes_at) with
      | Fixed f ->
          place vw (Field f.id) ~absent ~accept:(fun wk p ->
              placed_bytes vw wk p ~absent ~value:(value vw)
                (Fixed { f with offset = 0 }))
      | Sized (Tail (k, _) as node) ->
          place vw (Node node) ~absent ~accept:(fun wk p ->
              tail vw wk k
                ~pos:(pos_int target (W.position wk p))
                ~room:(pos_int target (W.room wk p))
                ~absent
                ~value:(value vw ~pos:(pos_int target (W.position wk p))))
      | Sized node ->
          place vw (Node node) ~absent ~accept:(fun wk p ->
              let pos = pos_int target (W.position wk p) in
              let n =
                W.conv ~from:(W.values_rep wk) ~into:Int
                  (Option.get (W.placed wk))
              in
              bytes_at vw ~pos ~n ~absent (fun g -> value vw ~pos g n)))

(* {1 Elements} *)

(* The type of an element of [e], and its value at [at] of [vw]'s window:
   in OCaml from the window [ew] of its bytes there; where windows are
   slices, from the slice [chunk] of them, which a view or bytes borrow. An
   element under a map is what the map decodes, placed at its offset in the
   buffer as the codec places it. *)
let element (t : Target.t) ~maps all (e : elems) ~slice =
  let kind = if slice then Slice else Copy in
  match (e.elem, e.body) with
  | Some s, _ ->
      let md = module_of all s in
      let stop = R.carries_stop all (R.record_of_sub all s) in
      let value vw ~at ~chunk _ =
        let buf, at =
          if t.slices then (Ir.Var chunk, int 0) else (Var vw.buf, add vw.off at)
        in
        Ir.Make
          ( md ^ ".t",
            [ buf; at ] @ if stop then [ add at (int e.stride) ] else [] )
      in
      (Ir.Named (md ^ ".t"), value)
  | None, Prefix ([ { store = Bytes n; _ } ], _) :: _ ->
      ( Ir.Fixed (n, bytes_ty t kind),
        fun vw ~at ~chunk ew ->
          if t.slices then Ir.Var chunk
          else bytes_value vw kind ~pos:at ew (int n) )
  | None, Prefix ([ f ], _) :: _ when Option.is_some f.map ->
      ( value_ty t ~maps f,
        fun vw ~at ~chunk:_ ew ->
          Ir.Apply
            ( Get (map_of f, "dec"),
              [ (Lab "at", add vw.off at); (Pos, map_raw ~target:t ew f) ] ) )
  | None, Prefix ([ f ], _) :: _ ->
      (carrier t f, fun _ ~at:_ ~chunk:_ ew -> typed t f (raw ew f))
  | None, _ -> fail "an element of more than one field"

(* The list of [elem i] for the [n / stride] elements, built from the last
   down so that no list is reversed. *)
let backwards ~ty ~n ~stride elem : Ir.t =
  let acc = Ir.var "acc" (List ty) and i = Ir.var "i" (Rep Int) in
  Mut
    ( acc,
      Make ("[]", []),
      Mut
        ( i,
          sub (Op (Int, Div, n, stride)) (int 1),
          Seq
            [
              While
                ( Cmp (Int, Signed, Ge, Var i, int 0),
                  Seq
                    [
                      Set (acc, Make ("::", [ elem i; Var acc ]));
                      Set (i, sub (Var i) (int 1));
                    ] );
              Var acc;
            ] ) )

(* The doc of the accessor [name] of an array or a repeat of [e]. *)
let elements_doc (target : Target.t) ~name ~optional (e : elems) =
  let through =
    match e.body with
    | Prefix ([ { map = Some path; _ } ], _) :: _ ->
        ", each read through " ^ Doc.code target path
    | _ -> ""
  in
  match (target.rustdoc, optional) with
  | true, false -> "The elements of the field, in wire order."
  | true, true ->
      "The elements of the field, in wire order, `None` where it is absent."
  | false, false ->
      Fmt.str
        "[%s v] is the elements of the field [%s] of the record [v]%s, as many \
         as lie in its buffer."
        name name through
  | false, true ->
      Fmt.str
        "[%s v] is the elements of the field [%s] of the record [v]%s, as many \
         as lie in its buffer, [None] where it is absent."
        name name through

(* The accessor of an array or a repeat: the list of its elements, as
   [View.get] answers it. Its bytes are found again, a size not negative
   and an end in the buffer, so the bytes written after the check read as
   some elements of the buffer, never past it. In OCaml the list is built
   from the last element down; in Rust it is the [Vec] of the elements of
   the slice of their bytes. *)
let elements ~target ~maps all (r : R.record) ~name ~slice ~presence (e : elems)
    node =
  let ty, value = element target ~maps all e ~slice in
  let a = answer presence (List ty) ~absent:(Ir.Make ("[]", [])) in
  let absent = a.absent in
  let stride = int e.stride in
  let each vw ~pos ~n =
    let ew = Ir.var "e" Window in
    let within ~of_ ~at ~chunk =
      Ir.Within
        {
          win = ew;
          of_ = Var of_;
          at;
          known = e.stride;
          in_ = value vw ~at ~chunk ew;
        }
    in
    if target.slices then
      let f = Ir.var "f" Window in
      bytes_at vw ~pos ~n ~absent (fun s ->
          a.value
            (Each
               {
                 vars = [ f ];
                 over = Chunks (s, stride);
                 body = within ~of_:f ~at:(int 0) ~chunk:f;
                 collect = true;
               }))
    else
      a.value
        (backwards ~ty ~n ~stride (fun i ->
             let at = add pos (Op (Int, Mul, Var i, stride)) in
             within ~of_:vw.w ~at ~chunk:ew))
  in
  placing ~target all r ~ret:a.ret ~attrs:[ Inline ]
    ~doc:(elements_doc target ~name ~optional:(Option.is_some presence) e)
    ~absent name
    (fun vw ->
      place vw (Node node) ~absent ~accept:(fun wk p ->
          let pos = pos_int target (W.position wk p) in
          let n =
            W.conv ~from:(W.values_rep wk) ~into:Int (Option.get (W.placed wk))
          in
          each vw ~pos ~n))

(* {1 Cases} *)

let case_types ~(target : Target.t) ~maps all (sw : switch) which
    ((a : arm), (body : R.body)) =
  let tag =
    match a.tag with None -> [ value_ty target ~maps sw.tag ] | Some _ -> []
  in
  let bytes slice =
    if target.slices then Ir.Slice else if slice then Ir.Slice else String
  in
  let body =
    match body with
    | Nothing -> []
    | Value f -> [ value_ty target ~maps f ]
    | Held s -> (
        let md = module_of all s in
        match which with
        | `View -> [ Ir.Named (md ^ ".t") ]
        | `Value -> [ Named (md ^ ".record") ])
    | Span_bytes { at = Sized _; slice } -> [ bytes slice ]
    | Span_bytes { at = Fixed f; slice } ->
        (* Bytes of a literal size are an array in Rust: borrowed in the
           view, a copy in the value of a [byte_array]. *)
        let k =
          match which with
          | `Value when target.slices && not slice -> Ir.String
          | _ -> bytes slice
        in
        [ Ir.Fixed (width_bytes f.store, k) ]
  in
  (a.ctor, tag @ body)

let choice_types ~target ~maps ~values all = function
  | R.Choice { module_name = md; switch = sw; arms; _ } ->
      let record =
        Ir.Variant
          {
            name = "record";
            cases = List.map (case_types ~target ~maps all sw `Value) arms;
            doc = "The case of the field, with the value of its body.";
          }
      in
      let t =
        Ir.Variant
          {
            name = "t";
            cases = List.map (case_types ~target ~maps all sw `View) arms;
            doc =
              "The case of the field its tag selects, with the view of its \
               body.";
          }
      in
      [ Ir.Sub (md, (if values then [ record ] else []) @ [ t ]) ]
  | _ -> []

(* The view of the case [a] at [p] of the walk [wk], its tag [tag]. A body
   under a map is what the map decodes, placed at its offset in the buffer. *)
let case_view vw wk p ~md ~tag ((a : arm), (body : R.body)) =
  let t = vw.target in
  let ctor = md ^ ".t." ^ a.ctor in
  let tags = match a.tag with None -> [ tag ] | Some _ -> [] in
  let make xs = some (Ir.Make (ctor, tags @ xs)) in
  match body with
  | Nothing -> make []
  | Value f ->
      W.guard wk p
        (f.offset + width_bytes f.store)
        (fun _ g d ->
          let f' = { f with offset = d + f.offset } in
          match f.map with
          | None -> make [ typed t f (raw g f') ]
          | Some _ ->
              let at =
                add vw.off (add (pos_int t (W.position wk p)) (int f.offset))
              in
              make
                [
                  Ir.Apply
                    ( Get (map_of f, "dec"),
                      [ (Lab "at", at); (Pos, map_raw ~target:t g f') ] );
                ])
  | Held s ->
      held vw s
        ~pos:(pos_int t (W.position wk p))
        ~room:(pos_int t (W.room wk p))
        ~some:(fun v -> make [ v ])
  | Span_bytes { at; slice } -> (
      let kind = if slice then Slice else Copy in
      let k g n =
        make [ bytes_value vw kind ~pos:(pos_int t (W.position wk p)) g n ]
      in
      let pos = pos_int t (W.position wk p) in
      let fixed n pos = bytes_at vw ~pos ~n ~absent:none (fun g -> k g n) in
      match at with
      | Fixed f -> fixed (int (width_bytes f.store)) (add pos (int f.offset))
      | Sized (Span size) ->
          let n = W.conv ~from:(W.values_rep wk) ~into:Int (W.term wk size) in
          fixed n pos
      | Sized _ -> invalid_arg "Lower_views.case_view: not a span")

(* The tag [on] of [sw] a default case carries, its cases at [p] of the walk
   [wk]. Under a map it is what the map decodes, placed at the tag's offset
   for a casetype, which reads its tag just before its cases, and at the
   record's for a union, whose tag is an expression. *)
let case_tag vw wk p (sw : switch) on =
  let t = vw.target in
  let vr = W.values_rep wk in
  match sw.tag.map with
  | None when is_word sw.tag.store ->
      typed t sw.tag
        (W.conv ~from:(W.word_rep wk) ~into:(rep sw.tag) (W.word wk sw.on))
  | None -> typed t sw.tag (W.conv ~from:vr ~into:(rep sw.tag) on)
  | Some _ ->
      let at =
        if sw.own then
          add vw.off
            (sub (pos_int t (W.position wk p)) (int (width_bytes sw.tag.store)))
        else vw.off
      in
      map_dec ~target:t sw.tag ~at (W.conv ~from:vr ~into:Int on)

(* The accessor of a casetype or a union: the walk to its first case's gate,
   where each case's body starts, then the tag tested against each case in
   the order of their gates, as the check selects one. *)
let choice ~target all (r : R.record) ~name ~md (sw : switch) arms =
  let first, _ = List.hd arms in
  placing ~target all r
    ~ret:(Option (Named (md ^ ".t")))
    ~attrs:[ Inline ]
    ~doc:
      (if target.rustdoc then
         "The case of the field its tag selects, with the view of its body: \
          `Some` of a variant of the module's `View`."
       else
         Fmt.str
           "[%s v] is the case of the field [%s] of the record [v] its tag \
            selects, with the view of its body, [None] where bytes of its \
            buffer written since the check select no case or move the body out \
            of the buffer."
           name name)
    ~absent:none name
    (fun vw ->
      place vw (Case first.presence.id) ~absent:none ~accept:(fun wk p ->
          let vr = W.values_rep wk in
          let on = W.term wk sw.on in
          let tag = case_tag vw wk p sw on in
          let case = case_view vw wk p ~md ~tag in
          (* A tag of 8 bytes is compared on its 64 bits, which [on] does
             not hold. *)
          let is_tag k =
            if is_word sw.tag.store then W.test wk (is_tag sw.on k)
            else Ir.Cmp (vr, Signed, Eq, on, Ir.Int (vr, k))
          in
          let rec go = function
            | [] -> none
            | [ ((({ tag = None; _ } : arm), _) as arm) ] -> case arm
            | (((a : arm), _) as arm) :: rest ->
                Ir.If (is_tag (Option.get a.tag), case arm, go rest)
          in
          go arms))

(* {1 The end of a record} *)

(* [end_at buf at limit], where the record at [at] in [buf] ends, its bytes
   ending at [limit] at most, or a negative position: the placing walk of
   its end, which another record's accessor calls to place what follows it.
   The walk tests its reads against [limit], which only its caller bounds:
   its window is guarded in [buf] on every target, as a slice is. *)
let end_at ~(target : Target.t) all (r : R.record) =
  if r.plan.inputs <> [] then fail "the end of a record with parameters";
  let buf = Ir.var "buf" Window and at = Ir.var "at" (Rep Int) in
  let stop = Ir.var "limit" (Rep Int) and w = Ir.var "w" Window in
  let len = Ir.var "len" (Rep Int) in
  let vw = { target; all; r; v = Var at; buf; off = Var at; limit = len; w } in
  let missing = int (-1) in
  let walk =
    W.run target r.plan (W.Place End) ~subs:r.subs ~ends:(ends vw) ~win:w
      ~limit:(to_pos target (Var len)) ~known:0
      ~fail:(fun _ _ -> missing)
      ~accept:(fun wk p -> add (Var at) (pos_int target (W.position wk p)))
  in
  Ir.Fn
    {
      name = "end_at";
      params = [ (Pos, buf); (Pos, at); (Pos, stop) ];
      requires = [];
      ret = Rep Int;
      attrs = [ Inline_never; Local buf ];
      body =
        Let
          ( len,
            sub (Var stop) (Var at),
            If
              ( Or (lt (Var at) (int 0), lt (Var len) (int 0)),
                missing,
                Guard
                  {
                    win = w;
                    of_ = Var buf;
                    at = Var at;
                    len = Var len;
                    fails = lt (sub (Length buf) (Var len)) (Var at);
                    rest = None;
                    ok = walk;
                    fail = missing;
                  } ) );
      doc = None;
    }

(* {1 The accessors} *)

(* The accessors of the member [m] of [r], placed again: one, but for a
   field that holds a record, whose view and copy are two. *)
let accessors ~target ~maps all (r : R.record) (m : R.member) =
  match m with
  | Scalar { name; field; presence } ->
      [ placed ~target ~maps all r ~name ~presence field ]
  | Result { name; field } -> [ result ~target all r ~name field ]
  | Sub { name; sub; _ } ->
      [ held_view ~target all r ~name sub; held_record ~target all ~name sub ]
  | Bytes { name; at; slice; uint; presence; _ } ->
      [ bytes ~target all r ~name ~at ~slice ~uint ~presence ]
  | Elements { name; node = Elems e as node; slice; presence; _ } ->
      [ elements ~target ~maps all r ~name ~slice ~presence e node ]
  | Elements { name; _ } -> fail "the accessor %s of no elements" name
  | Choice { name; module_name = md; switch = sw; arms } ->
      [ choice ~target all r ~name ~md sw arms ]
