(* The records of a module as code: the record a codec of constant size
   decodes to and its printer, the views and their accessors and setters,
   the submodule of each record a field holds, and the writers of a record of
   constant size. Each load and store lies in a window that a [Within] or a
   guard bounds, so [Ir.wf] holds of every member.

   The decisions are those of the OCaml generator they replace: the carriers
   and loads of [View_module] and [Access], the stores, merged words and
   first errors of [Record_module]'s [write], and the docs of [Interface]. *)

open Wire.Private
open Layout
module T = Types
open Plan
open Lower_fields

(* The accessor of [f], at a constant offset inside the [known] bytes of the
   view: one load. *)
let accessor ~target ~maps ~known ~name (f : field) =
  let value ~view:_ ~off w =
    match f.map with
    | None -> typed target f (raw w f)
    | Some _ ->
        Ir.Apply
          ( Get (map_of f, "dec"),
            [ (Lab "at", plus off f.offset); (Pos, map_raw ~target w f) ] )
  in
  of_view ~known ~ret:(value_ty target ~maps f)
    ~attrs:(Inline_always :: (if boxed f then [] else [ Ir.Zero_alloc ]))
    ~doc:(Fmt.str "[%s v] is the field [%s] of the record [v]." name name)
    name value

let fits = function 1 -> "1 bit" | n -> Fmt.str "%d bits" n

(* The stores of the plain value [x] of [f] at [at] in [w], the bits of a
   bitfield into its word, which keeps its other bits. *)
let store_field ?(target = Target.ocaml) w ~at (f : field) (x : Ir.t) : Ir.t =
  match f.store with
  | Int { width; endian; _ } when width < 32 ->
      let x = if f.bit then x else Op (Int, And, x, int (mask width)) in
      store w at (width / 8) endian x
  | Int { endian; _ } -> store w at 4 endian x
  | Bits { base; shift; width = bits } ->
      let n = Bitfield.byte_size base and e = bit_endian base in
      let keep = lnot (mask bits lsl shift) in
      let keep = if n = 4 then keep else keep land mask (8 * n) in
      let word = Ir.var "word" (Rep Int) in
      Let
        ( word,
          load ~sign:(if n = 4 then Signed else Unsigned) w at n e,
          store w at n e
            (Op (Int, Or, Op (Int, And, Var word, int keep), shl Int x shift))
        )
  | Num { bytes = 8; endian; _ } -> store w at 8 endian x
  | Num { kind = Float; endian; _ } -> store w at 4 endian x
  | Num { bytes; endian; _ } ->
      Seq
        (List.map
           (fun (k, n, sh) ->
             let v = if sh = 0 then x else Ir.Op (Int, Shr, x, int sh) in
             let v =
               if n = 4 then v else Op (Int, And, v, int (mask (8 * n)))
             in
             store w (at + k) n endian v)
           (uint_chunks ~bytes ~endian))
  | Bytes _ when target.slices ->
      Rt ("put", [ (Pos, Var w); (Pos, int at); (Pos, x) ])
  | Bytes n ->
      let b = Ir.var "b" Window in
      Within
        {
          win = b;
          of_ = Var w;
          at = int at;
          known = n;
          in_ = Rt ("Unchecked.blit_string", [ (Pos, x); (Pos, Var b) ]);
        }

(* The test that [x] does not fit the bits of a bitfield [f] or the bytes of
   its [uint], and the bits it has. *)
let too_wide (f : field) (x : Ir.t) =
  let past bits =
    Some (bits, Ir.Cmp (Int, Signed, Ne, Op (Int, Shr, x, int bits), int 0))
  in
  match f.store with
  | _ when f.bit -> None
  | Bits { width; _ } -> past width
  | Num { kind = Uint; bytes; _ } -> past (8 * bytes)
  | Int _ | Num _ | Bytes _ -> None

(* The codec's error at [at] of the field [f] for the value [x] it does not
   hold, which Rust's writers answer. *)
let out_of_range_error ~at (f : field) x : Ir.t =
  Err { at; field = [ f.name ]; error = Range x }

(* The codec's error for the [size] bytes at [at] that [buf] does not hold:
   [got] the bytes left from [at], none where [at] is negative or past the
   end. *)
let eof_error ?(field = []) ~size buf ~at : Ir.t =
  let outside =
    Ir.Or
      (Cmp (Int, Signed, Lt, at, int 0), Cmp (Int, Signed, Gt, at, Length buf))
  in
  let got = Ir.If (outside, int 0, Op (Int, Sub, Length buf, at)) in
  Err { at; field; error = Eof { expected = int size; got } }

let ok : Ir.t = Make ("Ok", [ Tuple [] ])

(* [set_<name> v x] stores [x] in place; a bitfield's value is tested against
   its width and a [uint]'s against its bytes, as [View.set] does. *)
let setter ~known (name, (f : field)) =
  let x = Ir.var "x" (carrier Target.ocaml f) in
  let sname = "set_" ^ name in
  let body ~view:_ ~off:_ w =
    let stores = store_field w ~at:f.offset f (plain Target.ocaml f (Var x)) in
    match (f.store, too_wide f (Var x)) with
    | Bits _, Some (bits, test) ->
        Ir.If
          ( test,
            Fmt.kstr
              (fun s -> Ir.Invalid_arg s)
              "%s: the value does not fit in %d bits" sname bits,
            stores )
    | Num { bytes; _ }, Some _ ->
        Seq
          [
            Rt ("UInt63.check_encode", [ (Lab "size", int bytes); (Pos, Var x) ]);
            stores;
          ]
    | _ -> stores
  in
  let raises =
    match too_wide f (Var x) with
    | None -> ""
    | Some (bits, _) ->
        Fmt.str " Raises [Invalid_argument] if [x] does not fit in %s."
          (match f.store with
          | Num { bytes = 1; _ } -> "1 byte"
          | Num { bytes; _ } -> Fmt.str "%d bytes" bytes
          | _ -> fits bits)
  in
  of_view ~known
    ~params:[ (Pos, x) ]
    ~ret:Unit ~attrs:[ Ir.Inline ]
    ~doc:
      (Fmt.str
         "[%s v x] writes [x] in place as the field {!val-%s} reads in the \
          record [v]. No constraint, enum, size or presence reads the field, \
          so the record still passes its check.%s"
         sname name raises)
    sname body

(* {1 Writing a record of constant size} *)

(* A store of [size] bytes at [at]: an [int] whose low [size] bytes it
   writes, or the values of a bitfield word's fields with their shifts. *)
type value = Plain of Ir.t | Bits of (Ir.t * int) list
type part = { at : int; size : int; endian : T.endian option; value : value }

(* The stores of a write, in offset order: each integer field and each
   bitfield word. A signed value is masked to its width, so that its sign
   does not reach the bytes beside it when stores merge. *)
let parts (fields : (field * Ir.t) list) =
  let words =
    List.filter_map
      (fun ((f : field), _) ->
        match f.store with
        | Bits { base; _ } -> Some (f.offset, base)
        | _ -> None)
      fields
    |> List.sort_uniq compare
  in
  let word (o, base) =
    let bits =
      List.filter_map
        (fun ((f : field), x) ->
          match f.store with
          | Bits { shift; _ } when f.offset = o -> Some (x, shift)
          | _ -> None)
        fields
    in
    let at = o and value = Bits bits in
    match (base : T.bitfield_base) with
    | U8 -> { at; size = 1; endian = None; value }
    | U16 e -> { at; size = 2; endian = Some e; value }
    | U32 e -> { at; size = 4; endian = Some e; value }
  in
  let int ((f : field), x) =
    let masked w signed =
      Plain (if signed then Ir.Op (Int, And, x, int (mask w)) else x)
    in
    match f.store with
    | Int { width = 8; signed; _ } ->
        Some { at = f.offset; size = 1; endian = None; value = masked 8 signed }
    | Int { width; endian; signed } ->
        Some
          {
            at = f.offset;
            size = width / 8;
            endian = Some endian;
            value = masked width signed;
          }
    | Bits _ | Bytes _ | Num _ -> None
  in
  List.map word words @ List.filter_map int fields
  |> List.sort (fun a b -> compare a.at b.at)

(* The parts from the head of [ps] that fill exactly [n] bytes from its
   first, all in one byte order, and the rest. *)
let take n ps =
  match ps with
  | [] -> None
  | p0 :: _ ->
      let base = p0.at in
      let rec go acc endian next ps =
        if next = base + n then Some (List.rev acc, endian, ps)
        else
          match ps with
          | p :: rest when p.at = next && p.at + p.size <= base + n -> (
              match (endian, p.endian) with
              | Some e, Some e' when e <> e' -> None
              | None, e | e, None -> go (p :: acc) e (next + p.size) rest
              | e, _ -> go (p :: acc) e (next + p.size) rest)
          | _ -> None
      in
      go [] None base ps

(* The position of a part's low bit in the [n]-byte word at [base]. *)
let shift_in (endian : T.endian) ~n base p =
  let r = p.at - base in
  match endian with Big -> (n - r - p.size) * 8 | Little -> r * 8

let int_value = function
  | Plain x -> x
  | Bits bits -> ors Int (List.map (fun (x, s) -> shl Int x s) bits)

(* A word of [n] bytes as the or of its parts, each widened to [rep] first,
   so that no [int] holds more than one field. With [split], each bitfield
   is widened alone, so that its untagging folds into its own shift. *)
let word ~split (rep : Ir.rep) ~n endian base ps =
  let widen x = Ir.Conv { from = Int; into = rep; sign = Unsigned; e = x } in
  ors rep
    (List.concat_map
       (fun p ->
         let sh = shift_in endian ~n base p in
         match p.value with
         | Bits bits when split ->
             List.map (fun (x, s) -> shl rep (widen x) (sh + s)) bits
         | v -> [ shl rep (widen (int_value v)) sh ])
       ps)

(* The stores of [parts], adjacent ones merged into one of 8 bytes, or of 4.
   On OxCaml a word of 4 bytes is built in an [int64_u] and stored from
   there, as the store of a 32-bit word takes it; elsewhere in an [int32]. *)
let stores (target : Target.t) w ps =
  let w32 : Ir.rep = if target.local then target.wide else I32 in
  let merged ~n p ws endian =
    let endian = Option.value endian ~default:T.Big in
    let v =
      if n = 8 then word ~split:false target.wide ~n endian p.at ws
      else word ~split:target.local w32 ~n endian p.at ws
    in
    store w p.at n endian v
  in
  let single p =
    let e = Option.value p.endian ~default:T.Big in
    match p.size with
    | 4 when target.local -> merged ~n:4 p [ p ] p.endian
    | n -> store w p.at n e (int_value p.value)
  in
  let rec go acc = function
    | [] -> List.rev acc
    | p :: _ as ps -> (
        match take 8 ps with
        | Some (ws, endian, rest) -> go (merged ~n:8 p ws endian :: acc) rest
        | None -> (
            match take 4 ps with
            | Some ((_ :: _ :: _ as ws), endian, rest) ->
                go (merged ~n:4 p ws endian :: acc) rest
            | _ -> go (single p :: acc) (List.tl ps)))
  in
  go [] ps

(* The bits of a plain value that put it out of its field's range, for a
   value its carrier does not hold in range: a bitfield's, a [uint]'s, and
   one a map gives. Or-ing the values of one width before masking makes one
   test that finds any. *)
let out_of_range ((f : field), x) =
  match (f.map, f.store) with
  | None, _ when f.bit -> None
  | None, Int _ -> None
  | None, Num { kind = Uint; bytes; _ } ->
      Some (`Other (Ir.Op (Int, Shr, x, int (8 * bytes))))
  | None, Bytes n -> (
      match x with
      | Ir.Var v -> Some (`Other (Ir.Op (Int, Xor, Length v, int n)))
      | _ -> None)
  | None, Num _ -> None
  | _, Bits { width; _ } -> Some (`Shift (width, x))
  | Some _, Int { width; signed = false; _ } when width < 32 ->
      Some (`Shift (width, x))
  | Some _, Int { width; signed = true; _ } when width < 32 ->
      Some (`Shift (width, plus x (1 lsl (width - 1))))
  | Some _, (Int _ | Num _ | Bytes _) -> None

(* The test that the value [x] of [f], an enum, is none of its cases. *)
let not_a_case ((f : field), x) =
  match f.enum with
  | None -> None
  | Some (_, valid) ->
      let r = rep f in
      let case v = Ir.Cmp (r, Signed, Eq, x, Int (r, Int64.of_int v)) in
      let cases =
        match List.map case valid with
        | [] -> Ir.Bool false
        | c :: cs -> List.fold_left (fun a b -> Ir.Or (a, b)) c cs
      in
      Some (Ir.Not cases)

let list xs : Ir.t =
  List.fold_right (fun x l -> Ir.Make ("::", [ int x; l ])) xs (Make ("[]", []))

let out_of_range_test bad : Ir.t option =
  let widths =
    List.sort_uniq compare
      (List.filter_map
         (function `Shift (w, _) -> Some w | `Other _ -> None)
         bad)
  in
  let terms =
    List.map
      (fun w ->
        let xs =
          List.filter_map
            (function `Shift (w', x) when w' = w -> Some x | _ -> None)
            bad
        in
        Ir.Op (Int, And, ors Int xs, int (lnot (mask w))))
      widths
    @ List.filter_map (function `Other e -> Some e | `Shift _ -> None) bad
  in
  match terms with
  | [] -> None
  | ts -> Some (Cmp (Int, Signed, Ne, ors Int ts, int 0))

(* [off lor (length - size) lor (length - size - off) < 0]: the one test
   that the [size] bytes at [off] do not lie in a buffer of [length] bytes. *)
let frame_fails ~length ~off ~size : Ir.t =
  let room = Ir.Op (Int, Sub, length, int size) in
  Cmp
    ( Int,
      Signed,
      Lt,
      Op (Int, Or, Op (Int, Or, off, room), Op (Int, Sub, room, off)),
      int 0 )

(* The raises of an OCaml write, each in a function of its own that the
   write calls out of line, so that the write allocates nothing: the record
   past the end of its buffer, and the record that fails its own checks. *)
let cold name body =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  Ir.Fn
    {
      name;
      params = [ (Pos, buf); (Pos, off) ];
      requires = [];
      ret = Unit;
      attrs = [ Inline_never; Zero_alloc_assume_error; Local buf ];
      body = body buf (Ir.Var off);
      doc = None;
    }

let too_short_fn ~codec ~size =
  cold "too_short" (fun buf off ->
      Rt
        ( "Errors.encode_too_short",
          [
            (Lab "name", Str codec);
            (Lab "size", int size);
            (Lab "len", Length buf);
            (Pos, off);
          ] ))

let rejected_fn ~codec =
  cold "rejected" (fun buf off ->
      let error = Ir.Call ("refused", [ (Pos, Var buf); (Pos, off) ]) in
      Rt ("Errors.encode_rejected", [ (Lab "name", Str codec); (Pos, error) ]))

let too_short buf off : Ir.t = Call ("too_short", [ (Pos, Var buf); (Pos, off) ])

let no_error ~codec : Ir.t =
  Invalid_arg (codec ^ ": the generated code found no error to report")

let carrier_module : Ir.carrier -> string = function
  | U8 -> "UInt8"
  | U16 -> "UInt16"
  | S8 -> "SInt8"
  | S16 -> "SInt16"
  | c ->
      fail "a carrier %s"
        (match c with U32 -> "UInt32" | _ -> "of no 16 bits")

let fn ?(attrs = []) ?doc name params ret body =
  Ir.Fn { name; params; requires = []; ret; attrs; body; doc }

(* Rust's [set_<name> buf at x]: a view holds its bytes shared, so the
   setter takes the buffer and the record's offset, and answers the codec's
   error for a value the field does not hold, then for a record past the
   end of [buf]. *)
let setter_rs (name, (f : field)) =
  let t = Target.rust in
  let buf = Ir.var "buf" Window and at = Ir.var "at" (Rep Int) in
  let x = Ir.var "x" (carrier t f) and k = Ir.var "k" (Rep Int) in
  let w = Ir.var "w" Window and n = width_bytes f.store in
  let length = Ir.var "length" (Rep Int) in
  let guard : Ir.t =
    Let
      ( length,
        Length buf,
        Guard
          {
            win = w;
            of_ = Var buf;
            at = Var k;
            len = int n;
            fails = frame_fails ~length:(Var length) ~off:(Var k) ~size:n;
            rest = None;
            ok = Seq [ store_field ~target:t w ~at:0 f (plain t f (Var x)); ok ];
            fail = Fail (eof_error ~field:[ f.name ] ~size:n buf ~at:(Var k));
          } )
  in
  (* A negative [at] is the end of input, though the field's own offset
     may land in [buf]. *)
  let guard : Ir.t =
    If
      ( Cmp (Int, Signed, Lt, Var at, int 0),
        Fail (eof_error ~field:[ f.name ] ~size:n buf ~at:(Var at)),
        guard )
  in
  let body =
    match too_wide f (plain t f (Var x)) with
    | None -> guard
    | Some (_, test) ->
        If
          ( test,
            Fail (out_of_range_error ~at:(Var k) f (plain t f (Var x))),
            guard )
  in
  fn
    ~doc:
      (Fmt.str
         "Writes [x] in place as the accessor [%s] reads it in the record at \
          [at]. No check reads the field, so the record still passes its \
          check. Answers the codec's error for a value the field cannot hold, \
          and for a record past the end of [buf]: a negative [at] is the end \
          of input."
         name)
    ~attrs:[ Ir.Inline ] ("set_" ^ name)
    [ (Pos, buf); (Pos, at); (Pos, x) ]
    (Result (Unit, Err))
    (Let (k, plus (Var at) f.offset, body))

(* The accessors and setters of the views of [r]. *)
let view_members ~target ~maps all (r : Records.record) =
  let one (m : Records.member) =
    match m with
    | Scalar { name; field } when Records.direct r field ->
        accessor ~target ~maps ~known:r.fixed ~name field
    | m -> Lower_views.accessor ~target all r m
  in
  let setter =
    if target.Target.slices then setter_rs else setter ~known:r.fixed
  in
  List.map one r.members @ List.map setter (Records.settable r)

(* What [first_error] raises for the value [x] of [f], after the frame: its
   bitfield's width, its [uint]'s bytes, then its enum's cases. *)
let field_checks ((f : field), (x : Ir.var)) =
  let store =
    match f.store with
    | Bits { width; _ } ->
        [
          Ir.Rt
            ("Errors.check_unsigned", [ (Lab "bits", int width); (Pos, Var x) ]);
        ]
    | Num { kind = Uint; bytes; _ } ->
        let v = Ir.Rt ("UInt63.of_int", [ (Pos, Var x) ]) in
        [ Ir.Rt ("UInt63.check_encode", [ (Lab "size", int bytes); (Pos, v) ]) ]
    | Bytes n ->
        [
          Ir.Rt
            ("Errors.check_length", [ (Lab "expected", int n); (Pos, Var x) ]);
        ]
    | Int _ | Num _ -> []
  in
  let enum =
    match f.enum with
    | None -> []
    | Some (name, valid) ->
        let check =
          if rep f = I64 then "Errors.check_enum64" else "Errors.check_enum"
        in
        [
          Ir.Rt
            ( check,
              [
                (Lab "name", Str name); (Lab "valid", list valid); (Pos, Var x);
              ] );
        ]
  in
  store @ enum

(* The conversion of the value a map gives [f] to its carrier, which raises
   where the carrier does not hold it. *)
let conversion ((f : field), (x : Ir.var)) =
  match (f.map, carrier Target.ocaml f) with
  | Some _, Carrier ((U8 | U16 | S8 | S16) as c) ->
      let v = Ir.Rt (carrier_module c ^ ".v", [ (Pos, Var x) ]) in
      Some (fun body -> Ir.Let (Ir.var "typed" (Carrier c), v, body))
  | _ -> None

(* [first_error] raises what the codec raises for these values: a value a
   map gives that its carrier does not hold, in field order; then the
   frame; then each field's own checks, in field order. *)
let first_error (target : Target.t) ~codec ~size (xs : (field * Ir.var) list) =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let ps = List.map (fun (f, (x : Ir.var)) -> (f, Ir.var x.name x.ty)) xs in
  let params =
    (Ir.Pos, buf) :: (Pos, off) :: List.map (fun (_, x) -> (Ir.Pos, x)) ps
  in
  let attrs = [ Ir.Inline_never; Ir.Zero_alloc_assume_error ] in
  if target.slices then
    (* Rust answers the error: the frame's, then each value's in field
       order. *)
    let value ((f : field), (x : Ir.var)) rest =
      match (f.store, too_wide f (Var x)) with
      | Bytes n, _ ->
          Ir.If
            ( Cmp (Int, Signed, Ne, Length x, int n),
              Err
                {
                  at = plus (Var off) f.offset;
                  field = [ f.name ];
                  error = Constraint (Field, None);
                },
              rest )
      | _, None -> rest
      | _, Some (_, test) ->
          Ir.If
            ( test,
              out_of_range_error ~at:(plus (Var off) f.offset) f (Var x),
              rest )
    in
    fn ~attrs "first_error" params Err
      (If
         ( frame_fails ~length:(Length buf) ~off:(Var off) ~size,
           eof_error ~size buf ~at:(Var off),
           List.fold_right value ps (no_error ~codec) ))
  else
    let frame =
      Ir.If
        ( frame_fails ~length:(Length buf) ~off:(Var off) ~size,
          too_short buf (Var off),
          Seq [] )
    in
    let body =
      Ir.Seq ((frame :: List.concat_map field_checks ps) @ [ no_error ~codec ])
    in
    let body =
      List.fold_right (fun c b -> c b) (List.filter_map conversion ps) body
    in
    fn ~attrs "first_error" params Unit body

(* The plain value of each argument of [write]: a map's [enc], or the
   carrier's [int]; a 32-bit map gives an [int32]. *)
let plains ~target ~maps fields =
  List.map
    (fun (f : field) ->
      let a = Ir.var f.label (value_ty target ~maps f) in
      let ty : Ir.ty =
        match (f.map, f.store) with
        | Some _, Int { width = 32; _ } -> Rep I32
        | None, Bytes _ -> carrier target f
        | _ -> Rep (rep f)
      in
      let v : Ir.t =
        match f.map with
        | Some _ -> map_enc ~target f (Var a)
        | None -> plain target f (Var a)
      in
      (f, a, Ir.var f.id ty, v))
    fields

let has_checks (plan : Plan.t) =
  List.exists (fun (f : field) -> f.checks <> []) (fields_of plan.nodes)
  || List.exists (function Test _ -> true | _ -> false) plan.nodes

(* A record with checks is checked once written, and a record that fails
   them raises [encode_rejected] of the codec's error. *)
let written (target : Target.t) ~buf ~off =
  let fails =
    Ir.Call
      ("check'", [ (Pos, Var buf); (Pos, Length buf); (Lab "off", Var off) ])
  in
  let args = [ (Ir.Pos, Ir.Var buf); (Pos, Var off) ] in
  Ir.If
    ( Cmp (Int, Signed, Lt, fails, int 0),
      (if target.slices then Fail (Call ("refused", args))
       else Call ("rejected", args)),
      Seq [] )

(* What a write answers where the record does not fit: OCaml raises, Rust
   leaves with the codec's error. *)
let does_not_fit (target : Target.t) ~size buf off =
  if target.slices then Ir.Fail (eof_error ~size buf ~at:off)
  else too_short buf off

(* The frame of [size] bytes at [off], then the stores of [xs]: integers and
   bitfields merged, a number and a map's [int32] alone. *)
let frame target ~size ~buf ~off ~after xs =
  let length = Ir.var "length" (Rep Int) and w = Ir.var "w" Window in
  let merged, alone =
    List.partition
      (fun ((f : field), (x : Ir.var)) ->
        x.ty = Rep Int
        && match f.store with Int _ | Bits _ -> true | _ -> false)
      xs
  in
  let stores =
    stores target w (parts (List.map (fun (f, x) -> (f, Ir.Var x)) merged))
    @ List.map
        (fun ((f : field), x) -> store_field ~target w ~at:f.offset f (Var x))
        alone
  in
  Ir.Let
    ( length,
      Length buf,
      Guard
        {
          win = w;
          of_ = Var buf;
          at = Var off;
          len = int size;
          fails = frame_fails ~length:(Var length) ~off:(Var off) ~size;
          rest = None;
          ok = Seq (stores @ after);
          fail = does_not_fit target ~size buf (Var off);
        } )

let raises ~checks fields =
  let ranged =
    List.exists
      (fun (f : field) ->
        match (f.map, f.store) with
        | None, _ when f.bit -> false
        | None, (Int _ | Num { kind = Uint64 | Sint64 | Float; _ }) ->
            Option.is_some f.enum
        | _ -> true)
      fields
  in
  let clauses =
    List.map (( ^ ) "if ")
      ("it does not fit"
       :: (if ranged then [ "a value does not fit its field" ] else [])
      @ if checks then [ "the record breaks a constraint" ] else [])
  in
  match List.rev clauses with
  | last :: (_ :: _ as rest) ->
      String.concat ", " (List.rev rest) ^ ", or " ^ last
  | _ -> String.concat "" clauses

(* The tests of the values a write takes that put one out of its field's
   range, all at once. Rust leaves an enum to the check of what was
   written, as its encoder does. *)
let value_tests (target : Target.t) xs =
  Option.to_list
    (out_of_range_test
       (List.filter_map (fun (f, x) -> out_of_range (f, Ir.Var x)) xs))
  @
  if target.slices then []
  else List.filter_map (fun (f, x) -> not_a_case (f, Ir.Var x)) xs

let write_doc (target : Target.t) ~checks fields =
  let labels = List.map (fun (f : field) -> " ~" ^ f.label) fields in
  Fmt.str
    "[write buf ~off%s] writes the record of these fields at [off] in [buf]. \
     %s %s."
    (String.concat "" labels)
    (if target.slices then "Answers the codec's error"
     else "Raises [Invalid_argument]")
    (raises ~checks fields)

(* [write buf ~off ~f1 ... ~fn]: the values its carriers do not hold in
   range, and an enum's that is none of its cases, are tested first, all at
   once, and [first_error] raises for them; then the frame, which raises
   [too_short]; then the stores, and where the record has checks, the check
   of what was written. A map's functions are the caller's code, so a write
   through one makes no promise about allocation. *)
let write (target : Target.t) ~codec ~maps ~(plan : Plan.t) ~size =
  let fields = fields_of plan.nodes in
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let ps = plains ~target ~maps fields in
  let xs = List.map (fun (f, _, x, _) -> (f, x)) ps in
  let checks = has_checks plan in
  let rust = target.slices in
  let after =
    (if checks then [ written target ~buf ~off ] else [])
    @ if rust then [ ok ] else []
  in
  let tests = value_tests target xs in
  let frame = frame target ~size ~buf ~off ~after xs in
  let body =
    match tests with
    | [] -> frame
    | t :: ts ->
        let args = List.map (fun (_, x) -> (Ir.Pos, Ir.Var x)) xs in
        let first =
          Ir.Call ("first_error", (Pos, Var buf) :: (Pos, Var off) :: args)
        in
        If
          ( List.fold_left (fun a b -> Ir.Or (a, b)) t ts,
            (if rust then Fail first else first),
            frame )
  in
  let body = List.fold_right (fun (_, _, x, v) b -> Ir.Let (x, v, b)) ps body in
  let mapped = List.exists (fun (f : field) -> Option.is_some f.map) fields in
  let doc = write_doc target ~checks fields in
  let cold =
    if rust then []
    else
      too_short_fn ~codec ~size
      :: (if checks then [ rejected_fn ~codec ] else [])
  in
  cold
  @ (if tests = [] then [] else [ first_error target ~codec ~size xs ])
  @ [
      fn ~doc
        ~attrs:
          ((Ir.Inline :: (if mapped then [] else [ Ir.Zero_alloc ]))
          @ [ Ir.Local buf ])
        "write"
        ((Pos, buf) :: (Lab "off", off)
        :: List.map (fun ((f : field), a, _, _) -> (Ir.Lab f.label, a)) ps)
        (if rust then Result (Unit, Err) else Unit)
        body;
    ]

let encode (target : Target.t) (plan : Plan.t) =
  let r = Ir.var "r" (Named "record") in
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let field (f : field) = (Ir.Lab f.label, Ir.Get (Var r, f.label)) in
  fn ~attrs:[ Ir.Local buf ]
    ~doc:
      (Fmt.str
         "[encode r buf ~off] writes the record [r] at [off] in [buf]. %s as \
          {!write} does."
         (if target.slices then "Answers" else "Raises"))
    "encode"
    [ (Pos, r); (Pos, buf); (Lab "off", off) ]
    (if target.slices then Result (Unit, Err) else Unit)
    (Call
       ( "write",
         (Pos, Var buf) :: (Lab "off", Var off)
         :: List.map field (fields_of plan.nodes) ))

let size (target : Target.t) size =
  let n : Ir.t = Call ("min_size", []) in
  fn
    ~doc:(Fmt.str "[size r] is {!min_size}: every record takes %d bytes." size)
    "size"
    [ (Pos, Ir.var "r" (Named "record")) ]
    (if target.slices then Result (Rep Int, Err) else Rep Int)
    (if target.slices then Make ("Ok", [ n ]) else n)

(* {1 The module} *)

let maps_of (d : Decl.t) =
  let (T { maps; _ }) = d in
  List.map
    (fun (m : Decl.map) -> (m.path, m.typ))
    (Option.value maps ~default:[])

let min_size (Decl.T { codec; parts; _ }) =
  match parts.record with
  | Some (_, size) -> size
  | None ->
      Wire.Private.struct_min_size
        (Wire.Private.validator_of_struct (Wire.Private.Gen.to_struct codec))

let accessor_names (plan : Plan.t) =
  let reserved = Parts.own_names @ Records.root_names in
  List.map
    (fun (f : field) -> (f, Names.escape reserved f.label))
    (fields_of plan.nodes)

(* The modules of the casetypes and unions of [r]. *)
let choices ~target all (r : Records.record) =
  List.concat_map (Lower_views.choice_types ~target ~values:false all) r.members

(* The types of the views of [d]: each record a field holds in a module of
   its own, with its members, then the root's. *)
let view_types (target : Target.t) ~maps (Decl.T { parts; _ }) =
  match parts.walk with
  | None -> [ view_type ~stop:false ~inputs:[] ]
  | Some w ->
      let t = w.views in
      let sub (r : Records.record) =
        Ir.Sub
          ( Option.get r.module_name,
            view_type ~stop:(Records.carries_stop t r) ~inputs:[]
            ::
            (match r.fixed_size with
            | Some _ -> []
            | None -> [ Lower_views.end_at ~target t r ])
            @ choices ~target t r
            @ view_members ~target ~maps t r )
      in
      List.map sub t.records
      @ [
          view_type
            ~stop:(Records.carries_stop t t.root)
            ~inputs:t.root.plan.inputs;
        ]
      @ choices ~target t t.root

let types (target : Target.t) (Decl.T { parts; _ } as d) =
  let maps = maps_of d in
  let record =
    match parts.record with
    | None -> []
    | Some (plan, _) ->
        let fields = fields_of plan.nodes in
        List.filter_map (map_binding target ~maps) fields
        @ [
            Ir.Record
              {
                name = "record";
                fields =
                  List.map
                    (fun (f : field) -> (f.label, value_ty target ~maps f))
                    fields;
                pp = true;
                abstract = false;
                doc = Fmt.str "The type for %s records." plan.record;
              };
          ]
  in
  let min_size =
    Ir.Fn
      {
        name = "min_size";
        params = [];
        requires = [];
        ret = Rep Int;
        attrs = [];
        body = int (min_size d);
        doc =
          Some
            (match parts.record with
            | Some (_, size) ->
                Fmt.str "[min_size] is the size of a record in bytes, [%d]."
                  size
            | None ->
                Fmt.str "[min_size] is the fewest bytes a record takes, [%d]."
                  (min_size d));
      }
  in
  (min_size :: record) @ view_types target ~maps d

let members (target : Target.t) (Decl.T { parts; _ } as d) =
  let maps = maps_of d in
  let codec = parts.codec in
  let views =
    match (parts.walk, parts.record) with
    | Some w, _ -> view_members ~target ~maps w.views w.views.root
    | None, Some (plan, size) ->
        List.map
          (fun (f, name) -> accessor ~target ~maps ~known:size ~name f)
          (accessor_names plan)
    | None, None -> []
  in
  let writes =
    match parts.record with
    | Some (plan, n) ->
        write target ~codec ~maps ~plan ~size:n
        @ [ encode target plan; size target n ]
    | None -> []
  in
  views @ writes
