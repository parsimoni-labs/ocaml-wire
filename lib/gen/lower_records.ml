(* The records of a module as code: the record a codec of constant size
   decodes to and its printer, the views and their accessors and setters,
   the submodule of each record a field holds, and the writers of a record of
   constant size. Each load and store lies in a window that a [Within] or a
   guard bounds, so [Ir.wf] holds of every member. *)

open Wire.Private
open Layout
module T = Types
open Plan
open Lower_fields

(* The accessor of [f], at a constant offset inside the [known] bytes of the
   view: one load. OCaml's 32-bit loads answer an [int32], extended and
   masked, so a word of 32 bits is read out of a 64-bit one; Rust's windows
   are slices, whose [u32] needs neither. *)
let accessor ~target ~maps ~known ~name (f : field) =
  let value ~view:_ ~off w =
    match f.map with
    | None ->
        typed target f
          (raw_in ~wide:target.local
             ~words:(if target.slices then None else Some target.wide)
             ~known w f)
    | Some _ ->
        Ir.Apply
          ( Get (map_of f, "dec"),
            [ (Lab "at", plus off f.offset); (Pos, map_raw ~target w f) ] )
  in
  let at = (match f.store with Bits _ -> "" | _ -> "the ") ^ Doc.where f in
  let map =
    match f.map with
    | Some path -> ", read through " ^ Doc.code target path
    | None -> ""
  in
  of_view ~known ~ret:(value_ty target ~maps f)
    ~attrs:(Inline_always :: (if boxed f then [] else [ Ir.Zero_alloc ]))
    ~doc:
      (if target.rustdoc then String.capitalize_ascii at ^ map ^ "."
       else Fmt.str "[%s v] is %s of [v]%s." name at map)
    name value

let fits = function 1 -> "1 bit" | n -> Fmt.str "%d bits" n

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

(* [off < 0 || off > length - size]: that the [size] bytes at [off] do not
   lie in a buffer of [length] bytes. A write in a loop over one buffer
   tests [off] against [length - size], which the loop computes once: two
   compares, where the one test [off lor (length - size) lor (length - size
   - off) < 0] that {!View.check} takes adds two operations a write. *)
let frame_fails ~length ~off ~size : Ir.t =
  Or
    ( Cmp (Int, Signed, Lt, off, int 0),
      Cmp (Int, Signed, Gt, off, Ir.Op (Int, Sub, length, int size)) )

(* The raises of an OCaml write, each in a function of its own that the
   write calls out of line, so that the write allocates nothing: the record
   past the end of its buffer, and the record that fails its own checks. *)
let cold ?(ins = []) name body =
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  Ir.Fn
    {
      name;
      params = [ (Ir.Pos, buf); (Pos, off) ] @ Lower_check.formals ins;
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

let rejected_fn ?(ins = []) ~target ~size ~codec () =
  cold "rejected" ~ins (fun buf off ->
      let error = Lower_check.call_refused target ~size ~buf ~off ins in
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
         "Writes `x` in place as the field `%s` in the record at `at`, the \
          [`offset`] of its view. No check reads the field, so the record \
          still passes its check. Answers an [`Error`] for a value the field \
          cannot hold, and for a record past the end of `buf`."
         f.name)
    ~attrs:[ Ir.Inline ] ("set_" ^ name)
    [ (Pos, buf); (Pos, at); (Pos, x) ]
    (Result (Unit, Err))
    (Let (k, plus (Var at) f.offset, body))

(* The accessors and setters of the views of [r]. *)
let view_members ~target ~maps all (r : Records.record) =
  let one (m : Records.member) =
    match m with
    | Scalar { name; field; _ } when Records.direct r field ->
        [ accessor ~target ~maps ~known:r.fixed ~name field ]
    | m -> Lower_views.accessors ~target ~maps all r m
  in
  let setter =
    if target.Target.slices then setter_rs else setter ~known:r.fixed
  in
  List.concat_map one r.members @ List.map setter (Records.settable r)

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
        let v = Ir.Rt ("UInt63.unsafe_of_int", [ (Pos, Var x) ]) in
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
      let v = Ir.Rt (carrier_module c ^ ".of_int", [ (Pos, Var x) ]) in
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

(* When a write of [fields] refuses its values: "if it does not fit, if a
   value does not fit its field, or if the record breaks a constraint". *)
let refusals (target : Target.t) ~checks fields =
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
      ((if target.rustdoc then "the record does not fit in `buf` there"
        else "[off] is negative or the record does not fit in [buf] there")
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

(* The raises of a write on OCaml, out of line: the record past the end of
   its buffer, and where it has [checks], one that fails them. *)
let raises (target : Target.t) ~codec ~size ~checks =
  if target.slices then []
  else
    too_short_fn ~codec ~size
    ::
    (if checks then [ rejected_fn ~target ~size:(Some size) ~codec () ] else [])

(* [write buf ~off ~f1 ... ~fn], which [encode] calls with the fields of its
   record: the values out of range, and an enum's that is none of its cases,
   are tested first, all at once, and [first_error] raises for them; then the
   frame, which raises [too_short]; then the stores, and where the record has
   checks, the check of what was written. A map's functions are the caller's
   code, so a write through one makes no promise about allocation. *)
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
  raises target ~codec ~size ~checks
  @ (if tests = [] then [] else [ first_error target ~codec ~size xs ])
  @ [
      fn
        ~attrs:
          ((Ir.Inline :: (if mapped then [] else [ Ir.Zero_alloc ]))
          @ [ Ir.Local buf ])
        "write"
        ((Pos, buf) :: (Lab "off", off)
        :: List.map (fun ((f : field), a, _, _) -> (Ir.Lab f.label, a)) ps)
        (if rust then Result (Unit, Err) else Unit)
        body;
    ]

(* Whether the values of [f] are immediates, which a record on the stack
   hands to a function that takes them on the heap: OxCaml crosses their
   mode. *)
let immediate target (f : field) =
  Option.is_none f.map
  &&
  match carrier target f with
  | Rep Int | Bool | Carrier (U8 | U16 | S8 | S16) -> true
  | _ -> false

(* [encode r buf ~off], which takes [r] on the stack where its fields are
   immediates, so a loop that builds the record it writes allocates
   nothing. *)
let encode (target : Target.t) (plan : Plan.t) =
  let r = Ir.var "r" (Named "record") in
  let buf = Ir.var "buf" Window and off = Ir.var "off" (Rep Int) in
  let field (f : field) = (Ir.Lab f.label, Ir.Get (Var r, f.label)) in
  let stack =
    if List.for_all (immediate target) (fields_of plan.nodes) then
      [ Ir.Local r ]
    else []
  in
  fn ~attrs:(Ir.Local buf :: stack)
    ~doc:
      (if target.rustdoc then
         Fmt.str
           "Writes the record `r` at `off` in `buf`. Answers an [`Error`] %s, \
            as `Wire.Codec.encode` refuses it."
           (refusals target ~checks:(has_checks plan) (fields_of plan.nodes))
       else
         Fmt.str
           "[encode r buf ~off] writes the record [r] at [off] in [buf]. \
            Raises [Invalid_argument] %s, as [Wire.Codec.encode] does."
           (refusals target ~checks:(has_checks plan) (fields_of plan.nodes)))
    "encode"
    [ (Pos, r); (Pos, buf); (Lab "off", off) ]
    (if target.slices then Result (Unit, Err) else Unit)
    (Call
       ( "write",
         (Pos, Var buf) :: (Lab "off", Var off)
         :: List.map field (fields_of plan.nodes) ))

let size (target : Target.t) size =
  let n : Ir.t = Call ("fixed_size", []) in
  fn
    ~doc:
      (if target.rustdoc then
         Fmt.str "Answers [`FIXED_SIZE`]: every record takes %d bytes." size
       else
         Fmt.str "[size r] is {!fixed_size}: every record takes %d bytes." size)
    "size"
    [ (Pos, Ir.var "r" (Named "record")) ]
    (if target.slices then Result (Rep Int, Err) else Rep Int)
    (if target.slices then Make ("Ok", [ n ]) else n)

(* {1 The module} *)

(* The values of [d], or [None] where they are not written: why, [left]
   takes for [decode]. *)
let lowered_values ?(left = fun _ _ -> ()) target d =
  let maps = Decl.map_types d in
  let accessors all r =
    List.filter_map
      (function Ir.Fn f -> Some f | _ -> None)
      (view_members ~target ~maps all r)
  in
  match Lower_values.values target d ~accessors with
  | v -> v
  | exception Unsupported why ->
      left "decode" why;
      None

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

(* The modules of the casetypes and unions of [r], with the variants of
   their values where [values]. *)
let choices ~target ~maps ~values all (r : Records.record) =
  List.concat_map (Lower_views.choice_types ~target ~maps ~values all) r.members

(* The fields of [nodes], an element of an array of scalars included. *)
let rec scalars nodes =
  List.concat_map
    (function
      | Prefix (fs, _) -> fs
      | Gate (_, _, _, b)
      | Region (_, _, b)
      | Elems { elem = None; body = b; _ } ->
          scalars b
      | Span _ | Test _ | Tail _ | Elems _ | Act _ -> [])
    nodes

(* The maps the fields of the [plans] of one scope call, the tags of their
   unions included, each bound once by its field's id, which names one field
   in every plan of a codec. *)
let map_bindings target ~maps plans =
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun (f : field) ->
      match (f.map, Hashtbl.find_opt seen f.id) with
      | None, _ -> None
      | Some p, Some q when p = q -> None
      | Some p, Some q -> fail "the field %s, under both %s and %s" f.id p q
      | Some p, None ->
          Hashtbl.replace seen f.id p;
          map_binding target ~maps f)
    (List.concat_map
       (fun (p : Plan.t) ->
         scalars p.nodes @ List.map (fun (sw : switch) -> sw.tag) p.switches)
       plans)

(* The view of the record [r] of [w]: on OxCaml, the views [w]'s folds hand
   out again are of the first one's type, their offset mutable. *)
let record_view (target : Target.t) (w : Parts.walk) ~head (r : Records.record)
    =
  let t = w.views in
  let handed = Lower_check.handed_modules target w.folds in
  let first =
    List.find_map
      (fun (r : Records.record) ->
        match r.module_name with
        | Some m when List.mem m handed -> Some m
        | _ -> None)
      t.records
  in
  match
    ( view_type ~target ~head ~stop:(Records.carries_stop t r) ~inputs:[],
      r.module_name,
      first )
  with
  | Ir.Record v, Some m, Some first when List.mem m handed ->
      Ir.Record
        {
          v with
          mutable_ = [ "off" ];
          same = (if m = first then None else Some (first ^ ".t"));
        }
  | v, _, _ -> v

(* The types of the views of [d]: each record a field holds in a module of
   its own, with the maps its fields call, its members and its values',
   then the root's, with the type of its values. *)
let view_types (target : Target.t) ~maps ~vals (Decl.T { parts; _ }) =
  let values = Option.is_some vals in
  let of_module m =
    match Option.bind vals (List.assoc_opt m) with
    | Some (ty, members) -> (ty, members)
    | None -> ([], [])
  in
  let head (r : Records.record) = if target.slices then r.fixed else 0 in
  match parts.walk with
  | None -> [ view_type ~target ~head:0 ~stop:false ~inputs:[] ]
  | Some w ->
      let t = w.views in
      let sub (r : Records.record) =
        let ty, members = of_module r.module_name in
        Ir.Sub
          ( Option.get r.module_name,
            record_view target w ~head:(head r) r
            :: map_bindings target ~maps [ r.plan ]
            @ (match r.fixed_size with
              | Some _ -> []
              | None -> [ Lower_views.end_at ~target t r ])
            @ choices ~target ~maps ~values t r
            @ view_members ~target ~maps t r
            @ ty @ members )
      in
      List.map sub t.records
      @ [
          view_type ~target ~head:(head t.root)
            ~stop:(Records.carries_stop t t.root)
            ~inputs:t.root.plan.inputs;
        ]
      @ choices ~target ~maps ~values t t.root
      @ fst (of_module None)

let types ?left (target : Target.t) (Decl.T { parts; codec; _ } as d) =
  let maps = Decl.map_types d in
  let vals =
    Option.map
      (List.map (fun (m, (ty, members)) -> (m, ([ ty ], members))))
      (lowered_values ?left target d)
  in
  (* The fixed record's fields, the walk's, those its folds hand out, and
     those of the root's views. *)
  let bindings =
    map_bindings target ~maps
      ((match parts.record with Some (plan, _) -> [ plan ] | None -> [])
      @
      match parts.walk with
      | Some w -> [ w.plan; w.views.root.plan ]
      | None -> [])
  in
  let record =
    match parts.record with
    | None -> []
    | Some (plan, _) ->
        let fields = fields_of plan.nodes in
        [
          Ir.Record
            {
              name = "record";
              fields =
                List.map
                  (fun (f : field) -> (f.label, value_ty target ~maps f))
                  fields;
              pp = true;
              abstract = false;
              mutable_ = [];
              same = None;
              doc =
                (if target.rustdoc then
                   Fmt.str "The records of `%s`, decoded." plan.record
                 else Fmt.str "The type for %s records." plan.record);
            };
        ]
  in
  let size =
    let name, n, doc =
      match Wire.Codec.fixed_size codec with
      | Some n -> ("fixed_size", n, "the bytes every record takes")
      | None -> ("min_size", min_size d, "the fewest bytes a record takes")
    in
    Ir.Fn
      {
        name;
        params = [];
        requires = [];
        ret = Rep Int;
        attrs = [];
        body = int n;
        doc = Fmt.kstr Option.some "[%s] is [%d], %s." name n doc;
      }
  in
  (size :: bindings) @ record @ view_types target ~maps ~vals d

let members (target : Target.t) (Decl.T { parts; _ } as d) =
  let maps = Decl.map_types d in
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
    match (parts.record, lowered_values target d) with
    | Some (plan, n), _ ->
        write target ~codec ~maps ~plan ~size:n
        @ [ encode target plan; size target n ]
    | None, Some vals ->
        let _, root = List.assoc None vals in
        let w = Option.get parts.walk in
        let plan = w.plan and size = w.views.size in
        root
        @ (if target.slices then []
           else
             [
               rejected_fn
                 ~ins:(Lower_check.inputs target plan)
                 ~target ~size ~codec ();
             ])
        @ [
            Lower_values.decode target plan ~min_size:(min_size d) ~size;
            Lower_values.encode target ~codec ~min_size:(min_size d)
              ~size:(Option.bind parts.walk (fun w -> w.views.size))
              plan;
          ]
    | None, None -> []
  in
  views @ writes
