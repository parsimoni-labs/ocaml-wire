(* The fields of a record as code: how a field is loaded, typed as the codec
   decodes it and stored, the maps a field goes through, and the function of
   a view that reads it. Shared by the accessors ([Lower_views]), the values
   ([Lower_values]) and the writers ([Lower_records]). *)

open Wire.Private
open Layout
module T = Types
open Plan

let fail fmt =
  Fmt.kstr (fun s -> raise (Unsupported ("Lower_records: " ^ s))) fmt

(* {1 Terms} *)

let int n : Ir.t = Int (Int, Int64.of_int n)
let plus a k : Ir.t = if k = 0 then a else Op (Int, Add, a, int k)
let mask w = (1 lsl w) - 1
let ir_endian : T.endian -> Ir.endian = function Big -> Big | Little -> Little

let width : int -> Ir.width = function
  | 1 -> W8
  | 2 -> W16
  | 4 -> W32
  | 8 -> W64
  | n -> fail "a word of %d bytes" n

let sign signed : Ir.sign = if signed then Signed else Unsigned

let bit_endian : T.bitfield_base -> T.endian = function
  | U8 -> Big
  | U16 e | U32 e -> e

let load ?(sign = Ir.Unsigned) ?(into : Ir.rep = Int) win at bytes e : Ir.t =
  Load { win; at; width = width bytes; endian = ir_endian e; sign; into }

let store win at bytes e value : Ir.t =
  Store { win; at; width = width bytes; endian = ir_endian e; value }

let ors rep = function
  | [] -> Ir.Int (rep, 0L)
  | x :: xs -> List.fold_left (fun a b -> Ir.Op (rep, Or, a, b)) x xs

let shl rep x k = if k = 0 then x else Ir.Op (rep, Shl, x, int k)

(* {1 Values}

   A field is read as the walk holds it, its plain value, then typed as the
   codec decodes it; a write takes the typed value and stores its plain one. *)

(* The rep of a field's plain value: an [int], the [int64] of a word of 8
   bytes, the [int32] of the bits of a 32-bit float. *)
let rep (f : field) : Ir.rep =
  match f.store with
  | Num { bytes = 8; _ } -> I64
  | Num { kind = Float; _ } -> I32
  | Int _ | Bits _ | Bytes _ | Num _ -> Int

(* The type of a field's value as the codec decodes it: its carrier, a copy
   of its bytes, [bool] for a {!Wire.bit}, and for a bitfield an [int] in OCaml, the narrowest
   unsigned integer that holds its bits in Rust. *)
let carrier (t : Target.t) (f : field) : Ir.ty =
  if f.bit then Bool
  else
    match f.store with
    | Bits { width; _ } when t.slices ->
        if width <= 8 then Carrier U8
        else if width <= 16 then Carrier U16
        else Carrier U32
    | Int { width = 8; signed; _ } -> Carrier (if signed then S8 else U8)
    | Int { width = 16; signed; _ } -> Carrier (if signed then S16 else U16)
    | Int { signed; _ } -> Carrier (if signed then S32 else U32)
    | Bits _ -> Rep Int
    | Bytes n -> Fixed (n, String)
    | Num { kind = Uint; _ } -> Carrier U63
    | Num { kind = Uint64; _ } -> Carrier U64
    | Num { kind = Sint64; _ } -> Rep I64
    | Num { kind = Float; bytes = 4; _ } -> Carrier F32
    | Num { kind = Float; _ } -> Carrier F64

(* A field under a map [~maps] names holds the map's OCaml type. *)
let value_ty t ~maps (f : field) : Ir.ty =
  match f.map with
  | None -> carrier t f
  | Some path -> (
      match List.assoc_opt path maps with
      | Some typ -> Named typ
      | None -> fail "the map %s, which no ~maps names" path)

(* The plain value of [f] in [win]. A 32-bit word of bitfields is read
   signed: the mask takes the field from below bit 32. *)
let raw win (f : field) : Ir.t =
  let at = f.offset in
  match f.store with
  | Int { width; endian; signed } ->
      load ~sign:(sign signed) win at (width / 8) endian
  | Bits { base; shift; width = w } ->
      let n = Bitfield.byte_size base in
      let word =
        load
          ~sign:(if n = 4 then Signed else Unsigned)
          win at n (bit_endian base)
      in
      let v = if shift = 0 then word else Op (Int, Shr, word, int shift) in
      if shift + w = 8 * n && n < 4 then v else Op (Int, And, v, int (mask w))
  | Num { bytes = 8; endian; _ } -> load ~into:I64 win at 8 endian
  | Num { kind = Float; endian; _ } -> load ~into:I32 win at 4 endian
  | Num { bytes; endian; _ } ->
      ors Int
        (List.map
           (fun (k, n, sh) -> shl Int (load win (at + k) n endian) sh)
           (uint_chunks ~bytes ~endian))
  | Bytes _ -> fail "the field of bytes %s: not written" f.name

(* The plain value of [f] in [win], which holds [known] bytes. Where
   integers are held as OxCaml holds them ([wide]), a word of 16 bits is read
   through the 32-bit load that ends or starts on it inside those bytes, one
   load and one swap with none of the extensions a 16-bit swap costs, and one
   that the accessors of the fields beside it load too; with [words], a word
   of 32 bits through the 64-bit load held in that rep. *)
let raw_in ~wide ~words ~known win (f : field) : Ir.t =
  let word16 ~whole at (e : T.endian) =
    let load32 k = load ~sign:Signed win k 4 e in
    (* The high half of a whole word shifted down in the 32-bit word before
       it is widened, which leaves its mask to [part]; a bitfield's shifted
       down in the widened [int], where ocamlopt folds the two shifts and
       the tag into one. *)
    let high k =
      if whole then
        Lower_walk.conv ~from:I32 ~into:Int
          (Ir.Op (I32, Shr, load ~sign:Signed ~into:I32 win k 4 e, int 16))
      else Ir.Op (Int, Shr, load32 k, int 16)
    in
    match e with
    | (Big | Little) when not wide -> None
    | Big when at >= 2 -> Some (load32 (at - 2))
    | Big when at + 4 <= known -> Some (high at)
    | Little when at + 4 <= known -> Some (load32 at)
    | Little when at >= 2 -> Some (high (at - 2))
    | _ -> None
  in
  let part x ~shift ~width =
    let v = if shift = 0 then x else Ir.Op (Int, Shr, x, int shift) in
    Ir.Op (Int, And, v, int (mask width))
  in
  (* A word of 32 bits as a half of the 64-bit load that starts or ends on
     it inside the [known] bytes: OCaml loads an [int32], which it extends
     and masks, where a 64-bit word gives it with a shift or a mask, and the
     accessor of the field beside it loads the same word. *)
  let word32 at (e : T.endian) =
    match words with
    | None -> None
    | Some (r : Ir.rep) -> (
        let load64 k = load ~into:r win k 8 e in
        let to_int x = Lower_walk.conv ~from:r ~into:Int x in
        let high x = to_int (Ir.Op (r, Shr, x, int 32)) in
        let low x = Ir.Op (Int, And, to_int x, int (mask 32)) in
        match e with
        | Big when at + 8 <= known -> Some (high (load64 at))
        | Big when at >= 4 -> Some (low (load64 (at - 4)))
        | Little when at + 8 <= known -> Some (low (load64 at))
        | Little when at >= 4 -> Some (high (load64 (at - 4)))
        | _ -> None)
  in
  match f.store with
  | Int { width = 16; signed = false; endian } -> (
      match word16 ~whole:true f.offset endian with
      | Some x -> part x ~shift:0 ~width:16
      | None -> raw win f)
  | Int { width = 32; signed = false; endian } -> (
      match word32 f.offset endian with Some x -> x | None -> raw win f)
  | Bits { base = U16 e; shift; width } -> (
      match word16 ~whole:false f.offset e with
      | Some x -> part x ~shift ~width
      | None -> raw win f)
  | _ -> raw win f

(* [x], the plain value of [f], typed. *)
let typed t (f : field) (x : Ir.t) : Ir.t =
  if f.bit then Cmp (rep f, Unsigned, Ne, x, Int (rep f, 0L))
  else match carrier t f with Carrier c -> Wrap (c, x) | _ -> x

(* The plain value of [x], the typed value of [f]: a bit as [1] or [0]. *)
let plain t (f : field) (x : Ir.t) : Ir.t =
  if f.bit then If (x, Int (rep f, 1L), Int (rep f, 0L))
  else match carrier t f with Carrier c -> Unwrap (c, x) | _ -> x

(* {1 Maps}

   A field under a map [~maps] names is read and written through the map's
   functions, bound once by its path. *)

let map_name (f : field) = "map_" ^ f.id
let map_of (f : field) : Ir.t = Call (map_name f, [])

let map_binding (t : Target.t) ~maps (f : field) =
  match f.map with
  | None -> None
  | Some path when t.slices -> fail "the map %s: Rust cannot call OCaml" path
  | Some path ->
      let make, wire =
        match f.store with
        | Int { width = 32; _ } -> ("map_int32", "int32")
        | _ -> ("map_int", "int")
      in
      let typ =
        match value_ty t ~maps f with Named t -> t | _ -> assert false
      in
      Some
        (Ir.Fn
           {
             name = map_name f;
             params = [];
             requires = [];
             ret =
               Fmt.kstr
                 (fun s -> Ir.Named s)
                 "(%s, %s) Wire.Private.Gen.map" wire typ;
             attrs = [];
             body =
               Apply
                 (Extern ("Wire.Private.Gen." ^ make), [ (Pos, Extern path) ]);
             doc = None;
           })

(* The plain value a map decodes: a 32-bit field's [int32], which OxCaml
   loads unboxed and the map takes boxed. *)
let map_raw ~(target : Target.t) win (f : field) : Ir.t =
  match f.store with
  | Int { width = 32; endian; signed } ->
      let x = load ~sign:(sign signed) ~into:I32 win f.offset 4 endian in
      if target.local then Apply (Extern "Int32_u.to_int32", [ (Pos, x) ])
      else x
  | _ -> raw win f

(* The value the map of [f] decodes from [x], its plain value held as an
   [int], of the field at [at]. *)
let map_dec ~(target : Target.t) (f : field) ~at x : Ir.t =
  let raw =
    match f.store with
    | Int { width = 32; _ } ->
        let x = Lower_walk.conv ~from:Int ~into:I32 x in
        if target.local then Ir.Apply (Extern "Int32_u.to_int32", [ (Pos, x) ])
        else x
    | _ -> x
  in
  Apply (Get (map_of f, "dec"), [ (Lab "at", at); (Pos, raw) ])

(* The plain value a map encodes [x] to, as a store takes it. *)
let map_enc ~(target : Target.t) (f : field) x : Ir.t =
  let v = Ir.Apply (Get (map_of f, "enc"), [ (Pos, x) ]) in
  match f.store with
  | Int { width = 32; _ } when target.local ->
      Apply (Extern "Int32_u.of_int32", [ (Pos, v) ])
  | _ -> v

(* {1 Views} *)

let view_doc (t : Target.t) =
  if t.rustdoc then
    "A view of a record that passed its check: it borrows the buffer and holds \
     the offset of the record in it."
  else
    "The type for the views of the records that passed their check: a buffer \
     and the offset of a record in it."

(* The type of the views of a record: its buffer and its offset, the [head]
   bytes from it its check proved where it holds them apart, the end of its
   window where it reads to it ([stop]), and its inputs. *)
let view_type ~target ~head ~stop ~(inputs : field list) =
  Ir.Record
    {
      name = "t";
      fields =
        [ ("buf", (Window : Ir.ty)); ("off", Rep Int) ]
        @ (if head > 0 then [ ("head", Ir.Fixed (head, Slice)) ] else [])
        @ (if stop then [ ("stop", Ir.Rep Int) ] else [])
        @ List.map (fun (f : field) -> (f.id, Ir.Rep Int)) inputs;
      pp = false;
      abstract = true;
      doc = view_doc target;
    }

(* The function [name] of a view [v] whose body reads the window [w], the
   [known] bytes its check proved. *)
let of_view ~known ?(params = []) ~attrs ~ret ~doc name body =
  let v = Ir.var "v" (Named "t") and w = Ir.var "w" Window in
  let off = Ir.Get (Var v, "off") in
  Ir.Fn
    {
      name;
      params = (Pos, v) :: params;
      requires = [];
      ret;
      attrs = attrs @ [ Ir.Local v; Method ];
      body =
        Within
          {
            win = w;
            of_ = Get (Var v, "buf");
            at = off;
            known;
            in_ = body ~view:(Ir.Var v) ~off w;
          };
      doc = Some doc;
    }

(* A float, an integer of 64 bits and a map's value are boxed where an
   accessor returns them. *)
let boxed (f : field) =
  Option.is_some f.map
  ||
  match f.store with
  | Num { kind; _ } -> kind <> Uint && not f.bit
  | _ -> false

(* The value of a field that is absent: its default, or its zero. *)
let absent t (f : field) =
  match f.default with
  | Some d when f.bit -> Ir.Bool (not (Int64.equal d 0L))
  | Some d -> typed t f (Int (rep f, d))
  | None -> if f.bit then Bool false else typed t f (Int (rep f, 0L))

(* {1 Stores} *)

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

(* The [lor] of [xs], the last innermost. *)
let ors_right rep xs =
  match List.rev xs with
  | [] -> Ir.Int (rep, 0L)
  | x :: xs -> List.fold_left (fun a b -> Ir.Op (rep, Or, b, a)) x xs

(* A word of [n] bytes as the or of its parts, each widened to [rep] first,
   so that no [int] holds more than one field. With [split], each bitfield
   is widened alone, so that its untagging folds into its own shift, and the
   bitfields of a part are ored apart from the other parts': flambda2 folds
   the constant fields of one chain into one constant, which arm64 then
   builds in two instructions where each alone is an immediate of [orr]. *)
let word ~split (rep : Ir.rep) ~n endian base ps =
  let widen x = Ir.Conv { from = Int; into = rep; sign = Unsigned; e = x } in
  ors rep
    (List.map
       (fun p ->
         let sh = shift_in endian ~n base p in
         match p.value with
         | Bits bits when split ->
             ors_right rep
               (List.map (fun (x, s) -> shl rep (widen x) (sh + s)) bits)
         | v -> shl rep (widen (int_value v)) sh)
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

let fn ?(attrs = []) ?doc name params ret body =
  Ir.Fn { name; params; requires = []; ret; attrs; body; doc }
