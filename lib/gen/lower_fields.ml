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

(* The type of a field's value as the codec decodes it: its carrier, [bool]
   for a {!Wire.bit}, and for a bitfield an [int] in OCaml, the unsigned
   integer of its word in Rust. *)
let carrier (t : Target.t) (f : field) : Ir.ty =
  if f.bit then Bool
  else
    match f.store with
    | Bits { base; _ } when t.slices -> (
        match Bitfield.byte_size base with
        | 1 -> Carrier U8
        | 2 -> Carrier U16
        | _ -> Carrier U32)
    | Int { width = 8; signed; _ } -> Carrier (if signed then S8 else U8)
    | Int { width = 16; signed; _ } -> Carrier (if signed then S16 else U16)
    | Int { signed; _ } -> Carrier (if signed then S32 else U32)
    | Bits _ -> Rep Int
    | Bytes _ when t.slices -> Slice
    | Bytes _ -> String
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

let view_doc =
  "The type for the views of the records that passed their check: a buffer and \
   the offset of a record in it."

(* The type of the views of a record: its buffer and its offset, the end of
   its window where it reads to it ([stop]), and its inputs. *)
let view_type ~stop ~(inputs : field list) =
  Ir.Record
    {
      name = "t";
      fields =
        [ ("buf", (Window : Ir.ty)); ("off", Rep Int) ]
        @ (if stop then [ ("stop", Ir.Rep Int) ] else [])
        @ List.map (fun (f : field) -> (f.id, Ir.Rep Int)) inputs;
      pp = false;
      abstract = true;
      doc = view_doc;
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
