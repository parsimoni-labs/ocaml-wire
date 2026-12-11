open Types
module Slice = Bytesrw.Bytes.Slice
open Codec_leaf
open Codec_repr

(* Bitfield helpers -- shared module for base operations, specialized closures
   for performance-critical read/write dispatched at codec construction time. *)

let bf_base_byte_size = Bitfield.byte_size
let bf_base_total_bits = Bitfield.total_bits
let bf_base_equal = Bitfield.equal
let bf_write_base = Bitfield.write_word

let equal_bit_order (a : Types.bit_order) (b : Types.bit_order) =
  match (a, b) with
  | Msb_first, Msb_first | Lsb_first, Lsb_first -> true
  | Msb_first, Lsb_first | Lsb_first, Msb_first -> false

(* Build-time dispatch: pattern match on base happens once at codec
   construction, not on every read/write call. The word reads are unchecked
   past the [U8]/[U16] primitives' own bounds check, so the caller has to know
   the word is in the buffer: the decoders have checked their frame's extent,
   and the field accessors go through {!build_bf_accessor_reader}. *)
let build_bf_reader base byte_off shift width =
  let mask = (1 lsl width) - 1 in
  match base with
  | U8 ->
      fun buf off -> (Bytes.get_uint8 buf (off + byte_off) lsr shift) land mask
  | U16 Little ->
      fun buf off ->
        (Bytes.get_uint16_le buf (off + byte_off) lsr shift) land mask
  | U16 Big ->
      fun buf off ->
        (Bytes.get_uint16_be buf (off + byte_off) lsr shift) land mask
  | U32 Little when not Bitfield.int_holds_u32 ->
      fun buf off -> Bitfield.u32_field_le buf (off + byte_off) shift mask
  | U32 Big when not Bitfield.int_holds_u32 ->
      fun buf off -> Bitfield.u32_field_be buf (off + byte_off) shift mask
  | U32 Little ->
      fun buf off -> (Bitfield.u32_le buf (off + byte_off) lsr shift) land mask
  | U32 Big ->
      fun buf off -> (Bitfield.u32_be buf (off + byte_off) lsr shift) land mask

(* A field accessor's offset is the application's, so its base word has still
   to be shown to be in the buffer. A u32 word is assembled from unchecked byte
   reads, so [Codec.get] on a frame shorter than the word used to answer with
   whatever followed it: the same bytes read one value where the frame lay and
   another once it moved along the buffer, and neither was in the frame. *)
(* The low 32 bits, from an [int64] literal so a 31-bit [int] build does not
   truncate it. *)
let mask32 = Int64.to_int 0xFFFF_FFFFL

(* A bitfield read for [Codec.get]: a bounds check that raises what
   [Bytes.get_uint8] raises, then one load, a shift and a mask. *)
let build_bf_accessor_reader base byte_off shift width =
  let mask = (1 lsl width) - 1 in
  match base with
  | U8 ->
      fun buf off ->
        let p = off + byte_off in
        if outside buf p 1 then out_of_bounds ()
        else (Unchecked.u8 buf p lsr shift) land mask
  | U16 Little ->
      fun buf off ->
        let p = off + byte_off in
        if outside buf p 2 then out_of_bounds ()
        else (Unchecked.u16le buf p lsr shift) land mask
  | U16 Big ->
      fun buf off ->
        let p = off + byte_off in
        if outside buf p 2 then out_of_bounds ()
        else (Unchecked.u16be buf p lsr shift) land mask
  | U32 Little when Bitfield.int_holds_u32 ->
      fun buf off ->
        (Int32.to_int (Bytes.get_int32_le buf (off + byte_off)) land mask32)
        lsr shift
        land mask
  | U32 Big when Bitfield.int_holds_u32 ->
      fun buf off ->
        (Int32.to_int (Bytes.get_int32_be buf (off + byte_off)) land mask32)
        lsr shift
        land mask
  | U32 _ ->
      let read = build_bf_reader base byte_off shift width in
      fun buf off ->
        Bitfield.check_word buf (off + byte_off) 4;
        read buf off

(* The reader {!Codec.get} makes for a bitfield: one closure, as
   {!Codec_leaf.build_immediate_get}. *)
let build_bf_get ~name base byte_off shift width =
  let mask = (1 lsl width) - 1 in
  let n = bf_base_byte_size base in
  let stop = byte_off + n in
  let eof buf base =
    short_field name ~base ~at:(base + byte_off) ~width:n buf
  in
  match base with
  | U8 ->
      Some
        (fun buf base ->
          if base < 0 || base > Bytes.length buf - stop then eof buf base
          else Ok ((Unchecked.u8 buf (base + byte_off) lsr shift) land mask))
  | U16 Little ->
      Some
        (fun buf base ->
          if base < 0 || base > Bytes.length buf - stop then eof buf base
          else Ok ((Unchecked.u16le buf (base + byte_off) lsr shift) land mask))
  | U16 Big ->
      Some
        (fun buf base ->
          if base < 0 || base > Bytes.length buf - stop then eof buf base
          else Ok ((Unchecked.u16be buf (base + byte_off) lsr shift) land mask))
  | U32 Little when Bitfield.int_holds_u32 ->
      Some
        (fun buf base ->
          if base < 0 || base > Bytes.length buf - stop then eof buf base
          else
            let w = Int32.to_int (Bytes.get_int32_le buf (base + byte_off)) in
            Ok (((w land mask32) lsr shift) land mask))
  | U32 Big when Bitfield.int_holds_u32 ->
      Some
        (fun buf base ->
          if base < 0 || base > Bytes.length buf - stop then eof buf base
          else
            let w = Int32.to_int (Bytes.get_int32_be buf (base + byte_off)) in
            Ok (((w land mask32) lsr shift) land mask))
  | U32 _ -> None

let build_bf_writer base byte_off shift width =
  let mask = (1 lsl width) - 1 in
  match base with
  | U8 ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        let cur = Bytes.get_uint8 buf (off + byte_off) in
        Bytes.set_uint8 buf (off + byte_off)
          (cur lor ((value land mask) lsl shift))
  | U16 Little ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        let cur = Bytes.get_uint16_le buf (off + byte_off) in
        Bytes.set_uint16_le buf (off + byte_off)
          (cur lor ((value land mask) lsl shift))
  | U16 Big ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        let cur = Bytes.get_uint16_be buf (off + byte_off) in
        Bytes.set_uint16_be buf (off + byte_off)
          (cur lor ((value land mask) lsl shift))
  | U32 Little when not Bitfield.int_holds_u32 ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        Bitfield.u32_field_or_le buf (off + byte_off) shift (value land mask)
  | U32 Big when not Bitfield.int_holds_u32 ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        Bitfield.u32_field_or_be buf (off + byte_off) shift (value land mask)
  | U32 Little ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        let cur = Bitfield.u32_le buf (off + byte_off) in
        Bitfield.set_u32_le buf (off + byte_off)
          (cur lor ((value land mask) lsl shift))
  | U32 Big ->
      fun buf off value ->
        Types.check_unsigned_encode ~bits:width value;
        let cur = Bitfield.u32_be buf (off + byte_off) in
        Bitfield.set_u32_be buf (off + byte_off)
          (cur lor ((value land mask) lsl shift))

(* The [View.set] writer, one closure per base. It range-checks like
   {!build_bf_writer}: masking here is the one silent truncation no later check
   can catch, because the masked result is a legal field value that
   [Codec.get] and [validate] both accept. [set] promises the buffer is
   untouched when it raises, so the word's span is checked before any of it is
   written: a u32 goes down as two halves, and a short buffer used to take the
   first before the second raised. The span check comes first and the range
   check second, then the word is rewritten with no further check. A value is
   in range when it has no bit in [wide]: the bits above the field, or the
   sign bit of a field as wide as the [int]. *)
(* The checks of {!build_bf_accessor_writer}, in order, once one has failed:
   the word's span, then the value's range. *)
let[@inline never] bf_set_failed buf p n ~width value =
  if outside buf p n then out_of_bounds ()
  else Types.check_unsigned_encode ~bits:width value

let build_bf_accessor_writer base byte_off shift width =
  let mask = (1 lsl width) - 1 in
  let clear_mask = lnot (mask lsl shift) in
  let wide = if width >= Sys.int_size then min_int else lnot mask in
  match base with
  | U8 ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 1 || value land wide <> 0 then
          bf_set_failed buf p 1 ~width value
        else
          Unchecked.set_u8 buf p
            (Unchecked.u8 buf p land clear_mask lor (value lsl shift))
  | U16 Little ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 2 || value land wide <> 0 then
          bf_set_failed buf p 2 ~width value
        else
          Unchecked.set_u16le buf p
            (Unchecked.u16le buf p land clear_mask lor (value lsl shift))
  | U16 Big ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 2 || value land wide <> 0 then
          bf_set_failed buf p 2 ~width value
        else
          Unchecked.set_u16be buf p
            (Unchecked.u16be buf p land clear_mask lor (value lsl shift))
  | U32 Little when not Bitfield.int_holds_u32 ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 4 || value land wide <> 0 then
          bf_set_failed buf p 4 ~width value
        else Bitfield.u32_field_set_le buf p shift mask value
  | U32 Big when not Bitfield.int_holds_u32 ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 4 || value land wide <> 0 then
          bf_set_failed buf p 4 ~width value
        else Bitfield.u32_field_set_be buf p shift mask value
  | U32 Little ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 4 || value land wide <> 0 then
          bf_set_failed buf p 4 ~width value
        else
          Bitfield.set_u32_le buf p
            (Bitfield.u32_le buf p land clear_mask lor (value lsl shift))
  | U32 Big ->
      fun buf off value ->
        let p = off + byte_off in
        if outside buf p 4 || value land wide <> 0 then
          bf_set_failed buf p 4 ~width value
        else
          Bitfield.set_u32_be buf p
            (Bitfield.u32_be buf p land clear_mask lor (value lsl shift))

let build_bf_clear base byte_off =
 fun buf off -> bf_write_base base buf (off + byte_off) 0

(* Add field [name] and the fields its sub-codec brings ([nested]) to a scope
   listed newest first. A codec's own field shadows a sub-codec's field of the
   same name, as in the 3D struct EverParse checks, and the first sub-codec to
   bring a name keeps it. Every entry stays, since its position numbers a slot,
   but an entry that loses its name has none, so each name is one field however
   the scope is searched. *)
let extend_scope name own nested prev =
  let name = Some name in
  let hide (_, r) = (None, r) in
  let prev =
    List.map (fun ((n, _) as e) -> if n = name then hide e else e) prev
  in
  let taken n = n = name || List.mem_assoc n prev in
  let nested =
    List.map
      (fun ((n, _) as e) -> if n <> None && taken n then hide e else e)
      nested
  in
  nested @ ((name, own) :: prev)

let unbound_check_ref name =
  Fmt.invalid_arg "Codec: unbound field ref %S in a field constraint or action"
    name

let unbound_where_ref name =
  Fmt.invalid_arg "Codec: unbound field ref %S in a where clause" name

(* [idx], noting each slot it hands out in [used]. *)
let used_idx used idx name =
  let i = idx name in
  Option.iter (fun i -> Hashtbl.replace used i ()) i;
  i

let build_idx readers =
  let rev_readers = List.rev readers in
  fun name ->
    let rec find i = function
      | [] -> None
      | (n, _) :: _ when n = Some name -> Some i
      | _ :: rest -> find (i + 1) rest
    in
    find 0 rev_readers

(* Collect local variable names from action statements *)
let rec action_vars acc = function
  | Types.Var (name, _) -> name :: acc
  | Types.If (_, then_, else_) -> (
      let acc = List.fold_left action_vars acc then_ in
      match else_ with
      | Some stmts -> List.fold_left action_vars acc stmts
      | None -> acc)
  | _ -> acc

(* Every leaf of [e] that names something: a parameter handle, or a field by
   name. *)
let rec iter_refs : type a.
    param:(Param.packed -> unit) -> field:(string -> unit) -> a expr -> unit =
 fun ~param ~field -> function
  | Param_ref p -> param (Param.Pack p)
  | Ref (_, name) -> field name
  | Add (a, b)
  | Sub (a, b)
  | Mul (a, b)
  | Div (a, b)
  | Mod (a, b)
  | Land (a, b)
  | Lor (a, b)
  | Lxor (a, b)
  | Lsl (a, b)
  | Lsr (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Land64 (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Lsr64 (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Lt (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Le (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Gt (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Ge (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Eq (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Ne (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | And (a, b) | Or (a, b) ->
      iter_refs ~param ~field a;
      iter_refs ~param ~field b
  | Not a -> iter_refs ~param ~field a
  | Lnot a -> iter_refs ~param ~field a
  | Cast (_, a) -> iter_refs ~param ~field a
  | If_then_else (c, t, e) ->
      iter_refs ~param ~field c;
      iter_refs ~param ~field t;
      iter_refs ~param ~field e
  | Int _ | Int64 _ | Bool _ | Sizeof _ | Sizeof_this | Field_pos -> ()
  | Previous (first, a) ->
      iter_refs ~param ~field first;
      iter_refs ~param ~field a

let iter_param_refs f e = iter_refs ~param:f ~field:ignore e

let rec iter_param_refs_stmt ~assign f = function
  | Types.Assign (p, e) ->
      assign (Param.Pack p);
      iter_param_refs f e
  | Types.Field_assign (_, _, e) -> iter_param_refs f e
  | Types.Extern_call (_, _) | Types.Field_pos_32 _ -> ()
  | Types.Return e -> iter_param_refs f e
  | Types.Abort -> ()
  | Types.If (c, t, e) ->
      iter_param_refs f c;
      List.iter (iter_param_refs_stmt ~assign f) t;
      Option.iter (List.iter (iter_param_refs_stmt ~assign f)) e
  | Types.Var (_, e) -> iter_param_refs f e

let iter_param_refs_action ~assign f = function
  | Types.Success stmts | Types.Act stmts ->
      List.iter (iter_param_refs_stmt ~assign f) stmts

(* Every parameter and field name the expressions inside [typ] read: sizes,
   counts, presence conditions, tags and [where] conditions. An embedded
   sub-codec's parameters are the outer codec's to bind, so they are reported;
   its field names are its own, so they are not. *)
let rec iter_typ_refs : type a.
    assign:(Param.packed -> unit) ->
    param:(Param.packed -> unit) ->
    field:(string -> unit) ->
    a typ ->
    unit =
 fun ~assign ~param ~field typ ->
  let walk t = iter_typ_refs ~assign ~param ~field t in
  let expr e = iter_refs ~param ~field e in
  match typ with
  | Byte_array { size } | Byte_slice { size } -> expr size
  | Byte_array_where { size; cond; _ } ->
      expr size;
      expr cond
  | Uint_var { size; _ } -> expr size
  | Zeroterm_at_most { size } -> expr size
  | Single_elem { size; elem; _ } ->
      expr size;
      walk elem
  | Array { len; elem; _ } ->
      expr len;
      walk elem
  | Repeat { size; elem; _ } ->
      expr size;
      walk elem
  | Where { cond; inner } ->
      expr cond;
      walk inner
  | Optional { present; inner } ->
      expr present;
      walk inner
  | Optional_or { present; inner; _ } ->
      expr present;
      walk inner
  | Apply { typ = t; args } ->
      walk t;
      List.iter (fun (Types.Pack_expr e) -> expr e) args
  | Map { inner; _ } -> walk inner
  | Enum { base; _ } -> walk base
  | Casetype { tag; cases; _ } ->
      walk tag;
      List.iter (fun (Types.Case_branch { cb_inner; _ }) -> walk cb_inner) cases
  | Union { on; cases; _ } ->
      expr on;
      List.iter (fun (Types.Case_branch { cb_inner; _ }) -> walk cb_inner) cases
  | Codec { codec_struct; _ } ->
      iter_params_fields ~assign param codec_struct.fields codec_struct.where
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ | Int8 | Int16 _ | Int32 _ | Int64 _
  | Float32 _ | Float64 _ | Bits _ | Unit | All_bytes | All_zeros | Zeroterm
  | Struct _ | Type_ref _ | Qualified_ref _ | Der _ | Cbor _ ->
      ()

and iter_param_refs_typ : type a.
    assign:(Param.packed -> unit) -> (Param.packed -> unit) -> a typ -> unit =
 fun ~assign f typ -> iter_typ_refs ~assign ~param:f ~field:ignore typ

and iter_params_fields ~assign f fields where =
  List.iter
    (fun (Types.Field fld) ->
      iter_param_refs_typ ~assign f fld.field_typ;
      Option.iter (iter_param_refs f) fld.constraint_;
      Option.iter (iter_param_refs_action ~assign f) fld.action)
    fields;
  Option.iter (iter_param_refs f) where

let iter_param_refs_fields f fields where =
  iter_params_fields ~assign:f f fields where

let iter_typ_field_refs f typ =
  iter_typ_refs ~assign:ignore ~param:ignore ~field:f typ

(* The check pass sees an output parameter as the actions before each field
   left it; the read phase sees one value throughout. They agree when no
   expression reads an output parameter, or when every field that assigns one
   comes before every field that reads one. *)
let param_use fields =
  let exception Found in
  let output (Param.Pack p) = if p.Types.mutable_ then raise Found in
  let found f = match f () with () -> false | exception Found -> true in
  let reads (Types.Field fld) =
    found (fun () -> iter_param_refs_typ ~assign:ignore output fld.field_typ)
  in
  let assigns (Types.Field fld) =
    found (fun () ->
        iter_param_refs_typ ~assign:output ignore fld.field_typ;
        Option.iter (iter_param_refs_action ~assign:output ignore) fld.action)
  in
  let rec go read = function
    | [] -> if read then Settled else Stable
    | fld :: rest ->
        let read = read || reads fld in
        if read && assigns fld then Unsettled else go read rest
  in
  go false fields

(* Kept at top level: as a local closure the scan would be heap-allocated on
   every terminator search, and a repeat of NUL-terminated elements searches
   once per element on a count the sender picks through the byte budget. *)

(* Byte size of a casetype tag. The tag is always a fixed-size scalar int, so
   the common widths answer directly: [field_wire_size] would box a [Some n]
   per call, and a casetype element reads its tag size on every iteration. *)
let tag_byte_size : type a. a typ -> int =
 fun typ ->
  match typ with
  | Uint8 | Int8 -> 1
  | Uint16 _ | Int16 _ -> 2
  | Uint32 _ | Int32 _ -> 4
  | Uint64 _ | Int64 _ -> 8
  | _ -> ( match field_wire_size typ with Some n -> n | None -> assert false)

(* Read one element of a typ at a given buffer position. Used by Repeat. *)
let rec read_elem : type a. a typ -> runtime -> Input_end.t -> bytes -> int -> a
    =
 fun typ runtime input_end buf off ->
  match typ with
  | Uint8 -> UInt8.get buf off
  | Uint16 Little -> UInt16.le buf off
  | Uint16 Big -> UInt16.be buf off
  | Uint32 Little -> UInt32.le buf off
  | Uint32 Big -> UInt32.be buf off
  | Uint64 Little -> UInt64.le buf off
  | Uint64 Big -> UInt64.be buf off
  | Int8 -> SInt8.get buf off
  | Int16 Little -> SInt16.le buf off
  | Int16 Big -> SInt16.be buf off
  | Int32 Little -> SInt32.le buf off
  | Int32 Big -> SInt32.be buf off
  | Int64 Little -> Bytes.get_int64_le buf off
  | Int64 Big -> Bytes.get_int64_be buf off
  | Float32 Little -> Float32.of_bits (Bytes.get_int32_le buf off)
  | Float32 Big -> Float32.of_bits (Bytes.get_int32_be buf off)
  | Float64 Little -> Int64.float_of_bits (Bytes.get_int64_le buf off)
  | Float64 Big -> Int64.float_of_bits (Bytes.get_int64_be buf off)
  | Uint_var { size = Int n; endian } -> Uint_var.read endian buf off n
  | Codec { codec_decode; _ } -> codec_decode runtime input_end buf off
  | Map { inner; decode; index_bound; _ } ->
      Types.map_decode ~index_bound decode ~at:off
        (read_elem inner runtime input_end buf off)
  | Where { inner; _ } -> read_elem inner runtime input_end buf off
  | Enum { base; cases; closed; _ } ->
      (* Applied whole rather than through [enum_check]: an element's check runs
         per element, and staging one here would allocate the closure per
         element too (the integer view included), on a count the sender picks
         through the byte budget. *)
      let v = read_elem base runtime input_end buf off in
      if closed then
        (* A base whose values all fit the native int cannot raise on the way to
           its integer view, so it skips the relocating handler entirely. *)
        if Types.int_view_is_total base then
          Types.check_enum_decode ~at:off ~cases (Types.int_of_exn base v)
        else
          Types.relocate_at ~at:off (fun () ->
              Types.check_enum_decode ~at:off ~cases (Types.int_of_exn base v));
      v
  | Casetype { tag; cases; _ } ->
      let tag_val = read_elem tag runtime input_end buf off in
      read_case_body ~at:off ~tag cases tag_val runtime input_end buf
        (off + tag_byte_size tag)
  | Unit -> ()
  (* NUL-terminated string element: the bytes up to (not including) the NUL. *)
  | Zeroterm ->
      let nul =
        zeroterm_nul_pos buf ~first:off ~limit:(Input_end.to_int input_end)
      in
      Bytes.sub_string buf off (nul - off)
  (* Same, bounded to a fixed [n]-byte region (the element spans the whole
     region; the value is the bytes up to the NUL within it). *)
  | Zeroterm_at_most { size = Int n } ->
      let nul = zeroterm_nul_pos buf ~first:off ~limit:(off + n) in
      Bytes.sub_string buf off (nul - off)
  (* Fixed-size byte spans as repeat / array elements: a list of n-byte
     chunks. The size is the element's own constant width. *)
  | Byte_array { size = Int n } -> Bytes.sub_string buf off n
  | Byte_array_where { size = Int n; elt_var; cond; test } ->
      refined_span_read
        (Eval.byte_test ~elt_var ~cond test)
        buf ~first:off ~len:n
  | Byte_slice { size = Int n } -> Slice.make_or_eod buf ~first:off ~length:n
  (* A lone bitfield occupies its base word; extract the value at its bit
     offset. *)
  | Bits { width; base; bit_order } ->
      let total = bf_base_total_bits base in
      let shift = Bitfield.shift ~bit_order ~total ~bits_used:0 ~width in
      build_bf_reader base 0 shift width buf off
  (* A fixed-count array inside a [nested] region (or a casetype case body):
     decode each element at its stride. *)
  | Array { len = Int n; elem; seq = Seq_map s } -> (
      match field_wire_size elem with
      | None ->
          Fmt.invalid_arg "Wire.array: element %s has no stride to read at"
            (field_shape elem)
      | Some esz ->
          let acc = Stdlib.ref s.empty in
          for i = 0 to n - 1 do
            acc :=
              s.add !acc
                (read_elem elem runtime input_end buf (off + (i * esz)))
          done;
          s.finish !acc)
  (* A nested region as an element: decode its inner at the region start; the
     enclosing region size (padding) is accounted for by the caller. *)
  | Single_elem { elem; _ } -> read_elem elem runtime input_end buf off
  | _ ->
      Fmt.invalid_arg "Wire.repeat: no element reader for %s" (field_shape typ)

(* Dispatch a casetype's matched case body. A top-level recursion rather than a
   [let rec find] inside [read_elem]: the inner form would allocate a fresh
   closure on every casetype element decoded. *)
and read_case_body : type a k.
    at:int ->
    tag:k typ ->
    (a, k) case_branch list ->
    k ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    a =
 fun ~at ~tag cases tag_val runtime input_end buf body_off ->
  match cases with
  | [] ->
      (* No branch matched the discriminant. [tag] is integer-typed in the
         common case (a version/type field); a non-integer (string) tag has no
         [int] form and reports index 0. *)
      raise_invalid_tag ~at (Option.value ~default:0 (Eval.int_of tag tag_val))
  | Case_branch { cb_tag = Some t; cb_inner; cb_inject; _ } :: _
    when t = tag_val ->
      cb_inject tag_val (read_elem cb_inner runtime input_end buf body_off)
  | Case_branch { cb_tag = None; cb_inner; cb_inject; _ } :: _ ->
      cb_inject tag_val (read_elem cb_inner runtime input_end buf body_off)
  | _ :: rest ->
      read_case_body ~at ~tag rest tag_val runtime input_end buf body_off

(* Write one element of a typ at a given buffer position. Used by Repeat. *)
let rec write_elem : type a. a typ -> runtime -> bytes -> int -> a -> unit =
 fun typ runtime buf off v ->
  match typ with
  | Uint8 -> UInt8.set buf off v
  | Uint16 Little -> UInt16.set_le buf off v
  | Uint16 Big -> UInt16.set_be buf off v
  | Uint32 Little -> UInt32.set_le buf off v
  | Uint32 Big -> UInt32.set_be buf off v
  | Uint64 Little -> UInt64.set_le buf off v
  | Uint64 Big -> UInt64.set_be buf off v
  | Int8 -> SInt8.set buf off v
  | Int16 Little -> SInt16.set_le buf off v
  | Int16 Big -> SInt16.set_be buf off v
  | Int32 Little -> Types.set_int32_le buf off v
  | Int32 Big -> Types.set_int32_be buf off v
  | Int64 Little -> Bytes.set_int64_le buf off v
  | Int64 Big -> Bytes.set_int64_be buf off v
  | Float32 Little -> Bytes.set_int32_le buf off (Float32.to_bits v)
  | Float32 Big -> Bytes.set_int32_be buf off (Float32.to_bits v)
  | Float64 Little -> Bytes.set_int64_le buf off (Int64.bits_of_float v)
  | Float64 Big -> Bytes.set_int64_be buf off (Int64.bits_of_float v)
  | Uint_var { size = Int n; endian } -> Uint_var.write endian buf off n v
  | Codec { codec_encode; _ } -> ignore (codec_encode v runtime buf off : int)
  | Map { inner; encode; _ } -> write_elem inner runtime buf off (encode v)
  | Where { inner; _ } -> write_elem inner runtime buf off v
  | Enum { base; _ } -> write_elem base runtime buf off v
  | Unit -> ()
  (* Casetype reuses the full field encoder (tag + dispatched body); the
     repeat loop advances by [elem_size_of], so the returned offset is
     discarded here. *)
  | Casetype _ ->
      (* Two steps, as in [Codec_compile]: one over-saturated call across an
         opaque module boundary allocates per extra argument. *)
      let encode = build_field_encoder_ctx typ in
      ignore (encode runtime buf off v : int)
  (* NUL-terminated string element: the bytes followed by a NUL terminator. *)
  | Zeroterm ->
      let n = String.length v in
      Bytes.blit_string v 0 buf off n;
      Bytes.set_uint8 buf (off + n) 0
  (* Fixed-size byte spans: the field encoder blits the constant width and
     returns the advanced offset, which the repeat loop recomputes. *)
  | Byte_array { size = Int _ } ->
      let encode = build_field_encoder typ in
      ignore (encode buf off v : int)
  | Byte_slice { size = Int _ } ->
      let encode = build_field_encoder typ in
      ignore (encode buf off v : int)
  | _ ->
      Fmt.invalid_arg "Wire.repeat: no element writer for %s" (field_shape typ)

(* Compute the wire size of one element at a buffer position. Used by Repeat
   for variable-size elements. *)
let rec elem_size_of : type a.
    a typ -> runtime -> Input_end.t -> bytes -> int -> int =
 fun typ runtime input_end buf off ->
  match typ with
  | Codec { codec_size_of; _ } -> codec_size_of runtime input_end buf off
  | Casetype { tag; cases; _ } ->
      let tag_size = tag_byte_size tag in
      (* The position comes from a preceding length field, so a truncated
         buffer can put the tag past the end. *)
      check_read_bounds input_end ~at:off ~width:tag_size;
      let tag_val = read_elem tag runtime input_end buf off in
      tag_size
      + size_case_body ~at:off ~tag cases tag_val runtime input_end buf
          (off + tag_size)
  | Map { inner; _ } -> elem_size_of inner runtime input_end buf off
  | Where { inner; _ } -> elem_size_of inner runtime input_end buf off
  (* Bytes up to the NUL plus the one-byte terminator. *)
  | Zeroterm ->
      let nul =
        zeroterm_nul_pos buf ~first:off ~limit:(Input_end.to_int input_end)
      in
      nul - off + 1
  (* A bounded NUL-terminated string spans its whole fixed [n]-byte region. *)
  | Zeroterm_at_most { size = Int n } -> n
  (* A lone bitfield occupies its base word. *)
  | Bits { base; _ } -> bf_base_byte_size base
  (* A nested region spans its whole fixed size, regardless of the inner. *)
  | Single_elem { size = Int n; _ } -> n
  | _ -> (
      match field_wire_size typ with
      | Some n -> n
      | None ->
          Fmt.invalid_arg "Wire.repeat: element %s has no determinable size"
            (field_shape typ))

(* Wire size of a casetype's matched case body. Top-level for the same reason
   as [read_case_body]: a per-call [let rec find] would allocate a closure on
   every element. *)
and size_case_body : type a k.
    at:int ->
    tag:k typ ->
    (a, k) case_branch list ->
    k ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    int =
 fun ~at ~tag cases tag_val runtime input_end buf body_off ->
  match cases with
  | [] ->
      raise_invalid_tag ~at (Option.value ~default:0 (Eval.int_of tag tag_val))
  | Case_branch { cb_tag = Some t; cb_inner; _ } :: _ when t = tag_val ->
      elem_size_of cb_inner runtime input_end buf body_off
  | Case_branch { cb_tag = None; cb_inner; _ } :: _ ->
      elem_size_of cb_inner runtime input_end buf body_off
  | _ :: rest ->
      size_case_body ~at ~tag rest tag_val runtime input_end buf body_off

(* The field refs of an action that [compile_stmt] resolves. *)
let rec iter_stmt_field_refs f = function
  | Types.Assign (_, e) | Types.Var (_, e) -> iter_refs ~param:ignore ~field:f e
  | Types.Return e -> iter_refs ~param:ignore ~field:f e
  | Types.If (c, then_, else_) ->
      iter_refs ~param:ignore ~field:f c;
      List.iter (iter_stmt_field_refs f) then_;
      Option.iter (List.iter (iter_stmt_field_refs f)) else_
  | Types.Field_assign _ | Types.Extern_call _ | Types.Field_pos_32 _
  | Types.Abort ->
      ()

(* The names a field adds to the scope of later fields and of the [where]
   clause, as [apply_compiled] adds them: an embedded sub-codec brings its own
   fields along. *)
let rec nested_names : type a. a typ -> string list = function
  | Codec { codec_field_readers; _ } -> List.map fst codec_field_readers
  | Map { inner; _ } -> nested_names inner
  | Enum { base; _ } -> nested_names base
  | Where { inner; _ } -> nested_names inner
  | _ -> []

(* How the check walk gets at an element's checks without keeping the value.

   [By_reading] is the derived answer: run the element's own reader and drop
   what it built. It cannot disagree with decode, because it is decode, so it is
   the default for anything not deliberately classified otherwise.

   [Value_only] says the reader's only product is the value it hands back, so on
   the check walk there is nothing left for it to do: a fixed-width byte span
   re-slices or copies bytes the budget prologue has already bounded to the
   buffer, a NUL-terminated one's terminator search has run in [size_of_elem]
   before the reader is called, and a 64-bit or floating-point scalar is one
   unchecked read of a word inside the same bounded budget.

   [By] says the element type carries its own validator, which a sub-codec does.

   The last two are departures from derivation, and each is a claim about a
   reader that [Codec.validate_exn] agreeing with [Codec.decode] is what keeps
   honest. *)
type 'a elem_strategy =
  | By_reading
  | Value_only
  | By of (runtime -> Input_end.t -> bytes -> int -> unit)

(* An array's walk: every element checked at its own stride. Top level and
   partially applied while the strategy is chosen, so no closure is built per
   element. *)
let array_elem_check ~n ~esz check runtime input_end buf off =
  for i = 0 to n - 1 do
    check runtime input_end buf (off + (i * esz))
  done

(* Run the matched case's check. Mirrors [read_case_body], on cases whose
   bodies already carry their check, and is a top-level recursion for the same
   reason: an inner [let rec find] would allocate a closure per casetype
   checked. *)
let rec dispatch_case_check : type k.
    at:int ->
    tag:k typ ->
    (k option * (runtime -> Input_end.t -> bytes -> int -> unit)) list ->
    k ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    unit =
 fun ~at ~tag cases tag_val runtime input_end buf body_off ->
  match cases with
  | [] ->
      raise_invalid_tag ~at (Option.value ~default:0 (Eval.int_of tag tag_val))
  | (Some t, _) :: rest when t <> tag_val ->
      dispatch_case_check ~at ~tag rest tag_val runtime input_end buf body_off
  | (_, check) :: _ -> check runtime input_end buf body_off

(* A casetype's check: read the discriminant, then run the selected body's
   check where the body starts. The tag's own extent was bounded before the
   walk was reached -- by the budget for a repeat element, by the field's size
   expression ([elem_size_of], which guards the tag) for a field. *)
let casetype_elem_check : type k.
    tag:k typ ->
    (k option * (runtime -> Input_end.t -> bytes -> int -> unit)) list ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    unit =
 fun ~tag cases runtime input_end buf off ->
  let tag_val = read_elem tag runtime input_end buf off in
  dispatch_case_check ~at:off ~tag cases tag_val runtime input_end buf
    (off + tag_byte_size tag)

(* Every constructor is listed and there is deliberately no [| _ -> ...]: a typ
   added later must not pick a strategy by falling through, since picking
   [Value_only] for a reader that checks something is how [Codec.validate_exn] comes
   to accept what [Codec.decode] rejects. Adding one stops the build until
   somebody chooses.

   Exhaustiveness only catches a typ arriving. Moving one that is already here,
   [Codec] out of [By] into [By_reading] above all, type-checks and keeps every
   verdict intact, because reading an element and dropping it reaches the same
   answer by building the record first. What catches that is
   [test_repeat_validate_allocation_is_bounded] in [test/test_codec.ml], which
   validates one repeat at two byte budgets and requires the words per call to
   come out equal, with a sub-codec among the element types it measures.

   A container has nothing of its own to check, so its strategy is its
   contents': reading one to drop it builds the sequence, the region's value or
   the case body first, and for a sub-codec body that is exactly the record
   [codec_validate] exists not to build. Putting one back on [By_reading] also
   type-checks and keeps every verdict;
   [test_container_subcodec_validate_no_alloc] is what catches it, by measuring
   a sub-codec through each container against the same sub-codec as a plain
   field. *)
let rec elem_strategy : type a. a typ -> a elem_strategy = function
  | Codec { codec_validate; _ } -> By codec_validate
  | Byte_array { size = Int _ } | Byte_slice { size = Int _ } | Zeroterm ->
      Value_only
  | Uint64 _ | Int64 _ | Float32 _ | Float64 _ -> Value_only
  | Single_elem { elem; _ } -> By (elem_check elem)
  | Array { len = Int n; elem; _ } -> (
      match field_wire_size elem with
      (* No stride to walk at. Leave it to [read_elem], which is where the
         missing element size is reported. *)
      | None -> By_reading
      | Some esz -> (
          match elem_strategy elem with
          | Value_only -> Value_only
          | By_reading | By _ -> By (array_elem_check ~n ~esz (elem_check elem))
          ))
  | Casetype { tag; cases; _ } ->
      By (casetype_elem_check ~tag (case_checks cases))
  | Uint8 | Uint16 _ | Uint32 _ | Int8 | Int16 _ | Int32 _ | Uint_var _ | Bits _
  | Unit | All_bytes | All_zeros | Zeroterm_at_most _ | Where _ | Array _
  | Byte_array _ | Byte_array_where _ | Byte_slice _ | Enum _ | Struct _
  | Type_ref _ | Qualified_ref _ | Map _ | Apply _ | Optional _ | Optional_or _
  | Repeat _ | Union _ | Der _ | Cbor _ ->
      By_reading

(* The element check the walk runs. Skipping a value-only reader keeps the span
   out of the heap, and letting a sub-codec check itself keeps the record out of
   it: the element count comes from the byte budget, which comes from a length
   field, so anything built per element is a multiplier the sender sizes on the
   path a server runs once per packet. This is the C's element loop, which calls
   the element validator and keeps one position. *)
and elem_check : type a. a typ -> runtime -> Input_end.t -> bytes -> int -> unit
    =
 fun typ ->
  match elem_strategy typ with
  | Value_only -> fun _runtime _input_end _buf _off -> ()
  | By check -> check
  | By_reading ->
      fun runtime input_end buf off ->
        ignore (read_elem typ runtime input_end buf off : a)

(* A casetype's cases with each body's check already chosen, so dispatching one
   is a tag comparison and a call. *)
and case_checks : type a k.
    (a, k) case_branch list ->
    (k option * (runtime -> Input_end.t -> bytes -> int -> unit)) list =
 fun cases ->
  List.map
    (fun (Case_branch { cb_tag; cb_inner; _ }) -> (cb_tag, elem_check cb_inner))
    cases
