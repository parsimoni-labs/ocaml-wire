open Types
module Slice = Bytesrw.Bytes.Slice
open Codec_leaf
open Codec_repr

let bf_base_byte_size = Bitfield.byte_size
let bf_base_total_bits = Bitfield.total_bits
let bf_base_equal = Bitfield.equal
let bf_write_base = Bitfield.write_word

let equal_bit_order (a : Types.bit_order) (b : Types.bit_order) =
  match (a, b) with
  | Msb_first, Msb_first | Lsb_first, Lsb_first -> true
  | Msb_first, Lsb_first | Lsb_first, Msb_first -> false

(* The match on [base] runs once, when the codec is built. The word reads are
   unchecked, so the caller has checked that the word lies in the buffer. *)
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

(* The [View.set] writer, one closure per base, range-checks as
   {!build_bf_writer} does. It leaves the buffer untouched when it raises, so
   the word's span is checked first, then the range. A value is in range when
   it has no bit in [wide]: the bits above the field, or the sign bit of a
   field as wide as the [int]. *)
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

(* A codec's own field shadows a sub-codec's field of the same name, as in the
   3D struct EverParse checks, and the first sub-codec to bring a name keeps
   it. *)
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
  | Types.Var (name, _) | Types.Field_pos_32 name -> name :: acc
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

exception No_label

(* The case a tag of label [w] selects: the first labelled [w], or a default
   before it. Top-level recursions, as a [let rec find] inside a reader would
   allocate a closure per casetype it reads. *)
let rec case_of_label : type a k.
    at:int -> (a, k) case_branch list -> int -> (a, k) case_branch =
 fun ~at cases w ->
  match cases with
  | [] -> raise_invalid_tag ~at w
  | (Case_branch { cb_label = Label l; _ } as c) :: rest ->
      if l = w then c else case_of_label ~at rest w
  | (Case_branch { cb_label = Default; _ } as c) :: _ -> c
  | Case_branch { cb_label = Wide _; _ } :: rest -> case_of_label ~at rest w

(* The case a tag whose wire value [w] the native int does not hold selects.
   [Invalid_tag] has no integer for it, and reports [0]. *)
let rec case_of_wide : type a k.
    at:int -> (a, k) case_branch list -> int64 -> (a, k) case_branch =
 fun ~at cases w ->
  match cases with
  | [] -> raise_invalid_tag ~at 0
  | (Case_branch { cb_label = Wide l; _ } as c) :: rest ->
      if Int64.equal l w then c else case_of_wide ~at rest w
  | (Case_branch { cb_label = Default; _ } as c) :: _ -> c
  | Case_branch { cb_label = Label _; _ } :: rest -> case_of_wide ~at rest w

(* The case of a tag no case is labelled with: the default. A tag of no
   integer reports [0]. *)
let rec default_case : type a k.
    at:int -> (a, k) case_branch list -> (a, k) case_branch =
 fun ~at -> function
  | [] -> raise_invalid_tag ~at 0
  | (Case_branch { cb_label = Default; _ } as c) :: _ -> c
  | _ :: rest -> default_case ~at rest

(* The label of the first case of tag [v], for a tag with no integer view. *)
let rec value_label : type a k. (a, k) case_branch list -> k -> int =
 fun cases v ->
  match cases with
  | [] -> raise_notrace No_label
  | Case_branch { cb_tag = Some t; cb_label = Label l; _ } :: _ when t = v -> l
  | _ :: rest -> value_label rest v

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
          Types.check_enum_decode ~at:off ~cases (Types.to_int base v)
        else
          Types.relocate_at ~at:off (fun () ->
              Types.check_enum_decode ~at:off ~cases (Types.to_int base v));
      v
  | Casetype { tag; cases; _ } -> (
      match select_case ~tag cases runtime input_end buf off with
      | Case_branch { cb_tag; cb_inner; cb_inject; _ } ->
          let k =
            match cb_tag with
            | Some k -> k
            | None -> read_elem tag runtime input_end buf off
          in
          cb_inject k
            (read_elem cb_inner runtime input_end buf (off + tag_byte_size tag))
      )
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

(* The integer a tag with an integer view holds on the wire, which 3D's switch
   compares with each case's label. The tag's checks run, an enum's membership
   and a lookup's bound; a map's decoder does not. Raises
   [Types.Wide_value] on a value the native int does not hold. *)
and wire_label : type k. k typ -> runtime -> Input_end.t -> bytes -> int -> int
    =
 fun typ runtime input_end buf off ->
  match typ with
  | Map { inner; index_bound = None; _ } ->
      wire_label inner runtime input_end buf off
  | Map { inner; index_bound = Some bound; _ } -> (
      match wire_label inner runtime input_end buf off with
      | w when w >= 0 && w < bound -> w
      | w -> raise_invalid_tag ~at:off w
      | exception Types.Wide_value _ ->
          (* Beyond the bound: refused as the lookup's decoder refuses it. *)
          Types.relocate_at ~at:off (fun () ->
              Types.to_int inner (read_elem inner runtime input_end buf off)))
  | Where { inner; _ } -> wire_label inner runtime input_end buf off
  | _ ->
      Types.int_view ~fail:Types.wide_value typ
        (read_elem typ runtime input_end buf off)

and tag_label : type a k.
    tag:k typ ->
    (a, k) case_branch list ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    int =
 fun ~tag cases runtime input_end buf off ->
  if Types.is_int_representable tag then
    wire_label tag runtime input_end buf off
  else value_label cases (read_elem tag runtime input_end buf off)

(* The case the tag at [off] selects. *)
and select_case : type a k.
    tag:k typ ->
    (a, k) case_branch list ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    (a, k) case_branch =
 fun ~tag cases runtime input_end buf off ->
  match tag_label ~tag cases runtime input_end buf off with
  | w -> case_of_label ~at:off cases w
  | exception Types.Wide_value w -> case_of_wide ~at:off cases w
  | exception No_label -> default_case ~at:off cases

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
      let (Case_branch { cb_inner; _ }) =
        select_case ~tag cases runtime input_end buf off
      in
      tag_size + elem_size_of cb_inner runtime input_end buf (off + tag_size)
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

(* The field refs of an action that [compile_stmt] resolves. *)
let rec iter_stmt_field_refs f = function
  | Types.Assign (_, e) | Types.Var (_, e) -> iter_refs ~param:ignore ~field:f e
  | Types.Return e -> iter_refs ~param:ignore ~field:f e
  | Types.If (c, then_, else_) ->
      iter_refs ~param:ignore ~field:f c;
      List.iter (iter_stmt_field_refs f) then_;
      Option.iter (List.iter (iter_stmt_field_refs f)) else_
  | Types.Extern_call _ | Types.Field_pos_32 _ | Types.Abort -> ()

(* The names a field adds to the scope of later fields and of the [where]
   clause, as [apply_compiled] adds them: an embedded sub-codec brings its own
   fields along. *)
let rec nested_names : type a. a typ -> string list = function
  | Codec { codec_field_readers; _ } -> List.map fst codec_field_readers
  | Map { inner; _ } -> nested_names inner
  | Enum { base; _ } -> nested_names base
  | Where { inner; _ } -> nested_names inner
  | _ -> []

(* How the check walk reaches an element's checks without keeping its value.
   [By_reading] runs the element's reader and drops the result, so it cannot
   disagree with decode. [Value_only] marks a reader whose only product is its
   value: a fixed-width byte span the budget has bounded, a NUL-terminated
   span whose terminator search ran in [size_of_elem], a 64-bit or
   floating-point scalar. [By] is the element type's own validator, which a
   sub-codec has. *)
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

(* The check of the case of label [w], as [case_of_label] selects it, on the
   labels the native int holds and the defaults, each with its body's check. *)
let rec check_of_label ~at checks w =
  match checks with
  | [] -> raise_invalid_tag ~at w
  | (None, check) :: _ -> check
  | (Some l, check) :: rest ->
      if l = w then check else check_of_label ~at rest w

(* The same on the labels the native int does not hold. *)
let rec check_of_wide ~at checks w =
  match checks with
  | [] -> raise_invalid_tag ~at 0
  | (None, check) :: _ -> check
  | (Some l, check) :: rest ->
      if Int64.equal l w then check else check_of_wide ~at rest w

let rec default_check ~at = function
  | [] -> raise_invalid_tag ~at 0
  | (None, check) :: _ -> check
  | _ :: rest -> default_check ~at rest

type check = runtime -> Input_end.t -> bytes -> int -> unit

(* A casetype's check: read the tag's label, then run the selected body's
   check where the body starts. The tag's extent was bounded before, by the
   budget for a repeat element and by [elem_size_of] for a field. A tag with an
   integer view compares its value on the wire. *)
let int_casetype_check ~tag ~wide checks runtime input_end buf off =
  let check =
    match wire_label tag runtime input_end buf off with
    | w -> check_of_label ~at:off checks w
    | exception Types.Wide_value w -> check_of_wide ~at:off wide w
  in
  check runtime input_end buf (off + tag_byte_size tag)

(* A tag with no integer view compares the label of the first case of its
   value. *)
let value_casetype_check ~tag cases checks runtime input_end buf off =
  let check =
    match value_label cases (read_elem tag runtime input_end buf off) with
    | w -> check_of_label ~at:off checks w
    | exception No_label -> default_check ~at:off checks
  in
  check runtime input_end buf (off + tag_byte_size tag)

(* No wildcard: a new typ must choose its strategy, since [Value_only] on a
   reader that checks something makes [Codec.validate_exn] accept what
   [Codec.decode] rejects. A container's strategy is its contents', so the walk
   never builds its sequence, region value or case body. A strategy that
   builds per element keeps every verdict; the allocation tests of
   [test/test_codec_alloc.ml] catch it. *)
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
      let checks, wide = case_checks cases in
      if Types.is_int_representable tag then
        By (int_casetype_check ~tag ~wide checks)
      else By (value_casetype_check ~tag cases checks)
  (* A map's [decode] is the caller's code, which no check calls: its wire
     value is checked. A lookup's checks its index, and runs. *)
  | Map { inner; index_bound = None; _ } -> (
      match elem_strategy inner with
      | Value_only -> Value_only
      | By_reading | By _ -> By (elem_check inner))
  | Uint8 | Uint16 _ | Uint32 _ | Int8 | Int16 _ | Int32 _ | Uint_var _ | Bits _
  | Unit | All_bytes | All_zeros | Zeroterm_at_most _ | Where _ | Array _
  | Byte_array _ | Byte_array_where _ | Byte_slice _ | Enum _ | Struct _
  | Type_ref _ | Qualified_ref _ | Map _ | Apply _ | Optional _ | Optional_or _
  | Repeat _ | Union _ | Der _ | Cbor _ ->
      By_reading

(* The element check the walk runs, which builds nothing per element: the
   element count comes from a length field the sender picks. This is the C's
   element loop, which calls the element validator and keeps one position. *)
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
   is an integer comparison and a call: the cases the native int labels and
   the defaults, then the cases it does not label and the defaults. *)
and case_checks : type a k.
    (a, k) case_branch list ->
    (int option * check) list * (int64 option * check) list =
 fun cases ->
  let checks =
    List.map
      (fun (Case_branch { cb_label; cb_inner; _ }) ->
        (cb_label, elem_check cb_inner))
      cases
  in
  ( List.filter_map
      (function
        | Label l, check -> Some (Some l, check)
        | Default, check -> Some (None, check)
        | Wide _, _ -> None)
      checks,
    List.filter_map
      (function
        | Wide w, check -> Some (Some w, check)
        | Default, check -> Some (None, check)
        | Label _, _ -> None)
      checks )
