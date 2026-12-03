(* How a single field is read and written in place, staged from its type and
   its place in the record: the readers and writers of [Codec.get] and
   [View.set]. *)

open Types
module Slice = Bytesrw.Bytes.Slice
open Codec_leaf
open Codec_repr
open Codec_elem
open Codec_compile

(* The [width] bytes of a field of type [typ] at [at] lie in the input, where
   the type has a width; a type without one checks the bytes it reads. *)
let field_bounds typ =
  match field_wire_size typ with
  | Some width -> fun input_end at -> check_read_bounds input_end ~at ~width
  | None -> fun _ _ -> ()

(* The value of the [len] bytes at [first] of a byte field. *)
let span_reader : type a. a typ -> bytes -> first:int -> len:int -> a = function
  | Byte_slice _ ->
      fun buf ~first ~len -> Slice.make_or_eod buf ~first ~length:len
  | Byte_array _ -> fun buf ~first ~len -> Bytes.sub_string buf first len
  | Byte_array_where { elt_var; cond; test; _ } ->
      refined_span_reader ~elt_var ~cond ~test
  | _ -> invalid_arg "Gen.with_field_reader: not a byte field"

(* Build a staged reader from field type and access info. Each read checks
   that the bytes it takes lie in the input, so bytes too short for the field
   are a [Parse_error] like any other bad input.
   For Fixed: use build_field_reader which handles Where/Enum/Map.
   For Bitfield: the GADT ensures 'a = int via Bits constructor.
   For Dynamic: compute offset at read time. *)
let rec build_staged_reader : type a.
    a typ -> field_access -> runtime -> Input_end.t -> bytes -> int -> a =
 fun typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      let read = build_bf_accessor_reader base byte_off shift width in
      let n = bf_base_byte_size base in
      fun _runtime input_end buf base ->
        check_read_bounds input_end ~at:(base + byte_off) ~width:n;
        read buf base
  | _, Fixed off ->
      let read = build_field_reader_ctx typ off in
      let bounds = field_bounds typ in
      fun runtime input_end buf base ->
        bounds input_end (base + off);
        read runtime input_end buf base
  | _, Dynamic fn ->
      let reader_at_0 = build_field_reader_ctx typ 0 in
      let bounds = field_bounds typ in
      fun runtime input_end buf base ->
        let at = base + fn runtime input_end buf base in
        bounds input_end at;
        reader_at_0 runtime input_end buf at
  | ( (Byte_slice _ | Byte_array _ | Byte_array_where _),
      Variable { off; size_fn } ) ->
      let read = span_reader typ in
      fun runtime input_end buf base ->
        let first = base + off and sz = size_fn runtime input_end buf base in
        check_span_bounds input_end ~first ~sz;
        read buf ~first ~len:sz
  | ( (Byte_slice _ | Byte_array _ | Byte_array_where _),
      Variable_dynamic { off_fn; size_fn } ) ->
      let read = span_reader typ in
      fun runtime input_end buf base ->
        let first = base + off_fn runtime input_end buf base in
        let sz = size_fn runtime input_end buf base in
        check_span_bounds input_end ~first ~sz;
        read buf ~first ~len:sz
  | Where { inner; _ }, _ -> build_staged_reader inner access
  | Enum { base; cases; closed; _ }, _ ->
      let read = build_staged_reader base access in
      let check =
        enum_check ~base ~to_int:(Types.int_of_exn base) cases closed
      in
      let at = access_at access in
      fun runtime input_end buf base ->
        check
          ~at:(at runtime input_end buf base)
          (read runtime input_end buf base)
  | Map { inner; decode; index_bound; _ }, _ -> (
      let read = build_staged_reader inner access in
      match index_bound with
      | None ->
          fun runtime input_end buf base ->
            decode (read runtime input_end buf base)
      | Some _ ->
          let decode = Types.map_decode ~index_bound decode in
          let at = access_at access in
          fun runtime input_end buf base ->
            decode
              ~at:(at runtime input_end buf base)
              (read runtime input_end buf base))
  | _, Bitfield _ ->
      invalid_arg
        "Gen.with_field_reader: non-bitfield type with bitfield access"
  | _, Variable _ | _, Variable_dynamic _ ->
      invalid_arg "Gen.with_field_reader: unsupported variable-size field type"

(* Every leaf encoder checks the value before it writes a byte, so it puts
   down the whole field or nothing. A composite one writes part by part: a
   sub-codec validates the record it has just laid down, a casetype writes its
   tag ahead of its body, an array walks its elements one at a time. Any of
   those can raise with bytes already in the buffer. *)
let rec encoder_writes_before_checking : type a. a typ -> bool = function
  | Codec _ | Casetype _ | Union _ | Array _ | Repeat _ -> true
  | Single_elem { elem; _ } -> encoder_writes_before_checking elem
  | Map { inner; _ } -> encoder_writes_before_checking inner
  | Where { inner; _ } -> encoder_writes_before_checking inner
  | Enum { base; _ } -> encoder_writes_before_checking base
  | Optional { inner; _ } -> encoder_writes_before_checking inner
  | Optional_or { inner; _ } -> encoder_writes_before_checking inner
  | Apply { typ; _ } -> encoder_writes_before_checking typ
  | _ -> false

(* [View.set] promises the buffer is untouched when it raises, so a writer
   that can raise mid-field keeps a copy of the bytes it is about to replace
   and puts them back. The width is the value-driven size the record encoder
   budgets the same field with, clipped to what the buffer holds so a short
   buffer still fails through the encoder's own message. *)
let field_writer : type a. a typ -> Types.eval_ctx -> bytes -> int -> a -> unit
    =
 fun typ ->
  let encode = build_field_encoder_ctx typ in
  if not (encoder_writes_before_checking typ) then fun runtime buf off value ->
    ignore (encode runtime buf off value : int)
  else fun runtime buf off value ->
    let room = Bytes.length buf - off in
    let saved =
      if off >= 0 && room > 0 then
        Bytes.sub buf off (min (Types.size_of_typ_value runtime typ value) room)
      else Bytes.empty
    in
    match encode runtime buf off value with
    | _ -> ()
    | exception e ->
        let n = Bytes.length saved in
        if n > 0 then Bytes.blit saved 0 buf off n;
        raise e

(* Build a staged writer from field type and access info. *)
let rec build_staged_writer : type a.
    a typ -> field_access -> runtime -> bytes -> int -> a -> unit =
 fun typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      let write = build_bf_accessor_writer base byte_off shift width in
      fun _runtime buf base value -> write buf base value
  | _, Fixed off ->
      let encode = field_writer typ in
      fun runtime buf base value -> encode runtime buf (base + off) value
  | _, Dynamic fn ->
      let encode = field_writer typ in
      fun runtime buf base value ->
        let off = fn runtime (Input_end.of_bytes buf) buf base in
        encode runtime buf (base + off) value
  (* A field whose size is only known at run time still owns exactly that many
     bytes: writing the value's length instead would overwrite the fields that
     follow. Check before blitting, with the same error [Codec.encode] gives. *)
  | Byte_slice _, Variable { off; size_fn } ->
      fun runtime buf base value ->
        let src = (value : Slice.t) in
        let len = Slice.length src in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        Bytes.blit (Slice.bytes src) (Slice.first src) buf (base + off) len
  | Byte_array _, Variable { off; size_fn } ->
      fun runtime buf base value ->
        let s = (value : string) in
        let len = String.length s in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        Bytes.blit_string s 0 buf (base + off) len
  | Byte_array_where { elt_var; cond; test; _ }, Variable { off; size_fn } ->
      let check = Eval.check_byte_refinement ~elt_var ~cond ~test in
      fun runtime buf base value ->
        let s = (value : string) in
        let len = String.length s in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        check s;
        Bytes.blit_string s 0 buf (base + off) len
  | Byte_slice _, Variable_dynamic { off_fn; size_fn } ->
      fun runtime buf base value ->
        let fo = off_fn runtime (Input_end.of_bytes buf) buf base in
        let src = (value : Slice.t) in
        let len = Slice.length src in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        Bytes.blit (Slice.bytes src) (Slice.first src) buf (base + fo) len
  | Byte_array _, Variable_dynamic { off_fn; size_fn } ->
      fun runtime buf base value ->
        let fo = off_fn runtime (Input_end.of_bytes buf) buf base in
        let s = (value : string) in
        let len = String.length s in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        Bytes.blit_string s 0 buf (base + fo) len
  | ( Byte_array_where { elt_var; cond; test; _ },
      Variable_dynamic { off_fn; size_fn } ) ->
      let check = Eval.check_byte_refinement ~elt_var ~cond ~test in
      fun runtime buf base value ->
        let fo = off_fn runtime (Input_end.of_bytes buf) buf base in
        let s = (value : string) in
        let len = String.length s in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        check s;
        Bytes.blit_string s 0 buf (base + fo) len
  | Where { inner; _ }, _ -> build_staged_writer inner access
  | Enum { base; _ }, _ -> build_staged_writer base access
  | Map { inner; encode; _ }, _ ->
      let write = build_staged_writer inner access in
      fun runtime buf base value -> write runtime buf base (encode value)
  | _, Bitfield _ ->
      invalid_arg "View.set: non-bitfield type with bitfield access"
  | _, Variable _ | _, Variable_dynamic _ ->
      invalid_arg "View.set: unsupported variable-size field type"

(* Fast accessor variants never construct or inspect an evaluation context.
   Returning [None] keeps parameter-dependent and compound layouts on the
   context-threaded path above. *)
let rec build_immediate_staged_reader : type a.
    a typ -> field_access -> (bytes -> int -> a) option =
 fun typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      Some (build_bf_accessor_reader base byte_off shift width)
  | _, Fixed off -> build_immediate_reader typ off
  | Where { inner; _ }, _ -> build_immediate_staged_reader inner access
  | Enum { base; cases; closed; _ }, _ -> (
      match build_immediate_staged_reader base access with
      | None -> None
      | Some read ->
          let check =
            enum_check ~base ~to_int:(Types.int_of_exn base) cases closed
          in
          let off = immediate_access_off access in
          Some (fun buf base -> check ~at:(base + off) (read buf base)))
  | Map { inner; decode; index_bound; _ }, _ -> (
      match build_immediate_staged_reader inner access with
      | None -> None
      | Some read ->
          let decode = Types.map_decode ~index_bound decode in
          let off = immediate_access_off access in
          Some (fun buf base -> decode ~at:(base + off) (read buf base)))
  | _ -> None

let rec build_immediate_staged_writer : type a.
    a typ -> field_access -> (bytes -> int -> a -> unit) option =
 fun typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      Some (build_bf_accessor_writer base byte_off shift width)
  | _, Fixed off -> build_immediate_setter typ off
  | Where { inner; _ }, _ -> build_immediate_staged_writer inner access
  | Enum { base; _ }, _ -> build_immediate_staged_writer base access
  | Map { inner; encode; _ }, _ -> (
      match build_immediate_staged_writer inner access with
      | None -> None
      | Some write -> Some (fun buf base value -> write buf base (encode value))
      )
  | _ -> None

(* The bytes from a record's offset to the end of a field at a constant
   offset, for a reader that needs no context: the field's own bytes. *)
let immediate_extent : type a. a typ -> field_access -> (int * int) option =
 fun typ access ->
  match access with
  | Bitfield { base; byte_off; _ } -> Some (byte_off, bf_base_byte_size base)
  | Fixed off -> Option.map (fun w -> (off, w)) (field_wire_size typ)
  | Dynamic _ | Variable _ | Variable_dynamic _ -> None

(* A closed enum's answer for the value [value] it does not list. *)
let[@inline never] invalid_enum name ~at cases value =
  Error
    {
      at;
      field = [ name ];
      kind = Invalid_enum { value; valid = Types.enum_values cases };
    }

let rec build_immediate_get : type a.
    name:string -> a typ -> field_access -> a get option =
 fun ~name typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      build_bf_get ~name base byte_off shift width
  | Where { inner; _ }, _ -> build_immediate_get ~name inner access
  | Enum { base; closed = false; _ }, _ -> build_immediate_get ~name base access
  | Enum { base; cases; closed = true; _ }, _ when Types.int_view_is_total base
    -> (
      match build_immediate_get ~name base access with
      | None -> None
      | Some get ->
          let off = immediate_access_off access in
          let to_int = Types.int_of_exn base in
          Some
            (fun buf at ->
              match get buf at with
              | Ok v as r ->
                  let i = to_int v in
                  if Types.enum_case_member cases i then r
                  else invalid_enum name ~at:(at + off) cases i
              | Error _ as e -> e))
  | Map { inner; decode; index_bound; _ }, _ -> (
      match
        ( build_immediate_staged_reader inner access,
          immediate_extent inner access )
      with
      | Some read, Some (off, width) ->
          (* The decoder is the caller's, so its parse errors are caught. *)
          let decode = Types.map_decode ~index_bound decode in
          let stop = off + width in
          Some
            (fun buf at ->
              if at < 0 || at > Bytes.length buf - stop then
                short_field name ~base:at ~at:(at + off) ~width buf
              else
                match decode ~at:(at + off) (read buf at) with
                | d -> Ok d
                | exception exn when Types.is_parse_error exn ->
                    let e = Types.parse_error_of exn in
                    Error { e with field = name :: e.field })
      | _ -> None)
  | Enum _, _ -> None
  | _, Fixed off -> Codec_leaf.build_immediate_get ~name typ off
  | _ -> None

(* {1 What a view reads and writes a type as} *)

(* What a read answers where the bytes written after the check move its
   field out of the buffer: [0] for an integer, empty bytes, an absent
   option. [None] for a type with no such value, such as a map whose decoder
   refuses its wire zero. *)
let rec zero_of : type a. a typ -> a option = function
  | Uint8 -> Some UInt8.zero
  | Uint16 _ -> Some UInt16.zero
  | Uint32 _ -> Some UInt32.zero
  | Uint64 _ -> Some UInt64.zero
  | Int8 -> Some SInt8.zero
  | Int16 _ -> Some SInt16.zero
  | Int32 _ -> Some SInt32.zero
  | Int64 _ -> Some 0L
  | Float32 _ -> Some 0.
  | Float64 _ -> Some 0.
  | Uint_var _ -> Some Optint.Int63.zero
  | Bits _ -> Some 0
  | Unit -> Some ()
  | All_bytes -> Some ""
  | All_zeros -> Some ""
  | Zeroterm -> Some ""
  | Zeroterm_at_most _ -> Some ""
  | Byte_array _ -> Some ""
  | Byte_array_where _ -> Some ""
  | Byte_slice _ -> Some Slice.eod
  | Where { inner; _ } -> zero_of inner
  | Enum { base; _ } -> zero_of base
  | Single_elem { elem; _ } -> zero_of elem
  | Apply { typ; _ } -> zero_of typ
  | Optional _ -> Some None
  | Optional_or { default; _ } -> Some default
  | Array { seq = Seq_map { empty; finish; _ }; _ } -> Some (finish empty)
  | Repeat { seq = Seq_map { empty; finish; _ }; _ } -> Some (finish empty)
  | Map { inner; decode; _ } -> (
      match zero_of inner with
      | Some w -> (
          match decode w with
          | v -> Some v
          | exception (Invalid_argument _ | Failure _ | Not_found) -> None
          | exception exn when Types.is_parse_error exn -> None)
      | None -> None)
  | Casetype _ | Union _ | Struct _ | Type_ref _ | Qualified_ref _ | Codec _
  | Der _ | Cbor _ ->
      None

(* The type a view reads a field as, under the [where] and [enum] the check
   made: a view reads what is there, as the module [Wire_ocaml] writes does. *)
let rec read_as : type a. a typ -> a typ = function
  | Where { inner; _ } -> read_as inner
  | Enum { base; _ } -> read_as base
  | t -> t

(* A type whose every value is valid bytes, with nothing to check: a
   number, a bit slice, a span of constant size. *)
let rec unchecked : type a. a typ -> bool = function
  | Uint8 | Uint16 _ | Uint32 _ | Uint64 _ | Int8 | Int16 _ | Int32 _ | Int64 _
  | Float32 _ | Float64 _ | Bits _ | Unit ->
      true
  | Byte_array { size = Int _ } | Byte_slice { size = Int _ } -> true
  | Map { inner; index_bound = None; _ } -> unchecked inner
  | _ -> false

(* The type a write puts down: the bytes of the value, its [where] and
   [enum] left to the check of the record, which answers their error. *)
let rec write_as : type a. a typ -> a typ = function
  | Where { inner; _ } -> write_as inner
  | Enum { base; _ } -> write_as base
  | Byte_array_where { size; _ } -> Byte_array { size }
  | Map m -> Map { m with inner = write_as m.inner }
  | t -> t

let[@inline never] wrong_length name ~expected ~got =
  Fmt.invalid_arg "View.set: field %S: expected %d bytes, got %d" name expected
    got

(* The length a span of constant size requires of its value, which its type
   states whatever the bytes. *)
let rec length_check : type a. string -> a typ -> (a -> unit) option =
 fun name typ ->
  let exactly n got = if got <> n then wrong_length name ~expected:n ~got in
  match typ with
  | Byte_array { size = Int n } -> Some (fun v -> exactly n (String.length v))
  | Byte_array_where { size = Int n; _ } ->
      Some (fun v -> exactly n (String.length v))
  | Byte_slice { size = Int n } -> Some (fun v -> exactly n (Slice.length v))
  | Map { inner; encode; _ } ->
      Option.map (fun c v -> c (encode v)) (length_check name inner)
  | _ -> None

(* The size of the region a field hands the record it holds. *)
let rec region_size : type s. s typ -> int expr option = function
  | Single_elem { size; _ } -> Some size
  | Optional { inner; _ } -> region_size inner
  | Optional_or { inner; _ } -> region_size inner
  | _ -> None

(* A read that answers [zero] where its field has left the buffer, or
   refuses with [Invalid_argument] for a type with no zero. *)
let[@inline never] no_zero name =
  Fmt.invalid_arg
    "View.get: field %S no longer lies in the buffer, and its type has no zero"
    name

(* A staged read raises [Invalid_argument] on bytes outside the buffer. *)
let left_the_buffer = function
  | Invalid_argument _ | Types.Unwalked -> true
  | exn -> Types.is_parse_error exn

let or_zero name zero read buf r =
  match read buf r with
  | v -> v
  | exception exn when left_the_buffer exn -> (
      match zero with Some z -> z | None -> no_zero name)
