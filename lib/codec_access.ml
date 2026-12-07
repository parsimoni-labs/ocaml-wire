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

(* The staged reader of a span of bytes whose size the record gives. *)
let span_staged_reader : type a.
    a typ ->
    field_access ->
    (runtime -> Input_end.t -> bytes -> int -> a) option =
 fun typ access ->
  match access with
  | Variable { off; size_fn } ->
      let read = span_reader typ in
      Some
        (fun runtime input_end buf base ->
          let first = base + off and sz = size_fn runtime input_end buf base in
          check_span_bounds input_end ~first ~sz;
          read buf ~first ~len:sz)
  | Variable_dynamic { off_fn; size_fn } ->
      let read = span_reader typ in
      Some
        (fun runtime input_end buf base ->
          let first = base + off_fn runtime input_end buf base in
          let sz = size_fn runtime input_end buf base in
          check_span_bounds input_end ~first ~sz;
          read buf ~first ~len:sz)
  | Fixed _ | Dynamic _ | Bitfield _ -> None

(* The staged reader of a field of type [typ] that [access] places, or [None]
   for a shape with none, which only the compiled record reads. Each read
   checks that the bytes it takes lie in the input, so bytes too short for the
   field are a [Parse_error] like any other bad input. *)
let rec build_staged_reader : type a.
    a typ ->
    field_access ->
    (runtime -> Input_end.t -> bytes -> int -> a) option =
 fun typ access ->
  match (typ, access) with
  | Bits _, Bitfield { base; byte_off; shift; width } ->
      let read = build_bf_accessor_reader base byte_off shift width in
      let n = bf_base_byte_size base in
      Some
        (fun _runtime input_end buf base ->
          check_read_bounds input_end ~at:(base + byte_off) ~width:n;
          read buf base)
  | _, Fixed off ->
      let bounds = field_bounds typ in
      Option.map
        (fun read runtime input_end buf base ->
          bounds input_end (base + off);
          read runtime input_end buf base)
        (field_reader_ctx typ off)
  | _, Dynamic fn ->
      let bounds = field_bounds typ in
      Option.map
        (fun reader_at_0 runtime input_end buf base ->
          let at = base + fn runtime input_end buf base in
          bounds input_end at;
          reader_at_0 runtime input_end buf at)
        (field_reader_ctx typ 0)
  | ( (Byte_slice _ | Byte_array _ | Byte_array_where _),
      (Variable _ | Variable_dynamic _) ) ->
      span_staged_reader typ access
  | Where { inner; _ }, _ -> build_staged_reader inner access
  | Enum { base; cases; closed; _ }, _ ->
      let check =
        enum_check ~base ~to_int:(Types.int_of_exn base) cases closed
      in
      let at = access_at access in
      Option.map
        (fun read runtime input_end buf base ->
          check
            ~at:(at runtime input_end buf base)
            (read runtime input_end buf base))
        (build_staged_reader base access)
  | Map { inner; decode; index_bound; _ }, _ -> (
      let read = build_staged_reader inner access in
      match index_bound with
      | None ->
          Option.map
            (fun read runtime input_end buf base ->
              decode (read runtime input_end buf base))
            read
      | Some _ ->
          let decode = Types.map_decode ~index_bound decode in
          let at = access_at access in
          Option.map
            (fun read runtime input_end buf base ->
              decode
                ~at:(at runtime input_end buf base)
                (read runtime input_end buf base))
            read)
  | _, (Bitfield _ | Variable _ | Variable_dynamic _) -> None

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

(* The zero of a type: what a view reads a field as where the bytes written
   after its check no longer hold it. [0] for a number, the first value a
   closed enum lists, empty bytes, an absent
   option, an empty sequence, the first case of a casetype or a union, a
   sub-record each of whose fields holds its zero, and a map's decode of the
   zero of its wire type, which raises what that decode raises. A type no
   binary record reads has none. *)
let rec zero : type a. a typ -> a = function
  | Uint8 -> UInt8.zero
  | Uint16 _ -> UInt16.zero
  | Uint32 _ -> UInt32.zero
  | Uint64 _ -> UInt64.zero
  | Int8 -> SInt8.zero
  | Int16 _ -> SInt16.zero
  | Int32 _ -> SInt32.zero
  | Int64 _ -> 0L
  | Float32 _ -> 0.
  | Float64 _ -> 0.
  | Uint_var _ -> Optint.Int63.zero
  | Bits _ -> 0
  | Unit -> ()
  | Struct _ -> ()
  | All_bytes -> ""
  | All_zeros -> ""
  | Zeroterm -> ""
  | Zeroterm_at_most _ -> ""
  | Byte_array _ -> ""
  | Byte_array_where _ -> ""
  | Byte_slice _ -> Slice.eod
  | Where { inner; _ } -> zero inner
  | Enum { base; cases = (_, n) :: _; closed = true; _ } -> Types.of_int base n
  | Enum { base; _ } -> zero base
  | Single_elem { elem; _ } -> zero elem
  | Apply { typ; _ } -> zero typ
  | Optional _ -> None
  | Optional_or { default; _ } -> default
  | Array { seq = Seq_map { empty; finish; _ }; _ } -> finish empty
  | Repeat { seq = Seq_map { empty; finish; _ }; _ } -> finish empty
  | Map { inner; decode; _ } -> decode (zero inner)
  | Casetype { tag; cases; name } -> first_case ~name tag cases
  | Union { tag; cases; name; _ } -> first_case ~name tag cases
  | Codec { codec_ref = Codec_ref c; _ } -> c.zero ()
  | (Codec _ | Type_ref _ | Qualified_ref _ | Der _ | Cbor _) as typ ->
      no_field_reader typ

and first_case : type a k. name:string -> k typ -> (a, k) case_branch list -> a
    =
 fun ~name tag -> function
  | Case_branch { cb_tag; cb_inner; cb_inject; _ } :: _ ->
      let k = match cb_tag with Some k -> k | None -> zero tag in
      cb_inject k (zero cb_inner)
  | [] -> Fmt.invalid_arg "casetype %S has no case" name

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

(* Whether [exn] is what a read raises on bytes that no longer hold its
   field: the end of input, a check its value fails, a walk that does not
   take it. A [map]'s decode raises its own exceptions, which are not. *)
let no_longer_held = function
  | Types.Unwalked -> true
  | exn -> Types.is_parse_error exn

(* The decode a view reads a map over a closed [enum] through, where bytes
   written after the check may hold a value the enum does not list, which a
   [variants] decode refuses: such a value reads as [zero ()]. A dense enum
   decodes its cases once, into a table a read indexes. *)
let rec view_decode : type w a. w typ -> (w -> a) -> (unit -> a) -> w -> a =
 fun inner decode zero ->
  match inner with
  | Where { inner; _ } -> view_decode inner decode zero
  | Enum { base; cases; closed = true; _ } -> (
      let valid = List.map snd cases in
      let lo = List.fold_left min max_int valid
      and hi = List.fold_left max min_int valid in
      if lo <= hi && hi - lo < 4096 && Types.int_view_is_total base then (
        let z = zero () and of_int = Types.of_int base in
        let values = Array.make (hi - lo + 1) z in
        List.iter (fun n -> values.(n - lo) <- decode (of_int n)) valid;
        match base with
        | Bits _ -> fun n -> if n >= lo && n <= hi then values.(n - lo) else z
        | Uint8 ->
            fun w ->
              let n = UInt8.to_int w in
              if n >= lo && n <= hi then values.(n - lo) else z
        | _ ->
            let to_int = Types.int_of_exn base in
            fun w ->
              let n = to_int w in
              if n >= lo && n <= hi then values.(n - lo) else z)
      else fun w ->
        match decode w with
        | v -> v
        | exception exn when no_longer_held exn -> zero ())
  | _ -> decode

(* [read buf r], or the zero of [typ] where the bytes no longer hold the
   field. *)
let or_zero typ read buf r =
  match read buf r with
  | v -> v
  | exception exn when no_longer_held exn -> zero typ
