open Types
module Slice = Bytesrw.Bytes.Slice
open Codec_leaf
open Codec_repr
open Codec_elem

(* A [compiled_field] is the plan for appending one field to a record: the
   per-type [compile_*] helpers build it and [apply_compiled] applies it. *)
type ('a, 'r) compiled_field = {
  raw_reader : runtime -> Input_end.t -> bytes -> int -> 'a;
  raw_writer : 'r -> runtime -> bytes -> int -> int -> int;
      (* [raw_writer v runtime buf base write_off] writes the field at
         [write_off] and is the offset after it; [base] is the record's, for
         the checks that read the record. *)
  extra_writers : ('r -> runtime -> bytes -> int -> int -> int) list;
      (* Writers run before [raw_writer], such as the clearing of a new
         bitfield base word; each returns [write_off] unchanged. *)
  field_access : field_access;
  size_delta : int; (* added to [min_size] *)
  next_off : next_off; (* new [next_off] *)
  bf_after : bf_codec_state option;
  int_reader : runtime -> Input_end.t -> bytes -> int -> int;
      (* Entry stored in [field_readers] under the field name; const 0 for
         composite types that have no int-array slot of their own. *)
  nested_readers : field_reader list;
      (* Embedded sub-codec field readers, shifted into the parent frame. *)
  validator_off : int; (* [-1] when the byte offset is dynamic *)
  populate : slots -> runtime -> Input_end.t -> bytes -> int -> unit;
      (* Pre-built populate function for the int-array validator path; the
         slot index (n_fields at the time the field is compiled) is baked
         in. Composite types use a no-op. *)
}

(* Parameter-free slice of the record state that [compile_field] needs. Kept
   separate so the per-type helpers do not need polymorphic recursion across
   the record's 'f type. *)
type layout_ctx = {
  next_off : next_off;
  fixed_prefix : int ref;
  bf : bf_codec_state option;
  field_readers : field_reader list;
  typed_readers : typed_reader list;
  field_at : string -> (runtime -> Input_end.t -> bytes -> int -> int) option;
      (* Where an earlier field's bytes start, by name: what a field that
         rejects another field's value reports as the place of the failure. *)
  n_fields : int;
}

let layout_ctx_of : type f r. (f, r) record -> layout_ctx =
 fun (Record r) ->
  {
    next_off = r.next_off;
    fixed_prefix = r.fixed_prefix;
    bf = r.r_bf;
    field_readers = r.field_readers;
    typed_readers = r.typed_readers;
    field_at =
      (fun name ->
        Option.map
          (fun (_id, access) -> access_at access)
          (List.assoc_opt name r.field_access_rev));
    n_fields = r.n_fields;
  }

let static_off_of (ctx : layout_ctx) : int option =
  match ctx.next_off with Static n -> Some n | Dynamic _ -> None

(* Where the next field starts, counted from the record base; [next_off_pos]
   counts from the buffer. *)
let next_off_rel : next_off -> runtime -> Input_end.t -> bytes -> int -> int =
  function
  | Static n -> fun _runtime _input_end _buf _base -> n
  | Dynamic f ->
      fun runtime input_end buf base -> f runtime input_end buf base - base

let off_fn_of (ctx : layout_ctx) = next_off_rel ctx.next_off

(* An expression of the record that [ctx] lays out, its [sizeof_this] the
   record's fixed prefix: one constant for the whole description, as 3D's
   [sizeof (this)] is, read once the last field is in. *)
let compile_ctx_expr (ctx : layout_ctx) e =
  compile_expr ~sizeof_this:ctx.fixed_prefix ctx.field_readers e

(* A presence condition, as {!compile_ctx_expr} an expression. *)
let compile_presence (ctx : layout_ctx) e =
  compile_bool_expr ~sizeof_this:ctx.fixed_prefix ~wide:ctx.typed_readers
    ctx.field_readers e

(* Byte offset a field's check step runs at: a real static offset when known,
   the [-1] sentinel otherwise. *)
let validator_off_of (ctx : layout_ctx) : int =
  match ctx.next_off with Static n -> n | Dynamic _ -> -1

(* Field access that stores a constant or dynamic offset, based on [ctx]. *)
let fixed_or_dynamic_fa (ctx : layout_ctx) : field_access =
  match ctx.next_off with
  | Static n -> Fixed n
  | Dynamic _ -> Dynamic (off_fn_of ctx)

let require_static_off (ctx : layout_ctx) ~what : int =
  match ctx.next_off with
  | Static n -> n
  | Dynamic _ ->
      invalid_arg
        ("add_field: " ^ what ^ " after variable-size field not supported")

(* Mirrors EverParse's [sum_size], which is what resolves 3D's [sizeof(this)]:
   while every field so far is fixed the count is the running offset, the first
   field with a dynamic extent freezes it at the offset that field starts from,
   and nothing after it moves the count again. *)
let note_fixed_prefix ~before ~after cell =
  match (before, after) with
  | Static _, Static n -> cell := n
  | Static n, Dynamic _ -> cell := n
  | Dynamic _, _ -> ()

let advance_next_off (no : next_off) (n : int) : next_off =
  match no with
  | Static k -> Static (k + n)
  | Dynamic f ->
      Dynamic
        (fun runtime input_end buf base ->
          offset_add (f runtime input_end buf base) n)

let null_int_reader : runtime -> Input_end.t -> bytes -> int -> int =
 fun _runtime _input_end _buf _base -> 0

let no_populate : slots -> runtime -> Input_end.t -> bytes -> int -> unit =
 fun _arr _runtime _input_end _buf _base -> ()

(* A sub-codec field's check runs the sub-codec's own validator where the
   field sits, as the generated C calls the nested struct's validator. It fills
   no int slot: no expression reads a record-typed field. *)
let sub_codec_populate ~codec_validate ~off_fn :
    slots -> runtime -> Input_end.t -> bytes -> int -> unit =
 fun _arr runtime input_end buf base ->
  codec_validate runtime input_end buf (base + off_fn runtime input_end buf base)

(* Reader+writer pair for a Codec-or-scalar inner type placed at the current
   frame offset. Extracted so [compile_optional] and [compile_optional_or]
   share it. *)
let inner_codec_accessors : type w.
    w typ ->
    layout_ctx ->
    (runtime -> Input_end.t -> bytes -> int -> w)
    * (runtime -> bytes -> int -> w -> int) =
 fun inner ctx ->
  let field_off_static = static_off_of ctx in
  let field_off_fn = off_fn_of ctx in
  let reader : runtime -> Input_end.t -> bytes -> int -> w =
    match inner with
    | Codec { codec_decode; _ } -> (
        match field_off_static with
        | Some fo ->
            fun runtime input_end buf base ->
              codec_decode runtime input_end buf (base + fo)
        | None ->
            fun runtime input_end buf base ->
              let fo = field_off_fn runtime input_end buf base in
              codec_decode runtime input_end buf (base + fo))
    | _ -> (
        match field_off_static with
        | Some fo ->
            let reader = build_field_reader_ctx inner fo in
            fun runtime input_end buf base -> reader runtime input_end buf base
        | None ->
            let reader_at_0 = build_field_reader_ctx inner 0 in
            fun runtime input_end buf base ->
              let fo = field_off_fn runtime input_end buf base in
              reader_at_0 runtime input_end buf (base + fo))
  in
  (* Writer takes the absolute byte position to write at. The caller
     gets this from the threaded [write_off]; no buffer-driven
     [off_fn] lookup happens on the encode path. *)
  let writer : runtime -> bytes -> int -> w -> int =
    match inner with
    | Codec { codec_encode; _ } ->
        fun runtime buf off iv -> codec_encode iv runtime buf off
    | _ ->
        fun runtime buf off iv ->
          let encode = build_field_encoder_ctx inner in
          encode runtime buf off iv
  in
  (reader, writer)

let build_nested_readers ctx readers =
  match static_off_of ctx with
  | Some fo ->
      List.map
        (fun (n, reader) ->
          ( n,
            fun runtime input_end buf base ->
              reader runtime input_end buf (base + fo) ))
        readers
  | None ->
      let off_fn = off_fn_of ctx in
      List.map
        (fun (n, reader) ->
          ( n,
            fun runtime input_end buf base ->
              reader runtime input_end buf
                (base + off_fn runtime input_end buf base) ))
        readers

(* Each per-type helper builds the [compiled_field] of its case; constraints
   and actions are added by [apply_compiled]. *)
let compile_bits : type r.
    layout_ctx ->
    (int, r) field ->
    int ->
    bitfield_base ->
    bit_order ->
    (int, r) compiled_field =
 fun ctx fld width base bit_order ->
  let total = bf_base_total_bits base in
  let static_off = require_static_off ctx ~what:"bitfields" in
  let base_byte_size = bf_base_byte_size base in
  let is_continuation =
    match ctx.bf with
    | Some bf ->
        bf_base_equal bf.base base
        && equal_bit_order bf.bit_order bit_order
        && bf.bits_used + width <= bf.total_bits
    | None -> false
  in
  let base_off, bits_used, size_delta, extra_writers =
    if is_continuation then
      match ctx.bf with
      | Some bf -> (bf.base_off, bf.bits_used, 0, [])
      | None -> assert false
    else
      let clear_at = build_bf_clear base 0 in
      ( static_off,
        0,
        base_byte_size,
        [
          (fun _v _runtime buf _base write_off ->
            clear_at buf write_off;
            write_off);
        ] )
  in
  let shift = Bitfield.shift ~bit_order ~total ~bits_used ~width in
  let read = build_bf_reader base base_off shift width in
  let raw_reader _runtime _input_end buf base = read buf base in
  let raw_writer_inner = build_bf_writer base 0 shift width in
  let get = fld.get in
  let back, advance =
    if is_continuation then (base_byte_size, 0) else (0, base_byte_size)
  in
  let raw_writer v _runtime buf _base write_off =
    raw_writer_inner buf (write_off - back) (get v);
    write_off + advance
  in
  {
    raw_reader;
    raw_writer;
    extra_writers;
    field_access = Bitfield { base; byte_off = base_off; shift; width };
    size_delta;
    next_off = Static (static_off + size_delta);
    bf_after =
      Some
        {
          base;
          bit_order;
          base_off;
          bits_used = bits_used + width;
          total_bits = total;
        };
    int_reader = raw_reader;
    nested_readers = [];
    (* Errors name the word, which a later field's cursor is past. *)
    validator_off = base_off;
    populate = build_populate fld.typ ctx.n_fields raw_reader;
  }

let compile_codec_variable : type a r.
    layout_ctx ->
    get:(r -> a) ->
    codec_decode:(runtime -> Input_end.t -> bytes -> int -> a) ->
    codec_validate:(runtime -> Input_end.t -> bytes -> int -> unit) ->
    codec_encode:(a -> runtime -> bytes -> int -> int) ->
    codec_min_size:int ->
    codec_size_of:(runtime -> Input_end.t -> bytes -> int -> int) ->
    nested_readers:field_reader list ->
    (a, r) compiled_field =
 fun ctx ~get ~codec_decode ~codec_validate ~codec_encode ~codec_min_size
     ~codec_size_of ~nested_readers ->
  let off_fn, (field_access : field_access), validator_off =
    match ctx.next_off with
    | Static n ->
        let size_fn runtime input_end buf base =
          codec_size_of runtime input_end buf (base + n)
        in
        ( (fun _runtime _input_end _buf _base -> n),
          Variable { off = n; size_fn },
          n )
    | Dynamic prev_end ->
        let off_fn runtime input_end buf base =
          prev_end runtime input_end buf base - base
        in
        let size_fn runtime input_end buf base =
          codec_size_of runtime input_end buf
            (base + off_fn runtime input_end buf base)
        in
        (off_fn, Variable_dynamic { off_fn; size_fn }, -1)
  in
  let size_fn =
    match field_access with
    | Variable { size_fn; _ } -> size_fn
    | Variable_dynamic { size_fn; _ } -> size_fn
    | _ -> assert false
  in
  {
    raw_reader =
      (fun runtime input_end buf base ->
        codec_decode runtime input_end buf
          (base + off_fn runtime input_end buf base));
    raw_writer =
      (fun v runtime buf _base write_off ->
        codec_encode (get v) runtime buf write_off);
    extra_writers = [];
    field_access;
    (* The sub-codec always holds at least its own [min_size]. *)
    size_delta = codec_min_size;
    next_off =
      Dynamic
        (fun runtime input_end buf base ->
          offset_add
            (base + off_fn runtime input_end buf base)
            (size_fn runtime input_end buf base));
    bf_after = None;
    int_reader = null_int_reader;
    nested_readers;
    validator_off;
    populate = sub_codec_populate ~codec_validate ~off_fn;
  }

let compile_codec : type a r.
    layout_ctx ->
    (a, r) field ->
    codec_decode:(runtime -> Input_end.t -> bytes -> int -> a) ->
    codec_validate:(runtime -> Input_end.t -> bytes -> int -> unit) ->
    codec_encode:(a -> runtime -> bytes -> int -> int) ->
    codec_fixed_size:int option ->
    codec_min_size:int ->
    codec_size_of:(runtime -> Input_end.t -> bytes -> int -> int) ->
    codec_field_readers:
      (string * (runtime -> Input_end.t -> bytes -> int -> int)) list ->
    (a, r) compiled_field =
 fun ctx fld ~codec_decode ~codec_validate ~codec_encode ~codec_fixed_size
     ~codec_min_size ~codec_size_of ~codec_field_readers ->
  let nested_readers =
    build_nested_readers ctx
      (List.map (fun (n, r) -> (Some n, r)) codec_field_readers)
  in
  let get = fld.get in
  match codec_fixed_size with
  | Some fsize ->
      let raw_reader, inner_writer = inner_codec_accessors fld.typ ctx in
      let raw_writer v runtime buf _base write_off =
        inner_writer runtime buf write_off (get v)
      in
      {
        raw_reader;
        raw_writer;
        extra_writers = [];
        field_access = fixed_or_dynamic_fa ctx;
        size_delta = fsize;
        next_off = advance_next_off ctx.next_off fsize;
        bf_after = None;
        int_reader = null_int_reader;
        nested_readers;
        validator_off = validator_off_of ctx;
        populate = sub_codec_populate ~codec_validate ~off_fn:(off_fn_of ctx);
      }
  | None ->
      compile_codec_variable ctx ~get ~codec_decode ~codec_validate
        ~codec_encode ~codec_min_size ~codec_size_of ~nested_readers

let dynamic_optional_next_off ctx present_fn fsize =
  let base_off = ctx.next_off in
  Dynamic
    (fun runtime input_end buf base ->
      let off =
        match base_off with
        | Static n -> base + n
        | Dynamic f -> f runtime input_end buf base
      in
      if present_fn runtime input_end buf base then offset_add off fsize
      else off)

(* Absolute byte position a [next_off] points at, given the record [base]. *)
let next_off_pos : next_off -> runtime -> Input_end.t -> bytes -> int -> int =
  function
  | Static n -> fun _runtime _input_end _buf base -> base + n
  | Dynamic f -> f

(* [present_fn] plus the bounds check of the field's read when the gate is set.
   [read_guard] takes the extent from [field_wire_size], which is [None] for a
   conditional optional since an absent one occupies nothing. *)
let present_in_bounds ctx present_fn fsize =
  let pos = next_off_pos ctx.next_off in
  fun runtime input_end buf base ->
    let present = present_fn runtime input_end buf base in
    if present then
      check_read_bounds input_end
        ~at:(pos runtime input_end buf base)
        ~width:fsize;
    present

let optional_compiled : type a r.
    layout_ctx ->
    ?int_reader:(runtime -> Input_end.t -> bytes -> int -> int) ->
    raw_reader:(runtime -> Input_end.t -> bytes -> int -> a) ->
    raw_writer:(r -> runtime -> bytes -> int -> int -> int) ->
    size_delta:int ->
    next_off:next_off ->
    populate:(slots -> runtime -> Input_end.t -> bytes -> int -> unit) ->
    unit ->
    (a, r) compiled_field =
 fun ctx ?(int_reader = null_int_reader) ~raw_reader ~raw_writer ~size_delta
     ~next_off ~populate () ->
  {
    raw_reader;
    raw_writer;
    extra_writers = [];
    field_access = fixed_or_dynamic_fa ctx;
    size_delta;
    next_off;
    bf_after = None;
    (* A later size reads an [optional_or] with an int inner as its
       present-or-default value. *)
    int_reader;
    nested_readers = [];
    validator_off = validator_off_of ctx;
    populate;
  }

let repeat_raw_fixed : type elt seq.
    (elt, seq) seq_map ->
    read:(runtime -> Input_end.t -> bytes -> int -> elt) ->
    int ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    seq =
 fun (Seq_map seq) ~read esz ~off_fn ~size_fn runtime input_end buf base ->
  let budget = size_fn runtime input_end buf base in
  let start = base + off_fn runtime input_end buf base in
  (* The budget comes from a length field, i.e. untrusted input. Bound it to the
     input before reading so an oversized length fails cleanly instead of
     crashing [read_elem] with an out-of-range [Bytes.sub]. *)
  if budget < 0 || start + budget > Input_end.to_int input_end then
    raise_eof ~at:start ~expected:budget ~got:(bytes_from input_end start);
  let input_end = Input_end.narrow input_end (start + budget) in
  let remainder = if esz > 0 then budget mod esz else budget in
  if remainder <> 0 then
    raise_eof ~at:(start + budget - remainder) ~expected:esz ~got:remainder;
  let n = if esz > 0 then budget / esz else 0 in
  let rec loop acc i =
    if i >= n then seq.finish acc
    else
      loop (seq.add acc (read runtime input_end buf (start + (i * esz)))) (i + 1)
  in
  loop seq.empty 0

let repeat_raw_variable : type elt seq.
    (elt, seq) seq_map ->
    read:(runtime -> Input_end.t -> bytes -> int -> elt) ->
    size_of_elem:(runtime -> Input_end.t -> bytes -> int -> int) ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    seq =
 fun (Seq_map seq) ~read ~size_of_elem ~off_fn ~size_fn runtime input_end buf
     base ->
  let budget = size_fn runtime input_end buf base in
  let start = base + off_fn runtime input_end buf base in
  (* Bound the untrusted budget to the input (see [repeat_raw_fixed]). *)
  if budget < 0 || start + budget > Input_end.to_int input_end then
    raise_eof ~at:start ~expected:budget ~got:(bytes_from input_end start);
  let input_end = Input_end.narrow input_end (start + budget) in
  let rec loop acc pos remaining =
    if remaining <= 0 then seq.finish acc
    else
      let esz = size_of_elem runtime input_end buf pos in
      if esz <= 0 || esz > remaining then
        raise_eof ~at:pos ~expected:esz ~got:remaining;
      let v = read runtime input_end buf pos in
      loop (seq.add acc v) (pos + esz) (remaining - esz)
  in
  loop seq.empty start budget

(* A sequence that keeps nothing: [Codec.validate_exn] reads a repeat's
   elements for their checks only, and a list built and dropped would be
   allocation the sender sizes through the byte budget. *)
let seq_discard : type elt. (elt, unit) seq_map =
  Seq_map
    {
      empty = ();
      add = (fun () _elt -> ());
      finish = (fun () -> ());
      iter = (fun _f () -> ());
    }

let repeat_raw_reader : type elt seq.
    (elt, seq) seq_map ->
    read:(runtime -> Input_end.t -> bytes -> int -> elt) ->
    size_of_elem:(runtime -> Input_end.t -> bytes -> int -> int) ->
    elem_size:int option ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    seq =
 fun seq ~read ~size_of_elem ~elem_size ~off_fn ~size_fn ->
  match elem_size with
  | Some esz -> repeat_raw_fixed seq ~read esz ~off_fn ~size_fn
  | None -> repeat_raw_variable seq ~read ~size_of_elem ~off_fn ~size_fn

(* Write a repeat's elements at their own strides. Kept out of
   [compile_repeat] so the writer is staged once, with the sequence, the element
   type and the field's projection already fixed. *)
let repeat_raw_writer : type elt seq r.
    (elt, seq) seq_map ->
    elt typ ->
    (r -> seq) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    r ->
    runtime ->
    bytes ->
    int ->
    int ->
    int =
 fun seq elem get ~size_fn v runtime buf base write_off ->
  let expected = size_fn runtime (Input_end.of_bytes buf) buf base in
  let sized_items =
    Types.exact_repeat_elements seq ~expected
      ~size_of:(Types.size_of_typ_value runtime elem)
      (get v)
  in
  let pos = Stdlib.ref write_off in
  List.iter
    (fun (item, size) ->
      write_elem elem runtime buf !pos item;
      pos := !pos + size)
    sized_items;
  !pos

let compile_repeat : type elt seq r.
    layout_ctx ->
    (seq, r) field ->
    int expr ->
    elt typ ->
    (elt, seq) seq_map ->
    (seq, r) compiled_field =
 fun ctx fld size_expr elem seq ->
  (* Same dynamic-offset dispatch as [compile_var_bytes] / [compile_codec]:
     when a [Repeat] sits after a variable-size field, the running offset is
     [Dynamic] and is resolved at runtime rather than from a static offset. *)
  let off_fn, (field_access : field_access), validator_off =
    let size_fn = compile_ctx_expr ctx size_expr in
    match ctx.next_off with
    | Static n ->
        ( (fun _runtime _input_end _buf _base -> n),
          Variable { off = n; size_fn },
          n )
    | Dynamic prev_end ->
        let off_fn runtime input_end buf base =
          prev_end runtime input_end buf base - base
        in
        (off_fn, Variable_dynamic { off_fn; size_fn }, -1)
  in
  let size_fn =
    match field_access with
    | Variable { size_fn; _ } -> size_fn
    | Variable_dynamic { size_fn; _ } -> size_fn
    | _ -> assert false
  in
  let elem_size = field_wire_size elem in
  let size_of_elem = elem_size_of elem in
  let raw_reader =
    repeat_raw_reader seq ~read:(read_elem elem) ~size_of_elem ~elem_size
      ~off_fn ~size_fn
  in
  {
    raw_reader;
    raw_writer = repeat_raw_writer seq elem fld.get ~size_fn;
    extra_writers = [];
    field_access;
    size_delta = 0;
    next_off =
      Dynamic
        (fun runtime input_end buf base ->
          offset_add
            (base + off_fn runtime input_end buf base)
            (size_fn runtime input_end buf base));
    bf_after = None;
    int_reader = null_int_reader;
    nested_readers = [];
    validator_off;
    (* [Codec.validate_exn] reaches a repeat only through its populate, and the
       budget checks live in [repeat_raw_reader]. Run the same walk over
       {!seq_discard}, which checks every element and keeps none. *)
    populate =
      (let check =
         repeat_raw_reader seq_discard ~read:(elem_check elem) ~size_of_elem
           ~elem_size ~off_fn ~size_fn
       in
       fun _arr runtime input_end buf base -> check runtime input_end buf base);
  }

(* The span [first, first + sz) a variable-size reader hands back must lie in
   the input. An empty byte_slice at or past the end is an eod slice. A negative
   size or offset, or a length past the end, would make [make_or_eod] raise a
   raw [Invalid_argument]: the record's bounds check does not catch the last,
   since a later span that takes the rest can take the bytes back. *)
let check_var_span : type a. a typ -> Input_end.t -> first:int -> sz:int -> unit
    =
 fun typ input_end ~first ~sz ->
  match typ with
  | Byte_slice _ ->
      if sz < 0 || first < 0 then
        raise_eof ~at:first
          ~expected:
            (missing_before ~first ~sz ~len:(Input_end.to_int input_end))
          ~got:(bytes_from input_end first)
      else if sz > 0 then check_span_bounds input_end ~first ~sz
  | _ -> check_span_bounds input_end ~first ~sz

(* The reader of a [byte_array_where] span, its refinement compiled once. *)
let refined_reader : type a. a typ -> bytes -> first:int -> len:int -> string =
  function
  | Byte_array_where { elt_var; cond; test; _ } ->
      refined_span_reader ~elt_var ~cond ~test
  | _ -> fun buf ~first ~len -> Bytes.sub_string buf first len

(* Raises unless [elem] at [first] fills the [sz] bytes of its region, or
   fits in them when [at_most]. *)
let fills_region elem ~at_most runtime region_end buf ~first ~sz =
  let consumed = elem_size_of elem runtime region_end buf first in
  if consumed > sz || ((not at_most) && consumed <> sz) then
    raise_eof ~at:(first + min consumed sz) ~expected:sz ~got:consumed

(* The value a nested [elem] holds in the [sz] bytes at [first]. The region
   hands its value [sz] bytes and no more, so the walk that sizes it stops
   there: a length field the data puts past the region is missing, not read
   from whatever follows. Bytes a check pass accepted had that walk there
   ([container_populate]), so their read skips it. *)
let read_region elem ~at_most runtime input_end buf ~first ~sz =
  let region_end = Input_end.narrow input_end (first + sz) in
  if not (Types.is_checked runtime) then
    fills_region elem ~at_most runtime region_end buf ~first ~sz;
  read_elem elem runtime region_end buf first

let var_bytes_reader : type a.
    a typ ->
    (runtime -> Input_end.t -> bytes -> int -> int) ->
    (runtime -> Input_end.t -> bytes -> int -> int) ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    a =
 fun typ off_fn size_fn ->
  let read_refined = refined_reader typ in
  fun runtime input_end buf base ->
    let fo = off_fn runtime input_end buf base in
    let sz = size_fn runtime input_end buf base in
    let first = base + fo in
    check_var_span typ input_end ~first ~sz;
    match typ with
    | Byte_slice _ -> Slice.make_or_eod buf ~first:(base + fo) ~length:sz
    | Byte_array _ -> Bytes.sub_string buf (base + fo) sz
    | Byte_array_where _ -> read_refined buf ~first:(base + fo) ~len:sz
    | All_bytes -> Bytes.sub_string buf (base + fo) sz
    (* [sz] already counts the terminator (see [compile_var_size_fn]). *)
    | Zeroterm -> Bytes.sub_string buf (base + fo) (sz - 1)
    | Zeroterm_at_most _ ->
        let first = base + fo in
        let nul = zeroterm_nul_pos buf ~first ~limit:(first + sz) in
        Bytes.sub_string buf first (nul - first)
    | All_zeros -> all_zeros_reader buf ~first:(base + fo) ~len:sz
    | Casetype _ ->
        read_elem typ runtime
          (Input_end.narrow input_end (first + sz))
          buf first
    | Single_elem { elem; at_most; _ } ->
        read_region elem ~at_most runtime input_end buf ~first ~sz
    | _ -> assert false

(* The scan a span type's reader performs, without the string it hands back,
   so that a check allocates nothing that scales with a length the sender
   chose. [None] for a span whose reader only re-slices the buffer. *)
let span_check : type a.
    a typ -> (Input_end.t -> bytes -> first:int -> len:int -> unit) option =
  function
  | Byte_array_where { elt_var; cond; test; _ } ->
      let check = refined_span_check ~elt_var ~cond ~test in
      Some
        (fun input_end buf ~first ~len ->
          check_span_bounds input_end ~first ~sz:len;
          check buf ~first ~len)
  | All_zeros ->
      Some
        (fun input_end buf ~first ~len ->
          check_span_bounds input_end ~first ~sz:len;
          all_zeros_check buf ~first ~len)
  | Zeroterm_at_most _ ->
      Some
        (fun input_end buf ~first ~len ->
          check_span_bounds input_end ~first ~sz:len;
          ignore (zeroterm_nul_pos buf ~first ~limit:(first + len) : int))
  | Zeroterm ->
      (* The terminator search is the size computation, so [len] could not have
         been reached without it. Only the span itself is left to check. *)
      Some
        (fun input_end _buf ~first ~len ->
          check_span_bounds input_end ~first ~sz:len)
  | Byte_array _ | Byte_slice _ | All_bytes ->
      (* The reader only re-slices the buffer, but the span is still checked: a
         size taken from a length field can reach past the end, which would
         otherwise be blamed on a later field. *)
      Some
        (fun input_end _buf ~first ~len ->
          check_span_bounds input_end ~first ~sz:len)
  | _ -> None

(* Populate for a span field: the reader's checks, none of its copying, and no
   slot to fill (a span has no int slot). [None] leaves the field to the
   generic [build_populate]. *)
let span_populate : type a.
    a typ ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    (slots -> runtime -> Input_end.t -> bytes -> int -> unit) option =
 fun typ ~off_fn ~size_fn ->
  match span_check typ with
  | None -> None
  | Some check ->
      Some
        (fun _slots runtime input_end buf base ->
          check input_end buf
            ~first:(base + off_fn runtime input_end buf base)
            ~len:(size_fn runtime input_end buf base))

(* Populate for a container field: the walk [elem_check] runs over what the
   container holds, instead of a reader that decodes all of it and drops the
   result. The region checks are the reader's own ([var_bytes_reader]), so a
   truncated or misdeclared region fails where decode fails. [None] leaves the
   field to the generic [build_populate]. *)
let container_populate : type a.
    a typ ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    (slots -> runtime -> Input_end.t -> bytes -> int -> unit) option =
 fun typ ~off_fn ~size_fn ->
  match typ with
  | Array _ | Casetype _ ->
      let check = elem_check typ in
      Some
        (fun _slots runtime input_end buf base ->
          let first = base + off_fn runtime input_end buf base in
          let sz = size_fn runtime input_end buf base in
          check_span_bounds input_end ~first ~sz;
          check runtime (Input_end.narrow input_end (first + sz)) buf first)
  | Single_elem { elem; at_most; _ } ->
      let check = elem_check elem in
      (* A sub-codec that measures and checks itself in one walk answers
         first. Otherwise a sub-codec is checked against the region's end
         before it is measured, so its contents fail before the region's size
         does; any other element reads its bytes unchecked and is measured
         first. *)
      let check_end, self_bounded =
        match elem with
        | Codec { codec_check_end; _ } -> (codec_check_end, true)
        | _ -> ((fun _ _ _ -> -2), false)
      in
      Some
        (fun _slots runtime input_end buf base ->
          let first = base + off_fn runtime input_end buf base in
          let sz = size_fn runtime input_end buf base in
          check_span_bounds input_end ~first ~sz;
          (* Sized against the region's own bytes, as the reader sizes it: a
             validate that answered from bytes the reader is not given would
             accept and reject on different grounds than the decode it stands
             in for. *)
          let region_end = Input_end.narrow input_end (first + sz) in
          let e =
            if is_fallback runtime then -2 else check_end region_end buf first
          in
          if e < 0 || e - first > sz || ((not at_most) && e - first <> sz) then begin
            (* A walk that did not accept ([-1]) has been tried: the general
               passes do not try it again. *)
            let runtime = if e = -1 then fallback_runtime else runtime in
            if self_bounded then check runtime region_end buf first;
            let consumed = elem_size_of elem runtime region_end buf first in
            if consumed > sz || ((not at_most) && consumed <> sz) then
              raise_eof ~at:(first + min consumed sz) ~expected:sz ~got:consumed;
            if not self_bounded then check runtime region_end buf first
          end)
  | _ -> None

(* What a field's validate runs in place of its reader: a span's scan, or a
   container's walk over its contents. *)
let check_populate : type a.
    a typ ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    size_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    (slots -> runtime -> Input_end.t -> bytes -> int -> unit) option =
 fun typ ~off_fn ~size_fn ->
  match span_populate typ ~off_fn ~size_fn with
  | Some p -> Some p
  | None -> container_populate typ ~off_fn ~size_fn

(* At top level, since a local closure would be allocated on every encode. *)
let var_bytes_check_len size_fn runtime buf base ~actual =
  let expected = size_fn runtime (Input_end.of_bytes buf) buf base in
  check_byte_field_size ~expected ~actual

let var_bytes_write_str buf write_off s =
  let len = String.length s in
  Bytes.blit_string s 0 buf write_off len;
  write_off + len

(* The per-byte refinement a [byte_array_where] writer checks, compiled once. *)
let refined_check : type a. a typ -> string -> unit = function
  | Byte_array_where { elt_var; cond; test; _ } ->
      Eval.check_byte_refinement ~elt_var ~cond ~test
  | _ -> ignore

let write_zeroterm_at_most size_fn runtime buf base write_off s =
  Types.check_zeroterm_encode s;
  let region = size_fn runtime (Input_end.of_bytes buf) buf base in
  let len = String.length s in
  Types.check_zeroterm_region ~region ~len;
  Bytes.blit_string s 0 buf write_off len;
  (* Single fill covers the NUL terminator and any trailing padding. *)
  Bytes.fill buf (write_off + len) (region - len) '\x00';
  write_off + region

let write_single_elem elem ~at_most size_fn runtime buf base write_off value =
  let n = size_fn runtime (Input_end.of_bytes buf) buf base in
  let actual = Types.size_of_typ_value runtime elem value in
  Types.check_nested_size ~at_most ~expected:n ~actual;
  let inner_end =
    let encode = build_field_encoder_ctx elem in
    encode runtime buf write_off value
  in
  if inner_end < write_off + n then
    Bytes.fill buf inner_end (write_off + n - inner_end) '\x00';
  write_off + n

let var_bytes_writer : type a r.
    a typ ->
    (r -> a) ->
    (runtime -> Input_end.t -> bytes -> int -> int) ->
    r ->
    runtime ->
    bytes ->
    int ->
    int ->
    int =
 fun typ get size_fn ->
  let check_refined = refined_check typ in
  fun v runtime buf base write_off ->
    let value = get v in
    match typ with
    | Byte_slice _ ->
        let src = (value : Slice.t) in
        let len = Slice.length src in
        var_bytes_check_len size_fn runtime buf base ~actual:len;
        Bytes.blit (Slice.bytes src) (Slice.first src) buf write_off len;
        write_off + len
    | Byte_array _ ->
        let s = (value : string) in
        var_bytes_check_len size_fn runtime buf base ~actual:(String.length s);
        var_bytes_write_str buf write_off s
    | Byte_array_where _ ->
        let s = (value : string) in
        var_bytes_check_len size_fn runtime buf base ~actual:(String.length s);
        check_refined s;
        var_bytes_write_str buf write_off s
    | All_bytes -> var_bytes_write_str buf write_off (value : string)
    | All_zeros ->
        let s = (value : string) in
        Types.check_all_zeros_encode s;
        var_bytes_write_str buf write_off s
    | Zeroterm ->
        let s = (value : string) in
        Types.check_zeroterm_encode s;
        let e = var_bytes_write_str buf write_off s in
        Bytes.set_uint8 buf e 0;
        e + 1
    | Zeroterm_at_most _ ->
        write_zeroterm_at_most size_fn runtime buf base write_off value
    | Casetype _ ->
        let encode = build_field_encoder_ctx typ in
        encode runtime buf write_off value
    | Single_elem { elem; at_most; _ } ->
        write_single_elem elem ~at_most size_fn runtime buf base write_off value
    | _ -> assert false

let compile_var_size_fn : type a.
    layout_ctx ->
    a typ ->
    off_fn:(runtime -> Input_end.t -> bytes -> int -> int) ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    int =
 fun ctx typ ~off_fn ->
  match typ with
  | All_bytes | All_zeros ->
      (* The rest of the input: the bytes left before [input_end], the end of
         the region the record sits in, as 3D's [consume-all] takes them. *)
      fun runtime input_end buf base ->
        Input_end.to_int input_end - (base + off_fn runtime input_end buf base)
  | Casetype _ ->
      (* Tag is decoded first; the case body's size is whatever the
         selected case's inner typ reports. *)
      fun runtime input_end buf base ->
        elem_size_of typ runtime input_end buf
          (base + off_fn runtime input_end buf base)
  | Zeroterm ->
      (* Consumed bytes = string length plus the one-byte NUL terminator. *)
      fun runtime input_end buf base ->
        let first = base + off_fn runtime input_end buf base in
        zeroterm_nul_pos buf ~first ~limit:(Input_end.to_int input_end)
        - first + 1
  | _ ->
      let size_expr =
        match typ with
        | Byte_slice { size } -> size
        | Byte_array { size } -> size
        | Byte_array_where { size; _ } -> size
        | Uint_var { size; _ } -> size
        | Single_elem { size; _ } -> size
        | Zeroterm_at_most { size } -> size
        | _ -> invalid_arg "add_field: unsupported variable-size field type"
      in
      compile_ctx_expr ctx size_expr

(* Prepend [name] to the field path of a parse error escaping [f], so a failure
   deep in a nested decode accumulates its root-to-leaf path as the exception
   unwinds. Only fields that can raise an attributable error are wrapped; a plain
   scalar read raises only [Unexpected_eof] from the record's bounds check, which
   is recorded without a path. *)
let prepend_field name f runtime input_end buf base =
  try f runtime input_end buf base
  with exn when Types.is_parse_error exn ->
    let e = Types.parse_error_of exn in
    Types.raise_parse_error (Errors.within name e)

let prepend_field_check name f arr runtime input_end buf base =
  try f arr runtime input_end buf base
  with exn when Types.is_parse_error exn ->
    let e = Types.parse_error_of exn in
    Types.raise_parse_error (Errors.within name e)

let compile_var_bytes : type a r.
    layout_ctx -> (a, r) field -> (a, r) compiled_field =
 fun ctx fld ->
  let typ = fld.typ in
  let off_fn = off_fn_of ctx in
  let validator_off = validator_off_of ctx in
  let size_fn = compile_var_size_fn ctx typ ~off_fn in
  let field_access : field_access =
    match ctx.next_off with
    | Static n -> Variable { off = n; size_fn }
    | Dynamic _ -> Variable_dynamic { off_fn; size_fn }
  in
  let raw_reader, raw_writer, int_reader =
    match typ with
    | Uint_var { endian; _ } ->
        let get = fld.get in
        let raw_reader : runtime -> Input_end.t -> bytes -> int -> a =
         fun runtime input_end buf base ->
          let fo = off_fn runtime input_end buf base in
          let sz = size_fn runtime input_end buf base in
          let first = base + fo in
          (* This branch bypasses [var_bytes_reader]; run the same span check it
             would have run, so a [uint_var] sized past the end reports
             truncation the way a [byte_array] does instead of crashing. *)
          check_span_bounds input_end ~first ~sz;
          Uint_var.read endian buf first sz
        in
        let raw_writer : r -> runtime -> bytes -> int -> int -> int =
         fun v runtime buf base write_off ->
          let sz = size_fn runtime (Input_end.of_bytes buf) buf base in
          Uint_var.write endian buf write_off sz (get v);
          write_off + sz
        in
        let int_reader runtime input_end buf base =
          Types.to_int typ (raw_reader runtime input_end buf base)
        in
        (raw_reader, raw_writer, int_reader)
    | _ ->
        let raw_reader = var_bytes_reader typ off_fn size_fn in
        let raw_writer = var_bytes_writer typ fld.get size_fn in
        let int_reader runtime input_end buf base =
          Types.to_int typ (raw_reader runtime input_end buf base)
        in
        (raw_reader, raw_writer, int_reader)
  in
  let populate =
    match check_populate typ ~off_fn ~size_fn with
    | Some p -> p
    | None -> build_populate typ ctx.n_fields raw_reader
  in
  {
    raw_reader;
    raw_writer;
    extra_writers = [];
    field_access;
    size_delta = 0;
    next_off =
      Dynamic
        (fun runtime input_end buf base ->
          let fo = off_fn runtime input_end buf base in
          offset_add (base + fo) (size_fn runtime input_end buf base));
    bf_after = None;
    int_reader;
    nested_readers = [];
    validator_off;
    populate;
  }

(* {2 Case bodies that read the record} ({!Codec_bind}) *)

(* A field of variable size laid out after [ctx]'s fields: a casetype or a
   union, which no slot holds. *)
let variable_field ctx ~off_fn ~size_fn ~raw_reader ~raw_writer ~populate =
  {
    raw_reader;
    raw_writer;
    extra_writers = [];
    field_access =
      (match ctx.next_off with
      | Static n -> Variable { off = n; size_fn }
      | Dynamic _ -> Variable_dynamic { off_fn; size_fn });
    size_delta = 0;
    next_off =
      Dynamic
        (fun runtime input_end buf base ->
          let fo = off_fn runtime input_end buf base in
          offset_add (base + fo) (size_fn runtime input_end buf base));
    bf_after = None;
    int_reader = null_int_reader;
    nested_readers = [];
    validator_off = validator_off_of ctx;
    populate;
  }

(* Writes the value [v] of the casetype of [cases]: the tag of its case, then
   its body bound to the record. *)
let rec write_bound encode_tag cases v runtime buf base write_off =
  match cases with
  | [] -> Types.raise_no_matching_case ()
  | Codec_bind.Case c :: rest -> (
      match c.project v with
      | None -> write_bound encode_tag rest v runtime buf base write_off
      | Some (t, w) ->
          let body =
            match c.bind with
            | None -> c.body
            | Some b -> b runtime (Input_end.of_bytes buf) buf base ~at:(-1)
          in
          let off = encode_tag runtime buf write_off t in
          build_field_encoder_ctx body runtime buf off w)

(* The case of [cases], bound from [branches], the tag at [first] selects, its
   body bound to the record, and the body's size, the field checked to hold
   them. *)
let select_bound tag ~tag_size branches cases runtime input_end buf base first =
  check_read_bounds input_end ~at:first ~width:tag_size;
  let (Codec_bind.Case c) =
    match tag_label ~tag branches runtime input_end buf first with
    | w -> Codec_bind.select ~at:first w cases
    | exception Types.Wide_value w -> Codec_bind.select_wide ~at:first w cases
    | exception No_label -> Codec_bind.default ~at:first cases
  in
  let body =
    match c.bind with
    | None -> c.body
    | Some b -> b runtime input_end buf base ~at:first
  in
  let sz = elem_size_of body runtime input_end buf (first + tag_size) in
  check_span_bounds input_end ~first ~sz:(tag_size + sz);
  (Codec_bind.Case { c with body; bind = None }, sz)

(* A casetype field one of whose case bodies has a size that is not a
   literal: the tag read where the field starts, then the body of the case it
   selects, bound to the record and measured from the field's start, tag
   included. *)
let compile_bound_casetype : type a k r.
    layout_ctx ->
    (a, r) field ->
    k typ ->
    (a, k) case_branch list ->
    (a, r) compiled_field =
 fun ctx fld tag cases ->
  let off_fn = off_fn_of ctx in
  let tag_size = tag_byte_size tag in
  let branches = cases in
  let cases = List.map (Codec_bind.case (compile_ctx_expr ctx)) branches in
  let selected = select_bound tag ~tag_size branches cases in
  let first runtime input_end buf base =
    base + off_fn runtime input_end buf base
  in
  let size_fn runtime input_end buf base =
    let first = first runtime input_end buf base in
    let _, sz = selected runtime input_end buf base first in
    tag_size + sz
  in
  let raw_reader runtime input_end buf base =
    let first = first runtime input_end buf base in
    let Codec_bind.Case c, _ = selected runtime input_end buf base first in
    let k =
      match c.tag with
      | Some k -> k
      | None -> read_elem tag runtime input_end buf first
    in
    c.inject k (read_elem c.body runtime input_end buf (first + tag_size))
  in
  let encode_tag = build_field_encoder_ctx tag in
  let get = fld.get in
  let raw_writer v runtime buf base write_off =
    write_bound encode_tag cases (get v) runtime buf base write_off
  in
  let populate _slots runtime input_end buf base =
    let first = first runtime input_end buf base in
    let Codec_bind.Case c, _ = selected runtime input_end buf base first in
    elem_check c.body runtime input_end buf (first + tag_size)
  in
  (* The record names the field on its reader and its check; its size, which
     the fields after it read, names it here, as a union's does. *)
  variable_field ctx ~off_fn
    ~size_fn:(prepend_field fld.name size_fn)
    ~raw_reader ~raw_writer ~populate

(* {2 Arrays and nested elements sized by the record} *)

(* Checks what [t], bound to the record, holds in the [sz] bytes at [first],
   as its reader would. *)
let check_bound : type a.
    a typ -> runtime -> Input_end.t -> bytes -> first:int -> sz:int -> unit =
 fun t runtime input_end buf ~first ~sz ->
  let region_end = Input_end.narrow input_end (first + sz) in
  match t with
  | Single_elem { elem; at_most; _ } ->
      fills_region elem ~at_most runtime region_end buf ~first ~sz;
      elem_check elem runtime region_end buf first
  | t -> elem_check t runtime region_end buf first

let read_bound : type a.
    a typ -> runtime -> Input_end.t -> bytes -> first:int -> sz:int -> a =
 fun t runtime input_end buf ~first ~sz ->
  match t with
  | Single_elem { elem; at_most; _ } ->
      read_region elem ~at_most runtime input_end buf ~first ~sz
  | t -> read_elem t runtime (Input_end.narrow input_end (first + sz)) buf first

(* The binding of an array or a nested element sized by the record. A nested
   element whose own sizes are literals keeps the path of a span. *)
let bound_by_record : type a. layout_ctx -> a typ -> a Codec_bind.t option =
 fun ctx t ->
  match t with
  | Single_elem { elem; _ } when not (Codec_bind.sized_by_record elem) -> None
  | t -> Codec_bind.v (compile_ctx_expr ctx) t

(* An array counted by the record, or a nested element whose element is sized
   by it: [bind] gives the type with the record's sizes in place, which is
   then read, checked and written as a type of literal sizes is. *)
let compile_bound : type a r.
    layout_ctx -> (a, r) field -> a Codec_bind.t -> (a, r) compiled_field =
 fun ctx fld bind ->
  let off_fn = off_fn_of ctx in
  let bound runtime input_end buf base =
    let first = base + off_fn runtime input_end buf base in
    let t = bind runtime input_end buf base ~at:first in
    let sz = elem_size_of t runtime input_end buf first in
    check_span_bounds input_end ~first ~sz;
    (t, first, sz)
  in
  let size_fn runtime input_end buf base =
    let _, _, sz = bound runtime input_end buf base in
    sz
  in
  let raw_reader runtime input_end buf base =
    let t, first, sz = bound runtime input_end buf base in
    read_bound t runtime input_end buf ~first ~sz
  in
  let get = fld.get in
  let raw_writer v runtime buf base write_off =
    let t = bind runtime (Input_end.of_bytes buf) buf base ~at:(-1) in
    build_field_encoder_ctx t runtime buf write_off (get v)
  in
  let populate _slots runtime input_end buf base =
    let t, first, sz = bound runtime input_end buf base in
    check_bound t runtime input_end buf ~first ~sz
  in
  variable_field ctx ~off_fn
    ~size_fn:(prepend_field fld.name size_fn)
    ~raw_reader ~raw_writer ~populate

(* {2 Unions}

   A union is a casetype whose tag is an earlier field: the tag comes from that
   field's reader as an integer and the union's bytes are the selected body
   alone. Everything a case needs is staged when the codec is built, so
   decoding one is an integer lookup and a call. *)

type 'a union_case = {
  read : int -> runtime -> Input_end.t -> bytes -> int -> int -> 'a;
      (* Takes the tag too: a default branch hands it to its [inject]. The
         record's base comes before the body's offset, for a body sized by a
         field of the record. *)
  size : runtime -> Input_end.t -> bytes -> int -> int -> int;
  check : runtime -> Input_end.t -> bytes -> int -> int -> unit;
  write : int -> runtime -> bytes -> int -> int -> 'a -> int;
      (* [-1] when the value is not this case's; otherwise the offset after the
         body, having checked the value's tag against the one on the wire. *)
}

(* How a tag selects its case. Small non-negative tags, the common shape of a
   type or version field, index a table; anything else is compared in turn. *)
type union_select =
  | Table of { index : int array; default : int }
  | Scan of { tags : int array; default : int }

let union_table_limit = 256

let union_select tags ~default =
  let fits t = t >= 0 && t < union_table_limit in
  if Array.for_all fits tags then begin
    let size = Array.fold_left (fun m t -> max m (t + 1)) 0 tags in
    let index = Array.make size default in
    (* Last to first, so the first case to claim a tag keeps it. *)
    for i = Array.length tags - 1 downto 0 do
      index.(tags.(i)) <- i
    done;
    Table { index; default }
  end
  else Scan { tags; default }

let rec scan_tags tags n i =
  if i = Array.length tags then -1
  else if tags.(i) = n then i
  else scan_tags tags n (i + 1)

(* The index of the case a tag selects, or [-1]. *)
let select_case select n =
  match select with
  | Table { index; default } ->
      if n >= 0 && n < Array.length index then Array.unsafe_get index n
      else default
  | Scan { tags; default } ->
      let i = scan_tags tags n 0 in
      if i < 0 then default else i

let union_tag_mismatch ~value ~field =
  Fmt.invalid_arg
    "Codec.encode: union value belongs to case %d but its tag field holds %d"
    value field

(* The default branch writes whatever tag its value carries. One an explicit
   case claims would decode as that case, with the default's body read as the
   other's, so the value is refused. *)
let union_default_claimed tag =
  Fmt.invalid_arg
    "Codec.encode: union value takes the default branch with tag %d, which a \
     case claims"
    tag

(* The write of a case: [-1] when the value is not its own, else its body
   written by [encode] once its tag is checked against the field's. *)
let union_write : type a k w.
    k typ ->
    claimed:int array ->
    is_default:bool ->
    (a -> (k * w) option) ->
    (w -> int) ->
    int ->
    a ->
    int =
 fun tag ~claimed ~is_default project encode expected v ->
  match project v with
  | None -> -1
  | Some (t, body) ->
      let value = Types.to_int tag t in
      if value <> expected then union_tag_mismatch ~value ~field:expected;
      if is_default && Array.mem value claimed then union_default_claimed value;
      encode body

(* A case whose body reads nothing of the record, staged once. *)
let union_case_plain : type a k w.
    k typ ->
    claimed:int array ->
    k option ->
    w typ ->
    (k -> w -> a) ->
    (a -> (k * w) option) ->
    a union_case =
 fun tag ~claimed cb_tag cb_inner cb_inject cb_project ->
  let encode = build_field_encoder_ctx cb_inner in
  let check = elem_check cb_inner in
  let is_default = Option.is_none cb_tag in
  (* [read_elem] reads where it is told, so the body is bounded first, as a
     bound case's is: bytes written after a check can select a case, or place
     the union, past their end. *)
  let body =
    match field_wire_size cb_inner with
    | Some sz ->
        fun runtime input_end buf off ->
          check_span_bounds input_end ~first:off ~sz;
          read_elem cb_inner runtime input_end buf off
    | None ->
        fun runtime input_end buf off ->
          check_span_bounds input_end ~first:off
            ~sz:(elem_size_of cb_inner runtime input_end buf off);
          read_elem cb_inner runtime input_end buf off
  in
  {
    read =
      (match cb_tag with
      | Some t ->
          fun _n runtime input_end buf _base off ->
            cb_inject t (body runtime input_end buf off)
      | None ->
          fun n runtime input_end buf _base off ->
            cb_inject (Types.of_int tag n) (body runtime input_end buf off));
    size =
      (fun runtime input_end buf _base off ->
        elem_size_of cb_inner runtime input_end buf off);
    check =
      (fun runtime input_end buf _base off -> check runtime input_end buf off);
    write =
      (fun expected runtime buf _base off v ->
        union_write tag ~claimed ~is_default cb_project
          (fun body -> encode runtime buf off body)
          expected v);
  }

(* A case whose body the record sizes, bound to it each time. *)
let union_case_bound : type a k w.
    k typ ->
    claimed:int array ->
    k option ->
    w Codec_bind.t ->
    (k -> w -> a) ->
    (a -> (k * w) option) ->
    a union_case =
 fun tag ~claimed cb_tag bind cb_inject cb_project ->
  let is_default = Option.is_none cb_tag in
  let inject n =
    match cb_tag with Some t -> cb_inject t | None -> cb_inject (of_int tag n)
  in
  {
    read =
      (fun n runtime input_end buf base off ->
        let t = bind runtime input_end buf base ~at:off in
        let sz = elem_size_of t runtime input_end buf off in
        check_span_bounds input_end ~first:off ~sz;
        inject n (read_elem t runtime input_end buf off));
    size =
      (fun runtime input_end buf base off ->
        elem_size_of
          (bind runtime input_end buf base ~at:off)
          runtime input_end buf off);
    check =
      (fun runtime input_end buf base off ->
        elem_check
          (bind runtime input_end buf base ~at:off)
          runtime input_end buf off);
    write =
      (fun expected runtime buf base off v ->
        union_write tag ~claimed ~is_default cb_project
          (fun body ->
            let t = bind runtime (Input_end.of_bytes buf) buf base ~at:(-1) in
            build_field_encoder_ctx t runtime buf off body)
          expected v);
  }

let union_case : type a k.
    layout_ctx ->
    k typ ->
    claimed:int array ->
    (a, k) case_branch ->
    a union_case =
 fun ctx tag ~claimed
     (Case_branch { cb_tag; cb_inner; cb_inject; cb_project; _ }) ->
  match Codec_bind.v (compile_ctx_expr ctx) cb_inner with
  | None -> union_case_plain tag ~claimed cb_tag cb_inner cb_inject cb_project
  | Some bind -> union_case_bound tag ~claimed cb_tag bind cb_inject cb_project

let rec write_union_case cases i expected runtime buf base off v =
  if i = Array.length cases then Types.raise_no_matching_case ()
  else
    let off' =
      (Array.unsafe_get cases i).write expected runtime buf base off v
    in
    if off' < 0 then
      write_union_case cases (i + 1) expected runtime buf base off v
    else off'

(* A union's cases as an array and the selector into it: the explicit cases
   first, then the default if there is one, so a case's position is its tag's
   position among the tags. *)
let union_dispatch : type a k.
    layout_ctx ->
    k typ ->
    (a, k) case_branch list ->
    a union_case array * union_select =
 fun ctx tag branches ->
  let explicit, defaults =
    List.partition
      (fun (Case_branch { cb_tag; _ }) -> Option.is_some cb_tag)
      branches
  in
  let tags =
    Array.of_list
      (List.filter_map
         (fun (Case_branch { cb_label; _ }) ->
           match cb_label with
           | Label l -> Some l
           (* [union] refuses an index the native int does not hold. *)
           | Default | Wide _ -> None)
         explicit)
  in
  let default, last =
    match defaults with d :: _ -> (Array.length tags, [ d ]) | [] -> (-1, [])
  in
  let cases =
    Array.of_list
      (List.map (union_case ctx tag ~claimed:tags) (explicit @ last))
  in
  (cases, union_select tags ~default)

let compile_union : type a k r.
    layout_ctx ->
    (a, r) field ->
    k typ ->
    int expr ->
    (a, k) case_branch list ->
    (a, r) compiled_field =
 fun ctx fld tag on branches ->
  let off_fn = off_fn_of ctx in
  let tag_fn = compile_ctx_expr ctx on in
  let cases, select = union_dispatch ctx tag branches in
  let off_abs runtime input_end buf base =
    base + off_fn runtime input_end buf base
  in
  (* An unclaimed tag is reported where the tag is, as a casetype reports its
     own: those are the bytes to change for the record to be accepted. *)
  let tag_at =
    match on with
    | Ref (_, name) -> (
        match ctx.field_at name with Some at -> at | None -> off_abs)
    | _ -> off_abs
  in
  let case_at n runtime input_end buf base =
    let i = select_case select n in
    if i < 0 then
      Types.raise_invalid_tag
        ~at:(tag_at runtime input_end buf base)
        (Int64.of_int n)
    else Array.unsafe_get cases i
  in
  let size_fn runtime input_end buf base =
    let first = base + off_fn runtime input_end buf base in
    let n = tag_fn runtime input_end buf base in
    (case_at n runtime input_end buf base).size runtime input_end buf base first
  in
  let size_fn = prepend_field fld.name size_fn in
  let raw_reader runtime input_end buf base =
    let first = base + off_fn runtime input_end buf base in
    let n = tag_fn runtime input_end buf base in
    (case_at n runtime input_end buf base).read n runtime input_end buf base
      first
  in
  let get = fld.get in
  let raw_writer v runtime buf base write_off =
    let expected = tag_fn runtime (Input_end.of_bytes buf) buf base in
    write_union_case cases 0 expected runtime buf base write_off (get v)
  in
  let populate _slots runtime input_end buf base =
    let first = base + off_fn runtime input_end buf base in
    let n = tag_fn runtime input_end buf base in
    let case = case_at n runtime input_end buf base in
    check_span_bounds input_end ~first
      ~sz:(case.size runtime input_end buf base first);
    case.check runtime input_end buf base first
  in
  variable_field ctx ~off_fn ~size_fn ~raw_reader ~raw_writer ~populate

let compile_scalar_or_var : type a r.
    layout_ctx -> (a, r) field -> (a, r) compiled_field =
 fun ctx fld ->
  let typ = fld.typ in
  let field_off_static = static_off_of ctx in
  let field_off_fn = off_fn_of ctx in
  match field_wire_size typ with
  | Some fsize ->
      let field_off = match field_off_static with Some n -> n | None -> -1 in
      let raw_reader =
        match field_off_static with
        | Some _ -> build_field_reader_ctx typ field_off
        | None ->
            let reader_at_0 = build_field_reader_ctx typ 0 in
            fun runtime input_end buf base ->
              let off = field_off_fn runtime input_end buf base in
              reader_at_0 runtime input_end buf (base + off)
      in
      let get = fld.get in
      (* The encoder is applied in two steps throughout this module: called
         across a module boundary that dune's dev profile makes opaque, one
         over-saturated application allocates a curried closure per extra
         argument. *)
      let encode = build_field_encoder_ctx typ in
      let raw_writer : r -> runtime -> bytes -> int -> int -> int =
       fun v runtime buf _base write_off -> encode runtime buf write_off (get v)
      in
      let int_reader runtime input_end buf base =
        Types.to_int typ (raw_reader runtime input_end buf base)
      in
      let populate =
        match
          check_populate typ ~off_fn:field_off_fn
            ~size_fn:(fun _runtime _input_end _buf _base -> fsize)
        with
        | Some p -> p
        | None -> build_populate typ ctx.n_fields raw_reader
      in
      {
        raw_reader;
        raw_writer;
        extra_writers = [];
        field_access = fixed_or_dynamic_fa ctx;
        size_delta = fsize;
        next_off = advance_next_off ctx.next_off fsize;
        bf_after = None;
        int_reader;
        nested_readers = [];
        validator_off = field_off;
        populate;
      }
  | None -> compile_var_bytes ctx fld

(* The scan a fixed-width span inner needs in place of its reader: a gate lays
   out its inner itself, not through the field path {!span_populate} serves.
   [None] for an inner with nothing to scan. *)
let inner_span_scan ctx inner fsize =
  if fsize < 0 then None
  else
    span_populate inner ~off_fn:(off_fn_of ctx)
      ~size_fn:(fun _runtime _input_end _buf _base -> fsize)

(* An absent field is not there to be checked, so its populate runs only when
   the gate says the bytes are. *)
(* The populate of a field of type [typ] read by [reader] at the place [ctx]
   gives: a map's from its value on the wire, whose decoder no check calls;
   a lookup's from its decoder, which checks its index. *)
let rec wire_populate : type a.
    layout_ctx ->
    a typ ->
    int ->
    (runtime -> Input_end.t -> bytes -> int -> a) ->
    slots ->
    runtime ->
    Input_end.t ->
    bytes ->
    int ->
    unit =
 fun ctx typ idx reader ->
  match typ with
  | Map { inner; index_bound = None; _ } ->
      wire_populate ctx inner idx (fst (inner_codec_accessors inner ctx))
  | _ -> build_populate typ idx reader

let gated_populate gate populate arr runtime input_end buf base =
  if gate runtime input_end buf base then
    populate arr runtime input_end buf base

(* An [optional] field whose value disagrees with its presence predicate cannot
   be encoded: reject it rather than write a record decode cannot read back. *)
let optional_presence_mismatch : type a. bool -> a =
 fun present ->
  if present then
    invalid_arg
      "Codec.encode: optional field absent but presence predicate is true"
  else
    invalid_arg
      "Codec.encode: optional field present but presence predicate is false"

(* An [optional_or] whose gate is fixed absent: the field occupies no bytes,
   every read answers the default and encode writes nothing. *)
let absent_optional_or : type a r.
    layout_ctx -> a typ -> a -> (a, r) compiled_field =
 fun ctx inner default ->
  optional_compiled ctx
    ~raw_reader:(fun _runtime _input_end _buf _base -> default)
    ~int_reader:(fun _runtime _input_end _buf _base ->
      Types.to_int inner default)
    ~raw_writer:(fun _v _runtime _buf _base write_off -> write_off)
    ~size_delta:0 ~next_off:ctx.next_off ~populate:no_populate ()

(* [check] applied to what [read] reads, a failure named at [cf]'s offset. A
   field after a variable-size one has no fixed offset: its check fails
   unplaced and [relocate] finds the field only once the check has failed, so
   a read that passes does not walk the record again. *)
let checked_read cf check read =
  match cf.validator_off with
  | off when off >= 0 ->
      fun runtime input_end buf base ->
        check ~at:(base + off) (read runtime input_end buf base)
  | _ -> (
      let at = access_at cf.field_access in
      fun runtime input_end buf base ->
        let v = read runtime input_end buf base in
        try check ~at:Types.unplaced v
        with exn when Types.is_parse_error exn ->
          let e = Types.parse_error_of exn in
          relocate at runtime input_end buf base e)

(* An enum's populate: the base's, then membership on the slot's int. A wide
   carrier's value can be refused by the conversion to that int, which knows
   no offset, so place it at the field, as the reader does. *)
let enum_populate ~base cf int_check =
  if Types.int_view_is_total base then (
    let check = checked_read cf int_check cf.int_reader in
    fun arr runtime input_end buf base ->
      cf.populate arr runtime input_end buf base;
      ignore (check runtime input_end buf base))
  else
    let at = access_at cf.field_access in
    fun arr runtime input_end buf base ->
      cf.populate arr runtime input_end buf base;
      try
        ignore
          (int_check ~at:Types.unplaced
             (cf.int_reader runtime input_end buf base))
      with exn when Types.is_parse_error exn ->
        let e = Types.parse_error_of exn in
        relocate at runtime input_end buf base e

let rec compile_field : type a r.
    layout_ctx -> (a, r) field -> (a, r) compiled_field =
 fun ctx fld ->
  match fld.typ with
  | Map { inner; decode; encode; index_bound; _ } ->
      compile_map ctx fld inner decode encode ~index_bound
  | Enum { name; base; cases; closed } ->
      (* Compile as the base integer, then validate the decoded value is one of
         the named cases. [compile_field] would otherwise strip the cases and
         accept any base value, unlike the EverParse validator. *)
      let cf = compile_field ctx { fld with typ = base } in
      let check = enum_check ~base ~to_int:(Types.to_int base) cases closed in
      (* [populate] reads the field's integer slot rather than its value, so it
         checks membership on the integer the slot already holds. *)
      let int_check = enum_check ~base ~to_int:Fun.id cases closed in
      let get = fld.get in
      let encode_check =
        enum_encode_check ~name ~cases ~closed ~to_int:(Types.to_int base)
      in
      {
        cf with
        raw_reader = checked_read cf check cf.raw_reader;
        raw_writer =
          (fun v runtime buf base write_off ->
            encode_check (get v);
            cf.raw_writer v runtime buf base write_off);
        populate = enum_populate ~base cf int_check;
      }
  | Where { inner; _ } -> compile_field ctx { fld with typ = inner }
  | Bits { width; base; bit_order } -> compile_bits ctx fld width base bit_order
  | Codec
      {
        codec_decode;
        codec_validate;
        codec_encode;
        codec_fixed_size;
        codec_min_size;
        codec_size_of;
        codec_field_readers;
        _;
      } ->
      compile_codec ctx fld ~codec_decode ~codec_validate ~codec_encode
        ~codec_fixed_size ~codec_min_size ~codec_size_of ~codec_field_readers
  | Optional { present; inner } -> compile_optional ctx fld present inner
  | Optional_or { present; inner; default } ->
      compile_optional_or ctx fld present inner default
  | Repeat { size; elem; seq } -> compile_repeat ctx fld size elem seq
  | Union { tag; on; cases; _ } -> compile_union ctx fld tag on cases
  | Casetype { tag; cases; _ } when Codec_bind.binds cases ->
      compile_bound_casetype ctx fld tag cases
  | Array _ | Single_elem _ -> (
      match bound_by_record ctx fld.typ with
      | Some bind -> compile_bound ctx fld bind
      | None -> compile_scalar_or_var ctx fld)
  | _ -> compile_scalar_or_var ctx fld

and compile_map : type a w r.
    layout_ctx ->
    (a, r) field ->
    w typ ->
    (w -> a) ->
    (a -> w) ->
    index_bound:int option ->
    (a, r) compiled_field =
 fun ctx fld inner decode encode ~index_bound ->
  let outer_get = fld.get in
  let inner_fld =
    {
      id = fld.id;
      name = fld.name;
      typ = inner;
      constraint_ = fld.constraint_;
      action = fld.action;
      doc = fld.doc;
      get = (fun v -> encode (outer_get v));
    }
  in
  let cf = compile_field ctx inner_fld in
  let checked_reader =
    match index_bound with
    | None ->
        fun runtime input_end buf base ->
          decode (cf.raw_reader runtime input_end buf base)
    | Some _ ->
        checked_read cf (Types.map_decode ~index_bound decode) cf.raw_reader
  in
  (* A lookup's [decode] is where it checks its index is in range: populate
     runs it too, so [Codec.validate_exn] enforces the bound decode does. Any
     other map's [decode] is the caller's code, which no check calls. The
     inner populate still fills the int slot from the raw value. *)
  let populate =
    match index_bound with
    | None -> cf.populate
    | Some _ ->
        fun arr runtime input_end buf base ->
          cf.populate arr runtime input_end buf base;
          ignore (checked_reader runtime input_end buf base)
  in
  { cf with raw_reader = checked_reader; populate }

and compile_optional : type a r.
    layout_ctx ->
    (a option, r) field ->
    bool expr ->
    a typ ->
    (a option, r) compiled_field =
 fun ctx fld present inner ->
  let inner_size = field_wire_size inner in
  let nfields = ctx.n_fields in
  match (present, inner_size) with
  | Bool true, Some fsize ->
      let inner_reader, inner_writer = inner_codec_accessors inner ctx in
      let inner_populate =
        match inner_span_scan ctx inner fsize with
        | Some scan -> scan
        | None -> wire_populate ctx inner nfields inner_reader
      in
      let get = fld.get in
      optional_compiled ctx
        ~raw_reader:(fun runtime input_end buf base ->
          Some (inner_reader runtime input_end buf base))
        ~raw_writer:(fun v runtime buf _base write_off ->
          match get v with
          | Some iv -> inner_writer runtime buf write_off iv
          | None -> write_off + fsize)
        ~size_delta:fsize
        ~next_off:(advance_next_off ctx.next_off fsize)
        ~populate:inner_populate ()
  | Bool false, _ ->
      optional_compiled ctx
        ~raw_reader:(fun _runtime _input_end _buf _base -> None)
        ~raw_writer:(fun _v _runtime _buf _base write_off -> write_off)
        ~size_delta:0 ~next_off:ctx.next_off ~populate:no_populate ()
  | _, Some fsize ->
      let present_fn = compile_presence ctx present in
      let readable = present_in_bounds ctx present_fn fsize in
      let inner_reader, inner_writer = inner_codec_accessors inner ctx in
      let inner_populate =
        match inner_span_scan ctx inner fsize with
        | Some scan -> scan
        | None -> wire_populate ctx inner nfields inner_reader
      in
      let get = fld.get in
      optional_compiled ctx
        ~raw_reader:(fun runtime input_end buf base ->
          if readable runtime input_end buf base then
            Some (inner_reader runtime input_end buf base)
          else None)
        ~raw_writer:(fun v runtime buf base write_off ->
          match
            (present_fn runtime (Input_end.of_bytes buf) buf base, get v)
          with
          | true, Some iv -> inner_writer runtime buf write_off iv
          | false, None -> write_off
          | present, _ -> optional_presence_mismatch present)
        ~size_delta:0
        ~next_off:(dynamic_optional_next_off ctx present_fn fsize)
        ~populate:(gated_populate readable inner_populate)
        ()
  | _ -> compile_optional_variable ctx fld present inner

(* Variable-size inner: compile it as its own field and gate that compiled plan
   on [present]. This reuses every per-type path (outer-sized byte slices,
   self-delimiting sub-codecs, casetypes), so the inner decodes and encodes
   exactly as it would unwrapped; an absent gate advances no bytes. *)
and compile_optional_variable : type a r.
    layout_ctx ->
    (a option, r) field ->
    bool expr ->
    a typ ->
    (a option, r) compiled_field =
 fun ctx fld present inner ->
  let present_fn = compile_presence ctx present in
  let get = fld.get in
  let inner_fld =
    {
      id = fld.id;
      name = fld.name;
      typ = inner;
      constraint_ = None;
      action = None;
      doc = fld.doc;
      get =
        (fun v ->
          match get v with
          | Some iv -> iv
          | None -> optional_presence_mismatch true);
    }
  in
  let cf = compile_field ctx inner_fld in
  optional_compiled ctx
    ~raw_reader:(fun runtime input_end buf base ->
      if present_fn runtime input_end buf base then
        Some (cf.raw_reader runtime input_end buf base)
      else None)
    ~raw_writer:(fun v runtime buf base write_off ->
      match (present_fn runtime (Input_end.of_bytes buf) buf base, get v) with
      | true, Some _ -> cf.raw_writer v runtime buf base write_off
      | false, None -> write_off
      | present, _ -> optional_presence_mismatch present)
    ~size_delta:0
    ~next_off:
      (Dynamic
         (fun runtime input_end buf base ->
           if present_fn runtime input_end buf base then
             next_off_pos cf.next_off runtime input_end buf base
           else next_off_pos ctx.next_off runtime input_end buf base))
    ~populate:(gated_populate present_fn cf.populate)
    ()

and compile_optional_or : type a r.
    layout_ctx ->
    (a, r) field ->
    bool expr ->
    a typ ->
    a ->
    (a, r) compiled_field =
 fun ctx fld present inner default ->
  let inner_size = field_wire_size inner in
  match (present, inner_size) with
  | Bool true, Some fsize ->
      let inner_reader, inner_writer = inner_codec_accessors inner ctx in
      let get = fld.get in
      let populate =
        match inner_span_scan ctx inner fsize with
        | Some scan -> scan
        | None -> wire_populate ctx inner ctx.n_fields inner_reader
      in
      optional_compiled ctx ~raw_reader:inner_reader
        ~int_reader:(fun runtime input_end buf base ->
          Types.to_int inner (inner_reader runtime input_end buf base))
        ~raw_writer:(fun v runtime buf _base write_off ->
          inner_writer runtime buf write_off (get v))
        ~size_delta:fsize
        ~next_off:(advance_next_off ctx.next_off fsize)
        ~populate ()
  | Bool false, _ -> absent_optional_or ctx inner default
  | _, Some fsize ->
      let present_fn = compile_presence ctx present in
      let readable = present_in_bounds ctx present_fn fsize in
      let inner_reader, inner_writer = inner_codec_accessors inner ctx in
      let get = fld.get in
      let raw_reader runtime input_end buf base =
        if readable runtime input_end buf base then
          inner_reader runtime input_end buf base
        else default
      in
      let populate =
        match inner_span_scan ctx inner fsize with
        (* The reader the generic populate would run answers [default] for an
           absent gate, so a scan standing in for it takes the same gate. *)
        | Some scan -> gated_populate readable scan
        | None ->
            let wire = wire_populate ctx inner ctx.n_fields inner_reader
            and absent =
              build_populate inner ctx.n_fields (fun _ _ _ _ -> default)
            in
            fun arr runtime input_end buf base ->
              if readable runtime input_end buf base then
                wire arr runtime input_end buf base
              else absent arr runtime input_end buf base
      in
      (* Encode always writes the inner's [fsize] bytes; the gate only chooses,
         on decode, between the inner and [default]. *)
      let raw_writer v runtime buf _base write_off =
        inner_writer runtime buf write_off (get v)
      in
      optional_compiled ctx ~raw_reader
        ~int_reader:(fun runtime input_end buf base ->
          Types.to_int inner (raw_reader runtime input_end buf base))
        ~raw_writer ~size_delta:fsize
        ~next_off:(advance_next_off ctx.next_off fsize)
        ~populate ()
  | _ -> compile_optional_or_variable ctx fld present inner default

(* Variable-size inner. As in the fixed case [optional_or] is value-driven and
   always occupies the inner's bytes; the gate only chooses the decoded inner
   vs [default] on the read side, so the layout always advances past it. *)
and compile_optional_or_variable : type a r.
    layout_ctx ->
    (a, r) field ->
    bool expr ->
    a typ ->
    a ->
    (a, r) compiled_field =
 fun ctx fld present inner default ->
  let present_fn = compile_presence ctx present in
  let inner_fld =
    {
      id = fld.id;
      name = fld.name;
      typ = inner;
      constraint_ = None;
      action = None;
      doc = fld.doc;
      get = fld.get;
    }
  in
  let cf = compile_field ctx inner_fld in
  optional_compiled ctx
    ~raw_reader:(fun runtime input_end buf base ->
      if present_fn runtime input_end buf base then
        cf.raw_reader runtime input_end buf base
      else default)
    ~raw_writer:(fun v runtime buf base write_off ->
      cf.raw_writer v runtime buf base write_off)
    ~int_reader:cf.int_reader ~size_delta:0 ~next_off:cf.next_off
    ~populate:cf.populate ()

(* Bitfields share a base word; [cf.size_delta] is the correct non-overlapping
   contribution. Key this off the compiled access rather than the field's type:
   wrapped bitfields such as [bit (bits ...)] arrive here as [Map]/[Where]/[Enum]
   even though they still pack into the current word. *)
let field_size_of_value (fld : (_, _) field) cf ~value_ints =
  match cf.field_access with
  | Bitfield _ -> fun _ _ -> cf.size_delta
  | _ when sized_by_field fld.typ ->
      (* A size naming an earlier field reads it from the record, as decode
         reads it from the buffer. *)
      fun ctx v ->
        let field name =
          match List.assoc_opt name value_ints with
          | Some int_of -> int_of v
          | None -> None
        in
        size_of_typ_value ~field ctx fld.typ (fld.get v)
  | _ -> fun ctx v -> size_of_typ_value ctx fld.typ (fld.get v)

(* The integer a later size reads [fld] as, from a record value: an
   [optional_or] holds its default when absent, as its [int_reader] does. *)
let rec value_int : type a. a typ -> a -> int option =
 fun typ v ->
  match typ with
  | Optional_or { inner; _ } -> value_int inner v
  | _ -> Types.int_of typ v

let field_value_int (fld : (_, _) field) =
  let typ = fld.typ and get = fld.get in
  (fld.name, fun v -> value_int typ (get v))
