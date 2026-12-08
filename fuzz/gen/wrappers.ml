open Gen
open Leaves

(* {1 More leaves and wrappers} *)

let lookup table inner =
  let n = max 1 (List.length table) in
  enum_like
    ~typ:(Wire.lookup table inner.typ)
    ~value_gen:
      (Alcobar.map
         Alcobar.[ Alcobar.range ~min:0 n ]
         (fun i -> List.nth table (i mod n)))
    ~random:inner.random ~adversarial:inner.adversarial

let bits ?bit_order ~width base =
  let typ = Wire.bits ?bit_order ~width base in
  let base_size =
    match base with Wire.U8 -> 1 | U16 | U16be -> 2 | U32 | U32be -> 4
  in
  let mask = (1 lsl width) - 1 in
  let value_gen = Alcobar.map Alcobar.[ Alcobar.int ] (fun n -> n land mask) in
  let boundaries = [ 0; 1; mask; mask - 1; mask lsr 1 ] in
  scalar_int ~hostile:(above_bit_width width) typ base_size value_gen boundaries

let bitfield_total = function
  | Wire.U8 -> 8
  | U16 | U16be -> 16
  | U32 | U32be -> 32

(* A bitfield word is packed in an [Int64]: a U32 word with its top bit set
   does not fit the 31-bit [int] of wasm_of_ocaml. *)
let word_bytes base word =
  let o k = Int64.to_int (Int64.shift_right_logical word k) land 0xFF in
  match base with
  | Wire.U8 -> bytes_of_octets [ o 0 ]
  | U16 -> bytes_of_octets [ o 0; o 8 ]
  | U16be -> bytes_of_octets [ o 8; o 0 ]
  | U32 -> bytes_of_octets [ o 0; o 8; o 16; o 24 ]
  | U32be -> bytes_of_octets [ o 24; o 16; o 8; o 0 ]

let bit_mask width = (1 lsl width) - 1

let pack_bits ~bit_order ~total fields =
  let _, word =
    List.fold_left
      (fun (used, acc) (width, value) ->
        let shift =
          match bit_order with
          | Wire.Lsb_first -> used
          | Msb_first -> total - used - width
        in
        let v = Int64.of_int (value land bit_mask width) in
        (used + width, Int64.logor acc (Int64.shift_left v shift)))
      (0, 0L) fields
  in
  word

let bit_value width =
  Alcobar.map Alcobar.[ Alcobar.int ] (fun n -> n land bit_mask width)

let bitpack3 name ~base ~bit_order (w_a, w_b, w_c) =
  let f_a = Wire.Field.v "a" (Wire.bits ~bit_order ~width:w_a base) in
  let f_b = Wire.Field.v "b" (Wire.bits ~bit_order ~width:w_b base) in
  let f_c = Wire.Field.v "c" (Wire.bits ~bit_order ~width:w_c base) in
  let codec =
    Wire.Codec.v name
      (fun a b c -> (a, b, c))
      Wire.Codec.
        [
          (f_a $ fun (a, _, _) -> a);
          (f_b $ fun (_, b, _) -> b);
          (f_c $ fun (_, _, c) -> c);
        ]
  in
  let total = bitfield_total base in
  let positive =
    Alcobar.map
      Alcobar.[ bit_value w_a; bit_value w_b; bit_value w_c ]
      (fun a b c ->
        let word =
          pack_bits ~bit_order ~total [ (w_a, a); (w_b, b); (w_c, c) ]
        in
        ((a, b, c), word_bytes base word))
  in
  {
    codec;
    typ = Wire.codec codec;
    positive;
    random = bytes_fixed (total / 8);
    adversarial = bytes_fixed (total / 8);
    equal = ( = );
    env = None;
    fields = triple_fields ("a", f_a) ("b", f_b) ("c", f_c);
    adversarial_value = None;
  }

let bitpack2_spill name ~base ~bit_order (w_a, w_b) =
  let f_a = Wire.Field.v "a" (Wire.bits ~bit_order ~width:w_a base) in
  let f_b = Wire.Field.v "b" (Wire.bits ~bit_order ~width:w_b base) in
  let codec =
    Wire.Codec.v name (fun a b -> (a, b)) Wire.Codec.[ f_a $ fst; f_b $ snd ]
  in
  let total = bitfield_total base in
  let one width value =
    word_bytes base (pack_bits ~bit_order ~total [ (width, value) ])
  in
  let positive =
    Alcobar.map
      Alcobar.[ bit_value w_a; bit_value w_b ]
      (fun a b -> ((a, b), Bytes.cat (one w_a a) (one w_b b)))
  in
  {
    codec;
    typ = Wire.codec codec;
    positive;
    random = bytes_fixed (2 * (total / 8));
    adversarial = bytes_fixed (2 * (total / 8));
    equal = ( = );
    env = None;
    fields = pair_fields ("a", f_a) ("b", f_b);
    adversarial_value = None;
  }

let bitpack_split_orders =
  let f_x =
    Wire.Field.v "x" (Wire.bits ~bit_order:Wire.Msb_first ~width:4 Wire.U8)
  in
  let f_y =
    Wire.Field.v "y" (Wire.bits ~bit_order:Wire.Lsb_first ~width:4 Wire.U8)
  in
  let codec =
    Wire.Codec.v "_bitpack_split_orders"
      (fun x y -> (x, y))
      Wire.Codec.[ f_x $ fst; f_y $ snd ]
  in
  let positive =
    Alcobar.map
      Alcobar.[ bit_value 4; bit_value 4 ]
      (fun x y -> ((x, y), bytes_of_octets [ x lsl 4; y ]))
  in
  {
    codec;
    typ = Wire.codec codec;
    positive;
    random = bytes_fixed 2;
    adversarial = bytes_fixed 2;
    equal = ( = );
    env = None;
    fields = pair_fields ("x", f_x) ("y", f_y);
    adversarial_value = None;
  }

let bitpack_u8_msb =
  bitpack3 "_bitpack_u8_msb" ~base:Wire.U8 ~bit_order:Wire.Msb_first (1, 2, 5)

let bitpack_u8_lsb =
  bitpack3 "_bitpack_u8_lsb" ~base:Wire.U8 ~bit_order:Wire.Lsb_first (1, 2, 5)

let bitpack_u8_spill =
  bitpack2_spill "_bitpack_u8_spill" ~base:Wire.U8 ~bit_order:Wire.Msb_first
    (5, 5)

let bitpack_u16_msb =
  bitpack3 "_bitpack_u16_msb" ~base:Wire.U16 ~bit_order:Wire.Msb_first (3, 2, 11)

let bitpack_u16_lsb =
  bitpack3 "_bitpack_u16_lsb" ~base:Wire.U16 ~bit_order:Wire.Lsb_first (3, 2, 11)

let bitpack_u16be_msb =
  bitpack3 "_bitpack_u16be_msb" ~base:Wire.U16be ~bit_order:Wire.Msb_first
    (3, 2, 11)

let bitpack_u16be_lsb =
  bitpack3 "_bitpack_u16be_lsb" ~base:Wire.U16be ~bit_order:Wire.Lsb_first
    (3, 2, 11)

let bitpack_u16be_spill =
  bitpack2_spill "_bitpack_u16be_spill" ~base:Wire.U16be
    ~bit_order:Wire.Lsb_first (9, 9)

let bitpack_u32_msb =
  bitpack3 "_bitpack_u32_msb" ~base:Wire.U32 ~bit_order:Wire.Msb_first
    (6, 10, 16)

let bitpack_u32_lsb =
  bitpack3 "_bitpack_u32_lsb" ~base:Wire.U32 ~bit_order:Wire.Lsb_first
    (6, 10, 16)

let bitpack_u32be_msb =
  bitpack3 "_bitpack_u32be_msb" ~base:Wire.U32be ~bit_order:Wire.Msb_first
    (6, 10, 16)

let bitpack_u32be_lsb =
  bitpack3 "_bitpack_u32be_lsb" ~base:Wire.U32be ~bit_order:Wire.Lsb_first
    (6, 10, 16)

let bit inner =
  let typ = Wire.bit inner.typ in
  let codec = codec_of_typ typ in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.bool ]
      (fun b ->
        let sz = Wire.Codec.size codec b in
        let buf = Bytes.create sz in
        Wire.Codec.encode codec b buf ~off:0;
        (b, buf))
  in
  {
    codec;
    typ;
    positive;
    random = inner.random;
    adversarial = inner.adversarial;
    equal = Bool.equal;
    env = None;
    fields = [];
    adversarial_value = None;
  }

let array_seq n inner =
  array_sized (Wire.array_seq Wire.Private.Types.seq_list) n inner

let repeat_seq ?(name = "_rep_seq") ~bytes inner =
  repeat_sized name
    (fun ~size typ ->
      Wire.Field.repeat_seq "_items" ~seq:Wire.Private.Types.seq_list ~size typ)
    ~bytes inner

(* Two-uint8 record where the second field's [~where] references
   the first via [Field.anon]. Exercises the anon constructor. *)
let field_anon =
  let f_a = Wire.Field.v "a" Wire.uint8 in
  let anon = Wire.Field.anon Wire.uint8 in
  let _ = anon in
  let codec =
    Wire.Codec.v "_anon"
      (fun a b -> (a, b))
      Wire.Codec.
        [
          (f_a $ fun (a, _) -> a);
          (Wire.Field.v "b" Wire.uint8 $ fun (_, b) -> b);
        ]
  in
  let typ = Wire.codec codec in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.uint8; Alcobar.uint8 ]
      (fun a b ->
        let buf = Bytes.create 2 in
        Bytes.set_uint8 buf 0 a;
        Bytes.set_uint8 buf 1 b;
        ((Wire.UInt8.v a, Wire.UInt8.v b), buf))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 2;
    adversarial = bytes_fixed 2;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Codec referencing [Param.input] in its [~where]. Each test run binds
   a fresh env with the input set, so adversarials can violate the
   constraint without spilling state. *)
let param_input =
  let limit = Wire.Param.input "limit" Wire.uint8 in
  let f_v =
    Wire.Field.v "v" Wire.uint8 ~where:(fun v ->
        Wire.Expr.(Wire.Field.ref v <= Wire.Param.expr limit))
  in
  let codec =
    Wire.Codec.v "_param_in" (fun v -> v) Wire.Codec.[ (f_v $ fun v -> v) ]
  in
  let typ = Wire.codec codec in
  let strategy =
    {
      positive = (fun env -> Wire.Param.bind limit (Wire.UInt8.v 100) env);
      fuzz =
        Alcobar.map
          Alcobar.[ u8_value_gen ]
          (fun lim env -> Wire.Param.bind limit lim env);
    }
  in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.range ~min:0 101 ]
      (fun v ->
        let buf = Bytes.create 1 in
        Bytes.set_uint8 buf 0 v;
        (Wire.UInt8.v v, buf))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 1;
    adversarial = bytes_fixed 1;
    equal = Wire.UInt8.equal;
    env = Some strategy;
    fields = [];
    adversarial_value = None;
  }

(* A 1-byte positive: a uint8 value written to a single-byte buffer. *)
let u8_positive =
  Alcobar.map
    Alcobar.[ Alcobar.uint8 ]
    (fun v ->
      let buf = Bytes.create 1 in
      Bytes.set_uint8 buf 0 v;
      (Wire.UInt8.v v, buf))

(* A single-uint8 codec whose field carries [action], with an env strategy
   that rebuilds the (param-free) env on demand. *)
let action_codec name action =
  let f = Wire.Field.v "v" ~action Wire.uint8 in
  let codec = Wire.Codec.v name (fun v -> v) Wire.Codec.[ (f $ fun v -> v) ] in
  (* Output params only: nothing to bind, so the binder is the identity. *)
  {
    codec;
    typ = Wire.codec codec;
    positive = u8_positive;
    random = bytes_fixed 1;
    adversarial = bytes_fixed 1;
    equal = Wire.UInt8.equal;
    env = Some { positive = Fun.id; fuzz = Alcobar.const Fun.id };
    fields = [];
    adversarial_value = None;
  }

(* Codec with [Action.on_success [assign out (Field.ref f); abort?]]
   exercising Action.assign, return_bool, abort, if_, var, on_act. *)
let action =
  let out = Wire.Param.output "out" Wire.uint8 in
  let f_v = Wire.Field.v "v" Wire.uint8 in
  action_codec "_action"
    (Wire.Action.on_success
       [
         Wire.Action.var "local" (Wire.Field.ref f_v);
         Wire.Action.assign out (Wire.Field.ref f_v);
         Wire.Action.if_ (Wire.Expr.bool true)
           [ Wire.Action.return_bool (Wire.Expr.bool true) ]
           None;
       ])

(* Codec whose field [~action] is [Action.abort]: every successful field
   parse triggers an unconditional failure. The driver uses
   {!reject_cases} since no input bytes can decode successfully. *)
let action_abort =
  let f =
    Wire.Field.v "v"
      ~action:(Wire.Action.on_success [ Wire.Action.abort ])
      Wire.uint8
  in
  let codec =
    Wire.Codec.v "_abort" (fun v -> v) Wire.Codec.[ (f $ fun v -> v) ]
  in
  let typ = Wire.codec codec in
  {
    codec;
    typ;
    (* Positive is unused by [reject_cases]; kept for type-shape parity. *)
    positive = u8_positive;
    random = bytes_fixed 1;
    adversarial = bytes_fixed 1;
    equal = Wire.UInt8.equal;
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Same as [action] but using [Action.on_act] in place of
   [on_success]. *)
let action_on_act =
  let out = Wire.Param.output "out" Wire.uint8 in
  let f_v = Wire.Field.v "v" Wire.uint8 in
  action_codec "_action_on_act"
    (Wire.Action.on_act
       [
         Wire.Action.assign out (Wire.Field.ref f_v);
         Wire.Action.return_bool (Wire.Expr.bool true);
       ])

(* Single-float codec whose field carries [~where:is_nan]. Positives are
   NaN bit patterns; non-NaN bytes are rejected. *)
let nan_float64 =
  let f = Wire.Field.v "v" ~where:Wire.is_nan Wire.float64 in
  let codec =
    Wire.Codec.v "_nan" (fun v -> v) Wire.Codec.[ (f $ fun v -> v) ]
  in
  let typ = Wire.codec codec in
  let nan_bit_patterns =
    [
      0x7FF8_0000_0000_0001L;
      0xFFF8_0000_0000_0001L;
      Int64.bits_of_float Float.nan;
    ]
  in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.choose (List.map Alcobar.const nan_bit_patterns) ]
      (fun bits ->
        let v = Int64.float_of_bits bits in
        let buf = Bytes.create 8 in
        Bytes.set_int64_le buf 0 bits;
        (v, buf))
  in
  let adversarial =
    Alcobar.map
      Alcobar.
        [ Alcobar.choose (List.map Alcobar.const [ 0.0; 1.0; Float.infinity ]) ]
      (fun v ->
        let buf = Bytes.create 8 in
        Bytes.set_int64_le buf 0 (Int64.bits_of_float v);
        buf)
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 8;
    adversarial;
    equal = float64_bits_equal;
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Single-field float codec whose field carries [~where:is_finite]. Adversarial
   bytes include NaN and infinity bit patterns. *)
let finite_float64 =
  let f = Wire.Field.v "v" ~where:Wire.is_finite Wire.float64 in
  let codec =
    Wire.Codec.v "_finite" (fun v -> v) Wire.Codec.[ (f $ fun v -> v) ]
  in
  let typ = Wire.codec codec in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.float ]
      (fun v ->
        let v = if Float.is_finite v then v else 0.0 in
        let buf = Bytes.create 8 in
        Wire.Codec.encode codec v buf ~off:0;
        (v, buf))
  in
  let adversarial =
    Alcobar.map
      Alcobar.
        [
          Alcobar.choose
            (List.map Alcobar.const
               [ Float.nan; Float.infinity; Float.neg_infinity ]);
        ]
      (fun v ->
        let buf = Bytes.create 8 in
        Bytes.set_int64_be buf 0 (Int64.bits_of_float v);
        buf)
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 8;
    adversarial;
    equal = float64_bits_equal;
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Codec whose constraint exercises every integer Expr operator 3D projects
   (arithmetic, bitwise, comparison, logical, casts), each where 3D verifies it:
   a divisor known to be non-zero, sums and products inside their types.
   Positives satisfy the chained predicate; the selected operation varies with
   [a], so adversarials reach each branch at its edges. *)
let build_expr_ops_pred a b =
  let module E = Wire.Expr in
  let selector = E.(a land Wire.int 7) in
  let divided =
    E.if_then_else E.(selector = Wire.int 3) E.(a / b) E.(a mod b)
  in
  let arith =
    E.if_then_else
      E.(selector = Wire.int 0)
      E.(Wire.int 1000 + (b / (a + Wire.int 1)))
      E.(if_then_else (b > Wire.int 0) divided (a * Wire.int 4))
  in
  let bw = E.(a land Wire.int 0xFF lor (a lxor a)) in
  let shifted = E.((a lsl Wire.int 0) lsr Wire.int 0) in
  let casts =
    E.(
      to_uint8 a + to_uint16 b + to_uint32 a
      + Wire.Private.Types.Expr.to_uint64 b)
  in
  E.(
    arith >= Wire.int 0
    && bw >= Wire.int 0
    && shifted >= Wire.int 0
    && casts >= Wire.int 0
    && a = a
    && a <> Wire.int 256
    && a >= Wire.int 0
    && b <= Wire.int 0xFF
    && not (bool false)
    || bool true)

let expr_ops =
  let f_a = Wire.Field.v "a" Wire.uint8 in
  let f_b =
    Wire.Field.v "b" Wire.uint8 ~where:(fun b ->
        build_expr_ops_pred (Wire.Field.ref f_a) (Wire.Field.ref b))
  in
  let codec =
    Wire.Codec.v "_expr_ops"
      (fun a b -> (a, b))
      Wire.Codec.[ (f_a $ fun (a, _) -> a); (f_b $ fun (_, b) -> b) ]
  in
  let typ = Wire.codec codec in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.uint8; Alcobar.uint8 ]
      (fun a b ->
        let b = 1 + (b mod 255) in
        let a = if a land 1 = 0 || b = 255 then b else b + 1 in
        let buf = Bytes.create 2 in
        Bytes.set_uint8 buf 0 a;
        Bytes.set_uint8 buf 1 b;
        ((Wire.UInt8.v a, Wire.UInt8.v b), buf))
  in
  let adversarial =
    Alcobar.choose
      (List.map
         (fun octets -> Alcobar.const (bytes_of_octets octets))
         [
           [ 0; 1 ];
           (* the sum *)
           [ 3; 0 ];
           (* the product, with a zero divisor ruled out *)
           [ 3; 1 ];
           (* the division *)
           [ 4; 255 ];
           (* the remainder *)
         ])
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 2;
    adversarial;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Codec ending in [rest_bytes] whose tail length is computed from a
   bound [Param.input "total"]. *)
let rest_bytes =
  let total = Wire.Param.input "total" Wire.uint16be in
  let f_hdr = Wire.Field.v "hdr" Wire.uint8 in
  let f_tail = Wire.Field.v "tail" (Wire.rest_bytes total) in
  let codec =
    Wire.Codec.v "_rest"
      (fun h t -> (h, t))
      Wire.Codec.[ (f_hdr $ fun (h, _) -> h); (f_tail $ fun (_, t) -> t) ]
  in
  let typ = Wire.codec codec in
  let tail_len = 5 in
  let strategy =
    {
      positive =
        (fun env -> Wire.Param.bind total (Wire.UInt16.v (1 + tail_len)) env);
      fuzz =
        Alcobar.map
          Alcobar.[ Alcobar.uint16 ]
          (fun n env -> Wire.Param.bind total (Wire.UInt16.v n) env);
    }
  in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.uint8; Alcobar.bytes_fixed tail_len ]
      (fun h tail ->
        let buf = Bytes.create (1 + tail_len) in
        Bytes.set_uint8 buf 0 h;
        Bytes.blit_string tail 0 buf 1 tail_len;
        ((Wire.UInt8.v h, tail), buf))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed (1 + tail_len);
    adversarial = bytes_fixed (1 + tail_len);
    equal = ( = );
    env = Some strategy;
    fields = [];
    adversarial_value = None;
  }

(* A [byte_array] whose [~size] is a bound [Param.input], bound through
   [bind_by_name] (the by-name binder the differential harness uses) rather than
   the typed [Param.bind] every other param gen uses. A binder that does not
   reach the param's runtime cell resolves the size to 0 and truncates the field,
   so it shows up here as a positive decode mismatch. *)
let param_size =
  let n = Wire.Param.input "n" Wire.uint8 in
  let f = Wire.Field.v "data" (Wire.byte_array ~size:(Wire.Param.expr n)) in
  let codec =
    Wire.Codec.v "_param_size" (fun d -> d) Wire.Codec.[ (f $ fun d -> d) ]
  in
  let typ = Wire.codec codec in
  let data_len = 4 in
  let strategy =
    {
      positive = (fun env -> Wire.Private.Param.bind_by_name "n" data_len env);
      fuzz =
        Alcobar.map
          Alcobar.[ Alcobar.uint8 ]
          (fun k env -> Wire.Private.Param.bind_by_name "n" k env);
    }
  in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.bytes_fixed data_len ]
      (fun b -> (b, bytes_of_string b))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_any;
    adversarial = bytes_any;
    equal = String.equal;
    env = Some strategy;
    fields = [];
    adversarial_value = None;
  }

(* [Wire.Expr.if_then_else] driving a field size: the [len] byte selects the
   payload width, with 0 meaning a fixed fallback (the documented "0 means N"
   shape). Exercises the ternary on the decode size path. *)
let if_then_else =
  let f_len = Wire.Field.v "len" Wire.uint8 in
  let f_data =
    Wire.Field.v "data"
      (Wire.byte_array
         ~size:
           Wire.Expr.(
             if_then_else
               (Wire.Field.ref f_len = Wire.int 0)
               (Wire.int 3) (Wire.Field.ref f_len)))
  in
  let codec =
    Wire.Codec.v "_ite"
      (fun len data -> (len, data))
      Wire.Codec.[ f_len $ fst; f_data $ snd ]
  in
  let typ = Wire.codec codec in
  let positive =
    Alcobar.dynamic_bind (Alcobar.range ~min:0 6) (fun len ->
        let sz = if len = 0 then 3 else len in
        Alcobar.map
          Alcobar.[ Alcobar.bytes_fixed sz ]
          (fun b ->
            let buf = Bytes.create (1 + sz) in
            Bytes.set_uint8 buf 0 len;
            Bytes.blit_string b 0 buf 1 sz;
            ((Wire.UInt8.v len, b), buf)))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* Two-field codec whose second field's [~where] references
   [Wire.sizeof_this] and [Wire.sizeof]. [sizeof_this] is the description's
   fixed prefix, so it is 2 here (both fields) wherever it is read, not the
   offset of the field reading it. *)
let sizeof =
  let f_a = Wire.Field.v "a" Wire.uint8 in
  let f_b =
    Wire.Field.v "b" Wire.uint8 ~where:(fun _ ->
        Wire.Expr.(
          Wire.sizeof_this = Wire.int 2 && Wire.sizeof Wire.uint8 = Wire.int 1))
  in
  let codec =
    Wire.Codec.v "_sizeof"
      (fun a b -> (a, b))
      Wire.Codec.[ (f_a $ fun (a, _) -> a); (f_b $ fun (_, b) -> b) ]
  in
  let typ = Wire.codec codec in
  let positive =
    Alcobar.map
      Alcobar.[ Alcobar.uint8; Alcobar.uint8 ]
      (fun a b ->
        let buf = Bytes.create 2 in
        Bytes.set_uint8 buf 0 a;
        Bytes.set_uint8 buf 1 b;
        ((Wire.UInt8.v a, Wire.UInt8.v b), buf))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_fixed 2;
    adversarial = bytes_fixed 2;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* A uint8 [gate] field followed by a [mk_payload]-built payload field that
   reads the gate (the shared shape behind the dynamic optional leaves). *)
let gate_codec name mk_payload positive =
  let f_gate = Wire.Field.v "gate" Wire.uint8 in
  let f_payload = mk_payload f_gate in
  let codec =
    Wire.Codec.v name
      (fun gate payload -> (gate, payload))
      Wire.Codec.[ (f_gate $ fun (g, _) -> g); (f_payload $ fun (_, p) -> p) ]
  in
  {
    codec;
    typ = Wire.codec codec;
    positive;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

let gate_present f_gate = Wire.Expr.(Wire.Field.ref f_gate <> Wire.int 0)

(* The present-branch bytes shared by both dynamic optional leaves: gate byte
   set to 1, then the uint16be payload. *)
let gate_on_bytes v =
  let buf = Bytes.create 3 in
  Bytes.set_uint8 buf 0 1;
  Bytes.set_uint16_be buf 1 v;
  buf

let gate_positive ~present_value ~absent =
  Alcobar.map
    Alcobar.[ Alcobar.bool; Alcobar.uint16 ]
    (fun present v ->
      if present then (present_value (Wire.UInt16.v v), gate_on_bytes v)
      else absent ())

(* Dynamic-gate optional: a uint8 [gate] field controls whether a uint16be
   payload is present via [Field.optional ~present:(Field.ref gate <> 0)]. *)
let optional_dynamic =
  gate_codec "_opt_dyn"
    (fun g ->
      Wire.Field.optional "payload" ~present:(gate_present g) Wire.uint16be)
    (gate_positive
       ~present_value:(fun v -> (Wire.UInt8.v 1, Some v))
       ~absent:(fun () -> ((Wire.UInt8.zero, None), bytes_of_octets [ 0 ])))

(* Dynamic-gate optional_or: same shape, with a default value used when
   absent. *)
let optional_or_dynamic =
  gate_codec "_opt_or_dyn"
    (fun g ->
      Wire.Field.optional_or "payload" ~present:(gate_present g)
        ~default:(Wire.UInt16.v 0xCAFE) Wire.uint16be)
    (gate_positive
       ~present_value:(fun v -> (Wire.UInt8.v 1, v))
       ~absent:(fun () ->
         let buf = Bytes.create 3 in
         Bytes.set_uint8 buf 0 0;
         Bytes.set_uint16_be buf 1 0xCAFE;
         ((Wire.UInt8.zero, Wire.UInt16.v 0xCAFE), buf)))

(* Present/absent gate, a span of the drawn length, and a zero tail, encoded
   through the codec so the span's length byte and the payload's offset stay
   consistent. *)
let opt_dyn_span_positive codec =
  Alcobar.map
    Alcobar.
      [
        Alcobar.bool;
        Alcobar.uint16;
        Alcobar.range ~min:0 8;
        Alcobar.range ~min:0 4;
      ]
    (fun present v span_len tail_len ->
      let value =
        ( Wire.UInt8.v (if present then 1 else 0),
          String.make span_len 'x',
          (if present then Some (Wire.UInt16.v v) else None),
          String.make tail_len '\x00' )
      in
      let sz = Wire.Codec.size codec value in
      let buf = Bytes.create sz in
      Wire.Codec.encode codec value buf ~off:0;
      (value, buf))

(* Dynamic-gate optional at a *runtime* offset. [optional_dynamic] keeps its
   gate and payload adjacent at static offsets, where the payload can never
   land past the end of the buffer. Here a length-prefixed span sits between
   them, so the payload's offset comes from the [len] byte, and the greedy
   tail lets the record's span resolve to the whole buffer -- the record-level
   bounds check passes and the optional's own read is the first thing that can
   leave the buffer. That is the shape whose read has no [field_wire_size] to
   bound-check it. *)
let optional_dyn_after_span =
  let f_gate = Wire.Field.v "gate" Wire.uint8 in
  let f_len = Wire.Field.v "len" Wire.uint8 in
  let f_span =
    Wire.Field.v "span" (Wire.byte_array ~size:(Wire.Field.ref f_len))
  in
  let f_payload =
    Wire.Field.optional "payload" ~present:(gate_present f_gate) Wire.uint16be
  in
  let f_tail = Wire.Field.v "tail" Wire.all_zeros in
  let gate_of (g, _, _, _) = g in
  let len_of (_, span, _, _) = Wire.UInt8.v (String.length span) in
  let span_of (_, span, _, _) = span in
  let payload_of (_, _, payload, _) = payload in
  let tail_of (_, _, _, tail) = tail in
  let codec =
    Wire.Codec.v "_opt_dyn_span"
      (fun gate _len span payload tail -> (gate, span, payload, tail))
      Wire.Codec.
        [
          f_gate $ gate_of;
          f_len $ len_of;
          f_span $ span_of;
          f_payload $ payload_of;
          f_tail $ tail_of;
        ]
  in
  (* Every slot of the shape #262 lived in: a span at a runtime size, an
     optional at a runtime offset behind it, and a greedy tail. Addressing them
     one at a time is what turns [View.get] loose on an attacker-supplied
     [len] and [View.set] loose next to a neighbour whose offset moves. *)
  let fields =
    [
      slot "gate" f_gate gate_of;
      slot "len" f_len len_of;
      slot "span" f_span span_of;
      slot "payload" f_payload payload_of;
      slot "tail" f_tail tail_of;
    ]
  in
  {
    codec;
    typ = Wire.codec codec;
    positive = opt_dyn_span_positive codec;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields;
    adversarial_value = None;
  }

(* {1 Union} *)

type union_body =
  | Short of Wire.UInt16.t
  | Long of Wire.UInt32.t
  | Unknown of Wire.UInt8.t * Wire.UInt8.t

let union_body_field f_kind =
  Wire.Field.union "body" ~on:f_kind ~casetype:"_union_body"
    [
      Wire.case ~index:(Wire.UInt8.v 1) Wire.uint16be
        ~inject:(fun v -> Short v)
        ~project:(function Short v -> Some v | _ -> None);
      Wire.case ~index:(Wire.UInt8.v 2) Wire.uint32be
        ~inject:(fun v -> Long v)
        ~project:(function Long v -> Some v | _ -> None);
      Wire.default Wire.uint8
        ~inject:(fun tag v -> Unknown (tag, v))
        ~project:(function Unknown (tag, v) -> Some (tag, v) | _ -> None);
    ]

(* One of the three branches, a span of the drawn length and a tail byte,
   encoded through the codec so the tag and the length byte stay consistent with
   the value. The default's tag is drawn from the ones no case claims. *)
let union_span_positive codec =
  Alcobar.map
    Alcobar.
      [
        Alcobar.range ~min:0 3;
        Alcobar.uint16;
        Alcobar.range ~min:3 253;
        Alcobar.range ~min:0 8;
        Alcobar.uint8;
      ]
    (fun case v tag span_len tail ->
      let body =
        match case with
        | 0 -> Short (Wire.UInt16.v v)
        | 1 -> Long (Wire.UInt32.of_int (v * 0x10001))
        | _ -> Unknown (Wire.UInt8.v tag, Wire.UInt8.v (v land 0xff))
      in
      let value = (String.make span_len 'x', body, Wire.UInt8.v tail) in
      let buf = Bytes.create (Wire.Codec.size codec value) in
      Wire.Codec.encode codec value buf ~off:0;
      (value, buf))

(* A union switching on a tag that is not next to it: a length-prefixed span
   sits between the two, so the union's offset comes from the [len] byte, and a
   fixed field follows it, so the union's own size places that one. The default
   branch takes every tag the two cases leave, which makes each buffer long
   enough a record. *)
let union_after_span =
  let f_kind = Wire.Field.v "kind" Wire.uint8 in
  let f_len = Wire.Field.v "len" Wire.uint8 in
  let f_span =
    Wire.Field.v "span" (Wire.byte_array ~size:(Wire.Field.ref f_len))
  in
  let f_body = union_body_field f_kind in
  let f_tail = Wire.Field.v "tail" Wire.uint8 in
  let kind_of (_, body, _) =
    match body with
    | Short _ -> Wire.UInt8.v 1
    | Long _ -> Wire.UInt8.v 2
    | Unknown (tag, _) -> tag
  in
  let len_of (span, _, _) = Wire.UInt8.v (String.length span) in
  let span_of (span, _, _) = span in
  let body_of (_, body, _) = body in
  let tail_of (_, _, tail) = tail in
  let codec =
    Wire.Codec.v "_union_span"
      (fun _kind _len span body tail -> (span, body, tail))
      Wire.Codec.
        [
          f_kind $ kind_of;
          f_len $ len_of;
          f_span $ span_of;
          f_body $ body_of;
          f_tail $ tail_of;
        ]
  in
  {
    codec;
    typ = Wire.codec codec;
    positive = union_span_positive codec;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields =
      [
        slot "kind" f_kind kind_of;
        slot "len" f_len len_of;
        slot "span" f_span span_of;
        slot "body" f_body body_of;
        slot "tail" f_tail tail_of;
      ];
    adversarial_value = None;
  }

(* A union whose case bodies are sized by the field before its tag, as an ITCH
   message is by its length: the explicit case takes [len] bytes, the default
   [len - 1], which a [len] of 0 makes negative, and a fixed field follows so
   the body's size places it. *)
type sized_body = Known of string | Unclaimed of Wire.UInt8.t * string

let union_sized_body f_len f_kind =
  Wire.Field.union "body" ~on:f_kind ~casetype:"_union_sized_body"
    [
      Wire.case ~index:(Wire.UInt8.v 1)
        (Wire.byte_array ~size:(Wire.Field.ref f_len))
        ~inject:(fun v -> Known v)
        ~project:(function Known v -> Some v | _ -> None);
      Wire.default
        (Wire.byte_array ~size:Wire.Expr.(Wire.Field.ref f_len - Wire.int 1))
        ~inject:(fun tag v -> Unclaimed (tag, v))
        ~project:(function Unclaimed (tag, v) -> Some (tag, v) | _ -> None);
    ]

(* Either case, the default's tag drawn from those no case claims, encoded
   through the codec so the length byte and the tag agree with the value. *)
let union_sized_positive codec =
  Alcobar.map
    Alcobar.
      [ Alcobar.bool; Alcobar.range ~min:2 254; Alcobar.range ~min:0 8; uint8 ]
    (fun known tag n tail ->
      let s = String.make n 'x' in
      let body = if known then Known s else Unclaimed (Wire.UInt8.v tag, s) in
      let value = (body, Wire.UInt8.v tail) in
      let buf = Bytes.create (Wire.Codec.size codec value) in
      Wire.Codec.encode codec value buf ~off:0;
      (value, buf))

let union_sized =
  let f_len = Wire.Field.v "len" Wire.uint8 in
  let f_kind = Wire.Field.v "kind" Wire.uint8 in
  let f_body = union_sized_body f_len f_kind in
  let f_tail = Wire.Field.v "tail" Wire.uint8 in
  let len_of (body, _) =
    match body with
    | Known s -> Wire.UInt8.v (String.length s)
    | Unclaimed (_, s) -> Wire.UInt8.v (String.length s + 1)
  in
  let kind_of (body, _) =
    match body with Known _ -> Wire.UInt8.v 1 | Unclaimed (tag, _) -> tag
  in
  let body_of (body, _) = body in
  let tail_of (_, tail) = tail in
  let codec =
    Wire.Codec.v "_union_sized"
      (fun _len _kind body tail -> (body, tail))
      Wire.Codec.
        [ f_len $ len_of; f_kind $ kind_of; f_body $ body_of; f_tail $ tail_of ]
  in
  {
    codec;
    typ = Wire.codec codec;
    positive = union_sized_positive codec;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields =
      [
        slot "len" f_len len_of;
        slot "kind" f_kind kind_of;
        slot "body" f_body body_of;
        slot "tail" f_tail tail_of;
      ];
    adversarial_value = None;
  }

(* A casetype, its tag inline, one of whose case bodies is sized by the field
   before it: [n - 2] bytes, which an [n] below 2 makes negative, beside a
   fixed case, then a fixed field. *)
type inline_body = Span of string | Word of Wire.UInt16.t

let casetype_sized_body f_n =
  Wire.casetype "_casetype_sized_body" Wire.uint8
    [
      Wire.case ~index:(Wire.UInt8.v 1)
        (Wire.byte_array ~size:Wire.Expr.(Wire.Field.ref f_n - Wire.int 2))
        ~inject:(fun v -> Span v)
        ~project:(function Span v -> Some v | _ -> None);
      Wire.case ~index:(Wire.UInt8.v 2) Wire.uint16be
        ~inject:(fun v -> Word v)
        ~project:(function Word v -> Some v | _ -> None);
    ]

let casetype_sized_positive codec =
  Alcobar.map
    Alcobar.[ Alcobar.bool; Alcobar.range ~min:0 8; uint16; uint8 ]
    (fun span k w tail ->
      (* A word's length byte is free; a span's is its size and 2. *)
      let n, body =
        if span then (k + 2, Span (String.make k 'x'))
        else (w land 0xff, Word (Wire.UInt16.v w))
      in
      let value = (Wire.UInt8.v n, body, Wire.UInt8.v tail) in
      let buf = Bytes.create (Wire.Codec.size codec value) in
      Wire.Codec.encode codec value buf ~off:0;
      (value, buf))

let casetype_sized =
  let f_n = Wire.Field.v "n" Wire.uint8 in
  let f_body = Wire.Field.v "body" (casetype_sized_body f_n) in
  let f_tail = Wire.Field.v "tail" Wire.uint8 in
  let n_of (n, _, _) = n in
  let body_of (_, body, _) = body in
  let tail_of (_, _, tail) = tail in
  let codec =
    Wire.Codec.v "_casetype_sized"
      (fun n body tail -> (n, body, tail))
      Wire.Codec.[ f_n $ n_of; f_body $ body_of; f_tail $ tail_of ]
  in
  {
    codec;
    typ = Wire.codec codec;
    positive = casetype_sized_positive codec;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields =
      [
        slot "n" f_n n_of;
        slot "body" f_body body_of;
        slot "tail" f_tail tail_of;
      ];
    adversarial_value = None;
  }

(* A union whose case bodies are bytes of a literal size: a copy, a slice and,
   for the default, a copy, with a fixed field after it. *)
type literal_body =
  | Copy of string
  | Slice of Bytesrw.Bytes.Slice.t
  | Filler of Wire.UInt8.t * string

let union_literal_body f_kind =
  Wire.Field.union "body" ~on:f_kind ~casetype:"_union_literal_body"
    [
      Wire.case ~index:(Wire.UInt8.v 1)
        (Wire.byte_array ~size:(Wire.int 3))
        ~inject:(fun v -> Copy v)
        ~project:(function Copy v -> Some v | _ -> None);
      Wire.case ~index:(Wire.UInt8.v 2)
        (Wire.byte_slice ~size:(Wire.int 2))
        ~inject:(fun v -> Slice v)
        ~project:(function Slice v -> Some v | _ -> None);
      Wire.default
        (Wire.byte_array ~size:(Wire.int 1))
        ~inject:(fun tag v -> Filler (tag, v))
        ~project:(function Filler (tag, v) -> Some (tag, v) | _ -> None);
    ]

(* A record of one of the three cases, the bytes of each from [span], which is
   given the size the case has. *)
let union_literal_value span =
  Alcobar.map
    Alcobar.[ range 3; span 3; span 2; span 1; range ~min:3 253; uint8 ]
    (fun case copy slice filler tag tail ->
      let body =
        match case with
        | 0 -> Copy copy
        | 1 -> Slice (slice_of_string slice)
        | _ -> Filler (Wire.UInt8.v tag, filler)
      in
      (body, Wire.UInt8.v tail))

let union_literal =
  let f_kind = Wire.Field.v "kind" Wire.uint8 in
  let f_body = union_literal_body f_kind in
  let f_tail = Wire.Field.v "tail" Wire.uint8 in
  let kind_of (body, _) =
    match body with
    | Copy _ -> Wire.UInt8.v 1
    | Slice _ -> Wire.UInt8.v 2
    | Filler (tag, _) -> tag
  in
  let body_of (body, _) = body in
  let tail_of (_, tail) = tail in
  let codec =
    Wire.Codec.v "_union_literal"
      (fun _kind body tail -> (body, tail))
      Wire.Codec.[ f_kind $ kind_of; f_body $ body_of; f_tail $ tail_of ]
  in
  let equal_body a b =
    match (a, b) with
    | Slice a, Slice b -> slice_equal a b
    | (Copy _ | Slice _ | Filler _), _ -> a = b
  in
  {
    codec;
    typ = Wire.codec codec;
    positive =
      Alcobar.map
        Alcobar.[ union_literal_value Alcobar.bytes_fixed ]
        (fun value ->
          let buf = Bytes.create (Wire.Codec.size codec value) in
          Wire.Codec.encode codec value buf ~off:0;
          (value, buf));
    random = bytes_any;
    adversarial = bytes_any;
    equal = (fun (a, x) (b, y) -> x = y && equal_body a b);
    env = None;
    fields =
      [
        slot "kind" f_kind kind_of;
        slot ~equal:equal_body "body" f_body body_of;
        slot "tail" f_tail tail_of;
      ];
    adversarial_value = Some (union_literal_value byte_lengths_around);
  }

(* {1 Casetype} *)

(* A case of tag [index], [None] for the default, whose values carry the tag
   they were decoded with; [positive] makes values of tag [tag]. *)
type 'a case =
  | Case : {
      index : int option;
      tag : int;
      inner : 'w t;
      inject : int -> 'w -> 'a;
      project : 'a -> (int * 'w) option;
    }
      -> 'a case

let case ~index inner ~inject ~project =
  Case
    {
      index = Some index;
      tag = index;
      inner;
      inject = (fun _ w -> inject w);
      project = (fun a -> Option.map (fun w -> (index, w)) (project a));
    }

let default_case ~tag inner ~inject ~project =
  Case { index = None; tag; inner; inject; project }

(* Combine the env strategies of a composite's parts: bind every part's params
   (by name) on the composite's own env. A record or casetype that contains a
   param leaf can then bind it, now that the composite codec surfaces the leaf's
   param ([Codec.v]'s param forwarding). The binders compose, so several param
   parts all bind on one env. *)
let combine_env_strategies (strategies : env_strategy option list) :
    env_strategy option =
  match List.filter_map Fun.id strategies with
  | [] -> None
  | ss ->
      let positive env =
        List.fold_left (fun e (s : env_strategy) -> s.positive e) env ss
      in
      let fuzz =
        List.fold_left
          (fun acc (s : env_strategy) ->
            Alcobar.map Alcobar.[ acc; s.fuzz ] (fun f g env -> g (f env)))
          (Alcobar.const Fun.id) ss
      in
      Some { positive; fuzz }

(* Convert one composer case to a Wire casetype branch. The tag is written as
   an [int], lifted into the discriminator's carrier by [lift] and read back
   by [unlift]. The default branch's value holds the tag it caught, which the
   encoder writes back, so its bytes round-trip as Wire.default documents:
   the module a generator writes from the codec holds that tag too. *)
let casetype_case_def_with lift unlift (Case c) =
  match c.index with
  | Some i ->
      Wire.case ~index:(lift i) c.inner.typ ~inject:(c.inject i)
        ~project:(fun a -> Option.map snd (c.project a))
  | None ->
      Wire.default c.inner.typ
        ~inject:(fun t w -> c.inject (unlift t) w)
        ~project:(fun a -> Option.map (fun (t, w) -> (lift t, w)) (c.project a))

(* The discriminator is a parameter because a casetype dispatches on any enum,
   and an enum takes any base with an integer view: the tag reaches the
   case-index projection wrapped in a [lookup]'s map, behind a [where], or over
   a 64-bit base. Generating only a bare [uint8] tag left every one of those
   carriers unreached. [lift] carries a case's integer index into whatever the
   tag's carrier turns out to be, and [unlift] carries the tag a default case
   caught back. *)
let casetype_tagged name tag lift unlift cases =
  let typ =
    Wire.casetype name tag (List.map (casetype_case_def_with lift unlift) cases)
  in
  let codec = codec_of_typ typ in
  let n = max 1 (List.length cases) in
  let env_strategy =
    combine_env_strategies (List.map (fun (Case c) -> c.inner.env) cases)
  in
  let positive =
    Alcobar.dynamic_bind (Alcobar.range ~min:0 n) (fun i ->
        let (Case c) = List.nth cases (i mod n) in
        Alcobar.map
          Alcobar.[ c.inner.positive ]
          (fun (w, _inner_bytes) ->
            let v = c.inject c.tag w in
            let env =
              Option.map
                (fun (s : env_strategy) -> s.positive (Wire.Codec.env codec))
                env_strategy
            in
            let buf = Bytes.create (Wire.Codec.size codec v) in
            Wire.Codec.encode ?env codec v buf ~off:0;
            (v, buf)))
  in
  (* Compare two casetype values through the case each projects to, using that
     case's own [equal]. Structural [( = )] is wrong when a case body is a
     [byte_slice], whose decoded value views a different buffer than the
     original even when the bytes match. *)
  let equal a b =
    List.exists
      (fun (Case c) ->
        match (c.project a, c.project b) with
        | Some (ta, wa), Some (tb, wb) -> ta = tb && c.inner.equal wa wb
        | _ -> false)
      cases
  in
  {
    codec;
    typ;
    positive;
    random = bytes_any;
    adversarial = bytes_any;
    equal;
    env = env_strategy;
    fields = [];
    adversarial_value = None;
  }

let casetype_u8 name cases =
  casetype_tagged name Wire.uint8 Wire.UInt8.v Wire.UInt8.to_int cases

(* A direct [Wire.casetype] over a wider discriminator, with a default branch
   that preserves the actual unclaimed tag. This mirrors [Wire.default]'s API
   more closely than [casetype_u8]'s fixed re-encode tag helper. *)
let casetype_u16be_default =
  let typ =
    Wire.casetype "WideTagged" Wire.uint16be
      [
        Wire.case ~index:(Wire.UInt16.v 0x0102) Wire.uint8
          ~inject:(fun v -> `A v)
          ~project:(function `A v -> Some v | _ -> None);
        Wire.default Wire.uint16be
          ~inject:(fun tag v -> `Other (tag, v))
          ~project:(function `Other (tag, v) -> Some (tag, v) | _ -> None);
      ]
  in
  let codec = codec_of_typ typ in
  let positive =
    Alcobar.dynamic_bind Alcobar.bool (function
      | true ->
          Alcobar.map
            Alcobar.[ Alcobar.uint8 ]
            (fun v ->
              let buf = Bytes.create 3 in
              Bytes.set_uint16_be buf 0 0x0102;
              Bytes.set_uint8 buf 2 v;
              (`A (Wire.UInt8.v v), buf))
      | false ->
          Alcobar.map
            Alcobar.[ Alcobar.uint16; Alcobar.uint16 ]
            (fun tag v ->
              let tag = if tag = 0x0102 then 0x0103 else tag in
              let buf = Bytes.create 4 in
              Bytes.set_uint16_be buf 0 tag;
              Bytes.set_uint16_be buf 2 v;
              (`Other (Wire.UInt16.v tag, Wire.UInt16.v v), buf)))
  in
  {
    codec;
    typ;
    positive;
    random = bytes_any;
    adversarial = bytes_any;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }
