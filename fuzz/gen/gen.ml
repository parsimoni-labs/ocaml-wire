type 'a t = {
  codec : 'a Wire.Codec.t;
  positive : ('a * bytes) Alcobar.gen;
  random : bytes Alcobar.gen;
  adversarial : bytes Alcobar.gen;
  equal : 'a -> 'a -> bool;
  typ : 'a Wire.typ;
  env : env_strategy option;
  adversarial_value : 'a Alcobar.gen option;
  fields : 'a field_check list;
      (* [Codec.make] keeps each field's Wire field and projection here, which the
         sealed codec drops. *)
}

(* One addressable field of a record gen, its field type packed away behind
   what a per-field property needs. *)
and 'r field_check =
  | Field_check : {
      name : string;
      field : ('a, 'r) Wire.Codec.field;
      proj : 'r -> 'a;
      equal : 'a -> 'a -> bool;
    }
      -> 'r field_check

and env_strategy = {
  positive : Wire.Param.env -> Wire.Param.env;
      (* Binds every [Param.input] by name on the env it is given, so a nested
         leaf's param is rebound on the outer codec's env. *)
  fuzz : (Wire.Param.env -> Wire.Param.env) Alcobar.gen;
}

let bytes_of_string s = Bytes.unsafe_of_string s
let string_of_bytes b = Bytes.unsafe_to_string b

let corpus_generation_mode () =
  Array.exists (String.equal "--gen-corpus") Sys.argv

let file_input_mode () =
  let argv = Sys.argv in
  let n = Array.length argv in
  n > 1
  && (not (corpus_generation_mode ()))
  &&
  let path = argv.(n - 1) in
  Sys.file_exists path
  && try not (Sys.is_directory path) with Sys_error _ -> false

let afl_mode () = corpus_generation_mode () || file_input_mode ()

(* Alcobar's AFL runner turns a failed property into a bare exception and
   prints nothing, so on a file input the failure is printed before it is
   raised. *)
let file_input = lazy (file_input_mode ())
let reported = ref false

module Alcobar = struct
  include Alcobar

  let fail msg =
    if Lazy.force file_input then begin
      reported := true;
      Fmt.epr "FAIL %s@." msg
    end;
    Alcobar.fail msg

  let failf fmt = Fmt.kstr fail fmt
end

let failure_reported () = !reported
let failf = Alcobar.failf

let slice_of_string s =
  let b = Bytes.of_string s in
  Bytesrw.Bytes.Slice.make_or_eod b ~first:0 ~length:(Bytes.length b)

let string_of_slice s =
  Bytes.sub_string
    (Bytesrw.Bytes.Slice.bytes s)
    (Bytesrw.Bytes.Slice.first s)
    (Bytesrw.Bytes.Slice.length s)

let slice_equal a b = String.equal (string_of_slice a) (string_of_slice b)

let bytes_of_octets xs =
  let b = Bytes.create (List.length xs) in
  List.iteri (fun i x -> Bytes.set_uint8 b i (x land 0xFF)) xs;
  b

let pp_hex ppf s = String.iter (fun c -> Fmt.pf ppf "%02x" (Char.code c)) s

let bytes_fixed n =
  Alcobar.map Alcobar.[ Alcobar.bytes_fixed n ] bytes_of_string

let bytes_any = Alcobar.map Alcobar.[ Alcobar.bytes ] bytes_of_string

(* Every leaf gen wraps its typ in this one-field record; [addressed] rebuilds
   the same pair to reach the slot through [View.get]. *)
let leaf_codec_name = "_leaf"
let leaf_slot_name = "v"

let leaf_field typ =
  Wire.Codec.(Wire.Field.make leaf_slot_name typ $ fun v -> v)

let codec_of_typ typ =
  Wire.Codec.make leaf_codec_name (fun v -> v) Wire.Codec.[ leaf_field typ ]

(* Checkers for a hand-built record, which seals its own codec: without them
   its fields (bitfields sharing a word, a span an earlier field sizes) are not
   addressable one at a time. The names are for failure messages. *)
let slot ?(equal = ( = )) name f proj =
  Field_check { name; field = Wire.Codec.( $ ) f proj; proj; equal }

let pair_fields (name_a, f_a) (name_b, f_b) =
  [ slot name_a f_a fst; slot name_b f_b snd ]

let triple_fields (name_a, f_a) (name_b, f_b) (name_c, f_c) =
  let proj_a (a, _, _) = a in
  let proj_b (_, b, _) = b in
  let proj_c (_, _, c) = c in
  [ slot name_a f_a proj_a; slot name_b f_b proj_b; slot name_c f_c proj_c ]

let encode_via_codec codec v =
  let sz = Wire.Codec.size codec v in
  let buf = Bytes.create sz in
  Wire.Codec.encode codec v buf ~off:0;
  buf

(* Hostile-value streams: each yields values that break a refinement decode
   enforces, which [check_encode_safety] requires encode to refuse or to write
   so they decode back unchanged. *)

(* A value a closed enum does not list: steps up from the drawn number until it
   lands outside the case set. *)
let unlisted_enum_gen ~mask valid =
  let rec step n tries =
    if tries > mask || not (List.mem n valid) then n
    else step ((n + 1) land mask) (tries + 1)
  in
  Alcobar.map Alcobar.[ Alcobar.int ] (fun n -> step (n land mask) 0)

(* A value with bits set above [width], for a [bits ~width] slice, the one
   unsigned shape still carried in a bare [int]. Only the low [width] bits reach
   the wire, and the masked remainder is itself a legal slice value, so encode
   has to refuse rather than truncate. *)
let above_bit_width width =
  let mask = (1 lsl width) - 1 in
  Alcobar.map Alcobar.[ Alcobar.int ] (fun n -> n land mask lor (mask + 1))

(* The [uint size] counterpart: a value needing more than [size] bytes. *)
let above_byte_width size =
  let max_v = (1 lsl (size * 8)) - 1 in
  Alcobar.map
    Alcobar.[ Alcobar.int ]
    (fun n -> Wire.UInt63.of_int (n land max_v lor (max_v + 1)))

(* A byte string of one of the lengths around [n], for a byte span whose
   declared size is [n]: only the exact length may encode. *)
let byte_lengths_around n =
  Alcobar.choose
    (List.map
       (fun k -> Alcobar.bytes_fixed k)
       (List.sort_uniq Int.compare [ 0; max 0 (n - 1); n; n + 1; n * 2 ]))

let leaf ~equal ~typ ~value_gen ~random ~adversarial =
  let codec = codec_of_typ typ in
  let positive =
    Alcobar.map Alcobar.[ value_gen ] (fun v -> (v, encode_via_codec codec v))
  in
  let adversarial_bytes =
    Alcobar.map Alcobar.[ adversarial ] (fun v -> encode_via_codec codec v)
  in
  {
    codec;
    typ;
    positive;
    random;
    adversarial = adversarial_bytes;
    equal;
    env = None;
    fields = [];
    adversarial_value = None;
  }

(* A leaf with raw [random] and [adversarial] byte streams, which can carry
   tags the encoder never writes. *)
let enum_like ~typ ~value_gen ~random ~adversarial =
  let codec = codec_of_typ typ in
  let positive =
    Alcobar.map Alcobar.[ value_gen ] (fun v -> (v, encode_via_codec codec v))
  in
  {
    codec;
    typ;
    positive;
    random;
    adversarial;
    equal = ( = );
    env = None;
    fields = [];
    adversarial_value = None;
  }

let pp ppf g = Wire.Ascii.pp ppf g.codec

let seq_list =
  Wire.Seq_map
    {
      empty = [];
      add = (fun acc x -> x :: acc);
      finish = List.rev;
      iter = List.iter;
    }
