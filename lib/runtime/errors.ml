exception Parse_error of Error.t

let pp_ints ppf l =
  Format.pp_print_list
    ~pp_sep:(fun ppf () ->
      Format.pp_print_string ppf ",";
      Format.pp_print_space ppf ())
    Format.pp_print_int ppf l

let invalid parts = invalid_arg (String.concat "" parts)
let int = string_of_int

let to_string pp v =
  let b = Buffer.create 64 in
  let ppf = Format.formatter_of_buffer b in
  pp ppf v;
  Format.pp_print_flush ppf ();
  Buffer.contents b

(* {1 Raising} *)

let fail e = raise (Parse_error e)
let is_error = function Parse_error _ -> true | _ -> false

let error_of = function
  | Parse_error e -> e
  | exn -> Printexc.raise_with_backtrace exn (Printexc.get_raw_backtrace ())

let raise_at ~at ~field kind = fail { Error.at; field; kind }

let[@inline never] negative_offset off =
  invalid [ "Codec: negative offset "; int off ]

let[@inline never] eof ~at ~expected ~got =
  raise_at ~at ~field:[] (Error.Unexpected_eof { expected; got })

let[@inline never] frame ~size ~len off =
  if off < 0 then negative_offset off;
  eof ~at:off ~expected:size ~got:(max 0 (len - off))

let[@inline never] field_constraint ~at ~field value =
  raise_at ~at ~field:[ field ]
    (Error.Constraint_failed
       { which = Field; value = Some (Int64.of_int value) })

let[@inline never] field_constraint64 ~at ~field value =
  raise_at ~at ~field:[ field ]
    (Error.Constraint_failed { which = Field; value = Some value })

let[@inline never] invalid_enum ~at ~field ~value ~valid =
  raise_at ~at ~field (Error.Invalid_enum { value; valid })

let[@inline never] invalid_enum64 ~at ~field ~value ~valid =
  match Int64.unsigned_to_int value with
  | Some value -> invalid_enum ~at ~field ~value ~valid
  | None -> raise_at ~at ~field (Error.Value_out_of_range { value })

let[@inline never] invalid_tag ~at ~field tag =
  raise_at ~at ~field:[ field ] (Error.Invalid_tag tag)

let[@inline never] where_clause ~at =
  raise_at ~at ~field:[]
    (Error.Constraint_failed { which = Where; value = None })

(* {1 Records a field holds} *)

let is_eof (e : Error.t) =
  match e.kind with Unexpected_eof _ -> true | _ -> false

let within name (e : Error.t) = { e with field = name :: e.field }

let framed ~at ~expected ~got = function
  | Error e when got < expected && is_eof e ->
      Error
        {
          Error.at;
          field = [];
          kind = Unexpected_eof { expected; got = max 0 got };
        }
  | r -> r

let[@inline never] window ~validate ~min_size buf start off len =
  let length = Bytes.length buf - start in
  if off < 0 || off > length then
    {
      Error.at = off;
      field = [];
      kind = Unexpected_eof { expected = min_size; got = 0 };
    }
  else
    let stop =
      if len < 0 then off else if len > length - off then length else off + len
    in
    match validate (Bytes.sub buf (start + off) (stop - off)) ~off:0 with
    | Error (e : Error.t) -> { e with at = e.at + off }
    | Ok () ->
        (* The bytes of [buf] hold a record where the window leaves them, and
           a record of no bytes is not followed by another. *)
        { Error.at = off; field = []; kind = Trailing_bytes (length - off) }

(* {1 Encoding} *)

let[@inline never] encode_too_short ~name ~size ~len off =
  if off < 0 then
    invalid [ "Codec.encode "; name; ": negative offset "; int off ];
  invalid
    [
      "Codec.encode ";
      name;
      ": buffer too short (need ";
      int size;
      ", got ";
      int (len - off);
      ")";
    ]

let[@inline never] encode_rejected ~name e =
  invalid
    [
      "Codec.encode ";
      name;
      ": the encoded record is rejected by its own constraints (";
      to_string Error.pp e;
      ")";
    ]

let[@inline never] unsigned_too_wide ~bits v =
  invalid
    [
      "Wire.encode: value ";
      int v;
      " does not fit an unsigned ";
      int bits;
      "-bit field";
    ]

let[@inline never] byte_length ~expected ~actual =
  invalid
    [
      "Wire.encode: byte field expected ";
      int expected;
      " bytes, got ";
      int actual;
      " (a fixed-size byte field is exact; use zeroterm_at_most for a shorter \
       value)";
    ]

let[@inline never] enum_encode ~name ~valid v =
  invalid
    [
      "Wire.encode: enum ";
      name;
      " expected one of [";
      to_string pp_ints valid;
      "], got ";
      int v;
    ]

let check_unsigned ~bits v =
  let out_of_range = if bits >= Sys.int_size then v < 0 else v lsr bits <> 0 in
  if out_of_range then unsigned_too_wide ~bits v

let check_length ~expected s =
  let actual = String.length s in
  if actual <> expected then byte_length ~expected ~actual

let check_enum ~name ~valid v =
  if not (List.exists (Int.equal v) valid) then enum_encode ~name ~valid v

let check_enum64 ~name ~valid v =
  match Int64.unsigned_to_int v with
  | Some v -> check_enum ~name ~valid v
  | None -> raise_at ~at:0 ~field:[] (Error.Value_out_of_range { value = v })
