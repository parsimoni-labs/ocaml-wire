(* The bytes of a binary or DER codec under a [containing]: its own check, read
   and write, on exactly the contents. *)
type 'a contents = {
  validate : Input_end.t -> bytes -> int -> unit;
  decode : Input_end.t -> bytes -> int -> 'a;
  measure : Input_end.t -> bytes -> int -> int;
  encode : 'a -> bytes -> int -> int;
  encoded_size : 'a -> int;
}

let contents : type a. a Types.typ -> a contents = function
  | Types.Codec c ->
      let ctx = Types.unbound_eval_ctx in
      {
        validate = c.codec_validate ctx;
        decode = c.codec_decode ctx;
        measure = c.codec_size_of ctx;
        encode = (fun v buf off -> c.codec_encode v ctx buf off);
        encoded_size = c.codec_size_of_value ctx;
      }
  | typ ->
      let c =
        Codec.make "content" Fun.id Codec.[ Field.make "content" typ $ Fun.id ]
      in
      let ctx = Types.unbound_eval_ctx in
      let size =
        match Codec.wire_size_info_ctx c with
        | `Fixed n -> fun _ _ _ -> n
        | `Variable f -> f ctx
      in
      {
        validate = Codec.embed_validate_ctx c ctx;
        decode = Codec.embed_decode_ctx c ctx;
        measure = size;
        encode = (fun v buf off -> Codec.embed_encode_ctx c v ctx buf off);
        encoded_size = Codec.encoded_size_ctx c ctx;
      }

let within buf ce = Input_end.narrow (Input_end.of_bytes buf) ce

let check c buf cs ce =
  let ie = within buf ce in
  c.validate ie buf cs;
  let e = cs + c.measure ie buf cs in
  if e <> ce then Types.raise_error ~at:e (Trailing_bytes (ce - e))

let read c buf cs ce = c.decode (within buf ce) buf cs

let write c v =
  let b = Bytes.create (c.encoded_size v) in
  let e = c.encode v b 0 in
  match check c b 0 e with
  | () -> Ok (Bytes.sub_string b 0 e)
  | exception exn when Types.is_parse_error exn ->
      Error (Types.parse_error_of exn)

type 'r whole = string -> Types.struct_ -> 'r list option

let rec held : type a.
    whole:'r whole ->
    field:(string -> string -> string) ->
    string ->
    a Types.typ ->
    'r list =
 fun ~whole ~field path -> function
  | Types.Codec { codec_struct; _ } ->
      struct_held ~whole ~field path codec_struct
  | Types.Map { inner; _ } -> held ~whole ~field path inner
  | Types.Where { inner; _ } -> held ~whole ~field path inner
  | Types.Optional { inner; _ } -> held ~whole ~field path inner
  | Types.Optional_or { inner; _ } -> held ~whole ~field path inner
  | Types.Enum { base; _ } -> held ~whole ~field path base
  | Types.Apply { typ; _ } -> held ~whole ~field path typ
  | Types.Array { elem; _ } -> held ~whole ~field path elem
  | Types.Repeat { elem; _ } -> held ~whole ~field path elem
  | Types.Single_elem { elem; _ } -> held ~whole ~field path elem
  | Types.Casetype { tag; cases; _ } ->
      held ~whole ~field path tag @ cases_held ~whole ~field path cases
  | Types.Union { tag; cases; _ } ->
      held ~whole ~field path tag @ cases_held ~whole ~field path cases
  | Types.Struct s -> fields_held ~whole ~field s
  | _ -> []

and cases_held : type a k.
    whole:'r whole ->
    field:(string -> string -> string) ->
    string ->
    (a, k) Types.case_branch list ->
    'r list =
 fun ~whole ~field path cases ->
  List.concat_map
    (fun (Types.Case_branch { cb_inner; _ }) ->
      held ~whole ~field path cb_inner)
    cases

and fields_held ~whole ~field (s : Types.struct_) =
  List.concat_map
    (fun (Types.Field f) ->
      let name = Option.value f.field_name ~default:"field" in
      held ~whole ~field (field s.name name) f.field_typ)
    s.fields

and struct_held ~whole ~field path s =
  match whole path s with Some ts -> ts | None -> fields_held ~whole ~field s

let codec_held ~whole ~field path c =
  struct_held ~whole ~field path (Codec.to_struct c)
