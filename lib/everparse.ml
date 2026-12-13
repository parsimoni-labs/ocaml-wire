(** 3D code generation from Wire codecs. *)

type t = {
  name : string;
  module_ : Types.module_;
  wire_size : int option;
  source : Types.struct_ option;
}

let pp ppf t =
  match t.wire_size with
  | Some n -> Fmt.pf ppf "%s(%d)" t.name n
  | None -> Fmt.pf ppf "%s(var)" t.name

let rec is_bitfield : type a. a Types.typ -> bool = function
  | Types.Bits _ -> true
  | Types.Map { inner; _ } -> is_bitfield inner
  | Types.Enum { base; _ } -> is_bitfield base
  | Types.Where { inner; _ } -> is_bitfield inner
  | _ -> false

let rec is_byte_field : type a. a Types.typ -> bool = function
  | Types.Byte_array _ | Types.Byte_array_where _ | Types.Byte_slice _
  | Types.Uint_var _ ->
      true
  | Types.All_bytes | Types.All_zeros -> true
  | Types.Zeroterm | Types.Zeroterm_at_most _ -> true
  | Types.Optional { present = Types.Bool true; inner } -> is_byte_field inner
  | Types.Optional { present = Types.Bool false; _ } -> false
  | Types.Optional _ -> true
  | Types.Optional_or { present = Types.Bool true; inner; _ } ->
      is_byte_field inner
  | Types.Optional_or { present = Types.Bool false; _ } -> false
  | Types.Optional_or _ -> true
  | Types.Map { inner; _ } -> is_byte_field inner
  (* 3D cannot read a struct, a list or a region in an action ("tag not
     readable"), so the setter is passed its offset. *)
  | Types.Casetype _ | Types.Union _ -> true
  | Types.Repeat _ -> true
  | Types.Array _ -> true
  | Types.Codec _ -> true
  | Types.Single_elem _ -> true
  | _ -> false

type setter_info = { name : string; val_typ : Types.packed_typ }

let rec type_suffix : type a. a Types.typ -> string = function
  | Types.Uint8 -> "U8"
  | Types.Uint16 Types.Little -> "U16"
  | Types.Uint16 Types.Big -> "U16BE"
  | Types.Uint32 Types.Little -> "U32"
  | Types.Uint32 Types.Big -> "U32BE"
  | Types.Uint64 Types.Little -> "U64"
  | Types.Uint64 Types.Big -> "U64BE"
  (* A signed or float field is its unsigned bit pattern in 3D. *)
  | Types.Int8 -> "U8"
  | Types.Int16 Types.Little -> "U16"
  | Types.Int16 Types.Big -> "U16BE"
  | Types.Int32 Types.Little -> "U32"
  | Types.Int32 Types.Big -> "U32BE"
  | Types.Int64 Types.Little -> "U64"
  | Types.Int64 Types.Big -> "U64BE"
  | Types.Float32 Types.Little -> "U32"
  | Types.Float32 Types.Big -> "U32BE"
  | Types.Float64 Types.Little -> "U64"
  | Types.Float64 Types.Big -> "U64BE"
  | Types.Bits { base = Types.U8; _ } -> "U8"
  | Types.Bits { base = Types.U16 Types.Little; _ } -> "U16"
  | Types.Bits { base = Types.U16 Types.Big; _ } -> "U16BE"
  | Types.Bits { base = Types.U32 Types.Little; _ } -> "U32"
  | Types.Bits { base = Types.U32 Types.Big; _ } -> "U32BE"
  | Types.Map { inner; _ } -> type_suffix inner
  | Types.Enum { base; _ } -> type_suffix base
  | Types.Where { inner; _ } -> type_suffix inner
  | _ -> "Bytes"

(* The setters are prefixed with the schema name, so that several schemas
   link into one binary. *)
let rec setter_of : type a. string -> a Types.typ -> setter_info =
 fun schema_name t ->
  match t with
  | Types.Byte_array _ | Types.Byte_array_where _ | Types.Byte_slice _
  | Types.Uint_var _ ->
      {
        name = schema_name ^ "SetBytes";
        val_typ = Types.Pack_typ (Types.Uint32 Types.Little);
      }
  | Types.Optional { inner; _ } -> setter_of schema_name inner
  | Types.Optional_or { inner; _ } -> setter_of schema_name inner
  | Types.Map { inner; _ } -> setter_of schema_name inner
  | Types.Enum { base; _ } -> setter_of schema_name base
  | Types.Where { inner; _ } -> setter_of schema_name inner
  | _ ->
      let suffix = type_suffix t in
      { name = schema_name ^ "Set" ^ suffix; val_typ = Types.Pack_typ t }

(* A field 3D cannot read passes [<Name>SetBytes] its position in the input,
   [field_pos_32]: a constant offset is wrong after a variable-size field. *)
let setter_call : type a.
    string ->
    a Types.typ ->
    string ->
    int ->
    pos:string ->
    Types.action_stmt list =
 fun schema_name typ name field_idx ~pos ->
  let idx = Fmt.str "(UINT32) %d" field_idx in
  if is_byte_field typ then
    [
      Types.Field_pos_32 pos;
      Types.Extern_call (schema_name ^ "SetBytes", [ "ctx"; idx; pos ]);
    ]
  else
    let { name = setter_name; _ } = setter_of schema_name typ in
    [ Types.Extern_call (setter_name, [ "ctx"; idx; Types.escape_3d name ]) ]

(* The name of the position variable of [s]'s actions: one no field or
   parameter of [s] has in 3D, since an action variable cannot shadow one. *)
let pos_var (s : Types.struct_) =
  let taken =
    "ctx"
    :: List.map (fun (p : Types.param) -> Types.escape_3d p.param_name) s.params
    @ List.filter_map
        (fun (Types.Field f) -> Option.map Types.escape_3d f.field_name)
        s.fields
  in
  let rec fresh v = if List.mem v taken then fresh (v ^ "_") else v in
  fresh "pos"

(* An [:act] block returns unit, so a trailing [return] is dropped. *)
let act_stmts stmts calls =
  let stmts =
    match List.rev stmts with
    | Types.Return _ :: rest -> List.rev rest
    | _ -> stmts
  in
  stmts @ calls

let ends_in_return stmts =
  match List.rev stmts with Types.Return _ :: _ -> true | _ -> false

(* 3D takes a [return] only as the last statement of an [:on-success] block,
   or in both branches of a last [if], so the setters go first when the action
   ends in one. *)
let on_success_stmts stmts calls =
  match List.rev stmts with
  | Types.If (cond, then_, else_opt) :: before when ends_in_return then_ ->
      let else_ =
        match else_opt with Some e -> e | None -> [ Types.Return Types.true_ ]
      in
      calls @ List.rev before @ [ Types.If (cond, then_, Some else_) ]
  | Types.Return _ :: _ -> calls @ stmts
  | _ -> stmts @ calls @ [ Types.Return Types.true_ ]

let with_setter_calls (Types.Field f) calls =
  let action =
    if is_bitfield f.field_typ then
      (* [:act] runs for each bitfield of the word. *)
      match f.action with
      | None -> Types.Act calls
      | Some (Types.Act stmts) | Some (Types.Success stmts) ->
          Types.Act (act_stmts stmts calls)
    else
      match f.action with
      | None -> Types.Success (calls @ [ Types.Return Types.true_ ])
      | Some (Types.Success stmts) ->
          Types.Success (on_success_stmts stmts calls)
      | Some (Types.Act stmts) -> Types.Act (act_stmts stmts calls)
  in
  Types.Field { f with action = Some action }

let bytes_setter schema_name : setter_info =
  {
    name = schema_name ^ "SetBytes";
    val_typ = Types.Pack_typ (Types.Uint32 Types.Little);
  }

(* The visitor has a slot per named field of the entrypoint and, for a codec
   embedded as a field, under an optional or in a [nested] region, a slot per
   field of that codec and a [<path>_present] flag per optional. A slot is
   named by its path, the field names joined with underscores, as
   [Wire_ocaml.outputs] names a fold's outputs. A codec inside an array, a
   repeat or a casetype body is validated in its own scope, not flattened.

   The fields under an absent optional are not written: 3D gives a literal no
   big-endian type, so no zero can be passed to a big-endian setter. The stubs
   zero the visitor before each validation, as a fold gives 0 for an absent
   field. *)

type slot = {
  member : string;
  field : string option;
  index : int;
  typ : Types.packed_typ;
  bytes : bool;
}

type walk = {
  schema : string;
  next : int ref;
  slots : slot list ref;
  uses : (string, int) Hashtbl.t;
}

let visitor_member name = Names.escape Names.c_keywords name
let ctx_struct = Types.struct_ "WireCtx" []
let ctx_param = Types.mutable_param "ctx" (Types.struct_typ ctx_struct)

let new_slot ?field w name typ ~bytes =
  let i = !(w.next) in
  incr w.next;
  w.slots := { member = name; field; index = i; typ; bytes } :: !(w.slots);
  i

(* Consecutive bitfields packed into one word count once. *)
let projected_field_count fields =
  let count, _ =
    List.fold_left
      (fun (n, group) (Types.Field f) ->
        match Types.unwrap_bits f.field_typ with
        | Some (base, order, width) -> (
            match group with
            | Some (b, o, used)
              when Bitfield.equal b base
                   && Types.equal_bit_order o order
                   && used + width <= Bitfield.total_bits base ->
                (n, Some (b, o, used + width))
            | _ -> (n + 1, Some (base, order, width)))
        | None -> (n + 1, None))
      (0, None) fields
  in
  count

(* EverParse reads a struct of one field as that field, and refuses two
   actions on it, so such a codec is flattened only where its field carries no
   action ([direct_ok]). *)
let flattens ~direct_ok (c : Types.struct_) =
  direct_ok || projected_field_count c.fields > 1

(* A DER or CBOR codec is a byte region to 3D, with no field to flatten. *)
let rec embeds : type a. direct_ok:bool -> a Types.typ -> bool =
 fun ~direct_ok -> function
  | Types.Codec { codec_struct; _ } ->
      Option.is_none (Types.backend codec_struct)
      && flattens ~direct_ok codec_struct
  | Types.Optional { present = Types.Bool false; _ } -> false
  | Types.Optional { inner; _ } -> embeds ~direct_ok:true inner
  | Types.Single_elem { elem; _ } -> embeds ~direct_ok:true elem
  | Types.Map { inner; _ } -> embeds ~direct_ok inner
  | Types.Where { inner; _ } -> embeds ~direct_ok inner
  | _ -> false

(* A codec reached more than once is renamed per path when it is flattened,
   since each copy calls the setters with its own indices. *)
let rec count_codecs : type a. (string, int) Hashtbl.t -> a Types.typ -> unit =
 fun uses -> function
  | Types.Codec { codec_name; codec_struct; _ } ->
      let n = Option.value ~default:0 (Hashtbl.find_opt uses codec_name) in
      Hashtbl.replace uses codec_name (n + 1);
      List.iter
        (fun (Types.Field f) -> count_codecs uses f.field_typ)
        codec_struct.fields
  | Types.Optional { inner; _ } -> count_codecs uses inner
  | Types.Optional_or { inner; _ } -> count_codecs uses inner
  | Types.Single_elem { elem; _ } -> count_codecs uses elem
  | Types.Array { elem; _ } -> count_codecs uses elem
  | Types.Repeat { elem; _ } -> count_codecs uses elem
  | Types.Map { inner; _ } -> count_codecs uses inner
  | Types.Where { inner; _ } -> count_codecs uses inner
  | Types.Enum { base; _ } -> count_codecs uses base
  | Types.Apply { typ; _ } -> count_codecs uses typ
  | Types.Casetype { cases; _ } ->
      List.iter
        (fun (Types.Case_branch { cb_inner; _ }) -> count_codecs uses cb_inner)
        cases
  | _ -> ()

let presence_call w idx present =
  let value = Types.If_then_else (present, Types.Int 1, Types.Int 0) in
  Types.Extern_call
    ( w.schema ^ "SetU8",
      [ "ctx"; Fmt.str "(UINT32) %d" idx; Fmt.str "%a" Types.pp_expr value ] )

let rec boxable : type a. a Types.typ -> bool = function
  | Types.Uint8 | Types.Uint16 _ | Types.Uint32 _ | Types.Uint64 _ -> true
  | Types.Int8 | Types.Int16 _ | Types.Int32 _ | Types.Int64 _ -> true
  | Types.Float32 _ | Types.Float64 _ -> true
  | Types.Map { inner; _ } -> boxable inner
  | Types.Enum { base; _ } -> boxable base
  | _ -> false

(* 3D reads an optional scalar as a byte region, which no action can read, so
   the scalar is boxed in a one-field codec whose field sets the slot. *)
let boxed : type a. walk -> path:string -> a Types.typ -> a Types.typ =
 fun w ~path t ->
  let idx = new_slot w path (Types.Pack_typ t) ~bytes:false in
  let c = Codec.v ("Some_" ^ path) Fun.id Codec.[ Field.v "v" t $ Fun.id ] in
  let s = Codec.to_struct c in
  let calls = setter_call w.schema t "v" idx ~pos:(pos_var s) in
  let codec_struct =
    {
      s with
      params = s.params @ [ ctx_param ];
      fields = List.map (fun f -> with_setter_calls f calls) s.fields;
    }
  in
  let size = Codec.min_size c in
  Types.Codec
    {
      codec_name = s.name;
      codec_id = Codec.id c;
      codec_decode = Codec.embed_decode_ctx c;
      codec_validate = Codec.embed_validate_ctx c;
      codec_validate_sized = Codec.embed_validate_sized_ctx c;
      codec_check_end = Codec.embed_check_end c;
      codec_walk = Codec.embed_walk c;
      codec_encode = Codec.embed_encode_ctx c;
      codec_fixed_size = Some size;
      codec_min_size = size;
      codec_size_of = (fun _ _ _ _ -> size);
      codec_size_of_value = Codec.encoded_size_ctx c;
      codec_field_readers = Codec.field_readers_ctx c;
      codec_returns_slice = false;
      codec_struct;
      codec_ref = Codec.embed_ref c;
    }

let boxes : type a. a Types.typ -> bool = function
  | Types.Optional { inner; _ } -> boxable inner
  | _ -> false

let box_optional : type a.
    walk -> path:string -> a Types.typ -> a Types.typ option =
 fun w ~path -> function
  | Types.Optional { present = Types.Bool false; _ } -> None
  | Types.Optional ({ inner; _ } as o) when boxable inner ->
      Some (Types.Optional { o with inner = boxed w ~path inner })
  | _ -> None

let absent : type a. a Types.typ -> bool = function
  | Types.Optional { present = Types.Bool false; _ }
  | Types.Optional_or { present = Types.Bool false; _ } ->
      true
  | _ -> false

(* An embedded field has no slot of its own where the slots of the codec it
   flattens or of its boxed scalar stand for it, nor when it is always
   absent. *)
let own_slot : type a.
    walk ->
    top:bool ->
    acted:bool ->
    path:string ->
    name:string ->
    pos:string ->
    a Types.typ ->
    Types.action_stmt list =
 fun w ~top ~acted ~path ~name ~pos t ->
  let bytes = is_byte_field t in
  let stood_for =
    (not top) && bytes && (embeds ~direct_ok:(not acted) t || boxes t)
  in
  if stood_for || absent t then []
  else
    let field = if top then Some name else None in
    let idx = new_slot ?field w path (Types.Pack_typ t) ~bytes in
    setter_call w.schema t name idx ~pos

let presence_slot : type a.
    walk -> nested:bool -> path:string -> a Types.typ -> Types.action_stmt list
    =
 fun w ~nested ~path -> function
  | Types.Optional { present = Types.Bool false; _ } -> []
  | Types.Optional { present; _ } when nested ->
      let idx =
        new_slot w (path ^ "_present") (Types.Pack_typ Types.Uint8) ~bytes:false
      in
      [ presence_call w idx present ]
  | _ -> []

let rec flatten_field w ~top ~nested ~prefix ~pos (Types.Field f as field) =
  match f.field_name with
  | None -> field
  | Some name ->
      let path = prefix ^ name in
      let own =
        own_slot w ~top ~acted:(Option.is_some f.action) ~path ~name ~pos
          f.field_typ
      in
      let presence = presence_slot w ~nested ~path f.field_typ in
      let calls = own @ presence in
      let direct_ok = calls = [] && Option.is_none f.action in
      let field_typ =
        match if own = [] then box_optional w ~path f.field_typ else None with
        | Some t -> t
        | None when nested -> thread w ~direct_ok ~path f.field_typ
        | None -> f.field_typ
      in
      let field = Types.Field { f with field_typ } in
      if calls = [] then field else with_setter_calls field calls

and thread : type a.
    walk -> direct_ok:bool -> path:string -> a Types.typ -> a Types.typ =
 fun w ~direct_ok ~path typ ->
  match typ with
  | Types.Codec c
    when Option.is_none (Types.backend c.codec_struct)
         && flattens ~direct_ok c.codec_struct ->
      let codec_name =
        if Hashtbl.find_opt w.uses c.codec_name = Some 1 then c.codec_name
        else c.codec_name ^ "_" ^ path
      in
      let s = c.codec_struct in
      let fields =
        List.map
          (flatten_field w ~top:false ~nested:true ~prefix:(path ^ "_")
             ~pos:(pos_var s))
          s.fields
      in
      let codec_struct =
        { s with name = codec_name; params = s.params @ [ ctx_param ]; fields }
      in
      Types.Codec { c with codec_name; codec_struct }
  | Types.Optional ({ present = Types.Bool false; _ } as o) -> Types.Optional o
  | Types.Optional o ->
      Types.Optional { o with inner = thread w ~direct_ok:true ~path o.inner }
  | Types.Single_elem e ->
      Types.Single_elem { e with elem = thread w ~direct_ok:true ~path e.elem }
  | Types.Map m ->
      Types.Map { m with inner = thread w ~direct_ok ~path m.inner }
  | Types.Where x ->
      Types.Where { x with inner = thread w ~direct_ok ~path x.inner }
  | t -> t

let flatten schema (s : Types.struct_) =
  let nested =
    List.exists
      (fun (Types.Field f) ->
        Option.is_some f.field_name && embeds ~direct_ok:false f.field_typ)
      s.fields
  in
  let uses = Hashtbl.create 8 in
  List.iter (fun (Types.Field f) -> count_codecs uses f.field_typ) s.fields;
  let w = { schema; next = ref 0; slots = ref []; uses } in
  let fields =
    List.map
      (flatten_field w ~top:true ~nested ~prefix:"" ~pos:(pos_var s))
      s.fields
  in
  let slots = List.rev !(w.slots) in
  (* A path can spell a field's own name ([ip_src] beside [ip.src]). *)
  let members =
    List.filter_map Fun.id
      (Names.apart Fun.id (List.map (fun sl -> Some sl.member) slots))
  in
  (nested, fields, List.map2 (fun sl member -> { sl with member }) slots members)

let slot_setter schema sl =
  if sl.bytes then bytes_setter schema
  else
    let (Types.Pack_typ t) = sl.typ in
    setter_of schema t

let collect_extern_setters schema_name slots =
  let seen = Hashtbl.create 8 in
  let u32 = Types.Uint32 Types.Little in
  List.filter_map
    (fun sl ->
      let si = slot_setter schema_name sl in
      if Hashtbl.mem seen si.name then None
      else begin
        Hashtbl.add seen si.name ();
        let (Types.Pack_typ val_typ) = si.val_typ in
        Some
          (Types.extern_fn si.name
             [ ctx_param; Types.param "idx" u32; Types.param "v" val_typ ]
             Types.Unit)
      end)
    slots

(* 3D has no refinement on the elements of a byte array, so each refined span
   reads a one-byte struct refined by [cond], named by
   [Types.synth_name_of_elt_var]. *)
let refined_byte_typedefs (s : Types.struct_) : Types.decl list =
  let rec synth_of_typ : type a.
      a Types.typ -> (string * bool Types.expr) option = function
    | Types.Byte_array_where { elt_var; cond; _ } -> Some (elt_var, cond)
    | Types.Array { elem; _ } -> Types.index_bound_elt elem
    | Types.Repeat { elem; _ } -> Types.index_bound_elt elem
    | Types.Optional { present = Types.Bool true; inner } -> synth_of_typ inner
    | Types.Optional_or { present = Types.Bool true; inner; _ } ->
        synth_of_typ inner
    | Types.Map { inner; _ } -> synth_of_typ inner
    | Types.Where { inner; _ } -> synth_of_typ inner
    | _ -> None
  in
  let synth_of (Types.Field f) = synth_of_typ f.field_typ in
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun field ->
      match synth_of field with
      | Some (elt_var, cond) ->
          let synth = Types.synth_name_of_elt_var elt_var in
          if
            Types.claim_name seen ~kind:"refined bytes" synth
              (Fmt.str "%a" Types.pp_expr cond)
          then
            let elt_field = Types.field elt_var ~constraint_:cond Types.uint8 in
            Some (Types.typedef (Types.struct_ synth [ elt_field ]))
          else None
      | None -> None)
    s.fields

let rewrite_absent_optional (Types.Field f) =
  match f.field_typ with
  | Types.Optional { present = Types.Bool false; _ }
  | Types.Optional_or { present = Types.Bool false; _ } ->
      Types.Field { f with field_typ = Types.Unit; constraint_ = None }
  | _ -> Types.Field f

(* The flag says whether a flattened struct names [WireCtx] and the setters,
   which are then declared first. *)
let ffi_decls (s : Types.struct_) : bool * Types.decl list =
  let ctx_decl = Types.typedef ~extern_:true ctx_struct in
  (* The slot indices are those of the declaration order, which the printer's
     bitfield reorder keeps. Flattening before [rewrite_absent_optional], as
     [visitor_fields] does, declares the setters the visitor defines. *)
  let nested, parse_fields, slots = flatten s.name s in
  let parse_fields = List.map rewrite_absent_optional parse_fields in
  let parse_struct =
    Types.param_struct s.name (s.params @ [ ctx_param ]) ?where:s.where
      parse_fields
  in
  let parse_decl = Types.typedef ~entrypoint:true parse_struct in
  let extern_decls = collect_extern_setters s.name slots in
  let refined_decls = refined_byte_typedefs s in
  (nested, [ ctx_decl ] @ extern_decls @ refined_decls @ [ parse_decl ])

(* [ffi_decls] without [WireCtx], the setters and their actions. *)
let standalone_decls ?doc (s : Types.struct_) : Types.decl list =
  let s = { s with fields = List.map rewrite_absent_optional s.fields } in
  let parse_struct =
    Types.param_struct s.name s.params ?where:s.where s.fields
  in
  refined_byte_typedefs s @ [ Types.typedef ?doc ~entrypoint:true parse_struct ]

(* Consecutive bitfields of one base and bit order share a word while their
   widths fit in it. *)
let coalesced_wire_size fields =
  let exception Bail in
  let close_bit_group total = function
    | None -> total
    | Some base -> total + Bitfield.byte_size base
  in
  try
    let total, open_base, _, _ =
      List.fold_left
        (fun (total, open_base, bits_used, bit_order) (Types.Field f) ->
          match Types.unwrap_bits f.field_typ with
          | Some (base, order, width) -> (
              match open_base with
              | Some b
                when Bitfield.equal b base
                     && Option.equal Types.equal_bit_order bit_order
                          (Some order)
                     && bits_used + width <= Bitfield.total_bits base ->
                  (total, open_base, bits_used + width, bit_order)
              | _ ->
                  let total' = close_bit_group total open_base in
                  (total', Some base, width, Some order))
          | None -> (
              let total' = close_bit_group total open_base in
              match Types.field_wire_size f.field_typ with
              | Some n -> (total' + n, None, 0, None)
              | None -> raise Bail))
        (0, None, 0, None) fields
    in
    Some (close_bit_group total open_base)
  with Bail -> None

let ffi_of_struct (s : Types.struct_) : t =
  (* [source] and [ffi_decls] see the same fields, the split body included,
     since the visitor and the stubs walk [source]. *)
  let s = Types.split_string_casetype_fields s in
  let name = Types.struct_name s in
  let wire_size = coalesced_wire_size s.fields in
  let nested, decls = ffi_decls s in
  let m = Types.module_ decls in
  (* Flattened sub-codecs take [ctx] and call the setters, so those go
     first. *)
  let m =
    if not nested then m
    else
      let is_ffi = function
        | Types.Typedef { extern_ = true; _ } | Types.Extern_fn _ -> true
        | _ -> false
      in
      let ffi, rest = List.partition is_ffi m.decls in
      { m with decls = ffi @ rest }
  in
  (* The printer refuses what has no 3D projection, so rendering once refuses
     it when the codec is projected. *)
  ignore (Types.to_3d m : string);
  { name; module_ = m; wire_size; source = Some s }

let standalone_of_struct ?doc (s : Types.struct_) : t =
  let s = Types.split_string_casetype_fields s in
  let name = Types.struct_name s in
  let wire_size = coalesced_wire_size s.fields in
  let m = Types.module_ (standalone_decls ?doc s) in
  ignore (Types.to_3d ~enum_as_type:true m : string);
  { name; module_ = m; wire_size; source = Some s }

type mode = [ `Ffi | `Standalone ]

let project : type r. ?mode:mode -> r Codec.t -> t =
 fun ?(mode = `Standalone) codec ->
  match mode with
  | `Ffi -> ffi_of_struct (Codec.to_struct codec)
  | `Standalone ->
      standalone_of_struct ?doc:(Codec.doc codec) (Codec.to_struct codec)

let ascii_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let ascii_digit c = c >= '0' && c <= '9'

(* Windows reads these names as devices, whatever their case or extension. *)
let reserved_device_name name =
  let name = String.uppercase_ascii name in
  match name with
  | "CON" | "PRN" | "AUX" | "NUL" -> true
  | _ when String.length name = 4 ->
      let prefix = String.sub name 0 3 in
      (prefix = "COM" || prefix = "LPT") && name.[3] >= '1' && name.[3] <= '9'
  | _ -> false

let validate_output_name name =
  let len = String.length name in
  let valid_start c = ascii_letter c || c = '_' in
  let valid_tail c = valid_start c || ascii_digit c in
  let rec valid_from i =
    i = len || (valid_tail name.[i] && valid_from (i + 1))
  in
  if
    len = 0
    || (not (valid_start name.[0]))
    || (not (valid_from 1))
    || reserved_device_name name
  then
    Fmt.invalid_arg
      "Everparse: invalid output name %S; expected an ASCII identifier \
       matching [A-Za-z_][A-Za-z0-9_]* and not a reserved device name"
      name

let filename (s : t) =
  validate_output_name s.name;
  String.capitalize_ascii s.name ^ ".3d"

let uses_wire_ctx s =
  List.exists
    (function
      | Types.Typedef { extern_ = true; struct_ = { name = "WireCtx"; _ }; _ }
        ->
          true
      | _ -> false)
    s.module_.decls

type visitor_field = {
  name : string;
  idx : int;
  c_type : string;
  setter : string;
  val_c_type : string;
}

let visitor_field (s : t) sl =
  let setter = slot_setter s.name sl in
  let (Types.Pack_typ val_typ) = setter.val_typ in
  let c_type = Types.c_type_of val_typ in
  {
    name = sl.member;
    idx = sl.index;
    c_type;
    setter = setter.name;
    val_c_type = c_type;
  }

let visitor_fields s =
  match s.source with
  | None -> []
  | Some src ->
      let _, _, slots = flatten s.name src in
      List.map (visitor_field s) slots

let visitor_setters s =
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun f ->
      if Hashtbl.mem seen f.setter then None
      else begin
        Hashtbl.add seen f.setter ();
        Some (f.setter, f.val_c_type)
      end)
    (visitor_fields s)

let entrypoint_struct s =
  List.find_map
    (function
      | Types.Typedef { entrypoint = true; extern_ = false; struct_ = st; _ } ->
          Some st
      | _ -> None)
    s.module_.decls

let extern_fn_names s =
  List.filter_map
    (function Types.Extern_fn { name; _ } -> Some name | _ -> None)
    s.module_.decls

type field_action_form = No_action | On_act | On_success

let equal_field_action_form a b =
  match (a, b) with
  | No_action, No_action | On_act, On_act | On_success, On_success -> true
  | (No_action | On_act | On_success), _ -> false

let field_action_forms (st : Types.struct_) =
  List.map
    (fun (Types.Field f) ->
      let form =
        match f.action with
        | None -> No_action
        | Some (Types.Act _) -> On_act
        | Some (Types.Success _) -> On_success
      in
      (f.field_name, is_bitfield f.field_typ, form))
    st.fields

let write_ffi ~outdir schemas =
  let outputs = List.map (fun s -> (s, filename s)) schemas in
  List.iter
    (fun (s, file) -> Types.to_3d_file (Filename.concat outdir file) s.module_)
    outputs

(* [entrypoint] and [doc] say how a typedef is used, not what it is: a
   sub-codec packed on its own and reached through a field is one
   declaration. *)
let decl_shape = function
  | Types.Typedef t -> Types.Typedef { t with entrypoint = false; doc = None }
  | d -> d

(* A [decl] holds closures, so two are compared by the 3D they print. One
   that does not print compares by its error, which [write] raises. *)
let decl_identity d =
  match Types.to_3d ~enum_as_type:true (Types.module_ [ decl_shape d ]) with
  | text -> Ok text
  | exception Invalid_argument msg -> Error msg

let decl_name = function
  | Types.Typedef { struct_ = { name; _ }; _ } -> Some name
  | Types.Enum_decl { name; _ } | Types.Casetype_decl { name; _ } -> Some name
  | Types.Define { name; _ } | Types.Extern_fn { name; _ } -> Some name
  | _ -> None

(* A merged typedef is an entrypoint if any copy is, with the first doc any
   copy has. *)
let typedef_roles (ts : t list) =
  let roles = Hashtbl.create 16 in
  let note d =
    match (decl_name d, d) with
    | Some n, Types.Typedef { entrypoint; doc; _ } ->
        let seen_entry, seen_doc =
          Option.value (Hashtbl.find_opt roles n) ~default:(false, None)
        in
        let doc = match seen_doc with None -> doc | kept -> kept in
        Hashtbl.replace roles n (seen_entry || entrypoint, doc)
    | _ -> ()
  in
  List.iter (fun (t : t) -> List.iter note t.module_.decls) ts;
  roles

let with_role roles d =
  match (decl_name d, d) with
  | Some n, Types.Typedef t ->
      let entrypoint, doc =
        Option.value (Hashtbl.find_opt roles n) ~default:(t.entrypoint, t.doc)
      in
      Types.Typedef { t with entrypoint; doc }
  | _ -> d

(* A shared declaration keeps its first place, which is before every use since
   each module declares a type before its uses. *)
let merge ~name (ts : t list) : t =
  let seen = Hashtbl.create 16 in
  let roles = typedef_roles ts in
  let keep owner d =
    match decl_name d with
    | None -> true
    | Some n -> (
        let identity = decl_identity d in
        match Hashtbl.find_opt seen n with
        | None ->
            Hashtbl.add seen n (owner, identity);
            true
        | Some (first_owner, first_identity) ->
            if first_identity = identity then false
            else
              Fmt.invalid_arg
                "Everparse.write: schemas %S and %S both declare %S with \
                 different definitions; rename one of them"
                first_owner owner n)
  in
  let decls =
    List.fold_left
      (fun acc (t : t) ->
        List.fold_left
          (fun acc d -> if keep t.name d then d :: acc else acc)
          acc t.module_.decls)
      [] ts
    |> List.rev
    |> List.map (with_role roles)
  in
  { name; module_ = Types.module_ decls; wire_size = None; source = None }

let write_standalone ~outdir ~name (ts : t list) =
  validate_output_name name;
  Types.to_3d_file ~enum_as_type:true
    (Filename.concat outdir (String.capitalize_ascii name ^ ".3d"))
    (merge ~name ts).module_

let write ~mode ~outdir (ts : t list) =
  match mode with
  | `Ffi -> write_ffi ~outdir ts
  | `Standalone name -> write_standalone ~outdir ~name ts

type struct_ = Types.struct_
type decl = Types.decl
type decl_case = Types.decl_case
type module_ = Types.module_

let struct_of_codec = Codec.to_struct

module Raw = struct
  type nonrec struct_ = struct_
  type field = Field.any
  type nonrec decl = decl
  type nonrec decl_case = decl_case
  type nonrec module_ = module_
  type nonrec t = t

  let typedef = Types.typedef
  let define = Types.define
  let extern_fn = Types.extern_fn
  let extern_probe = Types.extern_probe
  let enum_decl = Types.enum_decl
  let decl_case = Types.decl_case
  let decl_default = Types.decl_default
  let casetype_decl = Types.casetype_decl
  let module_ = Types.module_
  let to_3d = Types.to_3d
  let to_3d_file = Types.to_3d_file
  let struct_of_codec = struct_of_codec

  let project_struct ?(mode = `Standalone) s =
    match mode with
    | `Ffi -> ffi_of_struct s
    | `Standalone -> standalone_of_struct s

  let field name ?constraint_ ?action typ =
    let where = Option.map (fun c _ -> c) constraint_ in
    Field.Named (Field.v name ?where ?action typ)

  let anon_field typ = Field.Anon (Field.anon typ)

  let field_ref = function
    | Field.Named f -> Types.ref (Field.name f)
    | Field.Anon _ -> invalid_arg "Everparse.Raw.field_ref: anonymous field"

  let unpack_fields fields = List.map Field.decl_of_any fields
  let struct_ name fields = Types.struct_ name (unpack_fields fields)
  let struct_name = Types.struct_name
  let field_names = Types.field_names

  let struct_project s ~name ~keep =
    Types.struct_project s ~name ~keep:(List.map Field.decl_of_any keep)

  type ocaml_kind = Int | Int64 | Float32 | Float64 | Offset

  (* No wildcard, so that a new type is placed by hand. *)
  let rec ocaml_kind : type a. a Types.typ -> ocaml_kind =
   fun t ->
    if is_byte_field t then Offset
    else
      match t with
      | Types.Uint8 | Uint16 _ | Uint32 _ | Int8 | Int16 _ | Int32 _ | Bits _ ->
          Int
      | Uint64 _ | Int64 _ -> Int64
      | Float32 _ -> Float32
      | Float64 _ -> Float64
      | Map { inner; _ } -> ocaml_kind inner
      | Enum { base; _ } -> ocaml_kind base
      | Where { inner; _ } -> ocaml_kind inner
      | Optional { inner; _ } -> ocaml_kind inner
      | Optional_or { inner; _ } -> ocaml_kind inner
      | Uint_var _ | Unit | All_bytes | All_zeros | Zeroterm
      | Zeroterm_at_most _ | Array _ | Byte_array _ | Byte_array_where _
      | Byte_slice _ | Single_elem _ | Casetype _ | Struct _ | Type_ref _
      | Qualified_ref _ | Apply _ | Codec _ | Repeat _ | Union _ | Der _
      | Cbor _ ->
          Offset

  (* An always-absent field has no visitor member. *)
  let field_kinds (s : Types.struct_) =
    List.filter_map
      (fun (Types.Field f) ->
        match f.field_name with
        | Some name when not (absent f.field_typ) ->
            Some (name, ocaml_kind f.field_typ)
        | Some _ | None -> None)
      s.fields

  let members (s : Types.struct_) =
    let _, _, slots = flatten s.name s in
    List.filter_map
      (fun sl -> Option.map (fun f -> (f, sl.member)) sl.field)
      slots

  type int_slot = Types.int_slot = { width : int; endian : Types.endian }

  type field_seed = Types.field_seed = {
    field : string;
    slot : int_slot;
    values : int64 list;
  }

  let int_slots = Types.int_slots
  let field_seeds = Types.field_seeds
  let struct_params (s : Types.struct_) = s.params

  let input_param_names (s : Types.struct_) =
    List.filter_map
      (fun (p : Types.param) -> if p.mutable_ then None else Some p.param_name)
      s.params

  let input_param_c_types (s : Types.struct_) =
    List.filter_map
      (fun (p : Types.param) ->
        if p.mutable_ then None
        else
          let (Types.Pack_typ t) = p.param_typ in
          Some (Types.c_type_of t))
      s.params

  let param_c_types (s : Types.struct_) =
    List.map
      (fun (p : Types.param) ->
        let (Types.Pack_typ t) = p.param_typ in
        let c = Types.c_type_of t in
        if p.mutable_ then `Output c else `Input c)
      s.params

  let struct_typ = Types.struct_typ
  let param = Types.param
  let mutable_param = Types.mutable_param

  let param_struct name params ?where fields =
    Types.param_struct name params ?where (unpack_fields fields)

  let apply = Types.apply
  let type_ref = Types.type_ref
  let qualified_ref = Types.qualified_ref
  let pp_typ = Types.pp_typ
  let pp_module = Types.pp_module

  let struct_size (s : Types.struct_) =
    List.fold_left
      (fun acc (Types.Field f) ->
        match (acc, Types.field_wire_size f.field_typ) with
        | Some a, Some b -> Some (a + b)
        | _ -> None)
      (Some 0) s.fields

  let of_module ~name ~module_ ~wire_size =
    { name; module_; wire_size = Some wire_size; source = None }
end
