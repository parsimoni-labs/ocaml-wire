open Wire.Private
open Layout
module T = Types
open Wire_gen.Plan
open Legacy_planner
module V = View_module

(* {1 The values of a codec}

   A codec the walk covers whose record holds more than named scalars at
   constant offsets has its value written out too: a record type per record
   of the codec, a decoder that checks the record with [check] and then reads
   each field through its accessor, an encoder and a size over the record's
   plan, and the function that finds the codec's error where [check] fails,
   walking the same plan and naming the first field that fails, as the codec
   does. Each record a field holds has its own, in its module. *)

let errors = Emitter.errors
let error = Emitter.error
let rt = Emitter.rt

(* Positions and sizes are [int]s, as the views hold them. *)
let mode = Record_module.cold ~src:Emitter.bytes_src ~live:Sset.empty

let text (r : Wire_gen.Records.record) e =
  Emitter.expr_text mode ~ranges:r.plan.ranges e

(* The field of [s] whose label is [label]. *)
let field_of (s : T.struct_) label =
  List.find_map
    (fun (T.Field f as fld) ->
      match f.field_name with
      | Some n when Names.ocaml_label n = label -> Some (n, fld)
      | _ -> None)
    s.fields

let label_of_presence (o : output) =
  let suffix = "_present" in
  let n = String.length o.name - String.length suffix in
  if n > 0 && String.ends_with ~suffix o.name then Some (String.sub o.name 0 n)
  else None

let store_type = function
  | Int { width = 8; signed; _ } ->
      Fmt.str "%s.%sInt8.t" rt (if signed then "S" else "U")
  | Int { width = 16; signed; _ } ->
      Fmt.str "%s.%sInt16.t" rt (if signed then "S" else "U")
  | Int { signed; _ } -> Fmt.str "%s.%sInt32.t" rt (if signed then "S" else "U")
  | Bits _ -> "int"
  | Bytes _ -> "string"
  | Num { kind; _ } -> Emitter.kind_type kind

let sub_module (t : Wire_gen.Records.t) id =
  List.find_map
    (fun (r : Wire_gen.Records.record) ->
      if r.id = id then r.module_name else None)
    t.records
  |> Option.get

(* The OCaml type of a value of [typ], as the codec decodes it. *)
let rec typ_text : type a. Wire_gen.Records.t -> a T.typ -> string =
 fun t typ ->
  match typ with
  | T.Optional { inner; _ } -> typ_text t inner ^ " option"
  | T.Single_elem { elem; _ } -> typ_text t elem
  | T.Where { inner; _ } -> typ_text t inner
  | T.Enum { base; _ } -> typ_text t base
  | T.Map { kind = T.Bit; _ } -> "bool"
  | T.Map { inner; _ } -> typ_text t inner
  | T.Optional_or { inner; _ } -> typ_text t inner
  | T.Codec { codec_id; _ } -> sub_module t codec_id ^ ".record"
  | T.Byte_slice _ -> "Bytesrw.Bytes.Slice.t"
  | T.Byte_array _ | T.Byte_array_where _ -> "string"
  | T.All_bytes | T.All_zeros | T.Zeroterm | T.Zeroterm_at_most _ -> "string"
  | T.Unit -> "unit"
  | T.Uint_var _ -> rt ^ ".UInt63.t"
  | T.Array { elem; _ } -> typ_text t elem ^ " list"
  | T.Repeat { elem; _ } -> typ_text t elem ^ " list"
  | typ -> (
      match leaf typ with
      | Some s -> store_type s
      | None -> (
          match typ with
          | T.Bits _ -> "int"
          | _ -> fail_unsupported "its type, %a" T.pp_typ typ))

(* {2 The record and its decoder} *)

let named (s : T.struct_) =
  List.filter_map
    (fun (T.Field f as fld) ->
      Option.map (fun n -> (Names.ocaml_label n, fld)) f.field_name)
    s.fields

let member (r : Wire_gen.Records.record) p = List.find_opt p r.members

(* The casetype or union of label [l]. *)
let choice r l =
  member r (function
    | Wire_gen.Records.Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some l
    | _ -> false)

(* The type of the field [l] of type [typ]: a casetype's or a union's is the
   variant of its module's values. *)
let field_type t r l typ =
  match choice r l with
  | Some (Wire_gen.Records.Choice { module_name; _ }) -> module_name ^ ".record"
  | _ -> typ_text t typ

let pp_type ppf (t : Wire_gen.Records.t) (r : Wire_gen.Records.record) =
  match named r.struct_ with
  | [] -> Fmt.pf ppf "type record = unit@\n@\n"
  | fields ->
      Fmt.pf ppf "type record = {@\n";
      List.iter
        (fun (l, T.Field f) ->
          Fmt.pf ppf "  %s : %s;@\n" l (field_type t r l f.field_typ))
        fields;
      Fmt.pf ppf "}@\n@\n"

let scalar r l =
  member r (function
    | Wire_gen.Records.Scalar { field; _ } -> field.label = l
    | _ -> false)

let bytes r l =
  member r (function Wire_gen.Records.Bytes b -> b.label = l | _ -> false)

let elements r l =
  member r (function Wire_gen.Records.Elements e -> e.label = l | _ -> false)

(* The elements of the member [m], from its accessor: a record's each made
   its value. *)
let elements_value t m =
  match m with
  | Wire_gen.Records.Elements { name; node = Elems { elem = Some sub; _ }; _ }
    ->
      Fmt.str "(List.map %s.of_view (%s v'))" (sub_module t sub.codec_id) name
  | m -> Fmt.str "(%s v')" (Wire_gen.Records.member_name m)

let sub r l =
  member r (function
    | Wire_gen.Records.Sub { sub; _ } -> sub.path = Some [ l ]
    | _ -> false)

let present r l =
  member r (function
    | Wire_gen.Records.Present { presence; _ } ->
        label_of_presence presence = Some l
    | _ -> false)

let name m = Wire_gen.Records.member_name m

(* The record the view [s] of the member [m] holds, which reads it in the
   window the view has. *)
let sub_value ?id t m =
  match m with
  | Wire_gen.Records.Sub { sub; _ } ->
      let id = Option.value ~default:sub.codec_id id in
      Fmt.str "%s.of_view s" (sub_module t id)
  | _ -> invalid_arg "Value_module.sub_value: not a record"

(* The expression of the value of the field [l] of type [typ] in the record
   at the view [v] of [b], through its accessors. *)
let rec value : type a.
    Wire_gen.Records.t -> Wire_gen.Records.record -> string -> a T.typ -> string
    =
 fun t r l typ ->
  match (choice r l, typ) with
  | Some (Wire_gen.Records.Choice { name; module_name = md; arms; _ }), _ ->
      let conv =
        if
          List.for_all
            (function _, Wire_gen.Records.Held _ -> false | _ -> true)
            arms
        then "c"
        else
          Fmt.str "(match c with %s)"
            (String.concat " | "
               (List.map
                  (fun ((a : arm), body) ->
                    let tag x =
                      match a.tag with None -> "(t, " ^ x ^ ")" | Some _ -> x
                    in
                    let ctor = md ^ "." ^ a.ctor in
                    match body with
                    | Wire_gen.Records.Held sub ->
                        Fmt.str "%s %s -> (%s %s : %s.record)" ctor (tag "s")
                          ctor
                          (Fmt.kstr tag "(%s.of_view s)"
                             (sub_module t sub.codec_id))
                          md
                    | Wire_gen.Records.Value _ | Wire_gen.Records.Span_bytes _
                      ->
                        Fmt.str "%s %s -> (%s %s : %s.record)" ctor (tag "x")
                          ctor (tag "x") md
                    | Wire_gen.Records.Nothing when Option.is_none a.tag ->
                        Fmt.str "%s t -> (%s t : %s.record)" ctor ctor md
                    | Wire_gen.Records.Nothing ->
                        Fmt.str "%s -> (%s : %s.record)" ctor ctor md)
                  arms))
      in
      Fmt.str
        "(match %s v' with Some c -> %s | None -> invalid_arg (codec_name ^ \
         %S))"
        name conv
        (Fmt.str ": the case of %s moved" name)
  | _ -> value_of t r l typ

and value_of : type a.
    Wire_gen.Records.t -> Wire_gen.Records.record -> string -> a T.typ -> string
    =
 fun t r l typ ->
  let missing () = Fmt.invalid_arg "Value_module: no accessor for %s" l in
  let read m = Fmt.str "(%s v')" (name m) in
  match typ with
  | T.Optional { inner; _ } -> (
      match sub r l with
      | Some (Wire_gen.Records.Sub { name; _ } as m) ->
          Fmt.str "(match %s v' with Some s -> Some (%s) | None -> None)" name
            (sub_value t m)
      | _ -> (
          match present r l with
          | Some p ->
              Fmt.str "(if %s v' then Some %s else None)" (name p)
                (value t r l inner)
          | None -> missing ()))
  | T.Single_elem { elem; _ } -> value t r l elem
  | T.Where { inner; _ } -> value t r l inner
  | T.Enum { base; _ } -> value t r l base
  | T.Map { inner; _ } -> value t r l inner
  | T.Optional_or { inner; _ } -> value t r l inner
  | T.Unit -> "()"
  | T.Codec { codec_id; _ } -> (
      match sub r l with
      | Some m ->
          Fmt.str
            "(match %s v' with Some s -> %s | None -> invalid_arg (codec_name \
             ^ %S))"
            (name m)
            (sub_value ~id:codec_id t m)
            (Fmt.str ": the record %s moved" (name m))
      | None -> missing ())
  | T.Byte_slice _ | T.Byte_array _ | T.Byte_array_where _ -> (
      match bytes r l with
      | Some m -> Fmt.str "(%s v')" (name m)
      | None -> missing ())
  | T.Array _ | T.Repeat _ -> (
      match elements r l with
      | Some m -> elements_value t m
      | None -> missing ())
  | _ -> (
      match (scalar r l, bytes r l) with
      | Some m, _ | None, Some m -> read m
      | None, None -> missing ())

(* The printer of a list whose elements [pp_elem] prints. *)
let pp_list pp_elem =
  Fmt.str
    "(fun ppf l -> Format.pp_print_char ppf '['; List.iteri (fun i x -> if i > \
     0 then Format.pp_print_string ppf \"; \"; %s ppf x) l; \
     Format.pp_print_char ppf ']')"
    pp_elem

(* The printer of a span of bytes: a slice of the buffer or a string. *)
let bytes_pp ~slice =
  if slice then
    "(fun ppf s -> Format.pp_print_string ppf (String.escaped \
     (Bytesrw.Bytes.Slice.to_string s)))"
  else "(fun ppf s -> Format.pp_print_string ppf (String.escaped s))"

(* The printer of a value of [typ], with [Format]'s primitives and the
   carriers' printers only. *)
let rec pp_text : type a. Wire_gen.Records.t -> a T.typ -> string =
 fun t typ ->
  match typ with
  | T.Optional { inner; _ } ->
      Fmt.str
        "(fun ppf -> function None -> Format.pp_print_string ppf \"None\" | \
         Some x -> Format.pp_print_string ppf \"Some (\"; %s ppf x; \
         Format.pp_print_char ppf ')')"
        (pp_text t inner)
  | T.Single_elem { elem; _ } -> pp_text t elem
  | T.Where { inner; _ } -> pp_text t inner
  | T.Enum { base; _ } -> pp_text t base
  | T.Map { kind = T.Bit; _ } -> "Format.pp_print_bool"
  | T.Map { inner; _ } -> pp_text t inner
  | T.Optional_or { inner; _ } -> pp_text t inner
  | T.Codec { codec_id; _ } -> sub_module t codec_id ^ ".pp"
  | T.Byte_slice _ -> bytes_pp ~slice:true
  | T.Byte_array _ | T.Byte_array_where _ | T.All_bytes | T.All_zeros
  | T.Zeroterm | T.Zeroterm_at_most _ ->
      bytes_pp ~slice:false
  | T.Unit -> "(fun ppf () -> Format.pp_print_string ppf \"()\")"
  | T.Uint_var _ -> rt ^ ".UInt63.pp"
  | T.Array { elem; _ } -> pp_list (pp_text t elem)
  | T.Repeat { elem; _ } -> pp_list (pp_text t elem)
  | typ -> (
      match leaf typ with
      | Some (Bits _) | None -> "Format.pp_print_int"
      | Some (Num { kind = Sint64; _ }) ->
          "(fun ppf v -> Format.pp_print_string ppf (Int64.to_string v))"
      | Some (Num { kind = Float; _ }) -> "Format.pp_print_float"
      | Some s ->
          let t = store_type s in
          String.sub t 0 (String.length t - 2) ^ ".pp")

(* The printer of the value of a field [f] of a prefix. *)
let field_pp (f : field) =
  if f.bit then "Format.pp_print_bool"
  else
    match f.store with
    | Bits _ -> "Format.pp_print_int"
    | Num { kind = Sint64; _ } ->
        "(fun ppf v -> Format.pp_print_string ppf (Int64.to_string v))"
    | Num { kind = Float; _ } -> "Format.pp_print_float"
    | s ->
        let t = store_type s in
        String.sub t 0 (String.length t - 2) ^ ".pp"

(* The printer of the variant of the values of a casetype or a union: each
   case as its constructor applied to its values. *)
let choice_pp t = function
  | Wire_gen.Records.Choice { module_name = md; switch = sw; arms; _ } ->
      let arm ((a : arm), body) =
        let values =
          (match a.tag with None -> [ ("t", field_pp sw.tag) ] | Some _ -> [])
          @
          match body with
          | Wire_gen.Records.Nothing -> []
          | Wire_gen.Records.Value f -> [ ("x", field_pp f) ]
          | Wire_gen.Records.Held sub ->
              [ ("x", sub_module t sub.codec_id ^ ".pp") ]
          | Wire_gen.Records.Span_bytes { slice; _ } ->
              [ ("x", bytes_pp ~slice) ]
        in
        let pat =
          match values with
          | [] -> ""
          | vs -> " (" ^ String.concat ", " (List.map fst vs) ^ ")"
        in
        let print =
          match values with
          | [] -> Fmt.str "Format.pp_print_string ppf %S" a.ctor
          | vs ->
              Fmt.str
                "Format.pp_print_string ppf %S; %s; Format.pp_print_char ppf \
                 ')'"
                (a.ctor ^ " (")
                (String.concat "; Format.pp_print_string ppf \", \"; "
                   (List.map (fun (x, pp) -> Fmt.str "%s ppf %s" pp x) vs))
        in
        Fmt.str "%s.%s%s -> %s" md a.ctor pat print
      in
      Fmt.str "(fun ppf (c : %s.record) -> match c with %s)" md
        (String.concat " | " (List.map arm arms))
  | _ -> invalid_arg "Value_module.choice_pp: not a casetype"

(* [pp ppf r] prints [r] as an OCaml record, with [Format]'s primitives. *)
let pp_printer ppf t (r : Wire_gen.Records.record) =
  match named r.struct_ with
  | [] -> Fmt.pf ppf "let pp ppf () = Format.pp_print_string ppf \"()\"@\n@\n"
  | fields ->
      Fmt.pf ppf
        "let pp ppf (r : record) =@\n\
         let field name pp_v x =@\n\
         Format.pp_print_space ppf ();@\n\
         Format.pp_print_string ppf (name ^ \" = \");@\n\
         pp_v ppf x;@\n\
         Format.pp_print_char ppf ';'@\n\
         in@\n\
         Format.pp_open_hvbox ppf 2;@\n\
         Format.pp_print_char ppf '{';@\n";
      List.iter
        (fun (l, T.Field f) ->
          let pp =
            match choice r l with
            | Some m -> choice_pp t m
            | None -> pp_text t f.field_typ
          in
          Fmt.pf ppf "field %S %s r.%s;@\n" l pp l)
        fields;
      Fmt.pf ppf
        "Format.pp_print_string ppf \" }\";@\nFormat.pp_close_box ppf ()@\n@\n"

(* [of_view v] is the record at the view [v], read through the accessors:
   only after a check that passed. On OxCaml the view may be [local]. *)
let pp_of_view ppf ~target t (r : Wire_gen.Records.record) =
  let fields = named r.struct_ in
  let body =
    match fields with
    | [] -> "()"
    | fields ->
        Fmt.str "{ %s }"
          (String.concat "; "
             (List.map
                (fun (l, T.Field f) -> l ^ " = " ^ value t r l f.field_typ)
                fields))
  in
  let view = if target = `OxCaml then "t @ local" else "t" in
  (* Primed, the view is named apart from every accessor. *)
  let param body = if Record_module.uses body "v'" then "v'" else "_" in
  Fmt.pf ppf "let of_view (%s : %s) : record =@\n%s@\n@\n" (param body) view
    body

(* {2 Encoding}

   [encode_at r buf p] writes the record [r] at [p] and answers where it
   ends; [size r] is that many bytes. Each walks the record's plan with the
   plain value of every scalar bound first: an absent optional field is 0.
   A size, a presence or a where clause the values break is refused, as the
   codec's encoder refuses bytes its decoder would. *)

(* The plain value of an absent field: the word of a field of 64 bits is an
   [int64]. *)
let zero store = if is_word store then "0L" else "0"

let rec plain : type a. store -> string -> a T.typ -> string =
 fun store e typ ->
  match typ with
  | T.Optional { inner; _ } ->
      Fmt.str "(match %s with Some x -> %s | None -> %s)" e
        (plain store "x" inner) (zero store)
  | T.Single_elem { elem; _ } -> plain store e elem
  | T.Where { inner; _ } -> plain store e inner
  | T.Enum { base; _ } -> plain store e base
  | T.Map { kind = T.Bit; _ } ->
      Emitter.plain_of_bit ~word:(is_word store) ~unboxed:false e
  | T.Map { inner; _ } -> plain store e inner
  | T.Optional_or { inner; _ } -> plain store e inner
  | _ -> (
      match store with
      | Int { width = 8 | 16; _ } ->
          Fmt.str "(%s : %s :> int)" e (store_type store)
      | Int { signed; _ } ->
          Fmt.str "(%s.%sInt32.to_int %s)" rt (if signed then "S" else "U") e
      | Bits _ -> e
      | Num { kind = Float; bytes = 4; _ } ->
          Fmt.str "(Int32.to_int (%s.Float32.to_bits %s) land %s.UInt32.mask32)"
            rt e rt
      | Num { kind; bytes; _ } -> Emitter.plain_num ~unboxed:false kind ~bytes e
      | Bytes _ -> "0")

(* The plain value [e] of the field [f]'s carrier. *)
let field_plain (f : field) e =
  if f.bit then Emitter.plain_of_bit ~word:(is_word f.store) ~unboxed:false e
  else plain f.store e T.Unit

(* The plain value of the tag [k] of a case, in the store of [f]. *)
let tag_plain (f : field) k =
  if is_word f.store then Fmt.str "(%dL)" k else int_lit k

(* The tag of the casetype [m] whose value is [x], from its constructor. *)
let tag_of_case = function
  | Wire_gen.Records.Choice { module_name = md; switch = sw; arms; _ }, x ->
      Fmt.str "(match (%s : %s.record) with %s)" x md
        (String.concat " | "
           (List.map
              (fun ((a : arm), body) ->
                match (a.tag, body) with
                | Some k, Wire_gen.Records.Nothing ->
                    Fmt.str "%s.%s -> %s" md a.ctor (tag_plain sw.tag k)
                | Some k, _ ->
                    Fmt.str "%s.%s _ -> %s" md a.ctor (tag_plain sw.tag k)
                | None, Wire_gen.Records.Nothing ->
                    Fmt.str "%s.%s t -> %s" md a.ctor (field_plain sw.tag "t")
                | None, _ ->
                    Fmt.str "%s.%s (t, _) -> %s" md a.ctor
                      (field_plain sw.tag "t"))
              arms))
  | _ -> invalid_arg "Value_module.tag_of_case: not a casetype"

(* Each scalar of the plan, bound to its plain value: a casetype's tag to
   that of its value's case. *)
let pp_bindings ppf (r : Wire_gen.Records.record) =
  let tags =
    List.filter_map
      (function
        | Wire_gen.Records.Choice
            { switch = { own = true; tag; path = Some p; _ }; _ } as m ->
            Some (tag.id, (m, "r." ^ List.nth p (List.length p - 1)))
        | _ -> None)
      r.members
  in
  let bodies =
    List.concat_map
      (function
        | Wire_gen.Records.Choice { arms; _ } ->
            List.filter_map
              (function
                | _, Wire_gen.Records.Value (f : field) -> Some f.id | _ -> None)
              arms
        | _ -> [])
      r.members
  in
  List.iter
    (fun (f : field) ->
      match f.store with
      | Bytes _ -> ()
      | _ when List.mem f.id bodies -> ()
      | _ when List.mem_assoc f.id tags ->
          Fmt.pf ppf "let %s = %s in@\n" f.id
            (tag_of_case (List.assoc f.id tags))
      | store -> (
          match field_of r.struct_ f.label with
          | Some (_, T.Field fd) when f.name <> "" ->
              Fmt.pf ppf "let %s = %s in@\n" f.id
                (plain store ("r." ^ f.label) fd.field_typ)
          | _ -> Fmt.pf ppf "let %s = %s in@\n" f.id (zero store)))
    (fields_of r.plan.nodes);
  (* An output parameter starts at 0, and no action runs. *)
  List.iter
    (fun (f : field) -> Fmt.pf ppf "let %s = 0 in@\n" f.id)
    r.plan.results

type enc = {
  t : Wire_gen.Records.t;
  r : Wire_gen.Records.record;
  fresh : unit -> string;
  defs : Buffer.t;
      (** The functions an optional field of the record is cut into. *)
  name : string;
}

let refuse_if cond what = Fmt.str "refuse_if (%s) %S" cond what

(* The bytes of a field of bytes, and its length. *)
let bytes_length slice x =
  if slice then Fmt.str "(Bytesrw.Bytes.Slice.length %s)" x
  else Fmt.str "(String.length %s)" x

let blit slice x ~at ~n =
  if slice then
    Fmt.str
      "Bytes.blit (Bytesrw.Bytes.Slice.bytes %s) (Bytesrw.Bytes.Slice.first \
       %s) buf %s %s;"
      x x at n
  else Fmt.str "Bytes.blit_string %s 0 buf %s %s;" x at n

(* The value of the field [l] in [env], through the region and refinement
   around it: an optional field binds its value where it is present. *)
let env_value env l = List.assoc_opt l env

(* The value in [env] of the bytes of [r] that [here] places, whether it is a
   slice and the byte order of its integer: a field of bytes, or the body of a
   case, bound under the field's label and the constructor's. *)
let bytes_value (r : Wire_gen.Records.record) env here =
  List.find_map
    (function
      | Wire_gen.Records.Bytes { label; at; slice; uint; _ } when here at ->
          Option.map (fun x -> (x, slice, uint)) (env_value env label)
      | Wire_gen.Records.Choice
          { switch = { path = Some (_ :: _ as sp); _ }; arms; _ } ->
          List.find_map
            (fun ((a : arm), body) ->
              match body with
              | Wire_gen.Records.Span_bytes { at; slice } when here at ->
                  let l = List.nth sp (List.length sp - 1) in
                  Option.map
                    (fun x -> (x, slice, None))
                    (env_value env (l ^ "_" ^ String.lowercase_ascii a.ctor))
              | _ -> None)
            arms
      | _ -> None)
    r.members

let pp_word ppf ~p (o, base) bits =
  let v =
    String.concat " lor "
      (List.map (fun (id, sh) -> Fmt.str "(%s lsl %d)" id sh) bits)
  in
  match base with
  | T.U8 -> Fmt.pf ppf "Bytes.set_uint8 buf (%s + %d) (%s);@\n" p o v
  | T.U16 e ->
      Fmt.pf ppf "Bytes.set_uint16_%s buf (%s + %d) ((%s) land 0xffff);@\n"
        (Emitter.endian_suffix e) p o v
  | T.U32 e ->
      Fmt.pf ppf "Bytes.set_int32_%s buf (%s + %d) (Int32.of_int (%s));@\n"
        (Emitter.endian_suffix e) p o v

(* The store of the number [f] of a prefix at [p], from its plain value: a
   [uint] is checked to fit its bytes. *)
let pp_num ppf ~p (f : field) (kind : Layout.num) ~bytes e =
  match (kind, bytes) with
  | _, 8 ->
      Fmt.pf ppf "Bytes.set_int64_%s buf (%s + %d) %s;@\n" e p f.offset f.id
  | Float, _ ->
      Fmt.pf ppf "Bytes.set_int32_%s buf (%s + %d) (Int32.of_int %s);@\n" e p
        f.offset f.id
  | _ ->
      Fmt.pf ppf
        "%s.UInt63.set_%s buf (%s + %d) ~size:%d (%s.UInt63.of_int %s);@\n" rt e
        p f.offset bytes rt f.id

let pp_prefix ppf e env ~p fields n =
  begin
    Fmt.pf ppf "if write then begin@\n";
    let words = Hashtbl.create 4 in
    List.iter
      (fun (f : field) ->
        match f.store with
        | Int { width = 8; _ } ->
            Fmt.pf ppf "Bytes.set_uint8 buf (%s + %d) (%s land 0xff);@\n" p
              f.offset f.id
        | Int { width = 16; endian; _ } ->
            Fmt.pf ppf "Bytes.set_uint16_%s buf (%s + %d) (%s land 0xffff);@\n"
              (Emitter.endian_suffix endian)
              p f.offset f.id
        | Int { endian; _ } ->
            Fmt.pf ppf "Bytes.set_int32_%s buf (%s + %d) (Int32.of_int %s);@\n"
              (Emitter.endian_suffix endian)
              p f.offset f.id
        | Num { kind; bytes; endian } ->
            pp_num ppf ~p f kind ~bytes (Emitter.endian_suffix endian)
        | Bits { base; shift; width } ->
            Fmt.pf ppf "%s.check_unsigned ~bits:%d %s;@\n" errors width f.id;
            let k = (f.offset, base) in
            Hashtbl.replace words k
              ((f.id, shift)
              :: Option.value ~default:[] (Hashtbl.find_opt words k))
        | Bytes k -> (
            let here = function
              | Wire_gen.Records.Fixed g -> g.id = f.id
              | Sized _ -> false
            in
            match bytes_value e.r env here with
            | Some (x, slice, _) ->
                Fmt.pf ppf
                  "if %s <> %d then %s.byte_length ~expected:%d ~actual:%s;@\n"
                  (bytes_length slice x) k errors k (bytes_length slice x);
                Fmt.pf ppf "%s@\n"
                  (blit slice x
                     ~at:(Fmt.str "(%s + %d)" p f.offset)
                     ~n:(string_of_int k))
            | _ ->
                Fmt.pf ppf "Bytes.fill buf (%s + %d) %d '\\000';@\n" p f.offset
                  k))
      fields;
    Hashtbl.iter (fun k bits -> pp_word ppf ~p k (List.rev bits)) words;
    Fmt.pf ppf "end;@\n"
  end;
  Fmt.str "(%s + %d)" p n

(* A span of bytes: a named field's, whose length must be the span's size,
   or an anonymous one, zeros. *)
let pp_span ppf e env ~p node size =
  let here = function
    | Wire_gen.Records.Sized n -> n == node
    | Fixed _ -> false
  in
  let named = bytes_value e.r env here in
  let n = e.fresh () in
  Fmt.pf ppf "let %s = %s in@\n" n (text e.r size);
  Fmt.pf ppf "%s;@\n" (refuse_if (n ^ " < 0") "a negative size");
  (match named with
  | Some (x, _, Some endian) ->
      Fmt.pf ppf "if write then %s.UInt63.set_%s buf %s ~size:%s %s;@\n" rt
        (Emitter.endian_suffix endian)
        p n x
  | Some (x, slice, None) ->
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str "%s <> %s" (bytes_length slice x) n)
           "a field of bytes does not have its size");
      Fmt.pf ppf "if write then %s@\n" (blit slice x ~at:p ~n)
  | None -> Fmt.pf ppf "if write then Bytes.fill buf %s %s '\\000';@\n" p n);
  Fmt.str "(%s + %s)" p n

(* A field that takes the rest of its window: the bytes of a named one, all
   zero or with none that is, as its type has them, then the zero byte that
   ends them; an anonymous one is empty. *)
let pp_tail ppf e env ~p node kind =
  let named =
    List.find_map
      (function
        | Wire_gen.Records.Bytes { label; at = Sized n; _ } when n == node ->
            env_value env label
        | _ -> None)
      e.r.members
  in
  let length x = Fmt.str "(String.length %s)" x in
  match (kind, named) with
  | All, Some x ->
      Fmt.pf ppf "if write then %s@\n" (blit false x ~at:p ~n:(length x));
      Fmt.str "(%s + %s)" p (length x)
  | Zeros, Some x ->
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str "String.exists (fun c -> c <> '\\000') %s" x)
           "a field of zeros holds a byte that is not zero");
      Fmt.pf ppf "if write then Bytes.fill buf %s %s '\\000';@\n" p (length x);
      Fmt.str "(%s + %s)" p (length x)
  | Nul, Some x ->
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str "String.contains %s '\\000'" x)
           "a field that ends at a zero byte holds one");
      Fmt.pf ppf "if write then begin@\n%s@\n"
        (blit false x ~at:p ~n:(length x));
      Fmt.pf ppf "Bytes.set_uint8 buf (%s + %s) 0@\nend;@\n" p (length x);
      Fmt.str "(%s + %s + 1)" p (length x)
  | Each (byte, cond), Some x ->
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str
              "String.exists (fun c -> let %s = Char.code c in not (%s)) %s"
              byte (text e.r cond) x)
           "a byte of the field breaks its condition");
      Fmt.pf ppf "if write then %s@\n" (blit false x ~at:p ~n:(length x));
      Fmt.str "(%s + %s)" p (length x)
  | (All | Zeros | Each _), None -> p
  | Nul, None ->
      Fmt.pf ppf "if write then Bytes.set_uint8 buf %s 0;@\n" p;
      Fmt.str "(%s + 1)" p

(* The plain value [x] of an element of [typ], an array's or a repeat's. *)
let rec elem_plain : type a. store -> string -> a T.typ -> string =
 fun store x typ ->
  match typ with
  | T.Array { elem; _ } -> plain store x elem
  | T.Repeat { elem; _ } -> plain store x elem
  | T.Optional { inner; _ } -> elem_plain store x inner
  | _ -> invalid_arg "Value_module: a field of no elements"

(* The member of the elements [node], by its label. *)
let elements_label (r : Wire_gen.Records.record) node =
  List.find_map
    (function
      | Wire_gen.Records.Elements { label; node = n; _ } when n == node ->
          Some label
      | _ -> None)
    r.members

(* The elements of an array or a repeat: as many as fill their bytes, each
   written at its place, a record by its own encoder, which refuses its
   values as the codec's does; an anonymous field's bytes are zeros. *)
let pp_elems ppf e env ~p node (el : elems) =
  let label = elements_label e.r node in
  let n = e.fresh () in
  Fmt.pf ppf "let %s = %s in@\n" n (text e.r el.size);
  Fmt.pf ppf "%s;@\n" (refuse_if (n ^ " < 0") "a negative size");
  (match Option.bind label (env_value env) with
  | None -> Fmt.pf ppf "if write then Bytes.fill buf %s %s '\\000';@\n" p n
  | Some xs -> (
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str "List.length %s * %d <> %s" xs el.stride n)
           "its elements do not fill their bytes");
      let i = e.fresh () and x = e.fresh () in
      let at = Fmt.str "(%s + %s * %d)" p i el.stride in
      let each fmt =
        Fmt.kstr
          (fun body ->
            Fmt.pf ppf "List.iteri (fun %s %s -> %s) %s;@\n" i x body xs)
          fmt
      in
      match (el.elem, el.body) with
      | Some sub, _ ->
          each "ignore (%s.encode_at ~write %s buf %s : int)"
            (sub_module e.t sub.codec_id)
            x at
      | None, Prefix ([ { store = Bytes k; _ } ], _) :: _ ->
          let slice =
            match elements e.r (Option.get label) with
            | Some (Wire_gen.Records.Elements { slice; _ }) -> slice
            | _ -> false
          in
          let length = bytes_length slice x in
          each
            "if %s <> %d then %s.byte_length ~expected:%d ~actual:%s;@\n\
             if write then %s"
            length k errors k length
            (blit slice x ~at ~n:(string_of_int k))
      | None, Prefix ([ f ], _) :: _ ->
          let b = Buffer.create 128 in
          let bppf = Format.formatter_of_buffer b in
          let q = pp_prefix bppf e env ~p:at [ f ] el.stride in
          Format.pp_print_flush bppf ();
          ignore q;
          let typ =
            match field_of e.r.struct_ (Option.get label) with
            | Some (_, T.Field fd) -> elem_plain f.store x fd.field_typ
            | None -> invalid_arg "Value_module: an element of no field"
          in
          each "let %s = %s in@\n%s()" f.id typ (Buffer.contents b)
      | None, _ -> invalid_arg "Value_module: an element of more than one field"
      ));
  Fmt.str "(%s + %s)" p n

(* An optional field of the record's own is a function of its own, which
   binds the values it reads again, so each function of the encoder stays
   small. Its name has a prime, which no accessor's has. *)
let cut e ~p gate =
  let f = Fmt.str "%s'%s" e.name (e.fresh ()) in
  let b = Buffer.create 256 in
  let bppf = Format.formatter_of_buffer b in
  pp_bindings bppf e.r;
  Fmt.pf bppf "%s@\n" gate;
  Format.pp_print_flush bppf ();
  let body = Scan_module.without_dead_bindings (Buffer.contents b) in
  let param x = if Record_module.uses body x then x else "_" ^ x in
  Fmt.pf
    (Format.formatter_of_buffer e.defs)
    "let %s ~%s%s (r : record) %s %s =@\n%s@\n@\n%!" f
    (if Record_module.uses body "write" then "write" else "write:_")
    (Scan_module.formal_inputs e.r.plan.inputs body)
    (param "buf") p body;
  Fmt.str "(%s ~write%s r buf %s)" f (V.inputs_args e.r) p

(* The nodes of the gate of presence [presence] in [nodes]. *)
let rec gate_nodes nodes (presence : output) =
  match nodes with
  | [] -> []
  | Gate (_, q, _, b) :: _ when q.id = presence.id -> b
  | (Gate (_, _, _, b) | Region (_, _, b)) :: rest -> (
      match gate_nodes b presence with [] -> gate_nodes rest presence | r -> r)
  | _ :: rest -> gate_nodes rest presence

(* What the encoder of the union [sw] refuses of a value of its case [a], as
   the codec's does: a case its tag field does not select, and a default
   whose tag is not the tag field's or is one a case claims. A casetype
   writes its tag from the value. *)
let union_checks (r : Wire_gen.Records.record) (sw : switch) (a : arm) =
  let on = text r sw.on in
  if sw.own then ""
  else
    match a.tag with
    | Some k ->
        refuse_if (Fmt.str "%s <> %d" on k)
          "the union's case is not the one its tag field selects"
        ^ ";\n"
    | None ->
        let claimed = List.filter_map (fun (a : arm) -> a.tag) sw.arms in
        refuse_if
          (Fmt.str "%s <> %s" on (field_plain sw.tag "t"))
          "the union's default holds a tag other than its tag field's"
        ^ ";\n"
        ^ refuse_if
            (Fmt.str "List.mem %s [%s]" on
               (String.concat "; " (List.map string_of_int claimed)))
            "the union's default holds a tag a case claims"
        ^ ";\n"

let rec pp_nodes ppf e env ~p nodes =
  List.fold_left
    (fun p node ->
      let q = e.fresh () in
      let next = pp_node ppf e env ~p node in
      Fmt.pf ppf "let %s = %s in@\n" q next;
      q)
    p nodes

and pp_node ppf e env ~p node =
  match node with
  | Prefix (fields, n) -> pp_prefix ppf e env ~p fields n
  | Act _ ->
      (* [encode] runs no action, as [Codec.encode] does not. *)
      p
  | Test cond ->
      Fmt.pf ppf "%s;@\n"
        (refuse_if ("not " ^ text e.r cond) "the where clause does not hold");
      p
  | Span (T.Ref (T.I, var))
    when List.exists (fun (s : sub) -> s.var = var) e.r.subs -> (
      let s = List.find (fun (s : sub) -> s.var = var) e.r.subs in
      let m = sub_module e.t s.codec_id in
      match
        Option.bind s.path (fun p -> env_value env (String.concat "_" p))
      with
      | Some x -> Fmt.str "(%s.encode_at ~write %s buf %s)" m x p
      | None -> invalid_arg "Value_module: a record of no field")
  | Span size -> pp_span ppf e env ~p node size
  | Tail (kind, _) -> pp_tail ppf e env ~p node kind
  | Elems el -> pp_elems ppf e env ~p node el
  | Gate (_, presence, _, _) when Option.is_some (switch_of e.r.plan presence)
    ->
      pp_choice e env ~p presence
  | Gate (cond, presence, _, body) -> pp_gate e env ~p cond presence body
  | Region (size, at_most, body) ->
      let n = e.fresh () in
      Fmt.pf ppf "let %s = %s in@\n" n (text e.r size);
      Fmt.pf ppf "%s;@\n" (refuse_if (n ^ " < 0") "a negative size");
      let q = pp_nodes ppf e env ~p body in
      Fmt.pf ppf "%s;@\n"
        (refuse_if
           (Fmt.str "%s %s %s + %s" q (if at_most then ">" else "<>") p n)
           "a field does not fill its region");
      Fmt.pf ppf "if write then Bytes.fill buf %s (%s + %s - %s) '\\000';@\n" q
        p n q;
      Fmt.str "(%s + %s)" p n

(* A casetype or a union, at the gate of its first case: the body of the
   case of its value, written where the gate is; at any other gate, nothing.
   A union's value is refused where its case is not the one its tag field
   selects, and its default where a case claims its tag, as the codec's
   encoder refuses them. *)
and pp_choice e env ~p presence =
  let sw = Option.get (switch_of e.r.plan presence) in
  let first = List.hd sw.arms in
  let m =
    List.find_opt
      (function
        | Wire_gen.Records.Choice { switch = s; _ } ->
            (List.hd s.arms).presence.id = first.presence.id
        | _ -> false)
      e.r.members
  in
  match (m, sw.path) with
  | _ when first.presence.id <> presence.id -> p
  | Some (Wire_gen.Records.Choice { module_name = md; arms; _ }), Some path -> (
      let l = List.nth path (List.length path - 1) in
      match env_value env l with
      | None -> invalid_arg "Value_module: a casetype of no field"
      | Some x ->
          Fmt.str "(match (%s : %s.record) with@\n%s)" x md
            (String.concat "\n" (List.map (pp_case e env ~p ~md ~l sw) arms)))
  | _ -> invalid_arg "Value_module: a casetype of no field"

(* The case [a] of the casetype or union [sw] of label [l], of the module
   [md]: the bytes of its body at [p], from the value its constructor holds,
   once a union's checks of its tag field pass. *)
and pp_case e env ~p ~md ~l sw ((a : arm), body) =
  let nodes = gate_nodes e.r.plan.nodes a.presence in
  let x' = e.fresh () in
  let lbl = String.lowercase_ascii a.ctor in
  let t = if sw.own then "_" else "t" in
  let tag v =
    match a.tag with None -> "(" ^ t ^ ", " ^ v ^ ")" | Some _ -> v
  in
  let pat, bind, env =
    match body with
    | Wire_gen.Records.Nothing ->
        ((match a.tag with None -> " " ^ t | Some _ -> ""), "", env)
    | Wire_gen.Records.Value f ->
        (" " ^ tag x', Fmt.str "let %s = %s in@\n" f.id (field_plain f x'), env)
    | Wire_gen.Records.Held _ | Wire_gen.Records.Span_bytes _ ->
        (" " ^ tag x', "", (l ^ "_" ^ lbl, x') :: env)
  in
  let b = Buffer.create 256 in
  let bppf = Format.formatter_of_buffer b in
  let q = pp_nodes bppf e env ~p nodes in
  Format.pp_print_flush bppf ();
  Fmt.str "| %s.%s%s ->@\n%s%s%s%s" md a.ctor pat (union_checks e.r sw a) bind
    (Buffer.contents b) q

(* An optional field: its value must be present exactly where its condition
   holds. *)
and pp_gate e env ~p cond presence body =
  let walk env =
    let b = Buffer.create 256 in
    let bppf = Format.formatter_of_buffer b in
    let q = pp_nodes bppf e env ~p body in
    Format.pp_print_flush bppf ();
    (Buffer.contents b, q)
  in
  match label_of_presence presence with
  | Some l
    when Option.is_some (env_value env l)
         && (not (defaulted body))
         && not (chooses e.r.plan.nodes presence) ->
      let x = Option.get (env_value env l) in
      let inner = e.fresh () in
      let code, q = walk ((l, inner) :: env) in
      let gate =
        Fmt.str
          "(match %s with@\n| Some %s ->@\n%s;@\n%s%s@\n| None ->@\n%s;@\n%s)" x
          (if Record_module.uses code inner then inner else "_")
          (refuse_if
             ("not " ^ text e.r cond)
             (l ^ " is absent where its condition holds"))
          code q
          (refuse_if (text e.r cond)
             (l ^ " is present where its condition fails"))
          p
      in
      if x = "r." ^ l then cut e ~p gate else gate
  | _ ->
      let code, q = walk env in
      Fmt.str "(if %s then (%s%s) else %s)" (text e.r cond) code q p

let counter () =
  let n = ref 0 in
  fun () ->
    incr n;
    Fmt.str "q%d" !n

let env_of (r : Wire_gen.Records.record) =
  List.map (fun (l, _) -> (l, "r." ^ l)) (named r.struct_)

(* [encode_at ~write r buf p] walks [r] from [p] and answers where it ends,
   writing it with [write]: [size r] is the same walk with no write, so the
   two cannot disagree on where a field goes. *)
let pp_encode ppf t (r : Wire_gen.Records.record) =
  let b = Buffer.create 1024 in
  let bppf = Format.formatter_of_buffer b in
  pp_bindings bppf r;
  let defs = Buffer.create 256 in
  let e = { t; r; fresh = counter (); defs; name = "encode_at" } in
  let q = pp_nodes bppf e (env_of r) ~p:"p" r.plan.nodes in
  Fmt.pf bppf "%s@\n" q;
  Format.pp_print_flush bppf ();
  let body = Scan_module.without_dead_bindings (Buffer.contents b) in
  let param x = if Record_module.uses body x then x else "_" ^ x in
  Fmt.pf ppf "%slet encode_at ~%s%s %s %s p =@\n%s@\n@\n" (Buffer.contents defs)
    (if Record_module.uses body "write" then "write" else "write:_")
    (Scan_module.formal_inputs r.plan.inputs body)
    (if Record_module.uses body "r" then "(r : record)" else "(_ : record)")
    (param "buf") body;
  if r.plan.inputs = [] then
    Fmt.pf ppf "let size r = encode_at ~write:false r Bytes.empty 0@\n@\n"
  else
    Fmt.pf ppf
      "let size%s r =@\n%sencode_at ~write:false%s r Bytes.empty 0@\n@\n"
      (V.inputs_public r) (V.inputs_convert r) (V.inputs_args r)

(* {2 The codec's error}

   [error_at buf length p path] walks the record at [p] as the codec does and
   raises the first error it finds, as the codec names it: the record's fixed
   bytes, then each field in order, its bytes and then its checks, the where
   clause after the checks of the last field it reads
   ({!Wire_gen.Plan.where_placed}). It answers where the record ends when it finds
   none. A record whose fixed bytes do not fit is walked for a check that
   fails on a field that fits, as 3D checks a struct field by field: the end
   of input met at the first field that does not fit, in the record or in one
   it holds, gives way to the record's own. A record that starts past the end
   of its input has no field that fits, so it is not walked, as the codec's
   [Codec_fault.first_fault]. *)

(* The scans the walk that finds an error names its field by: the first
   zero byte from [i] before [stop], and the first byte that is not zero,
   [-1] where there is none. *)
let scans ~uses =
  let scan name test =
    if uses name then
      Fmt.str
        "let rec %s buf i stop =\n\
         if i >= stop then (-1)\n\
         else if Bytes.get_uint8 buf i %s 0 then i\n\
         else %s buf (i + 1) stop\n\n"
        name test name
    else ""
  in
  scan "nul_from" "=" ^ scan "non_zero_from" "<>"

(* The helpers the values' code raises through, one call each, those [uses]
   names. [fail] serves the others. *)
let helpers ~uses =
  let eof_if = uses "eof_if" and field_unless = uses "field_unless" in
  String.concat ""
    [
      (if uses "refuse_if" then
         "let[@inline never] refuse what = invalid_arg (codec_name ^ \": \" ^ \
          what)\n\n\
          let[@inline] refuse_if c what = if c then refuse what\n\n"
       else "");
      (if uses "fail_unless" || eof_if || field_unless then
         Fmt.str
           "let[@inline never] fail at field kind =\n\
            %s.fail { at; field; kind }\n\n"
           errors
       else "");
      (if uses "fail_unless" then
         "let[@inline] fail_unless c at field kind = if not c then fail at \
          field kind\n\n"
       else "");
      (if eof_if then
         Fmt.str
           "let[@inline] eof_if c at expected got field =@\n\
            if c then fail at field (%s.Unexpected_eof { expected; got })\n\n"
           error
       else "");
      (if uses "short_input" then
         Fmt.str
           "let short_input exn =@\n\
            %s.is_error exn@\n\
            && match (%s.error_of exn).kind with@\n\
            | %s.Unexpected_eof _ -> true@\n\
            | _ -> false\n\n"
           errors errors error
       else "");
      scans ~uses;
      (if field_unless then
         Fmt.str
           "let[@inline] field_unless c at field v =\n\
            if not c then@\n\
            fail at field (%s.Constraint_failed { which = %s.Field; value = \
            Some (Int64.of_int v) })\n\n"
           error error
       else "");
    ]

let path_text path name =
  if name = "" then path else Fmt.str "(%s @@ [ %S ])" path name

(* [eof ~at ~expected ~got ~field fmt ...] raises the codec's error for a
   short field where the condition [fmt ...] holds. *)
let eof ~at ~expected ~got ~field fmt =
  Fmt.kstr
    (fun cond -> Fmt.str "eof_if (%s) %s %s %s %s" cond at expected got field)
    fmt

let check_kind (f : field) (c : check) =
  match c.kind with
  | Constraint when is_word f.store ->
      Fmt.str "%s.Constraint_failed { which = %s.Field; value = Some %s }" error
        error f.id
  | Enum valid when is_word f.store ->
      Fmt.str
        "(match Int64.unsigned_to_int %s with Some value -> %s.Invalid_enum { \
         value; valid = [%s] } | None -> %s.Value_out_of_range { value = %s })"
        f.id error
        (String.concat "; " (List.map int_lit valid))
        error f.id
  | Constraint ->
      Fmt.str
        "%s.Constraint_failed { which = %s.Field; value = Some (Int64.of_int \
         %s) }"
        error error f.id
  | Enum valid ->
      Fmt.str "%s.Invalid_enum { value = %s; valid = [%s] }" error f.id
        (String.concat "; " (List.map int_lit valid))
  | Tag when is_word f.store ->
      Fmt.str
        "%s.Invalid_tag (match Int64.unsigned_to_int %s with Some v -> v | \
         None -> 0)"
        error f.id
  | Tag -> Fmt.str "%s.Invalid_tag %s" error f.id
  | Where ->
      Fmt.str "%s.Constraint_failed { which = %s.Where; value = None }" error
        error

(* The failure of the check [c] of [f] at [at], named [field]; the record's
   where clause names the record, [record] its start and path. *)
let fail_check cond ~at ~field ~record (f : field) (c : check) =
  match c.kind with
  | Constraint when is_word f.store ->
      Fmt.str "fail_unless %s %s %s (%s)" cond at field (check_kind f c)
  | Constraint -> Fmt.str "field_unless %s %s %s %s" cond at field f.id
  | Where ->
      let at, path = record in
      Fmt.str "fail_unless %s %s %s (%s)" cond at path (check_kind f c)
  | Enum _ | Tag ->
      Fmt.str "fail_unless %s %s %s (%s)" cond at field (check_kind f c)

let read (f : field) ~at =
  match f.store with
  | Int { width = 8; signed; _ } ->
      Fmt.str "Bytes.get_%s8 buf %s" (if signed then "int" else "uint") at
  | Int { width = 16; signed; endian } ->
      Fmt.str "Bytes.get_%s16_%s buf %s"
        (if signed then "int" else "uint")
        (Emitter.endian_suffix endian)
        at
  | Int { signed; endian; _ } ->
      let v =
        Fmt.str "Int32.to_int (Bytes.get_int32_%s buf %s)"
          (Emitter.endian_suffix endian)
          at
      in
      if signed then v else Fmt.str "(%s land %s.UInt32.mask32)" v rt
  | Bits { base; shift; width } ->
      let word =
        match base with
        | T.U8 -> Fmt.str "Bytes.get_uint8 buf %s" at
        | T.U16 e ->
            Fmt.str "Bytes.get_uint16_%s buf %s" (Emitter.endian_suffix e) at
        | T.U32 e ->
            Fmt.str
              "(Int32.to_int (Bytes.get_int32_%s buf %s) land %s.UInt32.mask32)"
              (Emitter.endian_suffix e) at rt
      in
      Fmt.str "((%s) lsr %d) land %s" word shift (mask width)
  | Num { bytes = 8; endian; _ } ->
      Fmt.str "Bytes.get_int64_%s buf %s" (Emitter.endian_suffix endian) at
  | Num { bytes; endian; _ } ->
      let e = Emitter.endian_suffix endian in
      let piece (k, n, shift) =
        let at = if k = 0 then at else Fmt.str "(%s + %d)" at k in
        let v =
          match n with
          | 4 ->
              Fmt.str
                "(Int32.to_int (Bytes.get_int32_%s buf %s) land \
                 %s.UInt32.mask32)"
                e at rt
          | 2 -> Fmt.str "Bytes.get_uint16_%s buf %s" e at
          | _ -> Fmt.str "Bytes.get_uint8 buf %s" at
        in
        if shift = 0 then Fmt.str "(%s)" v else Fmt.str "(%s lsl %d)" v shift
      in
      String.concat " lor "
        (List.map piece (Emitter.uint_chunks ~bytes ~endian))
  | Bytes _ -> "0"

type err = {
  er : Wire_gen.Records.record;
  et : Wire_gen.Records.t;
  efresh : unit -> string;
  edefs : Buffer.t;  (** The functions its optional fields are cut into. *)
}

let name_in e label =
  match field_of e.er.struct_ label with Some (n, _) -> n | None -> ""

(* The label of the field a region holds. *)
let rec region_label e nodes =
  List.find_map
    (function
      | Prefix (f :: _, _) when f.name <> "" -> Some f.label
      | Span (T.Ref (T.I, var)) -> (
          match List.find_opt (fun (s : sub) -> s.var = var) e.er.subs with
          | Some { path = Some [ l ]; _ } -> Some l
          | _ -> None)
      | (Span _ | Tail _) as node ->
          List.find_map
            (function
              | Wire_gen.Records.Bytes { label; at = Sized n; _ } when n == node
                ->
                  Some label
              | _ -> None)
            e.er.members
      | Elems _ as node -> elements_label e.er node
      | Gate (_, _, _, body) | Region (_, _, body) -> region_label e body
      | Prefix _ | Test _ | Act _ -> None)
    nodes

(* The record of fixed size an optional field holds, and its size: 3D reads
   it as an array of that many bytes, checked to fit before its fields. *)
let framed e = function
  | [ Span (T.Ref (T.I, var)) ] -> (
      match List.find_opt (fun (s : sub) -> s.var = var) e.er.subs with
      | Some ({ fixed_size = Some k; _ } as s) -> Some (s, k)
      | _ -> None)
  | _ -> None

(* A field of a prefix: its bytes, then its checks. The codec names a field
   it finds short only when it checks it, and inside a region the region. *)
let pp_error_field ?short ppf e ~p ~path (f : field) =
  let at = Fmt.str "(%s + %d)" p f.offset in
  let w = width_bytes f.store in
  let field = path_text path f.name in
  Fmt.pf ppf "%s;@\n"
    (eof ~at ~expected:(string_of_int w)
       ~got:(Fmt.str "(length - %s)" at)
       ~field:
         (match short with
         | Some region -> region
         | None ->
             let tag =
               List.exists
                 (fun (sw : switch) -> sw.own && sw.tag.id = f.id)
                 e.er.plan.switches
             in
             if checked f || tag then field else path)
       "%s > length - %d" at w);
  match f.store with
  | Bytes _ -> ()
  | _ ->
      Fmt.pf ppf "let %s = %s in@\n" f.id (read f ~at);
      List.iter
        (fun (c : check) ->
          Fmt.pf ppf "%s;@\n"
            (fail_check (text e.er c.cond) ~at ~field ~record:("p0", path) f c))
        f.checks

(* An optional field is a function of its own, which takes the position it
   starts at and the values of the fields before it its walk reads, so each
   function of the walk stays small. Its name has a prime, which no
   accessor's has. *)
let cut_error e ~p code =
  let code = Scan_module.without_dead_bindings code in
  let f = Fmt.str "error_at'%s" (e.efresh ()) in
  let binds id = Record_module.uses code ("let " ^ id) in
  let free =
    List.filter_map
      (fun (fd : field) ->
        if Record_module.uses code fd.id && not (binds fd.id) then Some fd.id
        else None)
      (e.er.plan.inputs @ e.er.plan.results @ fields_of e.er.plan.nodes)
  in
  let param x = if Record_module.uses code x then x else "_" ^ x in
  (* A field at the record's start starts at [p0], which it takes once. *)
  let at = if p = "p0" then "" else " " ^ p in
  Fmt.pf
    (Format.formatter_of_buffer e.edefs)
    "let[@inline never] %s %s %s %s %s%s%s =@\n%s@\n@\n%!" f (param "buf")
    (param "length") (param "p0") (param "path") at
    (String.concat "" (List.map (fun id -> " " ^ id) free))
    code;
  Fmt.str "(%s buf length p0 path%s%s)" f at
    (String.concat "" (List.map (fun id -> " " ^ id) free))

(* The elements of an array or a repeat: their bytes, the field named where
   the window is too short for them; then each element in turn, one its
   bytes do not hold named as the field, then its checks, a record's by its
   own walk, named under the field. A function of its own walks them. *)
let pp_error_elems ppf e ~p ~path node (el : elems) =
  let name =
    Option.fold ~none:"" ~some:(name_in e) (elements_label e.er node)
  in
  let field = path_text path name in
  let n = e.efresh () in
  Fmt.pf ppf "let %s = %s in@\n" n (text e.er el.size);
  Fmt.pf ppf "%s;@\n"
    (eof ~at:p ~expected:(Fmt.str "(max 0 %s)" n)
       ~got:(Fmt.str "(length - %s)" p)
       ~field "%s < 0 || %s > length - %s" n n p);
  (* Bytes that are not a whole number of elements are short before any
     element is read, as the codec finds them. *)
  if not (elems_whole el) then
    Fmt.pf ppf "%s;@\n"
      (eof
         ~at:(Fmt.str "(%s + %s - %s mod %d)" p n n el.stride)
         ~expected:(string_of_int el.stride)
         ~got:(Fmt.str "(%s mod %d)" n el.stride)
         ~field "%s mod %d <> 0" n el.stride);
  let check =
    match (el.elem, el.body) with
    | Some sub, _ ->
        Fmt.str "ignore (%s.error_at buf stop q %s : int);@\n"
          (sub_module e.et sub.codec_id)
          (path_text "path" name)
    | None, Prefix ([ { store = Bytes _; _ } ], _) :: _ -> ""
    | None, Prefix ([ fd ], _) :: _ ->
        Fmt.str "let %s = %s in@\n" fd.id (read fd ~at:"q")
        ^ String.concat ""
            (List.map
               (fun (c : check) ->
                 fail_check (text e.er c.cond) ~at:"q"
                   ~field:(path_text "path" name) ~record:("q", "path") fd c
                 ^ ";\n")
               fd.checks)
    | None, _ -> invalid_arg "Value_module: an element of more than one field"
  in
  if check <> "" || not (elems_whole el) then begin
    let f = Fmt.str "error_at'%s" (e.efresh ()) in
    Fmt.pf
      (Format.formatter_of_buffer e.edefs)
      "let rec %s %s path q stop =@\n\
       if q < stop then begin@\n\
       %s;@\n\
       %s%s buf path (q + %d) stop@\n\
       end@\n\
       @\n\
       %!"
      f
      (if Record_module.uses check "buf" then "buf" else "_buf")
      (eof ~at:"q" ~expected:(string_of_int el.stride) ~got:"(stop - q)"
         ~field:(path_text "path" name) "q > stop - %d" el.stride)
      check f el.stride;
    Fmt.pf ppf "%s buf %s %s (%s + %s);@\n" f path p p n
  end;
  Fmt.str "(%s + %s)" p n

(* The codec's error of a field that takes the rest of its window. *)
let pp_error_tail ppf e ~p ~path node kind =
  (* The codec names the field: the first of its bytes that is not zero,
     or its start where no byte is zero. *)
  let label =
    List.find_map
      (function
        | Wire_gen.Records.Bytes { label; at = Sized n; _ } when n == node ->
            Some label
        | _ -> None)
      e.er.members
  in
  let field = path_text path (Option.fold ~none:"" ~some:(name_in e) label) in
  let z = e.efresh () in
  match kind with
  | All -> "length"
  | Zeros ->
      Fmt.pf ppf "let %s = non_zero_from buf %s length in@\n" z p;
      Fmt.pf ppf "fail_unless (%s < 0) %s %s %s.Non_zero_padding;@\n" z z field
        error;
      "length"
  | Nul ->
      Fmt.pf ppf "let %s = nul_from buf %s length in@\n" z p;
      Fmt.pf ppf "fail_unless (%s >= 0) %s %s %s.Missing_terminator;@\n" z p
        field error;
      Fmt.str "(%s + 1)" z
  | Each (byte, cond) ->
      (* The codec names the first byte that breaks the condition. *)
      let find = e.efresh () in
      Fmt.pf ppf
        "let rec %s i = if i >= length then -1 else let %s = Bytes.get_uint8 \
         buf i in if %s then %s (i + 1) else i in@\n"
        find byte (text e.er cond) find;
      Fmt.pf ppf "let %s = %s %s in@\n" z find p;
      Fmt.pf ppf
        "fail_unless (%s < 0) %s %s (%s.Constraint_failed { which = \
         %s.Per_byte; value = None });@\n"
        z z field error error;
      "length"

(* The action [a] after the prefix that ends at [p]: the codec names its
   field, where it starts; the outputs it sets are those a later check
   reads. *)
let pp_error_act ppf e ~p ~path (a : act) =
  let sx =
    {
      test = text e.er;
      value = text e.er;
      ite = (fun c a b -> Fmt.str "(if %s then %s else %s)" c a b);
    }
  in
  (match act_ok sx a.body with
  | "true" -> ()
  | ok ->
      Fmt.pf ppf
        "fail_unless %s (%s - %d) %s (%s.Constraint_failed { which = \
         %s.Action; value = None });@\n"
        ok p a.back
        (path_text path a.field.name)
        error error);
  List.iter
    (fun v -> Fmt.pf ppf "let %s = %s in@\n" v (fst (act_value sx v a.body)))
    a.sets

let rec pp_errors ?short ppf e ~p ~path nodes =
  List.fold_left
    (fun p node ->
      let q = e.efresh () in
      let next = pp_error ?short ppf e ~p ~path node in
      Fmt.pf ppf "let %s = %s in@\n" q next;
      q)
    p nodes

and pp_error ?short ppf e ~p ~path node =
  match node with
  | Prefix (fields, n) ->
      List.iter (pp_error_field ?short ppf e ~p ~path) fields;
      Fmt.str "(%s + %d)" p n
  | Test cond ->
      Fmt.pf ppf
        "fail_unless %s p0 %s (%s.Constraint_failed { which = %s.Where; value \
         = None });@\n"
        (text e.er cond) path error error;
      p
  | Span (T.Ref (T.I, var))
    when List.exists (fun (s : sub) -> s.var = var) e.er.subs ->
      let s = List.find (fun (s : sub) -> s.var = var) e.er.subs in
      let m = sub_module e.et s.codec_id in
      let name = match s.path with Some (l :: _) -> name_in e l | _ -> "" in
      Fmt.str "(%s.error_at buf length %s %s)" m p (path_text path name)
  | Span size ->
      (* The codec names the record that holds a short span, not the span. *)
      let n = e.efresh () in
      Fmt.pf ppf "let %s = %s in@\n" n (text e.er size);
      Fmt.pf ppf "%s;@\n"
        (eof ~at:p ~expected:(Fmt.str "(max 0 %s)" n)
           ~got:(Fmt.str "(length - %s)" p)
           ~field:path "%s < 0 || %s > length - %s" n n p);
      Fmt.str "(%s + %s)" p n
  | Tail (kind, _) -> pp_error_tail ppf e ~p ~path node kind
  | Elems el -> pp_error_elems ppf e ~p ~path node el
  | Gate (cond, presence, _, body)
    when Option.is_some (switch_of e.er.plan presence) ->
      pp_error_switch e ~p ~path
        (Option.get (switch_of e.er.plan presence))
        cond body
  | Act a ->
      pp_error_act ppf e ~p ~path a;
      p
  | Gate (cond, _, _, body) ->
      let b = Buffer.create 256 in
      let bppf = Format.formatter_of_buffer b in
      Option.iter
        (fun ((s : sub), k) ->
          let name =
            match s.path with Some (l :: _) -> name_in e l | _ -> ""
          in
          Fmt.pf bppf "%s;@\n"
            (eof ~at:p ~expected:(string_of_int k)
               ~got:(Fmt.str "(max 0 (length - %s))" p)
               ~field:(path_text path name) "%s > length - %d" p k))
        (framed e body);
      let q = pp_errors bppf e ~p ~path body in
      Format.pp_print_flush bppf ();
      cut_error e ~p
        (Fmt.str "(if %s then (%s%s) else %s)" (text e.er cond)
           (Buffer.contents b) q p)
  | Region (size, at_most, body) ->
      pp_error_region ppf e ~p ~path size at_most body

(* The codec measures a case's body before it reads it, and names the
   casetype from its tag, or the union, where it does not fit. *)
and pp_error_switch e ~p ~path sw cond body =
  let b = Buffer.create 256 in
  let bppf = Format.formatter_of_buffer b in
  let size =
    match body with
    | [] -> Some 0
    | [ Prefix (_, n) ] -> Some n
    | [ Span (T.Ref (T.I, var)) ] -> (
        match List.find_opt (fun (s : sub) -> s.var = var) e.er.subs with
        | Some { fixed_size; _ } -> fixed_size
        | None -> None)
    | _ -> None
  in
  let name = match sw.path with Some (l :: _) -> name_in e l | _ -> "" in
  let tw = if sw.own then width_bytes sw.tag.store else 0 in
  let at = Fmt.str "(%s - %d)" p tw in
  Option.iter
    (fun k ->
      Fmt.pf bppf "%s;@\n"
        (eof ~at
           ~expected:(string_of_int (tw + k))
           ~got:(Fmt.str "(max 0 (length - %s))" at)
           ~field:(path_text path name) "%s > length - %d" p k))
    size;
  let q =
    match body with
    | [ Span size ]
      when not
             (match size with
             | T.Ref (T.I, var) ->
                 List.exists (fun (s : sub) -> s.var = var) e.er.subs
             | _ -> false) ->
        (* A span the record sizes: the field measured from its start,
           its tag included, as the codec measures it. *)
        let s = e.efresh () in
        Fmt.pf bppf "let %s = %s in@\n" s (text e.er size);
        Fmt.pf bppf "%s;@\n"
          (eof ~at
             ~expected:(Fmt.str "(if %s < 0 then 0 else %d + %s)" s tw s)
             ~got:(Fmt.str "(max 0 (length - %s))" at)
             ~field:(path_text path name) "%s < 0 || %d + %s > length - %s" s tw
             s at);
        Fmt.str "(%s + %s)" p s
    | _ -> pp_errors bppf e ~p ~path body
  in
  Format.pp_print_flush bppf ();
  cut_error e ~p
    (Fmt.str "(if %s then (%s%s) else %s)" (text e.er cond) (Buffer.contents b)
       q p)

(* A region is measured to fit first, the error naming it, or nothing for a
   region of one scalar, which is then measured against the region before it
   is read; its contents are then walked in its window, a field too short
   for it naming the region, a record it holds naming its own fields; and
   they must fill it, or fit in it. *)
and pp_error_region ppf e ~p ~path size at_most body =
  let holds_record =
    match body with
    | [ Span (T.Ref (T.I, var)) ] ->
        List.exists (fun (s : sub) -> s.var = var) e.er.subs
    | _ -> false
  in
  let scalar =
    match body with
    | [ Prefix ([ { store = Int _ | Bits _ | Num _; _ } ], w) ] -> Some w
    | _ -> None
  in
  let n = e.efresh () in
  let region =
    path_text path
      (Option.fold ~none:"" ~some:(name_in e) (region_label e body))
  in
  Fmt.pf ppf "let %s = %s in@\n" n (text e.er size);
  Fmt.pf ppf "%s;@\n"
    (eof ~at:p ~expected:(Fmt.str "(max 0 %s)" n)
       ~got:(Fmt.str "(length - %s)" p)
       ~field:(if Option.is_some scalar then path else region)
       "%s < 0 || %s > length - %s" n n p);
  let fill used =
    eof
      ~at:(Fmt.str "(%s + min %s %s)" p used n)
      ~expected:n ~got:used ~field:path "%s > %s%s" used n
      (if at_most then "" else Fmt.str " || %s <> %s" used n)
  in
  Option.iter (fun w -> Fmt.pf ppf "%s;@\n" (fill (string_of_int w))) scalar;
  let window = e.efresh () and used = e.efresh () in
  Fmt.pf ppf "let %s = min length (%s + %s) in@\n" window p n;
  Fmt.pf ppf "let %s =@\nlet length = %s in@\n" used window;
  let short = if holds_record then None else Some region in
  let q = pp_errors ?short ppf e ~p ~path body in
  Fmt.pf ppf "%s - %s@\nin@\n" q p;
  Fmt.pf ppf "%s;@\n" (fill used);
  Fmt.str "(%s + %s)" p n

let min_size (r : Wire_gen.Records.record) =
  Wire.Private.struct_min_size (Wire.Private.validator_of_struct r.struct_)

let pp_error_at ppf t (r : Wire_gen.Records.record) =
  let b = Buffer.create 1024 in
  let bppf = Format.formatter_of_buffer b in
  let e = { er = r; et = t; efresh = counter (); edefs = Buffer.create 256 } in
  (* An output parameter starts at 0, as [Codec.env] sets it. *)
  List.iter
    (fun (f : field) -> Fmt.pf bppf "let %s = 0 in@\n" f.id)
    r.plan.results;
  let q = pp_errors bppf e ~p:"p0" ~path:"path" (where_placed r.plan.nodes) in
  Format.pp_print_flush bppf ();
  let body = Scan_module.without_dead_bindings (Buffer.contents b ^ q) in
  let param x = if Record_module.uses body x then x else "_" ^ x in
  let args = V.inputs_args r in
  Fmt.pf ppf "%s" (Buffer.contents e.edefs);
  Fmt.pf ppf
    "let[@inline never] error_at'walk%s %s %s %s %s =@\n\
     %s@\n\
     @\n\
     let[@inline never] error_at%s buf length p0 path =@\n\
     if p0 > length - %d then begin@\n\
     if p0 <= length then@\n\
     (try ignore (error_at'walk%s buf length p0 path : int)@\n\
     with exn when short_input exn -> ());@\n\
     %s@\n\
     end;@\n\
     error_at'walk%s buf length p0 path@\n\
     @\n"
    (Scan_module.formal_inputs r.plan.inputs body)
    (param "buf") (param "length") (param "p0") (param "path") body args
    (min_size r) args
    (eof ~at:"p0"
       ~expected:(string_of_int (min_size r))
       ~got:"(max 0 (length - p0))" ~field:"path" "true")
    args

(* {2 The members} *)

(* The members of the record of a sub-record's module. *)
let ml_record ppf ~target t r =
  pp_type ppf t r;
  pp_printer ppf t r;
  pp_of_view ppf ~target t r;
  pp_encode ppf t r;
  pp_error_at ppf t r

(* The check over the bytes from [off] to [stop], or over the record's own
   bytes for a codec of constant size. *)
let root_check ?(fn = "check'") t ~stop =
  let args = V.inputs_args t.Wire_gen.Records.root in
  match t.Wire_gen.Records.size with
  | Some _ -> Fmt.str "%s buf (Bytes.length buf) ~off%s" fn args
  | None ->
      Fmt.str "%s buf (Bytes.length buf) ~off ~len:(%s - off)%s" fn stop args

(* [encode], which checks what it wrote: to its end, or over the record's
   own bytes for a codec of constant size, whose end is not bound. As
   [Codec.encode], it writes nothing into a buffer the record does not fit,
   at an offset it does not take. *)
let pp_root_encode ppf t =
  let r = t.Wire_gen.Records.root in
  let args = V.inputs_args r in
  let too_short size =
    Fmt.str
      "%s.encode_too_short ~name:codec_name ~size:%s ~len:(Bytes.length buf) \
       off"
      errors size
  in
  let fits =
    match t.Wire_gen.Records.size with
    | Some n ->
        Fmt.str "if off < 0 || off > Bytes.length buf - %d then %s;" n
          (too_short (string_of_int n))
    | None ->
        Fmt.str
          "if off < 0 then %s;@\n\
           let size = encode_at ~write:false%s r Bytes.empty 0 in@\n\
           if off > Bytes.length buf - size then %s;"
          (too_short "min_size") args (too_short "size")
  in
  Fmt.pf ppf
    "let encode (r : record) buf ~off%s =@\n\
     %s%s@\n\
     %s@\n\
     if %s < 0 then@\n\
     invalid_arg (codec_name ^ \": the record does not pass its own checks\")@\n\
     @\n"
    (V.inputs_public r) (V.inputs_convert r) fits
    (if Option.is_some t.Wire_gen.Records.size then
       Fmt.str "ignore (encode_at ~write:true%s r buf off : int);" args
     else Fmt.str "let stop = encode_at ~write:true%s r buf off in" args)
    (root_check
       ~fn:
         (if without_acts r.plan.nodes != r.plan.nodes then "check_written'"
          else "check'")
       t ~stop:"stop")

(* The codec's own: its record, then [decode], [validate] and [encode] over
   a buffer, from its offset to its end. *)
let ml_root ppf ~target t (r : Wire_gen.Records.record) =
  ml_record ppf ~target t r;
  let args = V.inputs_args r in
  Fmt.pf ppf
    "let min_size = %d@\n\
     @\n\
     let[@inline never] first_error buf off%s =@\n\
     match error_at%s buf (Bytes.length buf) off [] with@\n\
     | _ -> no_error ()@\n\
     | exception exn when %s.is_error exn -> Error (%s.error_of exn)@\n\
     @\n\
     let is_valid buf off%s = off >= 0 && %s >= 0@\n\
     @\n\
     let decode buf ~off%s =@\n\
     %sif off < 0 then %s.negative_offset off;@\n\
     let c = %s in@\n\
     if c >= 0 then Ok (of_view { buf; off = c%s%s }) else first_error buf \
     off%s@\n\
     @\n\
     let %s buf ~off%s =@\n\
     if off < 0 then %s.negative_offset off;@\n\
     if is_valid buf off%s then Ok () else first_error buf off%s@\n\
     @\n"
    (min_size r) args args errors errors args
    (root_check t ~stop:"Bytes.length buf")
    (V.inputs_public r) (V.inputs_convert r) errors
    (root_check t ~stop:"Bytes.length buf")
    (if Wire_gen.Records.carries_stop t r then "; stop = Bytes.length buf"
     else "")
    (V.inputs_fields r) args (V.validate_fn r) args errors args args;
  if r.plan.inputs <> [] then
    Fmt.pf ppf "let validate buf ~off%s =@\n%svalidate' buf ~off%s@\n@\n"
      (V.inputs_public r) (V.inputs_convert r) args;
  pp_root_encode ppf t

(* {1 The interface} *)

(* The values read slices through Bytesrw, which states no portability: on
   OxCaml they are stated nonportable. *)
let pp_val ~target:_ ppf name typ doc =
  Fmt.pf ppf "val %s : %s@\n(** %s *)@\n@\n" name typ doc

let mli_type ppf t (r : Wire_gen.Records.record) =
  (match named r.struct_ with
  | [] -> Fmt.pf ppf "type record = unit@\n"
  | fields ->
      Fmt.pf ppf "type record = {@\n";
      List.iter
        (fun (l, T.Field f) ->
          Fmt.pf ppf "  %s : %s;@\n" l (field_type t r l f.field_typ))
        fields;
      Fmt.pf ppf "}@\n");
  Fmt.pf ppf
    "(** The type for the records of [%s]: an optional field is an option, a \
     field of bytes a slice of the buffer it was decoded from or a string, a \
     record a field holds its module's. *)@\n\
     @\n"
    r.codec_name

let mli_record ppf ~target t r =
  mli_type ppf t r;
  pp_val ~target ppf "pp" "Format.formatter -> record -> unit"
    "[pp ppf r] prints an unspecified representation of [r] on [ppf].";
  pp_val ~target ppf "size"
    (String.concat " -> " (View_interface.inputs_types r @ [ "record"; "int" ]))
    ("[size r] is the number of bytes {!val-encode} writes for [r]."
    ^ View_interface.inputs_doc r)

let parse_error = rt ^ ".Error.t"

let mli_root ppf ~target t (r : Wire_gen.Records.record) =
  mli_record ppf ~target t r;
  pp_val ~target ppf "min_size" "int"
    (Fmt.str "[min_size] is the fewest bytes a record takes, [%d]." (min_size r));
  let ins = View_interface.inputs_types r
  and doc = View_interface.inputs_doc r in
  let sig_ args = String.concat " -> " args in
  pp_val ~target ppf "validate"
    (sig_
       ([ "bytes"; "off:int" ] @ ins
       @ [ Fmt.str "(unit, %s) result" parse_error ]))
    ("[validate buf ~off] is [Ok ()] if the record at [off] in [buf] passes \
      the codec's checks, and the codec's error otherwise. Raises \
      [Invalid_argument] if [off] is negative." ^ doc);
  pp_val ~target ppf "decode"
    (sig_
       ([ "bytes"; "off:int" ] @ ins
       @ [ Fmt.str "(record, %s) result" parse_error ]))
    ("[decode buf ~off] is the record at [off] in [buf], checked to the end of \
      [buf] as {!val-check} checks it, or the codec's error. Raises \
      [Invalid_argument] if [off] is negative." ^ doc);
  pp_val ~target ppf "encode"
    (sig_ ([ "record"; "bytes"; "off:int" ] @ ins @ [ "unit" ]))
    ("[encode r buf ~off] writes [r] at [off] in [buf]. Raises \
      [Invalid_argument] if [r] does not fit, or if its values break a size, a \
      presence or a check of the record, as the codec's encoder does; the \
      bytes it wrote are then scrap."
    ^ (if List.exists (function Act _ -> true | _ -> false) r.plan.nodes then
         " It runs no action, as [Codec.encode] does not."
       else "")
    ^ doc)
