open Wire.Private
open Layout
module T = Types
module P = Wire_ocaml.Plan
module V = Wire_gen.Records
open Walk

(* A buffer of Rust lines. *)
let pr b fmt =
  Fmt.kstr
    (fun s ->
      Buffer.add_string b s;
      Buffer.add_char b '\n')
    fmt

let counter () =
  let n = ref 0 in
  fun prefix ->
    incr n;
    Fmt.str "%s%d" prefix !n

(* {1 The records}

   The records of a codec as the Rust module names them: the module of each,
   the Rust types of their values, and their members by label. *)

type ctx = {
  all : V.t;
  r : V.record;
  scope : Scope.t;
  up : string;  (** The path to the module that holds every record's. *)
}

let module_of (r : V.record) =
  match r.module_name with
  | Some n -> String.lowercase_ascii n
  | None -> invalid_arg "Rust_module.module_of: the root"

(* The path of the module of the codec [id], from the module of [ctx]. *)
let sub_ref ctx id = ctx.up ^ module_of (record_of_id ctx.all id)
let sub_of ctx v = List.find_opt (fun (s : P.sub) -> s.var = v) ctx.r.subs

let field_of (s : T.struct_) label =
  List.find_map
    (fun (T.Field f as fld) ->
      match f.field_name with
      | Some n when Names.ocaml_label n = label -> Some (n, fld)
      | _ -> None)
    s.fields

(* The fields of a record, by OCaml label, with their codec name. *)
let named (s : T.struct_) =
  List.filter_map
    (fun (T.Field f as fld) ->
      Option.map (fun n -> (Names.ocaml_label n, n, fld)) f.field_name)
    s.fields

let min_size (r : V.record) =
  Wire.Private.struct_min_size (Wire.Private.validator_of_struct r.struct_)

(* Whether a value of [typ] holds a borrow of the buffer it was read from. *)
let rec typ_borrows : type a. V.t -> a T.typ -> bool =
 fun all typ ->
  match typ with
  | T.Optional { inner; _ } -> typ_borrows all inner
  | T.Single_elem { elem; _ } -> typ_borrows all elem
  | T.Where { inner; _ } -> typ_borrows all inner
  | T.Optional_or { inner; _ } -> typ_borrows all inner
  | T.Enum { base; _ } -> typ_borrows all base
  | T.Codec { codec_id; _ } -> borrows all (record_of_id all codec_id)
  | T.Byte_slice _ -> true
  | T.Byte_array { size = T.Int _ } -> false
  | T.Byte_array _ -> true
  | T.All_bytes | T.All_zeros | T.Zeroterm | T.Zeroterm_at_most _ -> true
  | T.Array { elem; _ } -> typ_borrows all elem
  | T.Repeat { elem; _ } -> typ_borrows all elem
  | T.Byte_array_where _ -> true
  | T.Casetype { cases; _ } -> cases_borrow all cases
  | T.Union { cases; _ } -> cases_borrow all cases
  | _ -> false

and cases_borrow : type a k. V.t -> (a, k) T.case_branch list -> bool =
 fun all cases ->
  List.exists
    (fun (T.Case_branch { cb_inner; _ }) -> typ_borrows all cb_inner)
    cases

and borrows all (r : V.record) =
  List.exists
    (fun (_, _, T.Field f) -> typ_borrows all f.field_typ)
    (named r.struct_)

let record_type all (r : V.record) =
  if borrows all r then "Record<'a>" else "Record"

(* Whether a value of [typ] holds a float, which is neither [Eq] nor
   [Hash]. *)
let rec typ_floats : type a. V.t -> a T.typ -> bool =
 fun all typ ->
  match typ with
  | T.Optional { inner; _ } -> typ_floats all inner
  | T.Single_elem { elem; _ } -> typ_floats all elem
  | T.Where { inner; _ } -> typ_floats all inner
  | T.Optional_or { inner; _ } -> typ_floats all inner
  | T.Map { inner; kind = T.Functions; _ } -> typ_floats all inner
  | T.Codec { codec_id; _ } -> floats all (record_of_id all codec_id)
  | T.Array { elem; _ } -> typ_floats all elem
  | T.Repeat { elem; _ } -> typ_floats all elem
  | T.Float32 _ | T.Float64 _ -> true
  | T.Casetype { cases; _ } -> cases_float all cases
  | T.Union { cases; _ } -> cases_float all cases
  | _ -> false

and cases_float : type a k. V.t -> (a, k) T.case_branch list -> bool =
 fun all cases ->
  List.exists
    (fun (T.Case_branch { cb_inner; _ }) -> typ_floats all cb_inner)
    cases

and floats all (r : V.record) =
  List.exists
    (fun (_, _, T.Field f) -> typ_floats all f.field_typ)
    (named r.struct_)

(* Whether a value of [typ] holds the list of an array or a repeat, a [Vec],
   which is not [Copy]. *)
let rec typ_lists : type a. V.t -> a T.typ -> bool =
 fun all typ ->
  match typ with
  | T.Optional { inner; _ } -> typ_lists all inner
  | T.Single_elem { elem; _ } -> typ_lists all elem
  | T.Codec { codec_id; _ } -> lists all (record_of_id all codec_id)
  | T.Array _ | T.Repeat _ -> true
  | T.Casetype { cases; _ } -> cases_list all cases
  | T.Union { cases; _ } -> cases_list all cases
  | _ -> false

and cases_list : type a k. V.t -> (a, k) T.case_branch list -> bool =
 fun all cases ->
  List.exists
    (fun (T.Case_branch { cb_inner; _ }) -> typ_lists all cb_inner)
    cases

and lists all (r : V.record) =
  List.exists
    (fun (_, _, T.Field f) -> typ_lists all f.field_typ)
    (named r.struct_)

(* The Rust type of a value of [typ], as the record holds it. *)
let rec typ_text : type a. ctx -> a T.typ -> string =
 fun ctx typ ->
  match typ with
  | T.Optional { inner; _ } -> Fmt.str "Option<%s>" (typ_text ctx inner)
  | T.Single_elem { elem; _ } -> typ_text ctx elem
  | T.Where { inner; _ } -> typ_text ctx inner
  | T.Enum { base; _ } -> typ_text ctx base
  | T.Map { kind = T.Bit; _ } -> "bool"
  | T.Map { inner; _ } -> typ_text ctx inner
  | T.Optional_or { inner; _ } -> typ_text ctx inner
  | T.Codec { codec_id; _ } ->
      Fmt.str "%s::%s" (sub_ref ctx codec_id)
        (record_type ctx.all (record_of_id ctx.all codec_id))
  | T.Byte_slice { size = T.Int n } -> Fmt.str "&'a [u8; %d]" n
  | T.Byte_slice _ -> "&'a [u8]"
  | T.Byte_array { size = T.Int n } -> Fmt.str "[u8; %d]" n
  | T.Byte_array _ -> "&'a [u8]"
  | T.All_bytes | T.All_zeros | T.Zeroterm | T.Zeroterm_at_most _
  | T.Byte_array_where _ ->
      "&'a [u8]"
  | T.Unit -> "()"
  | T.Bits { width; _ } -> bits_type width
  | T.Uint_var _ -> "u64"
  | T.Array { elem; _ } -> Fmt.str "Vec<%s>" (typ_text ctx elem)
  | T.Repeat { elem; _ } -> Fmt.str "Vec<%s>" (typ_text ctx elem)
  | typ -> (
      match leaf typ with
      | Some s -> store_type s
      | None -> fail_unsupported "its type, %a" T.pp_typ typ)

let name_in (r : V.record) label =
  match field_of r.struct_ label with Some (n, _) -> n | None -> ""

let label_of_presence (o : P.output) =
  let suffix = "_present" in
  let n = String.length o.name - String.length suffix in
  if n > 0 && String.ends_with ~suffix o.name then Some (String.sub o.name 0 n)
  else None

(* An accessor of [r] is named after its field, as the field of [r]'s record
   is: [ident n] for the field [n], [ident (n ^ "_present")] for its
   presence. *)
let acc (r : V.record) m =
  match m with
  | V.Scalar { field; _ } -> ident field.name
  | V.Bytes { label; _ } | V.Elements { label; _ } -> ident (name_in r label)
  | V.Sub { sub = { path = Some [ l ]; _ }; _ } -> ident (name_in r l)
  | V.Present { presence; _ } -> (
      match label_of_presence presence with
      | Some l -> ident (name_in r l ^ "_present")
      | None -> ident (member_name m))
  | V.Sub _ -> ident (member_name m)
  | V.Choice { switch = { path = Some [ l ]; _ }; _ } -> ident (name_in r l)
  | V.Choice _ -> ident (member_name m)
  | V.Result { field; _ } -> ident field.name

let member (r : V.record) p = List.find_opt p r.V.members

let scalar r l =
  member r (function V.Scalar { field; _ } -> field.label = l | _ -> false)

let bytes r l = member r (function V.Bytes b -> b.label = l | _ -> false)

let elements r l =
  member r (function V.Elements e -> e.label = l | _ -> false)

let sub r l =
  member r (function V.Sub { sub; _ } -> sub.path = Some [ l ] | _ -> false)

let present r l =
  member r (function
    | V.Present { presence; _ } -> label_of_presence presence = Some l
    | _ -> false)

(* The casetype or union of label [l]. *)
let choice r l =
  member r (function
    | V.Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some l
    | _ -> false)

(* The Rust module of a casetype or a union, and its variant of a case: the
   OCaml constructor in CamelCase. *)
let choice_module md = ident (String.lowercase_ascii md)

let variants (arms : (P.arm * V.body) list) =
  let camel c =
    let v =
      String.concat ""
        (List.map String.capitalize_ascii (String.split_on_char '_' c))
    in
    if v = "Self" then "Self_" else v
  in
  let rec go taken = function
    | [] -> []
    | ((a : P.arm), _) :: rest ->
        let rec unique v = if List.mem v taken then unique (v ^ "_") else v in
        let v = unique (camel a.ctor) in
        (a.presence.id, v) :: go (v :: taken) rest
  in
  go [] arms

let variant arms (a : P.arm) = List.assoc a.presence.id (variants arms)

(* A field read with one load from the view's array: at a constant offset
   inside the bytes a view of [r] holds. *)
let direct (r : V.record) (f : P.field) =
  match r.plan.P.nodes with
  | P.Prefix (fields, _) :: _ ->
      List.memq f fields && f.offset + width_bytes f.store <= r.fixed
  | _ -> false

(* Whether the views of a casetype or a union's cases borrow the buffer:
   those of the records and the bytes they hold. *)
let holds arms =
  List.exists
    (function _, (V.Held _ | V.Span_bytes _) -> true | _ -> false)
    arms

(* A field's value as an [i64], from the array [a] that holds its bytes. *)
let value_of a (f : P.field) =
  match f.store with Bytes _ -> "0i64" | s -> bits_at a 0 s

(* Binds [f] at [at] of [buf], read with [rd]: zeros past the end, which
   the bounds tested before it keep out. *)
let bind_rd b (f : P.field) ~at =
  match f.store with
  | Bytes _ -> ()
  | _ ->
      pr b "let %s: i64 = { let a = rd::<%d>(buf, %s); %s };" f.id
        (width_bytes f.store) at (value_of "a" f)

(* Binds each output the action [a] sets to its value where it ends. *)
let act_values b scope (a : P.act) =
  let sx = Walk.act_syntax scope in
  List.iter
    (fun v ->
      pr b "let %s: i64 = %s;" v
        (Wire_ocaml.Legacy_planner.act_value sx v a.body))
    a.sets

let path_push path name =
  if name = "" then path else Fmt.str "%s.push(%s)" path (rust_string name)

(* The failure of the check [k] of [f] at [at], as the codec answers it; the
   record's where clause names the record, [record] its start and path. *)
let fail_check c ~at ~field ~record (f : P.field) (k : P.check) =
  let at, field = match k.kind with Where -> record | _ -> (at, field) in
  let kind =
    match k.kind with
    | Where -> "Kind::ConstraintFailed { which: Predicate::Where, value: None }"
    | Constraint ->
        Fmt.str
          "Kind::ConstraintFailed { which: Predicate::Field, value: Some(%s) }"
          f.id
    | Enum valid when is_word f.store ->
        (* A value past the 63-bit int of the codec is out of range. *)
        Fmt.str
          "if (%s as u64) > 0x3fff_ffff_ffff_ffff { Kind::ValueOutOfRange { \
           value: %s } } else { Kind::InvalidEnum { value: %s, valid: &[%s] } \
           }"
          f.id f.id f.id
          (String.concat ", " (List.map int_lit valid))
    | Enum valid ->
        Fmt.str "Kind::InvalidEnum { value: %s, valid: &[%s] }" f.id
          (String.concat ", " (List.map int_lit valid))
    | Tag when is_word f.store ->
        (* A tag past the 63-bit int of the codec is reported as 0. *)
        Fmt.str
          "Kind::InvalidTag(if (%s as u64) > 0x3fff_ffff_ffff_ffff { 0 } else \
           { %s })"
          f.id f.id
    | Tag -> Fmt.str "Kind::InvalidTag(%s)" f.id
  in
  Fmt.str "if !(%s) { return Err(fail(%s, %s, %s)); }"
    (Walk.expr c.scope k.cond) at field kind
