open Wire.Private
open Layout
module T = Types
open Plan

(* {1 The records}

   Each record a scan reaches has a view: the root's, at the top of the
   scanner, and one module per codec a field holds, named after the codec
   and written once however many fields hold it. A record is planned on its
   own, each record a field of it holds kept as a span of a variable standing
   for its size ([Plan.apart]), so the plan of a record holds its own
   fields only. *)

type member =
  | Scalar of { name : string; field : field; presence : output option }
  | Sub of { name : string; sub : sub; presence : output option }
  | Bytes of {
      name : string;
      label : string;
      at : bytes_at;
      slice : bool;
      uint : T.endian option;
      presence : output option;
    }
  | Elements of {
      name : string;
      label : string;
      node : node;
      slice : bool;
      presence : output option;
    }
  | Choice of {
      name : string;
      module_name : string;
      switch : switch;
      arms : (arm * body) list;
    }
  | Result of { name : string; field : field }

and bytes_at = Fixed of field | Sized of node

(* The body of a case: a scalar, a record, a span of bytes, or nothing. *)
and body =
  | Value of field
  | Held of sub
  | Span_bytes of { at : bytes_at; slice : bool }
  | Nothing

type record = {
  id : int;
  codec_name : string;
  module_name : string option;
  struct_ : T.struct_;
  plan : Plan.t;
  subs : sub list;
  fixed : int;
  fixed_size : int option;
  members : member list;
}

type t = { root : record; records : record list; size : int option }

let pp_record ppf r =
  Fmt.pf ppf "%s%a" r.codec_name
    Fmt.(option (any " as " ++ string))
    r.module_name

let pp ppf t =
  Fmt.pf ppf "@[<v>%a@]" Fmt.(list ~sep:cut pp_record) (t.root :: t.records)

(* The values the module of every codec exports at its top level, and a
   view module in its own: an accessor of that name would be a second value
   of the module. *)
let root_names =
  [
    "check";
    "decode";
    "validate";
    "is_valid";
    "encode";
    "write";
    "fold";
    "end_at";
    "size";
    "min_size";
    "pp";
  ]

let sub_names = [ "end_at"; "size"; "pp" ]

(* The helpers the module binds at its top level, which an accessor of that
   name would shadow for the code after it. *)
let helper_names =
  [
    "cast";
    "codec_name";
    "no_error";
    "mask32";
    "uint32_eq";
    "sint32_eq";
    "of_view";
    "encode_at";
    "error_at";
    "first_error";
    "refuse";
    "refuse_if";
    "fail";
    "fail_unless";
    "eof_if";
    "short_input";
    "field_unless";
    "window_error";
    "window_ok";
    "slot_error";
    "frame_error";
    "refused";
    "nul_from";
    "non_zero_from";
  ]

(* The modules the walks define on OxCaml, and those of a fixed record's
   members. *)
let reserved_modules =
  [
    "U";
    "B";
    "L";
    "Int32_u";
    "Int64_u";
    "Value";
    "Get";
    "Valid";
    "View";
    "Field";
    "Global";
    "X4";
  ]

(* [CapturedIPv4] is [Captured_ipv4], [StackUDPHeader] [Stack_udp_header]: a
   word starts at a capital after a small letter or a digit, or at the last
   capital of a run followed by two small letters. A name that would start
   with [_] starts with [R_]. *)
let module_of_codec name =
  let n = String.length name in
  let is_upper c = c >= 'A' && c <= 'Z' and is_lower c = c >= 'a' && c <= 'z' in
  let is_digit c = c >= '0' && c <= '9' in
  let b = Buffer.create (n + 4) in
  String.iteri
    (fun i c ->
      if i > 0 && is_upper c then begin
        let prev = name.[i - 1] in
        let lowers_after =
          i + 2 < n && is_lower name.[i + 1] && is_lower name.[i + 2]
        in
        if is_lower prev || is_digit prev || (is_upper prev && lowers_after)
        then Buffer.add_char b '_'
      end;
      Buffer.add_char b c)
    name;
  let label = Names.ocaml_label (Buffer.contents b) in
  (* A module name starts with a letter. *)
  String.capitalize_ascii (if label.[0] = '_' then "r" ^ label else label)

let fixed_of (s : T.struct_) =
  match (Plan.of_struct s).nodes with Prefix (_, n) :: _ -> n | _ -> 0

(* The sub-record a node list is exactly, through a region. *)
let marker subs = function
  | [ Span (T.Ref (T.I, v)) ] | [ Region (_, _, [ Span (T.Ref (T.I, v)) ]) ] ->
      List.find_opt (fun (s : sub) -> s.var = v) subs
  | _ -> None

let path_name = function
  | Some (_ :: _ as p) -> Some (String.concat "_" p)
  | _ -> None

(* A reading of a field's type. *)
type 'b reading = { read : 'a. 'a T.typ -> 'b option }

(* Whether the named field of bytes [label] of [s] is a slice, rather than a
   string: the type of the field of that label, through an optional field or
   a sized region. *)
let rec bytes_slice : type a. a T.typ -> bool option = function
  | T.Byte_slice _ -> Some true
  | T.Byte_array _ -> Some false
  | T.All_bytes | T.All_zeros | T.Zeroterm | T.Zeroterm_at_most _ -> Some false
  | T.Byte_array_where _ -> Some false
  | T.Optional { inner; _ } -> bytes_slice inner
  | T.Single_elem { elem; _ } -> bytes_slice elem
  | T.Where { inner; _ } -> bytes_slice inner
  | _ -> None

(* The byte order of the named field [label] of [s] when it is a [uint_var]
   whose size the record gives: its bytes are read as an unsigned integer. *)
let rec bytes_uint : type a. a T.typ -> T.endian option = function
  | T.Uint_var { endian; _ } -> Some endian
  | T.Optional { inner; _ } -> bytes_uint inner
  | T.Single_elem { elem; _ } -> bytes_uint elem
  | T.Where { inner; _ } -> bytes_uint inner
  | _ -> None

let typ_of (s : T.struct_) label read =
  List.find_map
    (fun (T.Field f) ->
      match f.field_name with
      | Some n when Names.ocaml_label n = label -> read.read f.field_typ
      | _ -> None)
    s.fields

let slice_of (s : T.struct_) label = typ_of s label { read = bytes_slice }
let uint_of (s : T.struct_) label = typ_of s label { read = bytes_uint }

let bytes_member s label at =
  match (slice_of s label, uint_of s label) with
  | Some slice, _ ->
      Some
        (Bytes { name = label; label; at; slice; uint = None; presence = None })
  | None, (Some _ as uint) ->
      Some
        (Bytes { name = label; label; at; slice = false; uint; presence = None })
  | None, None -> None

(* Whether the elements of the array or the repeat [label] of [s] are
   slices of the buffer: its element's type, through an optional field. *)
let rec elems_slice : type a. a T.typ -> bool option = function
  | T.Array { elem; _ } -> Some (bytes_slice elem = Some true)
  | T.Repeat { elem; _ } -> Some (bytes_slice elem = Some true)
  | T.Optional { inner; _ } -> elems_slice inner
  | _ -> None

let elements_member s label node =
  let slice = typ_of s label { read = elems_slice } = Some true in
  Elements { name = label; label; node; slice; presence = None }

(* What the gate of the case [a] of [nodes] holds. *)
let case_nodes nodes (a : arm) =
  List.find_map
    (function
      | Gate (_, q, _, body) when q.id = a.presence.id -> Some body | _ -> None)
    nodes

(* The size of the bytes of the case [a] of [nodes], when its body is a span. *)
let case_span nodes (a : arm) =
  match (a.span, case_nodes nodes a) with
  | Some _, Some [ Span e ] -> Some e
  | Some _, Some [ Prefix ([ { store = Layout.Bytes n; _ } ], _) ] ->
      Some (T.Int n)
  | _ -> None

(* The body of the case [a] of [nodes], of the casetype or union [name]. *)
let case_body subs nodes ~name (a : arm) =
  let body = case_nodes nodes a in
  match (Option.map (marker subs) body, body, a.span) with
  | Some (Some sub), _, _ -> Held sub
  | _, Some [], _ -> Nothing
  | _, Some [ Prefix ([ f ], _) ], _ when Option.is_some f.output -> Value f
  | _, Some [ Prefix ([ ({ store = Layout.Bytes _; _ } as f) ], _) ], Some slice
    ->
      Span_bytes { at = Fixed f; slice }
  | _, Some [ (Span _ as node) ], Some slice ->
      Span_bytes { at = Sized node; slice }
  | _ ->
      fail_unsupported
        "field %s: a case whose body is not a scalar, a record, a span of \
         bytes or nothing"
        name

(* The member of the casetype or union [sw], at the gate of its first case,
   whose bodies are those of the gates of [nodes]. *)
let choice_member ~top ~bound subs nodes (sw : switch) =
  match path_name sw.path with
  | None -> []
  | Some name ->
      (* Its accessor reads the tag, and the fields that size a case's bytes,
         as the walk binds them at the top of the record. *)
      let sizes =
        List.concat_map
          (fun a ->
            Option.fold ~none:[] ~some:T.collect_refs (case_span nodes a))
          sw.arms
      in
      if
        (not top)
        || not
             (List.for_all
                (fun v -> List.mem v bound)
                (T.collect_refs sw.on @ sizes))
      then
        fail_unsupported
          "field %s: a casetype or a union inside an optional field or a sized \
           region, or whose tag one holds"
          name;
      [
        Choice
          {
            name;
            module_name = String.capitalize_ascii name;
            switch = sw;
            arms = List.map (fun a -> (a, case_body subs nodes ~name a)) sw.arms;
          };
      ]

(* The casetype or union of [switches] one of whose gates has presence
   [p]. *)
let switch_at switches (p : output) =
  List.find_opt
    (fun (sw : switch) ->
      List.exists (fun (a : arm) -> a.presence.id = p.id) sw.arms)
    switches

(* The member of the casetype or union of [plan] at the gate of its first
   case, of presence [p]; the gates of its other cases have none. *)
let switch_member ~top subs (plan : Plan.t) nodes (p : output) =
  let sw = Option.get (switch_at plan.switches p) in
  (* The fields the walk binds at the level of [nodes], and the input
     parameters, which the view holds. *)
  let fields = function Prefix (fields, _) -> fields | _ -> [] in
  let bound =
    List.map
      (fun (f : field) -> f.id)
      (plan.inputs @ List.concat_map fields nodes)
  in
  match sw.arms with
  | first :: _ when first.presence.id = p.id ->
      choice_member ~top ~bound subs nodes sw
  | _ -> []

(* The member [m] of the optional field of presence [p]: its accessor
   answers an option, as [View.get] does. *)
let optional p = function
  | Scalar s -> Scalar { s with presence = Some p }
  | Bytes b -> Bytes { b with presence = Some p }
  | Elements e -> Elements { e with presence = Some p }
  | Sub _ | Choice _ | Result _ ->
      fail_unsupported "an optional field inside another"

let rec members_of ?(top = true) s subs spans (plan : Plan.t) nodes =
  let members_of = members_of ~top:false s subs spans plan in
  List.concat_map
    (function
      | Prefix (fields, _) ->
          List.filter_map
            (fun (f : field) ->
              match (f.output, f.store) with
              | Some o, _ when o.name <> "" ->
                  Some (Scalar { name = o.name; field = f; presence = None })
              | None, Layout.Bytes _ when f.name <> "" && f.label <> "anon" ->
                  bytes_member s f.label (Fixed f)
              | _ -> None)
            fields
      | Elems _ as node when List.exists (fun (_, n) -> n == node) spans ->
          let path, _ = List.find (fun (_, n) -> n == node) spans in
          [ elements_member s (String.concat "_" path) node ]
      | (Span _ | Tail _) as span
        when List.exists (fun (_, n) -> n == span) spans -> (
          match List.find (fun (_, n) -> n == span) spans with
          | path, _ ->
              Option.to_list
                (bytes_member s (String.concat "_" path) (Sized span)))
      | Span (T.Ref (T.I, v)) -> (
          match List.find_opt (fun (s : sub) -> s.var = v) subs with
          | Some sub -> (
              match path_name sub.path with
              | Some name -> [ Sub { name; sub; presence = None } ]
              | None -> [])
          | None -> [])
      | Span _ | Test _ | Tail _ | Elems _ | Act _ -> []
      | Region (_, _, body) -> members_of body
      | Gate (_, p, _, _) when Option.is_some (switch_at plan.switches p) ->
          switch_member ~top subs plan nodes p
      | Gate (_, p, _, body) -> (
          match marker subs body with
          | Some sub -> (
              match path_name sub.path with
              | Some name -> [ Sub { name; sub; presence = Some p } ]
              | None -> [])
          | None ->
              let members = members_of body in
              if p.name = "" || defaulted body || chooses nodes p then members
              else List.map (optional p) members))
    nodes

let member_name = function
  | Scalar { name; _ }
  | Sub { name; _ }
  | Bytes { name; _ }
  | Elements { name; _ }
  | Choice { name; _ }
  | Result { name; _ } ->
      name

(* The accessor of the view of the record a field holds: [sub_x] for [x],
   which copies the record, as a setter is [set_x]. *)
let sub_name n = "sub_" ^ n

(* The name a field was given, from the OCaml label lowering names it by:
   [type_] is the field [type], escaped for OCaml. *)
let unlabel s =
  let n = String.length s in
  let stem = if n > 0 then String.sub s 0 (n - 1) else s in
  if
    n > 0
    && s.[n - 1] = '_'
    && Names.escapes (Names.ocaml_keywords @ Names.oxcaml_keywords) stem
  then stem
  else s

let rust_name s = Names.rust_ident (unlabel s)

(* Rust's accessors are methods, which no value shadows: the escape for a
   value of the OCaml module is undone, [size_] is [size], and [sub_size_]
   is [sub_size]. *)
let rec rust_member s =
  let n = String.length s in
  let reserved = helper_names @ root_names @ sub_names in
  let held () = String.sub s 4 (n - 4) in
  if
    n > 4
    && String.starts_with ~prefix:"sub_" s
    && rust_member (held ()) <> rust_name (held ())
  then "sub_" ^ rust_member (held ())
  else if
    n > 1 && s.[n - 1] = '_' && Names.escapes reserved (String.sub s 0 (n - 1))
  then rust_name (String.sub s 0 (n - 1))
  else rust_name s

(* An accessor takes its field's name, suffixed with ['_'] where that is a
   name the module defines, as a keyword is: [size] is [size_] and [size_]
   [size__], so no two fields take one name. *)
let escape reserved = function
  | Scalar s -> Scalar { s with name = Names.escape reserved s.name }
  | Sub s -> Sub { s with name = Names.escape reserved s.name }
  | Bytes b -> Bytes { b with name = Names.escape reserved b.name }
  | Elements e -> Elements { e with name = Names.escape reserved e.name }
  | Choice c -> Choice { c with name = Names.escape reserved c.name }
  | Result r -> Result { r with name = Names.escape reserved r.name }

let record_of ~pick ~reserved ~id ~codec_name ~module_name ~fixed_size s =
  let plan, subs, spans = apart s in
  let reserved =
    helper_names
    @ if module_name = None then reserved @ root_names else sub_names
  in
  let members =
    List.map (escape reserved)
      (members_of s subs spans plan plan.nodes
      @ List.map
          (fun (f : field) -> Result { name = f.label; field = f })
          plan.results)
  in
  (* The module of a casetype or a union takes a name no other module of the
     generated module takes. *)
  let members =
    List.map
      (function
        | Choice c -> Choice { c with module_name = pick c.module_name }
        | m -> m)
      members
  in
  (* A setter is named after its accessor, [set_x] for [x], and so is the
     view of a record a field holds, [sub_x]. *)
  let names = List.map member_name members in
  (match Names.clash (List.mapi (fun i n -> (i, n)) names) with
  | Some (_, _, n) ->
      fail_unsupported "a field and an output parameter both define %s" n
  | None -> ());
  List.iter
    (fun n ->
      if List.mem ("set_" ^ n) names then
        fail_unsupported "the fields %s and set_%s both define set_%s" n n n)
    names;
  List.iter
    (function
      | Sub { name = n; _ } when List.mem (sub_name n) names ->
          fail_unsupported "the fields %s and sub_%s both define sub_%s" n n n
      | _ -> ())
    members;
  {
    id;
    codec_name;
    module_name;
    struct_ = s;
    plan;
    subs;
    fixed = fixed_of s;
    fixed_size;
    members;
  }

(* The records under the root, each once, those a record holds before it,
   with a module name of its own. *)
let of_struct ~reserved (s : T.struct_) =
  let seen = Hashtbl.create 8 and names = Hashtbl.create 8 in
  List.iter (fun n -> Hashtbl.replace names n ()) reserved_modules;
  let pick base =
    let rec go i =
      let n = if i = 1 then base else Fmt.str "%s_%d" base i in
      if Hashtbl.mem names n then go (i + 1) else n
    in
    let n = go 1 in
    Hashtbl.replace names n ();
    n
  in
  let root =
    record_of ~pick ~reserved ~id:(-1) ~codec_name:s.name ~module_name:None
      ~fixed_size:None s
  in
  let order = ref [] in
  let rec visit (r : record) =
    List.iter
      (fun (sub : sub) ->
        if not (Hashtbl.mem seen sub.codec_id) then begin
          Hashtbl.replace seen sub.codec_id ();
          let name = pick (module_of_codec sub.codec_name) in
          let r =
            record_of ~pick ~reserved ~id:sub.codec_id
              ~codec_name:sub.codec_name ~module_name:(Some name)
              ~fixed_size:sub.fixed_size sub.codec
          in
          visit r;
          order := r :: !order
        end)
      r.subs
  in
  visit root;
  { root; records = List.rev !order; size = None }

let record_of_sub t (sub : sub) =
  List.find (fun r -> r.id = sub.codec_id) t.records

(* A field read with one load and no check: at a constant offset inside the
   bytes a view of [r] holds, and not chosen against its default by a
   condition, which its accessor reads too. *)
let direct (r : record) (f : field) =
  match r.plan.nodes with
  | Prefix (fields, _) :: _ ->
      Option.is_none f.chosen && List.memq f fields
      && f.offset + width_bytes f.store <= r.fixed
  | _ -> false

(* Whether the views of [r] hold where their window ends: [r] has a field
   that takes the rest of its window or ends at a zero byte, or holds a
   record whose views do. A view of any other record reads no byte its
   window decides. *)
let rec carries_stop t (r : record) =
  let rec tail = function
    | Tail _ -> true
    | Gate (_, _, _, body) | Region (_, _, body) -> List.exists tail body
    | Prefix _ | Span _ | Test _ | Elems _ | Act _ -> false
  in
  List.exists tail r.plan.nodes
  || List.exists (fun (s : sub) -> carries_stop t (record_of_sub t s)) r.subs

(* The variables the checks of [nodes] read: the constraints and enums of
   their fields, the sizes of their spans and regions, the conditions of
   their optional fields and their where clauses. *)
let rec read_by_checks nodes =
  let refs e = Sset.of_list (T.collect_refs e) in
  List.fold_left
    (fun acc -> function
      | Prefix (fields, _) ->
          List.fold_left
            (fun acc (f : field) ->
              List.fold_left
                (fun acc (c : check) -> Sset.union acc (refs c.cond))
                acc f.checks)
            acc fields
      | Span e -> Sset.union acc (refs e)
      | Test e -> Sset.union acc (refs e)
      | Tail _ -> acc
      | Elems e -> Sset.union acc (refs e.size)
      | Act a -> Sset.union acc (Sset.of_list (stmt_refs a.body))
      | Region (e, _, body) ->
          Sset.union (Sset.union acc (refs e)) (read_by_checks body)
      | Gate (c, _, _, body) ->
          Sset.union (Sset.union acc (refs c)) (read_by_checks body))
    Sset.empty nodes

(* The fields of [r] a setter writes: an integer or a bitfield at a constant
   offset inside the bytes a view of [r] holds, which no constraint, enum,
   size, presence or where clause reads, so that one store keeps the record
   one that passes its check. *)
let settable (r : record) =
  let read = read_by_checks r.plan.nodes in
  let free (f : field) =
    f.checks = [] && f.enum = None && f.map = None && f.default = None
    && not (Sset.mem f.id read)
  in
  List.filter_map
    (function
      | Scalar { name; field = f; _ } when direct r f && free f -> (
          match f.store with
          | Int _ | Bits _ | Num _ -> Some (name, f)
          | Bytes _ -> None)
      | _ -> None)
    r.members

let v ?(reserved = []) c =
  try
    {
      (of_struct ~reserved (Gen.to_struct c)) with
      size = Wire.Codec.fixed_size c;
    }
  with Unsupported why -> invalid_arg why
