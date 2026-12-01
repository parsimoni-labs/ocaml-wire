open Wire.Private
open Layout
module T = Types
open Planner
open Emitter

(* {1 The records}

   Each record a scan reaches has a view: the root's, at the top of the
   scanner, and one module per codec a field holds, named after the codec
   and written once however many fields hold it. A record is planned on its
   own, each record a field of it holds kept as a span of a variable standing
   for its size ([Planner.plan_apart]), so the plan of a record holds its own
   fields only. *)

type member =
  | Scalar of { name : string; field : field }
  | Present of { name : string; presence : output }
  | Sub of { name : string; sub : sub; presence : output option }
  | Bytes of {
      name : string;
      label : string;
      at : bytes_at;
      slice : bool;
      uint : T.endian option;
    }
  | Elements of { name : string; label : string; node : node; slice : bool }
  | Choice of {
      name : string;
      module_name : string;
      switch : switch;
      arms : (arm * body) list;
    }

and bytes_at = Fixed of field | Sized of node

(* The body of a case: a scalar, a record, or nothing. *)
and body = Value of field | Held of sub | Nothing

type record = {
  id : int;
  codec_name : string;
  module_name : string option;
  struct_ : T.struct_;
  plan : plan;
  subs : sub list;
  fixed : int;
  fixed_size : int option;
  members : member list;
}

type t = { root : record; records : record list; size : int option }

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
  match (plan_of s).nodes with Prefix (_, n) :: _ -> n | _ -> 0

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
      Some (Bytes { name = label; label; at; slice; uint = None })
  | None, (Some _ as uint) ->
      Some (Bytes { name = label; label; at; slice = false; uint })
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
  Elements { name = label; label; node; slice }

(* The member of the casetype or union [sw], at the gate of its first case,
   whose bodies are those of the gates of [nodes]. *)
let choice_member ~top ~bound subs nodes (sw : switch) =
  match path_name sw.path with
  | None -> []
  | Some name ->
      (* Its accessor reads the tag the walk binds at the top of the record. *)
      if
        (not top)
        || not (List.for_all (fun v -> List.mem v bound) (T.collect_refs sw.on))
      then
        fail_unsupported
          "field %s: a casetype or a union inside an optional field or a sized \
           region, or whose tag one holds"
          name;
      let body_of (a : arm) =
        let body =
          List.find_map
            (function
              | Gate (_, q, _, b) when q.id = a.presence.id -> Some b
              | _ -> None)
            nodes
        in
        match (Option.map (marker subs) body, body) with
        | Some (Some sub), _ -> Held sub
        | _, Some [] -> Nothing
        | _, Some [ Prefix ([ f ], _) ] when Option.is_some f.output -> Value f
        | _ ->
            fail_unsupported
              "field %s: a case whose body is not a scalar, a record or nothing"
              name
      in
      [
        Choice
          {
            name;
            module_name = String.capitalize_ascii name;
            switch = sw;
            arms = List.map (fun a -> (a, body_of a)) sw.arms;
          };
      ]

(* The casetype or union of [switches] one of whose gates has presence
   [p]. *)
let switch_at switches (p : output) =
  List.find_opt
    (fun (sw : switch) ->
      List.exists (fun (a : arm) -> a.presence.id = p.id) sw.arms)
    switches

(* The member of the casetype or union of [switches] at the gate of its
   first case, of presence [p]; the gates of its other cases have none. *)
let switch_member ~top subs switches nodes (p : output) =
  let sw = Option.get (switch_at switches p) in
  (* The fields the walk binds at the level of [nodes]. *)
  let bound =
    List.concat_map
      (function
        | Prefix (fields, _) -> List.map (fun (f : field) -> f.id) fields
        | _ -> [])
      nodes
  in
  match sw.arms with
  | first :: _ when first.presence.id = p.id ->
      choice_member ~top ~bound subs nodes sw
  | _ -> []

let rec members_of ?(top = true) s subs spans switches nodes =
  let members_of = members_of ~top:false s subs spans switches in
  List.concat_map
    (function
      | Prefix (fields, _) ->
          List.filter_map
            (fun (f : field) ->
              match (f.output, f.store) with
              | Some o, _ when o.name <> "" ->
                  Some (Scalar { name = o.name; field = f })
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
      | Span _ | Test _ | Tail _ | Elems _ -> []
      | Region (_, _, body) -> members_of body
      | Gate (_, p, _, _) when Option.is_some (switch_at switches p) ->
          switch_member ~top subs switches nodes p
      | Gate (_, p, _, body) -> (
          match marker subs body with
          | Some sub -> (
              match path_name sub.path with
              | Some name -> [ Sub { name; sub; presence = Some p } ]
              | None -> [])
          | None ->
              (if p.name = "" || defaulted body || chooses nodes p then []
               else [ Present { name = p.name; presence = p } ])
              @ members_of body))
    nodes

let member_name = function
  | Scalar { name; _ }
  | Present { name; _ }
  | Sub { name; _ }
  | Bytes { name; _ }
  | Elements { name; _ }
  | Choice { name; _ } ->
      name

(* An accessor takes its field's name, suffixed with ['_'] where that is a
   name the module defines, as a keyword is: [size] is [size_] and [size_]
   [size__], so no two fields take one name. *)
let escape reserved = function
  | Scalar s -> Scalar { s with name = Names.escape reserved s.name }
  | Present p -> Present { p with name = Names.escape reserved p.name }
  | Sub s -> Sub { s with name = Names.escape reserved s.name }
  | Bytes b -> Bytes { b with name = Names.escape reserved b.name }
  | Elements e -> Elements { e with name = Names.escape reserved e.name }
  | Choice c -> Choice { c with name = Names.escape reserved c.name }

let record_of ~pick ~reserved ~id ~codec_name ~module_name ~fixed_size s =
  let plan, subs, spans = plan_apart s in
  let reserved =
    helper_names
    @ if module_name = None then reserved @ root_names else sub_names
  in
  let members =
    List.map (escape reserved)
      (members_of s subs spans plan.switches plan.nodes)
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
  (* A setter is named after its accessor: [set_x] for [x]. *)
  let names = List.map member_name members in
  List.iter
    (fun n ->
      if List.mem ("set_" ^ n) names then
        fail_unsupported "the fields %s and set_%s both define set_%s" n n n)
    names;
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
let v ~reserved (s : T.struct_) =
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

let module_name t sub =
  match (record_of_sub t sub).module_name with
  | Some n -> n
  | None -> assert false

(* {1 Accessors}

   An accessor reads its field, or places its sub-record, from the view [v]:
   a field at a constant offset inside the bytes a view of the record is
   known to hold ([fixed]) is one load; anything else is placed again from
   the bytes that place it, read with a bound check against the buffer, as
   the check placed it, but with none of the record's checks: the bytes may
   have been written since. A presence or a tag is tested again for the same
   reason. A sub-record is placed, then its own fixed bytes are tested
   against the buffer's length: its view then reads them with no check. *)

type target =
  | Field of string
  | Gate of string
  | Case of string
  | Marker of string
  | Bytes_span of node
  | End

let rec contains target node =
  match (target, node) with
  | Field id, Prefix (fields, _) ->
      List.exists (fun (f : field) -> f.id = id) fields
  | Marker v, Span (T.Ref (T.I, x)) -> x = v
  | Bytes_span n, ((Span _ | Tail _ | Elems _) as m) -> n == m
  | (Gate id | Case id), Gate (_, p, _, _) when p.id = id -> true
  | _, (Gate (_, _, _, body) | Region (_, _, body)) ->
      List.exists (contains target) body
  | _ -> false

(* The conditions of the optional fields around [target], or of [target]
   itself, outermost first. *)
let rec chain target nodes =
  match List.find_opt (contains target) nodes with
  | Some (Gate (c, p, _, body)) -> (
      match target with
      | Gate id when p.id = id -> [ c ]
      | Case id when p.id = id -> []
      | _ -> c :: chain target body)
  | Some (Region (_, _, body)) -> chain target body
  | _ -> []

(* The condition that chooses the value of the field [target] between its
   bytes and its default. *)
let rec chosen_by target nodes =
  match target with
  | Field id ->
      List.concat_map
        (function
          | Prefix (fields, _) ->
              List.filter_map
                (fun (f : field) ->
                  match f.chosen with
                  | Some (c, _) when f.id = id -> Some c
                  | _ -> None)
                fields
          | Gate (_, _, _, body) | Region (_, _, body) -> chosen_by target body
          | Span _ | Test _ | Tail _ | Elems _ -> [])
        nodes
  | _ -> []

type pos = { var : string; at : int }

let ptext p = if p.at = 0 then p.var else Fmt.str "(%s + %d)" p.var p.at

exception Absent

type walk = {
  r : record;
  t : t;
  m : mode;
  target : target;
  out : Buffer.t;
  mutable n : int;
  needed : Sset.t;
  mutable used : Sset.t;
  mutable bound : Sset.t;
  mutable pending : bool T.expr list;
  mutable ranges : (int * int) Smap.t;
  mutable views : (string * int T.expr) list;
      (* A bitfield as an expression over its word. *)
  mutable words : (string * int) list; (* A bitfield word and its mask. *)
  mutable wide_words : int list;
      (* The 64-bit words bound at constant offsets from [v]. *)
  mutable known_at : (string * int) option;
      (* Bytes known to be in the buffer from a variable position. *)
  ends : (int, unit) Hashtbl.t;
  known : int;
  absent : string;
  mutable limit : string;
      (* Where the window of the position ends: the buffer's, or that of the
         region around it. *)
  mutable limit_from : (pos * int option) option;
      (* Where the window starts, when a region's, and its size when a
         constant. *)
  windowed : bool;
      (* Whether the walk finds where each region it enters ends, which only
         a field that takes the rest of its window, or the caller, reads. *)
}

let fresh w s =
  w.n <- w.n + 1;
  Fmt.str "%s%d" s w.n

(* Positions are [int]s; values are held as the mode holds them, [int64_u]
   on OxCaml, where a load takes its position as one. *)
let origin w x = if w.m.num = Unboxed then Fmt.str "(U.of_int %s)" x else x
let to_int w v = if w.m.num = Unboxed then Fmt.str "(U.to_int %s)" v else v
let emit w fmt = Fmt.kstr (fun s -> Buffer.add_string w.out s) fmt
let refs e = Sset.of_list (T.collect_refs e)

let text w e =
  w.used <- Sset.union w.used (refs e);
  expr_text w.m ~ranges:w.ranges e

(* A condition, its bitfields read through their words, so that tests of
   bits of one word are one test of a mask, as the check makes them. *)
let cond_text w facts c =
  w.used <- Sset.union w.used (refs c);
  let c = T.subst_expr w.views c in
  expr_text w.m ~ranges:w.ranges
    (simplify facts (Bit_tests.bit_predicate w.words c))

(* Bytes known to be in the buffer from [p]'s variable, and from [p]. *)
let known_from w var =
  if var = "v" then w.known
  else match w.known_at with Some (x, n) when x = var -> n | _ -> 0

let known w p = known_from w p.var - p.at
let fixed_of_sub t sub = (record_of_sub t sub).fixed
let sub_of w v = List.find_opt (fun (s : sub) -> s.var = v) w.r.subs

(* Tests each pending condition whose variables are bound: the target is
   absent where one fails. *)
let flush w facts =
  let ready, later =
    List.partition (fun c -> Sset.subset (refs c) w.bound) w.pending
  in
  w.pending <- later;
  List.fold_left
    (fun facts c ->
      match simplify facts c with
      | T.Bool true -> facts
      | T.Bool false -> raise Absent
      | c' ->
          emit w "if not %s then %s else\n" (cond_text w facts c') w.absent;
          assume (assume facts c true) c' true)
    facts ready

(* The fields of a prefix a later test reads and that are not bound yet. *)
let todo w fields =
  List.filter
    (fun (f : field) -> Sset.mem f.id w.needed && not (Sset.mem f.id w.bound))
    fields

let extent_of fields =
  List.fold_left
    (fun a (f : field) -> max a (f.offset + width_bytes f.store))
    0 fields

(* The bytes from [o] a read of [need] bytes at [p] may load from, and the
   first of them: those known to be there, or else the [need] bytes, tested
   against the buffer here. *)
let room w ~bad p need =
  let kb = known_from w p.var in
  if need <= kb - p.at then (kb, 0)
  else begin
    emit w "if %s > len - %d then %s else\n" (ptext p) need
      (bad ~at:(ptext p) ~need:(string_of_int need));
    (p.at + need, p.at)
  end

(* The 64-bit words at constant offsets from [v] worth loading once for
   [fields] at [p], bound. *)
let wide_words w p ~size fields =
  if p.var <> "v" then []
  else
    let shifted =
      List.map (fun (f : field) -> { f with offset = p.at + f.offset }) fields
    in
    let ws = Wide_loads.words ~unboxed:(w.m.num = Unboxed) ~size shifted in
    List.iter
      (fun a ->
        if not (List.mem a w.wide_words) then begin
          emit w "let w%d = %s in\n" a
            (load w.m ~o:(origin w "v") ~k:a ~bytes:8 ~endian:T.Big);
          w.wide_words <- a :: w.wide_words
        end)
      ws;
    ws

(* Binds the fields of a prefix at [p] a later test reads: a bitfield
   through its word, bound once, and fields that share a 64-bit word at a
   constant offset through it. *)
let bind_prefix w ~bad fields p =
  match todo w fields with
  | [] -> ()
  | todo ->
      let size, lo = room w ~bad p (extent_of todo) in
      let ws = wide_words w p ~size todo in
      let bitwords = Hashtbl.create 4 in
      List.iter
        (fun (f : field) ->
          let value =
            match f.store with
            | Bits { base; shift; width } ->
                let word =
                  match Hashtbl.find_opt bitwords (f.offset, base) with
                  | Some word -> word
                  | None ->
                      let word = fresh w "bw" in
                      let bytes = Bitfield.byte_size base in
                      emit w "let %s = %s in\n" word
                        (unsigned w.m ~size ~lo ~o:(origin w p.var) ~words:ws
                           ~k:(p.at + f.offset) ~bytes ~endian:(bit_endian base)
                           ());
                      Hashtbl.replace bitwords (f.offset, base) word;
                      if 8 * bytes < Sys.int_size then begin
                        let mask = (1 lsl (8 * bytes)) - 1 in
                        w.ranges <- Smap.add word (0, mask) w.ranges;
                        w.words <- (word, mask) :: w.words
                      end;
                      word
                in
                if 8 * Bitfield.byte_size base < Sys.int_size then
                  w.views <-
                    ( f.id,
                      T.Land
                        ( T.Lsr (T.Ref (T.I, word), T.Int shift),
                          T.Int ((1 lsl width) - 1) ) )
                    :: w.views;
                value w.m ~bitword:word ~o:(origin w p.var) ~words:ws ~k:p.at f
            | _ -> value w.m ~size ~lo ~o:(origin w p.var) ~words:ws ~k:p.at f
          in
          emit w "let %s = %s in\n" f.id value;
          w.bound <- Sset.add f.id w.bound)
        todo

let at_var x = { var = x; at = 0 }

(* The bytes the first read at the position after [nodes] starts needs
   there, when that read tests its bound at that very position: one test
   then covers the span before it and the read. *)
let rec next_need w ~top facts nodes =
  match nodes with
  | Test _ :: rest -> next_need w ~top facts rest
  | node :: _ when contains w.target node -> target_need w facts node
  | Gate (c, _, _, _) :: rest when simplify facts c = T.Bool false ->
      next_need w ~top facts rest
  | Prefix (fields, _) :: _ when top -> (
      match todo w fields with [] -> None | todo -> Some (extent_of todo))
  | _ -> None

and target_need w facts = function
  | Gate (_, p, _, body) -> (
      match w.target with
      | (Gate id | Case id) when p.id = id -> None
      | _ -> next_need w ~top:false facts body)
  | Region (_, _, body) -> next_need w ~top:false facts body
  | Span (T.Ref (T.I, v)) -> Option.map (fixed_of_sub w.t) (sub_of w v)
  | Prefix (fields, _) -> (
      match w.target with
      | Field id -> (
          match List.find_opt (fun (f : field) -> f.id = id) fields with
          | Some f when not (Sset.mem f.id w.bound) ->
              Some (f.offset + width_bytes f.store)
          | _ -> None)
      | _ -> None)
  | _ -> None

(* [p] after [size] bytes, checked not negative unless its range proves it,
   as the check refuses a negative size, and to leave the [ahead] bytes a
   read needs right after it in the buffer. *)
let skip w ~bad ~ahead (size : int T.expr) p =
  match size with
  | T.Int k when k >= 0 -> { p with at = extent p.at k }
  | _ ->
      let s = fresh w "s" in
      let n = Option.value ~default:0 ahead in
      let room =
        if n = 0 then Fmt.str "(len - %s)" (ptext p)
        else Fmt.str "(len - %s - %d)" (ptext p) n
      in
      let fail = bad ~at:(ptext p) ~need:s in
      if past_native w.ranges size then begin
        w.used <- Sset.union w.used (refs size);
        emit w "let %s = %s in\n" s (wide_text w.m ~ranges:w.ranges size);
        emit w
          "if %s < 0 || Int64.unsigned_compare %s (Int64.of_int %s) > 0 then \
           %s else\n"
          room s room fail;
        emit w "let %s = Int64.to_int %s in\n" s s
      end
      else begin
        let lo, _ = range w.ranges size in
        emit w "let %s = %s in\n" s (to_int w (text w size));
        emit w "if %s%s > %s then %s else\n"
          (if lo >= 0 then "" else s ^ " < 0 || ")
          s room fail
      end;
      let x = fresh w "p" in
      emit w "let %s = %s + %s in\n" x (ptext p) s;
      if n > 0 then w.known_at <- Some (x, n);
      at_var x

(* [p] after the sub-record [sub] there: its size, or where its walk ends. *)
let sub_end w ~bad (sub : sub) p =
  match sub.fixed_size with
  | Some n -> { p with at = extent p.at n }
  | None ->
      Hashtbl.replace w.ends sub.codec_id ();
      let x = fresh w "p" in
      emit w "let %s = %s.end_at buf %s %s in\n" x (module_name w.t sub) w.limit
        (ptext p);
      emit w "if %s < 0 then %s else\n" x (bad ~at:(ptext p) ~need:"0");
      at_var x

(* Whether [nodes] hold a field that takes the rest of its window. *)
let rec holds_tail nodes =
  List.exists
    (function
      | Tail _ -> true
      | Gate (_, _, _, body) | Region (_, _, body) -> holds_tail body
      | Prefix _ | Span _ | Test _ | Elems _ -> false)
    nodes

(* Where the region of [size] bytes at [p] ends, tested to lie in the
   buffer: a field that takes the rest of that window reads up to there. *)
let window_end w ~bad (size : int T.expr) p =
  match size with
  | T.Int k when k >= 0 ->
      if k > known w p then
        emit w "if %s > len - %d then %s else\n" (ptext p) k
          (bad ~at:(ptext p) ~need:(string_of_int k));
      { p with at = extent p.at k }
  | _ -> skip w ~bad ~ahead:None size p

(* Tests that [p] is no further than the end of its window, unless known:
   the bytes from [p] to that end are then in the buffer. *)
let within w ~bad p =
  let in_buffer =
    (p.var = "v" && p.at <= w.known)
    ||
    match w.known_at with
    | Some (x, n) -> x = p.var && p.at <= n
    | None -> false
  in
  let known =
    (w.limit = "len" && in_buffer)
    || match w.limit_from with Some (q, _) -> q = p | None -> false
  in
  if not known then
    emit w "if %s > %s then %s else\n" (ptext p) w.limit
      (bad ~at:(ptext p) ~need:"0")

(* The bytes [p] has left in its window. *)
let rest w p =
  match w.limit_from with
  | Some (q, Some k) when q = p -> string_of_int k
  | _ -> Fmt.str "(%s - %s)" w.limit (ptext p)

(* [p] after a field there that takes the rest of its window, which starts
   no further than the window's end: that end, or the byte after the first
   that is zero, found again. *)
let past_tail w ~bad kind p =
  within w ~bad p;
  match kind with
  | All | Zeros | Each _ -> at_var w.limit
  | Nul ->
      let n = fresh w "s" in
      emit w "let %s = %s.nul_end buf %s %s in\n" n w.m.src.u (ptext p)
        (rest w p);
      emit w "if %s < 0 then %s else\n" n (bad ~at:(ptext p) ~need:"1");
      let x = fresh w "p" in
      emit w "let %s = %s + %s in\n" x (ptext p) n;
      at_var x

let rec advance w ~top ~bad facts nodes p =
  match nodes with
  | [] -> (facts, p)
  | node :: rest ->
      let facts, p = step w ~top ~bad ~rest facts node p in
      advance w ~top ~bad facts rest p

and step w ~top ~bad ~rest facts node p =
  match node with
  | Prefix (fields, n) ->
      let facts =
        if top then begin
          bind_prefix w ~bad fields p;
          flush w facts
        end
        else facts
      in
      (facts, { p with at = extent p.at n })
  | Test _ -> (facts, p)
  | Tail (kind, _) -> (facts, past_tail w ~bad kind p)
  | Span (T.Ref (T.I, v)) when Option.is_some (sub_of w v) ->
      (facts, sub_end w ~bad (Option.get (sub_of w v)) p)
  | Span size | Region (size, _, _) | Elems { size; _ } ->
      (facts, skip w ~bad ~ahead:(next_need w ~top facts rest) size p)
  | Gate (c, _, _, body) -> (
      match simplify facts c with
      | T.Bool false -> (facts, p)
      | T.Bool true -> (facts, snd (advance w ~top:false ~bad facts body p))
      | c' ->
          let x = fresh w "p" in
          emit w "let %s =\nif %s then (\n" x (cond_text w facts c');
          let failed = ref false in
          let inner ~at:_ ~need:_ =
            failed := true;
            "-1"
          in
          let _, q =
            advance w ~top:false ~bad:inner (assume facts c' true) body p
          in
          emit w "%s) else %s in\n" (ptext q) (ptext p);
          (* Only a failure inside the gate answers a negative position. *)
          if !failed then
            emit w "if %s < 0 then %s else\n" x (bad ~at:(ptext p) ~need:"0");
          (facts, at_var x))

(* Writes the walk to the target and what [finish] makes of the position of
   the node that holds it. A presence is known once the conditions around it
   are tested. *)
let locate w ~bad ~finish =
  let presence = match w.target with Gate _ -> true | _ -> false in
  let rec inner facts nodes p =
    match nodes with
    | [] -> finish facts p
    | node :: _ when contains w.target node -> descend facts node p
    | node :: rest ->
        let facts, p = step w ~top:false ~bad ~rest facts node p in
        inner facts rest p
  and descend facts node p =
    match node with
    | Gate (_, q, _, _) when w.target = Case q.id -> finish facts p
    | Gate (c, _, _, body) ->
        let facts =
          match simplify facts c with
          | T.Bool true -> facts
          | T.Bool false -> raise Absent
          | c' ->
              emit w "if not %s then %s else\n" (cond_text w facts c') w.absent;
              assume facts c' true
        in
        if presence && w.pending = [] then finish facts p
        else inner facts body p
    | Region (size, _, body) ->
        if w.windowed || holds_tail body then begin
          let stop = window_end w ~bad size p in
          w.limit <- ptext stop;
          w.limit_from <-
            Some (p, match size with T.Int k when k >= 0 -> Some k | _ -> None)
        end;
        inner facts body p
    | Prefix (fields, _) when w.pending <> [] ->
        (* The condition that chooses a field's value can read a field of
           the field's own prefix, which no step before it binds. *)
        bind_prefix w ~bad fields p;
        finish (flush w facts) p
    | _ -> finish facts p
  in
  let rec top facts nodes p =
    match nodes with
    | _ when presence && w.pending = [] -> finish facts p
    | [] -> finish facts p
    | node :: _ when contains w.target node -> descend facts node p
    | node :: rest ->
        let facts, p = step w ~top:true ~bad ~rest facts node p in
        top facts rest p
  in
  top (flush w no_facts) w.r.plan.nodes { var = "v"; at = 0 }

(* The body of an accessor of [r], from the view [v] in [buf] of [len]
   bytes. *)
let body ?(windowed = false) ~t ~m ~known ~absent ~bad ~target ~finish r =
  let all =
    Sset.of_list
      (List.concat_map
         (function
           | Prefix (fields, _) -> List.map (fun (f : field) -> f.id) fields
           | _ -> [])
         r.plan.nodes)
  in
  let run needed =
    let w =
      {
        r;
        t;
        m;
        target;
        out = Buffer.create 256;
        n = 0;
        needed;
        used = Sset.empty;
        bound = Sset.empty;
        pending = chain target r.plan.nodes @ chosen_by target r.plan.nodes;
        ranges = r.plan.ranges;
        views = [];
        words = [];
        wide_words = [];
        known_at = None;
        ends = Hashtbl.create 4;
        known;
        absent;
        limit = "len";
        limit_from = None;
        windowed;
      }
    in
    (match locate w ~bad ~finish:(finish w) with
    | () -> ()
    | exception Absent ->
        Buffer.clear w.out;
        emit w "%s\n" absent);
    w
  in
  let first = run all in
  let w = run first.used in
  (Buffer.contents w.out, w.ends)

(* {1 Writing the module} *)

(* The value an accessor returns, read as an [int]: on OxCaml from a buffer
   the caller may hold [local], each load given its distance as a constant.
   flambda2 keeps it untagged where the caller computes on it, where an
   [int64_u] converted to [int] costs a sign extension of each operand. *)
let result_mode target =
  {
    num = Tagged;
    src = (match target with `OxCaml -> local_bytes_src | `OCaml -> bytes_src);
    ox = target = `OxCaml;
    raw32 = false;
    ranged = false;
    live = Sset.empty;
    exported = Sset.empty;
    slots = Sset.empty;
    ahead = Sset.empty;
    fail = (fun _ -> "");
    decide = ignore;
    note = ignore;
  }

(* On OxCaml an accessor holds the values its tests read as the check does,
   as [int64_u], read through the scanner's [L], [B] and [U]; elsewhere as
   [int]s. *)
let mode target =
  let num, src =
    match target with
    | `OxCaml -> (Unboxed, { local_bytes_src with u = "L"; checked = "L" })
    | `OCaml -> (Tagged, bytes_src)
  in
  {
    num;
    src;
    ox = false;
    raw32 = false;
    ranged = false;
    live = Sset.empty;
    exported = Sset.empty;
    slots = Sset.empty;
    ahead = Sset.empty;
    fail = (fun _ -> "");
    decide = ignore;
    note = ignore;
  }

(* What an accessor answers where the bytes written after the check move its
   field out of the buffer: the field's value when it is absent, [absent]. A
   view never raises, as [View.enter] refuses a record those bytes move
   out of the buffer rather than raise. *)
let absent_where absent ~at:_ ~need:_ = absent

(* A field read with one load and no check: at a constant offset inside the
   bytes a view of [r] holds. *)
let direct (r : record) (f : field) =
  match r.plan.nodes with
  | Prefix (fields, _) :: _ ->
      List.memq f fields && f.offset + width_bytes f.store <= r.fixed
  | _ -> false

(* Whether the views of [r] hold where their window ends: [r] has a field
   that takes the rest of its window or ends at a zero byte, or holds a
   record whose views do. A view of any other record reads no byte its
   window decides. *)
let rec carries_stop t (r : record) =
  let rec tail = function
    | Tail _ -> true
    | Gate (_, _, _, body) | Region (_, _, body) -> List.exists tail body
    | Prefix _ | Span _ | Test _ | Elems _ -> false
  in
  List.exists tail r.plan.nodes
  || List.exists (fun (s : sub) -> carries_stop t (record_of_sub t s)) r.subs

(* The type of the views of a record: its buffer and its offset there, and,
   with [stop], the end of its window. On OxCaml a view may be [local], its
   buffer global. *)
let view_type ~stop target =
  Fmt.str "type t = { buf : bytes%s; off : int%s }\n\n"
    (if target = `OxCaml then " @@ global" else "")
    (if stop then "; stop : int" else "")

let view_param target = if target = `OxCaml then "t @ local" else "t"

(* The function [name] of the view [v], its buffer [buf] of length [len] and
   its offset [v], returning [ret], whose body is [code]; a view the body
   does not read is written [_v]. With [zero_alloc], on OxCaml, the compiler
   checks that it allocates nothing. With [stop], the view holds the end of
   its window, no further than the buffer's, and [len] is that end: the
   function reads no byte past it. *)
let pp_function ?(zero_alloc = false) ?(stop = false) ppf ~target ~name ~ret
    code =
  let head =
    if stop then
      [ "let buf = v.buf in"; "let len = v.stop in"; "let v = v.off in" ]
    else
      [
        "let buf = v.buf in";
        "let v = v.off in";
        "let len = Bytes.length buf in";
      ]
  in
  let lines =
    head @ String.split_on_char '\n' code
    |> List.filter (fun l -> l <> "")
    |> Lines.prune
  in
  let param = if List.exists (Lines.reads "v") lines then "v" else "_v" in
  Fmt.pf ppf "let[@inline always]%s %s (%s : %s)%s =\n%s\n\n"
    (if zero_alloc && target = `OxCaml then "[@zero_alloc]" else "")
    name param (view_param target) ret (String.concat "\n" lines)

(* A presence whose last test is its answer answers that test. *)
let last_test code =
  match List.rev (String.split_on_char '\n' code) with
  | "true" :: test :: before
    when String.starts_with ~prefix:"if not " test
         && String.ends_with ~suffix:" then false else" test ->
      let c =
        String.sub test 7
          (String.length test - 7 - String.length " then false else")
      in
      String.concat "\n" (List.rev (c :: before))
  | _ -> code

(* An unsigned big-endian 32-bit field at [at] is the top half of the 64-bit
   word that starts on it, or else the bottom half of the one that ends on
   it, when that word is known to be there: one load, a shift or a mask,
   where a 32-bit load is sign-extended and then masked. The word is the one
   a test of the accessor may have loaded at that offset, of the same type
   on either target. *)
let result_words w m (f : field) ~at ~size ~lo p =
  let word a =
    if not (List.mem a w.wide_words) then
      emit w "let w%d = %s in\n" a (load m ~o:"v" ~k:a ~bytes:8 ~endian:T.Big);
    [ a ]
  in
  match f.store with
  | Int { width = 32; signed = false; endian = T.Big } when p.var = "v" ->
      if at + 8 <= size && lo <= at then word at
      else if at + 4 <= size && lo <= at - 4 then word (at - 4)
      else []
  | _ -> []

(* The type of a field's value, as the codec decodes it, and the proof that
   its values are [int]s: [Wire_runtime.UInt16.t] for a 16-bit integer, [int]
   for a bitfield. A 32-bit integer is an [int] where the module loads, which
   it refuses where ints have 32 bits or fewer; the header binds the proof.
   A narrower integer is typed by its carrier's [unsafe_of_int], a primitive,
   which OCaml without flambda compiles to nothing where a call to [cast]
   would leave a binding that tags the value. *)
let carrier (f : field) =
  match f.store with
  | Int { width = (8 | 16) as w; signed; _ } ->
      let m = Fmt.str "Wire_runtime.%sInt%d" (if signed then "S" else "U") w in
      Some (m, m ^ ".int_eq")
  | Int { width = 32; signed; _ } ->
      Some
        ( (if signed then "Wire_runtime.SInt32" else "Wire_runtime.UInt32"),
          if signed then "sint32_eq" else "uint32_eq" )
  | Int _ | Bits _ | Bytes _ | Num _ -> None

let carrier_type f =
  match (f.store, carrier f) with
  | _ when f.bit -> "bool"
  | Num { kind; _ }, _ -> kind_type kind
  | _, Some (m, _) -> m ^ ".t"
  | _, None -> "int"

(* A float, and an integer of 64 bits, is boxed where an accessor returns
   it. *)
let boxed (f : field) =
  match f.store with Num { kind; _ } -> kind <> Uint && not f.bit | _ -> false

(* The plain value of a field that is absent. *)
let zero (f : field) = if is_word f.store then "0L" else "0"

(* [x] in the carrier of [f]: the same [int], typed; for a field of 64 bits,
   the [int64] of its word. *)
let typed f x =
  match (carrier f, f.store) with
  | _ when f.bit -> bit_of_plain ~word:(is_word f.store) x
  | _, Num { kind; bytes; _ } -> typed_num kind ~bytes x
  | Some (_, eq), Int { width = 32; _ } -> Fmt.str "(cast %s %s)" eq x
  | Some (m, _), _ -> Fmt.str "(%s.unsafe_of_int %s)" m x
  | None, _ -> x

(* The value of a field that is absent, in its carrier. *)
let typed_zero f =
  match f.default with
  | Some d when f.bit -> string_of_bool (not (Int64.equal d 0L))
  | Some d when is_word f.store -> typed f (Fmt.str "(%LdL)" d)
  | Some d -> typed f (int_lit (Int64.to_int d))
  | None -> if f.bit then "false" else typed f (zero f)

(* The bytes of a field that takes the rest of its window from [p], as the
   codec reads them again, [absent] where one that must be zero is not, where
   none is, or where one breaks the condition on each. *)
let tail_bytes w ~u ~absent ~make kind p =
  match kind with
  | All -> emit w "%s" (make (ptext p) (rest w p))
  | Zeros ->
      emit w "if not (%s.zeros buf %s %s) then %s else\n" u (ptext p) (rest w p)
        absent;
      emit w "%s" (make (ptext p) (rest w p))
  | Nul ->
      let n = fresh w "s" in
      emit w "let %s = %s.nul_end buf %s %s in\n" n u (ptext p) (rest w p);
      emit w "if %s < 0 then %s else\n" n absent;
      emit w "%s" (make (ptext p) (Fmt.str "(%s - 1)" n))
  | Each (byte, cond) ->
      let bind x = if w.m.num = Unboxed then Fmt.str "(U.of_int %s)" x else x in
      let n = fresh w "s" in
      emit w "let %s = %s in\n" n (rest w p);
      emit w "if not %s then %s else\n"
        (each_byte ~u ~loop:(fresh w "each") ~byte ~bind ~cond:(text w cond)
           ~first:(ptext p) n)
        absent;
      emit w "%s" (make (ptext p) n)

(* The accessor of a field of bytes: a slice of the buffer, which keeps the
   buffer and so takes it global, or a copy, read as the mode reads a
   buffer. *)
let bytes_accessor ppf ~target ~stop ~run ~name ~at ~slice ~uint =
  let make pos n =
    match uint with
    | Some endian ->
        Fmt.str "Wire_runtime.UInt63.%s buf %s ~size:%s" (endian_suffix endian)
          pos n
    | None when slice ->
        Fmt.str "Bytesrw.Bytes.Slice.make_or_eod buf ~first:%s ~length:%s" pos n
    | None -> Fmt.str "%s.sub_string buf %s %s" (mode target).src.checked pos n
  in
  let absent =
    match uint with
    | Some _ -> "(Wire_runtime.UInt63.of_int 0)"
    | None -> if slice then "Bytesrw.Bytes.Slice.eod" else "\"\""
  in
  let bad = absent_where absent in
  (match at with
    | Fixed f ->
        let n = width_bytes f.store in
        run ~absent ~bad ~target:(Field f.id) ~finish:(fun w _ p ->
            ignore (room w ~bad p (f.offset + n));
            emit w "%s"
              (make (ptext { p with at = p.at + f.offset }) (string_of_int n)))
    | Sized (Tail (kind, _) as node) ->
        (* The bytes its window has left, as the codec reads them again: none
           where one that must be zero is not, or where none is. *)
        let u = (mode target).src.u in
        run ~absent ~bad ~target:(Bytes_span node) ~finish:(fun w _ p ->
            within w ~bad p;
            tail_bytes w ~u ~absent ~make kind p)
    | Sized node ->
        let size = match node with Span e -> e | _ -> assert false in
        run ~absent ~bad ~target:(Bytes_span node) ~finish:(fun w _ p ->
            match size with
            | T.Int k when k >= 0 ->
                emit w "if %s > len - %d then %s else\n" (ptext p) k
                  (bad ~at:(ptext p) ~need:(string_of_int k));
                emit w "%s" (make (ptext p) (string_of_int k))
            | _ ->
                let q = skip w ~bad ~ahead:None size p in
                emit w "%s"
                  (make (ptext p) (Fmt.str "(%s - %s)" (ptext q) (ptext p)))))
  |> pp_function ~stop ppf ~target ~name
       ~ret:
         (if Option.is_some uint then " : Wire_runtime.UInt63.t"
          else if slice then " : Bytesrw.Bytes.Slice.t"
          else " : string")

(* The value of the field [f] at [at] from [p], typed, read by the mode [m]:
   a 32-bit float is the float of the 32 bits loaded, with no [int] between. *)
let loaded m (f : field) ~size ~lo ~words ~at p =
  match f.store with
  | Num { kind = Float; bytes = 4; endian } ->
      let bits = load m ~o:p.var ~k:at ~bytes:4 ~endian in
      Fmt.str "(Wire_runtime.Float32.of_bits %s)"
        (if m.src.unboxed then Fmt.str "(Int32_u.to_int32 %s)" bits else bits)
  | _ ->
      let v = value m ~size ~lo ~o:p.var ~words ~k:p.at f in
      typed f (if is_word f.store then word64 ~src:m.src v else v)

(* The body of the accessor of a field that holds the record [sub], and
   the type it returns. *)
let sub_accessor ~t ~run_in sub =
  let sub_fixed = fixed_of_sub t sub in
  let m = module_name t sub in
  (* The view of a record that holds the end of its window ends where
     the region around it does, or else where this one does; its frame
     lies before that end. *)
  let held = carries_stop t (record_of_sub t sub) in
  let view w p =
    Fmt.str "Some { %s.buf = buf; off = %s%s }" m (ptext p)
      (if held then "; stop = " ^ w.limit else "")
  in
  run_in ~windowed:held ~absent:"None"
    ~bad:(fun ~at:_ ~need:_ -> "None")
    ~target:(Marker sub.var)
    ~finish:(fun w _ p ->
      if w.limit = "len" && sub_fixed <= known w p then emit w "%s" (view w p)
      else
        emit w "if %s > %s - %d then None else %s" (ptext p) w.limit sub_fixed
          (view w p))
  |> fun code -> (code, Fmt.str " : %s.t option" m)

(* The value of an element of [e] at [at], and its type: the field of a
   scalar element, read by the mode [m] from the [stride] bytes there; a
   slice of them or their copy; the view of a record. *)
let element ~target ~t ~slice (e : elems) at =
  let m = result_mode target in
  match (e.elem, e.body) with
  | Some sub, _ ->
      let md = module_name t sub in
      (Fmt.str "{ %s.buf = buf; off = %s }" md at, md ^ ".t")
  | None, Prefix ([ ({ store = Layout.Bytes n; _ } : field) ], _) :: _ ->
      if slice then
        ( Fmt.str "Bytesrw.Bytes.Slice.make_or_eod buf ~first:%s ~length:%d" at n,
          "Bytesrw.Bytes.Slice.t" )
      else (Fmt.str "%s.sub_string buf %s %d" m.src.checked at n, "string")
  | None, Prefix ([ f ], _) :: _ ->
      ( loaded m f ~size:e.stride ~lo:0 ~words:[] ~at:f.offset
          { var = at; at = 0 },
        carrier_type f )
  | None, _ -> fail_unsupported "an element of more than one field"

(* The accessor of an array or a repeat: the list of its elements, as
   [View.get] answers it, built from the last element down to the first by a
   loop that closes over nothing. Its bytes are found again, a size not
   negative and an end in the buffer, so the bytes written after the check
   read as some elements of the buffer, never past it. *)
let elements_accessor ppf ~target ~t ~stop ~run ~name ~slice node =
  let e = match node with Elems e -> e | _ -> assert false in
  let value, ty = element ~target ~t ~slice e "at" in
  let bad = absent_where "[]" in
  run ~absent:"[]" ~bad ~target:(Bytes_span node) ~finish:(fun w _ p ->
      let q = skip w ~bad ~ahead:None e.size p in
      emit w
        "let rec elements buf at first acc = if at < first then acc else \
         elements buf (at - %d) first (%s :: acc) in\n"
        e.stride value;
      emit w "elements buf (%s + ((%s - %s) / %d - 1) * %d) %s []" (ptext p)
        (ptext q) (ptext p) e.stride e.stride (ptext p))
  |> pp_function ~stop ppf ~target ~name ~ret:(Fmt.str " : %s list" ty)

(* The view of a case's body at [p], in the variant of the module [md], read
   by the walk [w] that found the case: the default with its tag, [tag]. A
   body that no longer lies in the buffer is [None]. *)
let case_view w ~target ~t ~md ~tag (a : arm) body p =
  let ctor = Fmt.str "%s.%s" md a.ctor in
  let with_tag x =
    match a.tag with None -> Fmt.str "(%s, %s)" tag x | Some _ -> x
  in
  match body with
  | Nothing -> (
      match a.tag with
      | None -> Fmt.str "Some (%s %s)" ctor tag
      | Some _ -> Fmt.str "Some %s" ctor)
  | Value f ->
      let bad = absent_where "None" in
      let size, lo = room w ~bad p (f.offset + width_bytes f.store) in
      let m = result_mode target in
      let v = loaded m f ~size ~lo ~words:[] ~at:(p.at + f.offset) p in
      Fmt.str "Some (%s %s)" ctor (with_tag v)
  | Held sub ->
      let sub_fixed = fixed_of_sub t sub in
      let held = carries_stop t (record_of_sub t sub) in
      let view =
        Fmt.str "{ %s.buf = buf; off = %s%s }" (module_name t sub) (ptext p)
          (if held then "; stop = " ^ w.limit else "")
      in
      let some = Fmt.str "Some (%s %s)" ctor (with_tag view) in
      if w.limit = "len" && sub_fixed <= known w p then some
      else
        Fmt.str "if %s > %s - %d then None else %s" (ptext p) w.limit sub_fixed
          some

(* The accessor of a casetype or a union: the walk to its first case's gate,
   where each case's body starts, then the tag tested against each case in
   the order of their gates, as the check selects one, read again. *)
let choice_accessor ppf ~target ~t ~run_in ~stop ~name ~md (sw : switch) arms =
  let held =
    List.exists
      (function
        | _, Held sub -> carries_stop t (record_of_sub t sub) | _ -> false)
      arms
  in
  let first, _ = List.hd arms in
  run_in ~windowed:held ~absent:"None" ~bad:(absent_where "None")
    ~target:(Case first.presence.id) ~finish:(fun w facts p ->
      let tag =
        let v = text w sw.on in
        typed sw.tag
          (if is_word sw.tag.store then word64 ~num:w.m.num ~src:w.m.src v
           else to_int w v)
      in
      let rec go = function
        | [] -> emit w "None"
        | [ ((({ tag = None; _ } : arm) as a), body) ] ->
            emit w "%s" (case_view w ~target ~t ~md ~tag a body p)
        | ((a : arm), body) :: rest ->
            let k = Option.get a.tag in
            emit w "if %s then (\n" (cond_text w facts T.(Eq (sw.on, Int k)));
            emit w "%s" (case_view w ~target ~t ~md ~tag a body p);
            emit w ") else\n";
            go rest
      in
      go arms)
  |> pp_function ~stop ppf ~target ~name ~ret:(Fmt.str " : %s.t option" md)

let accessor ppf ~target ~t ~ends (r : record) member =
  let m = mode target in
  let stop = carries_stop t r in
  let run_in ~windowed ~absent ~bad ~target:tg ~finish =
    let code, e =
      body ~windowed ~t ~m ~known:r.fixed ~absent ~bad ~target:tg ~finish r
    in
    Hashtbl.iter (fun k () -> Hashtbl.replace ends k ()) e;
    code
  in
  let run = run_in ~windowed:false in
  let pp_function ?zero_alloc = pp_function ?zero_alloc ~stop in
  match member with
  | Scalar { name; field = f } ->
      let absent = typed_zero f in
      let bad = absent_where absent in
      run ~absent ~bad ~target:(Field f.id) ~finish:(fun w _ p ->
          if Sset.mem f.id w.bound then
            emit w "%s"
              (typed f
                 (if is_word f.store then word64 ~num:w.m.num ~src:w.m.src f.id
                  else to_int w f.id))
          else
            let size, lo = room w ~bad p (f.offset + width_bytes f.store) in
            (* An unsigned big-endian 32-bit field is the top half of the
               64-bit word that starts on it, when that word is known to be
               there: a shift, and no mask. *)
            let at = p.at + f.offset in
            let m = result_mode target in
            let words = result_words w m f ~at ~size ~lo p in
            emit w "%s" (loaded m f ~size ~lo ~words ~at p))
      |> pp_function
           ~zero_alloc:(not (boxed f))
           ppf ~target ~name
           ~ret:(" : " ^ carrier_type f)
  | Present { name; presence } ->
      run ~absent:"false" ~bad:(absent_where "false") ~target:(Gate presence.id)
        ~finish:(fun w _ _ -> emit w "true")
      |> last_test
      |> pp_function ~zero_alloc:true ppf ~target ~name ~ret:" : bool"
  | Sub { name; sub; _ } ->
      let code, ret = sub_accessor ~t ~run_in sub in
      pp_function ppf ~target ~name ~ret code
  | Bytes { name; at; slice; uint; _ } ->
      bytes_accessor ppf ~target ~stop ~run ~name ~at ~slice ~uint
  | Elements { name; node; slice; _ } ->
      elements_accessor ppf ~target ~t ~stop ~run ~name ~slice node
  | Choice { name; module_name = md; switch = sw; arms } ->
      choice_accessor ppf ~target ~t ~run_in ~stop ~name ~md sw arms

(* [end_at buf len v] is where the record at [v] ends, or [-1]. *)
let end_at ppf ~target ~t ~ends (r : record) =
  let m = mode target in
  let code, e =
    body ~t ~m ~known:0 ~absent:"(-1)"
      ~bad:(fun ~at:_ ~need:_ -> "(-1)")
      ~target:End
      ~finish:(fun w _ p -> emit w "%s" (ptext p))
      r
  in
  Hashtbl.iter (fun k () -> Hashtbl.replace ends k ()) e;
  let lines =
    String.split_on_char '\n' code
    |> List.filter (fun l -> l <> "")
    |> Lines.prune
  in
  let param x = if List.exists (Lines.reads x) lines then x else "_" ^ x in
  Fmt.pf ppf "let[@inline never] end_at %s (%s : int) (%s : int) =\n%s\n\n"
    (match target with
    | `OxCaml -> Fmt.str "(%s @@ local)" (param "buf")
    | `OCaml -> Fmt.str "(%s : bytes)" (param "buf"))
    (param "len") (param "v") (String.concat "\n" lines)

(* The names the code of an accessor reads unqualified. An accessor of that
   name is written after the others, so that it shadows the name for no code
   that reads it. *)
let read_names = [ "mask32"; "not" ]

(* {2 Writing a field in place} *)

(* The variables the checks of [nodes] read: the constraints and enums of
   their fields, the sizes of their spans and regions, the conditions of
   their optional fields and their where clauses. *)
let rec read_by_checks nodes =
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
      | Scalar { name; field = f } when direct r f && free f -> (
          match f.store with
          | Int _ | Bits _ | Num _ -> Some (name, f)
          | Bytes _ -> None)
      | _ -> None)
    r.members

let setter_name name = "set_" ^ name

(* The word of a bitfield a setter loads and stores, as [Unchecked] names
   its load. *)
let bits_word = function
  | T.U8 -> "u8"
  | T.U16 e -> "u16" ^ endian_suffix e
  | T.U32 e -> "i32" ^ endian_suffix e

let set_bits base = "set_bits'" ^ bits_word base

(* [set_bits'<word> buf at ~mask ~shift x msg] stores the bits [x] under
   [mask lsl shift] of the word at [at], keeping its other bits, or raises
   [Invalid_argument msg] if [x] has a bit outside [mask]: the one body of
   every setter of a bitfield of that word, which inlines it with [mask],
   [shift] and [msg] constants. *)
let pp_set_bits ppf base =
  let u = "Wire_runtime.Unchecked" in
  let word = bits_word base in
  Fmt.pf ppf
    "let[@inline] %s (buf : bytes) at ~mask ~shift x msg =@\n\
     if x land lnot mask <> 0 then invalid_arg msg;@\n\
     let w = %s.%s buf at in@\n"
    (set_bits base) u word;
  match base with
  | T.U8 ->
      Fmt.pf ppf
        "%s.set_%s buf at (w land lnot (mask lsl shift) lor (x lsl shift))@\n\
         @\n"
        u word
  | T.U16 _ ->
      Fmt.pf ppf
        "%s.set_%s buf at@\n\
         (w land lnot (mask lsl shift) lor (x lsl shift) land 0xffff)@\n\
         @\n"
        u word
  | T.U32 _ ->
      Fmt.pf ppf
        "%s.set_%s buf at@\n\
         (Int32.logor@\n\
         (Int32.logand w (Int32.lognot (Int32.shift_left (Int32.of_int mask) \
         shift)))@\n\
         (Int32.shift_left (Int32.of_int x) shift))@\n\
         @\n"
        u word

(* [set_<f> v x] stores [x] as the field [f] of the record [v], in place:
   one store for an integer, and for a bitfield its word's [set_bits'], which
   tests [x] against its width and keeps the word's other bits. Any other
   carrier holds its range by construction. *)
let setter ppf ~target (name, (f : field)) =
  let u = "Wire_runtime.Unchecked" in
  let at = Fmt.str "(v.off + %d)" f.offset in
  let sfx e = endian_suffix e in
  Fmt.pf ppf "let[@inline] %s (v : %s) x =@\nlet buf = v.buf in@\n"
    (setter_name name) (view_param target);
  (* A bit is stored as [1] or [0], which every field holds. *)
  let x =
    if f.bit then plain_of_bit ~word:(is_word f.store) ~unboxed:false "x"
    else "x"
  in
  match f.store with
  | Int { width = 8; _ } when f.bit ->
      Fmt.pf ppf "%s.set_u8 buf %s %s@\n@\n" u at x
  | Int { width = 16; endian; _ } when f.bit ->
      Fmt.pf ppf "%s.set_u16%s buf %s %s@\n@\n" u (sfx endian) at x
  | Int { endian; _ } when f.bit ->
      Fmt.pf ppf "%s.set_i32%s buf %s (Int32.of_int %s)@\n@\n" u (sfx endian) at
        x
  | Bits { base; shift; _ } when f.bit ->
      Fmt.pf ppf "%s buf %s ~mask:1 ~shift:%d %s@\n%S@\n@\n" (set_bits base) at
        shift x (setter_name name)
  | Num { kind = Uint; bytes; endian } when f.bit ->
      Fmt.pf ppf
        "Wire_runtime.UInt63.set_%s buf %s ~size:%d \
         (Wire_runtime.UInt63.of_int %s)@\n\
         @\n"
        (sfx endian) at bytes x
  | Num { bytes; endian; _ } when f.bit ->
      Fmt.pf ppf "%s.set_i%d%s buf %s %s@\n@\n" u (8 * bytes) (sfx endian) at x
  | Int { width = 8; _ } ->
      Fmt.pf ppf "%s.set_u8 buf %s ((x : %s :> int) land 0xff)@\n@\n" u at
        (carrier_type f)
  | Int { width = 16; endian; _ } ->
      Fmt.pf ppf "%s.set_u16%s buf %s ((x : %s :> int) land 0xffff)@\n@\n" u
        (sfx endian) at (carrier_type f)
  | Int { endian; _ } ->
      Fmt.pf ppf "%s.set_i32%s buf %s (%s.to_int32 x)@\n@\n" u (sfx endian) at
        (fst (Option.get (carrier f)))
  | Bits { base; shift; width } ->
      Fmt.pf ppf "%s buf %s ~mask:%s ~shift:%d x@\n%S@\n@\n" (set_bits base) at
        (mask width) shift
        (Fmt.str "%s: the value does not fit in %d bits" (setter_name name)
           width)
  | Num { kind = Uint; bytes; endian } ->
      Fmt.pf ppf "Wire_runtime.UInt63.set_%s buf %s ~size:%d x@\n@\n"
        (sfx endian) at bytes
  | Num { kind; bytes; endian } ->
      Fmt.pf ppf "%s.set_i%d%s buf %s %s@\n@\n" u (8 * bytes) (sfx endian) at
        (plain_num ~unboxed:false kind ~bytes "x")
  | Bytes _ -> ()

(* The words of the bitfields the setters of [t] write, once each. *)
let bits_words t =
  List.concat_map
    (fun (r : record) ->
      List.filter_map
        (function
          | _, ({ store = Bits { base; _ }; _ } : field) -> Some base
          | _ -> None)
        (settable r))
    (t.root :: t.records)
  |> List.sort_uniq compare

(* The payload of the case [a] in the type of its module's views ([`View])
   or values ([`Value]): its body's, the default's after its tag. *)
let case_payload ~t which (sw : switch) ((a : arm), body) =
  let body =
    match (body, which) with
    | Nothing, _ -> []
    | Value f, _ -> [ carrier_type f ]
    | Held sub, `View -> [ module_name t sub ^ ".t" ]
    | Held sub, `Value -> [ module_name t sub ^ ".record" ]
  in
  match (a.tag, body) with
  | None, body -> " of " ^ String.concat " * " (carrier_type sw.tag :: body)
  | Some _, [] -> ""
  | Some _, body -> " of " ^ String.concat " * " body

(* The module of a casetype or a union: the variant of its values, [record],
   and that of its views, [t], one constructor per case. Where no case holds
   a record, the two are one type. *)
let pp_choice_types ppf ~t ~sig_ = function
  | Choice { module_name = md; switch = sw; arms; _ } ->
      let variant which =
        String.concat ""
          (List.map
             (fun (((a : arm), _) as arm) ->
               Fmt.str "\n  | %s%s" a.ctor (case_payload ~t which sw arm))
             arms)
      in
      let same =
        List.for_all (function _, Held _ -> false | _ -> true) arms
      in
      Fmt.pf ppf "module %s %s@\ntype record =%s@\n@\ntype t = %s%s@\nend@\n@\n"
        md
        (if sig_ then ": sig" else "= struct")
        (variant `Value)
        (if same then "record =" else "")
        (variant `View)
  | _ -> ()

let pp_members ppf ~target ~t ~ends (r : record) =
  List.iter (pp_choice_types ppf ~t ~sig_:false) r.members;
  let late, early =
    List.partition (fun m -> List.mem (member_name m) read_names) r.members
  in
  List.iter (fun member -> accessor ppf ~target ~t ~ends r member) (early @ late);
  List.iter (setter ppf ~target) (settable r)

(* The modules of the sub-records, then the root's members. The writer binds
   [Int32_u] and [Int64_u] where the text reads them. A record's [end_at] is
   written when an accessor needs it, so the records are written to text
   parents first, then put children first; the root's, with [ends], is for
   its fold. With the text, whether it reads [mask32]. *)
let ml ?(values = fun _ -> "") ?(ends = false) ~target t =
  let root_ends = ends in
  let ends = Hashtbl.create 8 in
  let text f =
    let b = Buffer.create 4096 in
    let ppf = Format.formatter_of_buffer b in
    f ppf;
    Format.pp_print_flush ppf ();
    Buffer.contents b
  in
  let root =
    text (fun ppf ->
        Fmt.pf ppf "%s" (view_type ~stop:(carries_stop t t.root) target);
        if root_ends then end_at ppf ~target ~t ~ends t.root;
        pp_members ppf ~target ~t ~ends t.root;
        Fmt.pf ppf "%s" (values t.root))
  in
  let modules =
    List.rev_map
      (fun (r : record) ->
        let name = Option.get r.module_name in
        text (fun ppf ->
            Fmt.pf ppf "module %s = struct\n%s" name
              (view_type ~stop:(carries_stop t r) target);
            if Hashtbl.mem ends r.id then end_at ppf ~target ~t ~ends r;
            pp_members ppf ~target ~t ~ends r;
            Fmt.pf ppf "%send\n\n" (values r)))
      (List.rev t.records)
  in
  let helpers = text (fun ppf -> List.iter (pp_set_bits ppf) (bits_words t)) in
  let text = String.concat "" ((helpers :: modules) @ [ root ]) in
  let reads_mask32 =
    List.exists
      (fun l ->
        (not (String.starts_with ~prefix:"let[@inline" l))
        && Lines.reads "mask32" l)
      (String.split_on_char '\n' text)
  in
  (text, reads_mask32)

(* {2 The check}

   [check] is the walk's [check'], which answers the offset of the record it
   accepts or a negative [int], made a view of the buffer, or the codec's
   error. The error is found by [refused], out of line, from the buffer, the
   offset and the window only, and is a heap value on either target. Both
   answers are constructors [check] builds itself, so that flambda2, inlining
   [check] where its answer is matched, builds neither the view nor its [Ok]:
   an [Error] that a call answered would be a block it cannot see into. A
   record only its frame refuses has no [refused]: its [check] tests the
   frame and builds the end of input itself ([pp_frame_check]). *)

let eof ~expected ~got =
  Fmt.str
    "{ Wire_runtime.Error.at = off; field = []; kind = \
     Wire_runtime.Error.Unexpected_eof { expected = %s; got = %s } }"
    expected got

(* A record only its frame refuses: fields at constant offsets, none with a
   check, an enum or a map, so the walk reads nothing. *)
let frame_only t =
  let plain (f : field) = f.checks = [] && f.enum = None && f.map = None in
  Option.is_some t.size
  &&
  match t.root.plan.nodes with
  | [] -> true
  | [ Prefix (fields, _) ] -> List.for_all plain fields
  | _ -> false

(* The check of a record only its frame refuses: one test, [off], the room
   for a record in the buffer and the room after it all non-negative, and
   the end of input [validate] answers, built in place. The room after the
   record cannot overflow once [off] and [length - size] are non-negative;
   without [length - size], an [off] near [max_int] in a buffer shorter than
   the record wraps it to a positive number. Neither answer is a call, so a
   caller that drops the error keeps nothing of it and saves no register
   around it. *)
let pp_frame_check ppf ~stop size =
  Fmt.pf ppf
    "let[@inline] check (buf : bytes) ~off =@\n\
     let length = Bytes.length buf in@\n\
     if off lor (length - %d) lor (length - %d - off) < 0 then@\n\
     Error %s@\n\
     else Ok { buf; off%s }@\n\
     @\n"
    size size
    (eof ~expected:(string_of_int size)
       ~got:"(if off < 0 || off > length then 0 else length - off)")
    (if stop then "; stop = length" else "")

let pp_check ppf t =
  match t.size with
  | Some size when frame_only t ->
      pp_frame_check ppf ~stop:(carries_stop t t.root) size
  | Some size ->
      Fmt.pf ppf
        "let%s refused buf off =@\n\
         if off < 0 then %s@\n\
         else match validate buf ~off with Error e -> e | Ok () -> no_error ()@\n\
         @\n\
         let[@inline] check (buf : bytes) ~off =@\n\
         let c = check' buf (Bytes.length buf) ~off in@\n\
         if c >= 0 then Ok { buf; off = c%s } else Error (refused buf off)@\n\
         @\n"
        "[@inline never]"
        (eof ~expected:(string_of_int size) ~got:"0")
        (if carries_stop t t.root then "; stop = Bytes.length buf" else "")
  | None ->
      Fmt.pf ppf
        "let%s refused buf off len =@\n\
         let length = Bytes.length buf in@\n\
         if off < 0 || len < 0 || off > length - len then@\n\
         %s@\n\
         else if len = length - off then@\n\
         match validate buf ~off with Error e -> e | Ok () -> no_error ()@\n\
         else@\n\
         match validate (Bytes.sub buf off len) ~off:0 with@\n\
         | Error e -> { e with Wire_runtime.Error.at = e.Wire_runtime.Error.at \
         + off }@\n\
         | Ok () -> no_error ()@\n\
         @\n\
         let[@inline] check ?len (buf : bytes) ~off =@\n\
         let len = match len with Some len -> len | None -> Bytes.length buf - \
         off in@\n\
         let c = check' buf (Bytes.length buf) ~off ~len in@\n\
         if c >= 0 then Ok { buf; off = c%s } else Error (refused buf off len)@\n\
         @\n"
        "[@inline never]"
        (eof ~expected:"(if len < 0 then min_size else len)"
           ~got:"(if off < 0 then 0 else max 0 (length - off))")
        (if carries_stop t t.root then "; stop = c + len" else "")

(* {1 The interface} *)

let pp_val ?(zero_alloc = false) ?(portable = true) ~target ppf name typ doc =
  let ox = target = `OxCaml in
  Fmt.pf ppf "val%s %s : %s%s@\n(** %s *)@\n@\n"
    (if ox && zero_alloc then "[@zero_alloc]" else "")
    name typ
    (if ox && portable then " @@ portable" else "")
    doc

let pp_view_type ppf ~codec =
  Fmt.pf ppf
    "type t@\n\
     (** The type for the views of the records of [%s] that passed their \
     check: a buffer and the offset of a record in it. *)@\n\
     @\n"
    codec

(* [t -> ret], a view taken [local] on OxCaml. *)
let of_view ~target ret = Fmt.str "%s -> %s" (view_param target) ret

let moved =
  " If bytes of its buffer written since the check move it out of the buffer, \
   it is read as absent."

let pp_choice_val ~target ppf name md =
  pp_val ~target ppf name
    (of_view ~target (md ^ ".t option"))
    (Fmt.str
       "[%s v] is the case of the field [%s] of the record [v] its tag \
        selects, with the view of its body, [None] where bytes of its buffer \
        written since the check select no case or move the body out of the \
        buffer."
       name name)

let pp_member_val ~target ~t ppf (r : record) = function
  | Scalar { name; field = f } ->
      let gated = chain (Field f.id) r.plan.nodes <> [] in
      pp_val
        ~zero_alloc:(not (boxed f))
        ~target ppf name
        (of_view ~target (carrier_type f))
        (Fmt.str "[%s v] is the field [%s] of the record [v]%s.%s" name name
           (if not gated then ""
            else if Option.is_some f.default then
              Fmt.str ", [%s] when it is absent" (typed_zero f)
            else if f.bit then ", [false] when it is absent"
            else ", [0] when it is absent")
           (if direct r f then "" else moved))
  | Present { name; _ } ->
      pp_val ~zero_alloc:true ~target ppf name (of_view ~target "bool")
        (Fmt.str
           "[%s v] is [true] iff the optional field it names is present in the \
            record [v].%s"
           name moved)
  | Sub { name; sub; _ } ->
      let m = module_name t sub in
      pp_val ~target ppf name
        (of_view ~target (m ^ ".t option"))
        (Fmt.str
           "[%s v] is the view of the record [%s] of [v], [None] when it is \
            absent or its fixed bytes do not lie in the buffer. The check of \
            [v] made the record's checks and none runs again: if bytes of the \
            buffer were written since, a read may return a value they break, \
            never a byte outside the buffer."
           name name)
  | Bytes { name; uint = Some _; _ } ->
      pp_val ~target ppf name
        (of_view ~target "Wire_runtime.UInt63.t")
        (Fmt.str
           "[%s v] is the field [%s] of the record [v], the unsigned integer \
            its bytes hold.%s"
           name name moved)
  | Bytes { name; at = Sized (Tail (kind, _)); _ } ->
      pp_val ~target ppf name (of_view ~target "string")
        (Fmt.str "[%s v] is the field [%s] of the record [v], a copy of %s.%s"
           name name
           (match kind with
           | All ->
               "its bytes: those to the end of the window of [v], or of the \
                region of the record that holds the field"
           | Zeros ->
               "its bytes: the zeros to the end of the window of [v], or of \
                the region of the record that holds the field, and [\"\"] \
                where one of them is not zero"
           | Nul ->
               "its bytes: those before the first zero byte, and [\"\"] where \
                no byte is zero"
           | Each _ -> "its bytes, and [\"\"] where one breaks its condition")
           moved)
  | Bytes { name; slice; _ } ->
      (* Bytesrw states no portability, so a slice's accessor has none. *)
      pp_val ~portable:(not slice) ~target ppf name
        (of_view ~target (if slice then "Bytesrw.Bytes.Slice.t" else "string"))
        (Fmt.str "[%s v] is the field [%s] of the record [v], %s.%s" name name
           (if slice then "a slice of its buffer, with no byte copied"
            else "a copy of its bytes")
           moved)
  | Elements { name; node; slice; _ } ->
      let e = match node with Elems e -> e | _ -> assert false in
      let _, ty = element ~target ~t ~slice e "at" in
      pp_val ~portable:(not slice) ~target ppf name
        (of_view ~target (ty ^ " list"))
        (Fmt.str
           "[%s v] is the list of the elements of the field [%s] of the record \
            [v], in order%s, [[]] when it is absent.%s"
           name name
           (if Option.is_some e.elem then ", each the view of its record"
            else "")
           moved)
  | Choice { name; module_name = md; _ } -> pp_choice_val ~target ppf name md

let pp_setter_val ~target ppf (name, (f : field)) =
  pp_val ~target ppf (setter_name name)
    (of_view ~target (carrier_type f ^ " -> unit"))
    (Fmt.str
       "[%s v x] writes [x] in place as the field {!val-%s} reads in the \
        record [v]. No constraint, enum, size or presence reads the field, so \
        the record still passes its check.%s"
       (setter_name name) name
       (match f.store with
       | _ when f.bit -> ""
       | Bits { width; _ } ->
           Fmt.str " Raises [Invalid_argument] if [x] does not fit in %s."
             (if width = 1 then "1 bit" else Fmt.str "%d bits" width)
       | Num { kind = Uint; bytes; _ } ->
           Fmt.str " Raises [Invalid_argument] if [x] does not fit in %s."
             (if bytes = 1 then "1 byte" else Fmt.str "%d bytes" bytes)
       | Int _ | Bytes _ | Num _ -> ""))

let pp_check_val ~target ppf t =
  let result = Fmt.str "(t, %s.Error.t) result" rt in
  let where =
    if target = `OxCaml then
      " Inlined where its answer is matched, the check allocates nothing on \
       the record it accepts: the view and its [Ok] are not built. The error \
       of a refused record is found out of line, on the heap."
    else ""
  in
  match t.size with
  | None ->
      pp_val ~target ppf "check"
        (String.concat " -> " [ "?len:int"; "bytes"; "off:int"; result ])
        (Fmt.str
           "[check ~len buf ~off] is the view of the record at [off] in the \
            [len] bytes there (defaults to the bytes from [off] to the end of \
            [buf]), as [View.check] makes it, or the codec's error on those \
            bytes. It never raises: a negative [off] or a window [buf] does \
            not hold is an [Unexpected_eof] at [off].%s"
           where)
  | Some size ->
      pp_val ~target ppf "check"
        (String.concat " -> " [ "bytes"; "off:int"; result ])
        (Fmt.str
           "[check buf ~off] is the view of the record at [off] in [buf], \
            whose %d bytes must lie in [buf], as [View.check] makes it, or the \
            codec's error. It never raises: a negative [off] or a record [buf] \
            does not hold is an [Unexpected_eof] at [off].%s"
           size where)

let mli ?(values = fun _ _ -> ()) ppf ~target t =
  Fmt.pf ppf "(** {1:views Views} *)@\n@\n";
  List.iter
    (fun (r : record) ->
      Fmt.pf ppf "(** The views of the records of [%s]. *)@\nmodule %s : sig@\n"
        r.codec_name (Option.get r.module_name);
      pp_view_type ppf ~codec:r.codec_name;
      List.iter (pp_choice_types ppf ~t ~sig_:true) r.members;
      List.iter (pp_member_val ~target ~t ppf r) r.members;
      List.iter (pp_setter_val ~target ppf) (settable r);
      values ppf r;
      Fmt.pf ppf "end@\n@\n")
    t.records;
  pp_view_type ppf ~codec:t.root.codec_name;
  List.iter (pp_choice_types ppf ~t ~sig_:true) t.root.members;
  pp_check_val ~target ppf t;
  List.iter (pp_member_val ~target ~t ppf t.root) t.root.members;
  List.iter (pp_setter_val ~target ppf) (settable t.root);
  values ppf t.root

let of_codec ?(reserved = []) c =
  { (v ~reserved (Gen.to_struct c)) with size = Wire.Codec.fixed_size c }

(* {1 The plan} *)

let pp_member ppf = function
  | Scalar { name; field } -> Fmt.pf ppf "%s (at %d)" name field.offset
  | Present { name; _ } -> Fmt.pf ppf "%s (presence)" name
  | Bytes { name; uint = Some _; _ } -> Fmt.pf ppf "%s (uint)" name
  | Bytes { name; slice; _ } ->
      Fmt.pf ppf "%s (%s)" name (if slice then "slice" else "string")
  | Elements { name; node; _ } ->
      let stride = match node with Elems e -> e.stride | _ -> 0 in
      Fmt.pf ppf "%s (elements of %d bytes)" name stride
  | Sub { name; sub; presence } ->
      Fmt.pf ppf "%s : %s%s" name sub.codec_name
        (if Option.is_some presence then " (optional)" else "")
  | Choice { name; arms; _ } ->
      Fmt.pf ppf "%s (cases %a)" name
        Fmt.(list ~sep:sp string)
        (List.map (fun ((a : arm), _) -> a.ctor) arms)

let pp_record ppf r =
  Fmt.pf ppf "@[<v 2>%s (%s):@,%a@]"
    (Option.value ~default:"root" r.module_name)
    r.codec_name
    Fmt.(list ~sep:cut pp_member)
    r.members

let pp ppf t =
  Fmt.pf ppf "@[<v>%a%a@]"
    Fmt.(list ~sep:cut pp_record)
    (t.records @ [ t.root ])
    Fmt.(option (any "@,size " ++ int))
    t.size
