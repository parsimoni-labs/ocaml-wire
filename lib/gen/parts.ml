open Wire.Private
module T = Types
open Plan

(* {1 Refusals} *)

let refuse ~by ~codec reason =
  Fmt.invalid_arg "%s: cannot specialise %s: %s" by codec reason

(* A reason to refuse the module, which {!v} raises as [Invalid_argument]. *)
exception Refused of string

let fail fmt = Fmt.kstr (fun s -> raise (Refused s)) fmt

(* [f ()], whose [Invalid_argument], a shape [Plan] refuses at its entry
   points, is raised as [Unsupported]. *)
let planned f = try f () with Invalid_argument why -> raise (Unsupported why)

(* {1 The names the module defines} *)

let own_names =
  [
    "codec_name";
    "cast";
    "no_error";
    "fail";
    "too_short";
    "size";
    "is_valid";
    "validate";
    "validate_written";
    "rejected";
    "decode";
    "first_error";
    "error";
    "write";
    "check";
    "refused";
    "encode";
    "min_size";
    "t";
    "Field";
    "Global";
    "mask32";
    "pp";
  ]

(* The values the record's members define; a type or a module takes no
   accessor's name. *)
let record_values =
  List.filter (fun n -> n <> "t" && n = String.uncapitalize_ascii n) own_names

let fold_helpers = [ "window_error"; "window_ok"; "slot_error"; "frame_error" ]
let step_of name = if name = "fold" then "fold_step" else name ^ "_step"
let iter_of name = if name = "fold" then "iter" else name ^ "_iter"
let for_each_of name = if name = "fold" then "for_each" else name ^ "_for_each"

let step_names name =
  let s = step_of name in
  [
    s;
    s ^ "_within";
    s ^ "_index";
    s ^ "_frames";
    s ^ "_frames_short";
    s ^ "_back";
    s ^ "_seq";
  ]

(* {1 A module as declared} *)

type path = Accessors of string | Fields of string list
type 'r fold = { name : string; paths : 'r Wire.Codec.t -> path list }

let fold ?(name = "fold") fields =
  { name; paths = (fun c -> List.map (fun p -> Fields p) (Gen.paths c fields)) }

let fold_paths ?(name = "fold") paths =
  { name; paths = (fun _ -> List.map (fun p -> Accessors p) paths) }

type reduction = R : 'a Reduce.t -> reduction
type reduce = { name : string; reduction : reduction }

let reduce ?(name = "reduce") r = { name; reduction = R (Reduce.v r) }

type require = [ `Record | `Walk | `Any ]

(* A fold with its paths found in the codec. *)
type spec = { name : string; paths : path list }

(* {1 The parts} *)

(* The record's members cover a fixed record of named scalars, each one
   argument of [make]: a nested record, an optional field, a slice or an
   anonymous field has no place in it. *)
let record_scope (s : T.struct_) =
  if s.params <> [] then fail_unsupported "the codec has parameters";
  List.iter
    (fun (T.Field f) ->
      let rec scalar : type a. a T.typ -> bool = function
        | T.Byte_slice _ -> false
        | T.Where { inner; _ } -> scalar inner
        | T.Enum { base; _ } -> scalar base
        | T.Map { inner; _ } -> scalar inner
        | t -> is_leaf t
      in
      match f.field_name with
      | None -> fail_unsupported "an anonymous field"
      | Some name -> (
          if not (scalar f.field_typ) then
            match f.field_typ with
            | T.Optional _ | T.Optional_or _ ->
                fail_unsupported "field %s: an optional field" name
            | T.Repeat _ -> fail_unsupported "field %s: a repeated field" name
            | T.Codec _ -> fail_unsupported "field %s: a nested record" name
            | T.Single_elem _ ->
                fail_unsupported "field %s: a sized region" name
            | T.Byte_slice _ -> fail_unsupported "field %s: a byte slice" name
            | t -> fail_unsupported "field %s: its type, %a" name T.pp_typ t))
    s.fields

let record_plan ~maps c =
  let s = Gen.to_struct c in
  record_scope s;
  let plan = planned (fun () -> Plan.v ~maps:(maps_of maps) c) in
  match plan.nodes with
  | [] | [ Test _ ] -> (plan, 0)
  | [ Prefix (_, n) ] | [ Prefix (_, n); Test _ ] -> (plan, n)
  | _ -> fail_unsupported "its size is not fixed"

(* The records a field of type [t] holds. *)
let rec held : type a. a T.typ -> T.struct_ list = function
  | T.Codec { codec_struct; _ } -> [ codec_struct ]
  | T.Optional { inner; _ } -> held inner
  | T.Single_elem { elem; _ } -> held elem
  | T.Where { inner; _ } -> held inner
  | T.Array { elem; _ } -> held elem
  | T.Repeat { elem; _ } -> held elem
  | _ -> []

(* Two fields of one record whose labels are one OCaml name would define it
   twice, as accessors and in the record type of its values, whatever their
   types. *)
let rec labels_apart (s : T.struct_) =
  let named =
    List.filter_map
      (fun (i, T.Field f) ->
        Option.map (fun n -> ((i, n), label n)) f.field_name)
      (List.mapi (fun i f -> (i, f)) s.fields)
  in
  (match Names.clash named with
  | Some ((_, g), (_, f), n) ->
      fail_unsupported "fields %S and %S both define %s" g f n
  | None -> ());
  List.iter
    (fun (T.Field f) -> List.iter labels_apart (held f.field_typ))
    s.fields

let walk_plan c =
  labels_apart (Gen.to_struct c);
  let plan = planned (fun () -> Plan.v c) in
  (match
     Names.clash (List.map (fun (o : output) -> (o.id, o.name)) plan.outputs)
   with
  | Some (_, _, n) -> fail_unsupported "the output name %S is ambiguous" n
  | None -> ());
  plan

(* The record's members cover a record of named scalars at constant offsets,
   with its size: the plan's size is the codec's. *)
let record_part ~maps c =
  match record_plan ~maps c with
  | exception Unsupported reason -> Error reason
  | _, size when Wire.Codec.fixed_size c <> Some size ->
      Error "its size is not fixed"
  | plan, size -> Ok (plan, size)

(* The walk covers a codec of any shape in its scope, with no map: the fold
   hands out each field's value on the wire. *)
let walk_part ~maps c =
  if maps <> [] then Error "a map, which the walks do not take"
  else
    match walk_plan c with
    | exception Unsupported reason -> Error reason
    | plan -> Ok plan

(* {1 Names} *)

(* Two fields whose labels are one OCaml name would define it twice, in the
   record type and as accessors. *)
let clash (plan, _) =
  let names =
    List.map (fun (f : field) -> (f.name, f.label)) (fields_of plan.nodes)
  in
  match Names.clash names with
  | Some (g, f, n) -> fail "fields %S and %S both define %s" g f n
  | None -> ()

(* The names a fold defines, which no accessor takes: its own, its iters'
   and those of its walks, the Rust one included. *)
let fold_names (s : spec) =
  s.name :: iter_of s.name :: for_each_of s.name :: (s.name ^ "_frame")
  :: step_names s.name

(* Each fold has a name of its own, which no value of the module, no helper
   and no walk of another fold takes. *)
let check_names ~record specs =
  let values =
    List.filter (fun n -> n <> "fold") Records.root_names
    @ (if record then record_values else [])
    @ fold_helpers
  in
  List.iter
    (fun (s : spec) ->
      if
        (not (Names.is_identifier s.name))
        || s.name <> String.uncapitalize_ascii s.name
        || List.mem s.name Names.ocaml_keywords
        || List.mem s.name Names.oxcaml_keywords
      then fail "the fold name %S is not an OCaml value name" s.name;
      if List.mem s.name values then
        fail "the fold name %S is a value of the module" s.name;
      let iter = iter_of s.name in
      if List.mem iter values then
        fail "the iter %S of the fold %S is a value of the module" iter s.name)
    specs;
  let names =
    List.concat
      (List.mapi
         (fun i (s : spec) ->
           List.map (fun n -> ((i, s.name), n)) (fold_names s))
         specs)
  in
  match Names.clash names with
  | Some ((_, a), (_, b), n) when a = b -> fail "two folds are named %S" n
  | Some ((_, a), (_, b), n) -> fail "the folds %S and %S both define %s" a b n
  | None -> ()

(* {1 The fold's fields}

   A path names a field by the accessor names from the codec down. The walk
   hands out its value, and the presences that make it an option: its own,
   when the field is optional, and one more through a layer, absent where the
   innermost optional layer of the path is. *)

type scalar = { field : field; out : output }

type body =
  | No_body
  | Scalar of scalar
  | View of { sub : sub; module_name : string; at : int }
  | Bytes_at of { slice : bool; at : int; size : int T.expr }

type case = {
  ctor : string;
  default_case : bool;
  present : output;
  body : body;
}

type cases = { variant : string; tag : scalar option; arms : case list }

type arg =
  | Value of {
      label : string;
      field : field;
      value : output;
      own : output option;
      default : bool;
      layered : bool;
      layer : output option;
    }
  | Cases of { label : string; value : output; cases : cases }

type resolved = {
  name : string;
  paths : string list;
  args : arg list;
  selected : output list;
}

(* Each output of [nodes] with its field and the presences of the optional
   fields around it, outermost first. *)
let rec placed around = function
  | [] -> []
  | Gate (_, p, _, body) :: rest ->
      placed (around @ [ p ]) body @ placed around rest
  | Region (_, _, body) :: rest -> placed around body @ placed around rest
  | Prefix (fields, _) :: rest ->
      List.filter_map
        (fun (f : field) ->
          Option.map (fun (o : output) -> (o.name, (o, f, around))) f.output)
        fields
      @ placed around rest
  | (Span _ | Test _ | Tail _ | Elems _ | Act _) :: rest -> placed around rest

(* A step of a path matches a member by its accessor's name, or by the
   codec's name of its field. *)
let matches ~fields c m =
  if not fields then Records.member_name m = c
  else
    match m with
    | Records.Scalar { field; _ } -> field.name = c
    | Sub { sub = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (label c)
    | Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (label c)
    | Present _ | Sub _ | Bytes _ | Elements _ | Choice _ | Result _ -> false

(* The output of the scalar body of the case of the casetype or union [m] a
   step names, by its constructor lower-cased. *)
let case_output ~path m leaf =
  let arms = match m with Records.Choice { arms; _ } -> arms | _ -> [] in
  match
    List.find_map
      (function
        | (a : arm), Records.Value { output = Some o; _ }
          when String.lowercase_ascii a.ctor = leaf ->
            Some o
        | _ -> None)
      arms
  with
  | Some o -> o
  | None ->
      fail "the fold path %S names no case %S with a scalar body" path leaf

(* The output a fold path names, the presence outputs of the optional layers
   it goes through, innermost first, and the accessors' names of its steps. *)
let resolve_path ~fields (views : Records.t) path steps =
  let global prefix n = if prefix = "" then n else prefix ^ "_" ^ n in
  let member (r : Records.record) c =
    List.find_opt (matches ~fields c) r.members
  in
  let rec go prefix r layers names = function
    | [] -> fail "the fold path %S names no field" path
    | [ c; leaf ]
      when match member r c with Some (Records.Choice _) -> true | _ -> false ->
        let m = Option.get (member r c) in
        ( global prefix (case_output ~path m leaf).name,
          layers,
          List.rev (leaf :: Records.member_name m :: names),
          true )
    | [ leaf ] -> (
        match member r leaf with
        | Some (Records.Scalar { field = { output = Some o; _ }; _ } as m) ->
            ( global prefix o.name,
              layers,
              List.rev (Records.member_name m :: names),
              false )
        | Some _ -> fail "the fold path %S names a field no fold reads" path
        | None -> fail "the fold path %S names no field %S" path leaf)
    | c :: rest -> (
        match member r c with
        | Some
            (Records.Sub { sub = { path = Some p; _ } as sub; presence; _ } as m)
          ->
            let layer =
              Option.map (fun (o : output) -> global prefix o.name) presence
            in
            go
              (global prefix (String.concat "_" p))
              (Records.record_of_sub views sub)
              (Option.to_list layer @ layers)
              (Records.member_name m :: names)
              rest
        | Some _ ->
            fail "the fold path %S goes through %S, which holds no record" path
              c
        | None -> fail "the fold path %S names no field %S" path c)
  in
  go "" views.root [] [] steps

(* The text of a path, its steps, and whether they are the codec's names. *)
let path_steps = function
  | Accessors p -> (p, String.split_on_char '.' p, false)
  | Fields names -> (String.concat "." names, names, true)

(* The bytes from the start of a record to the gate of its case [first],
   where only fields at constant offsets come before it. *)
let case_offset (plan : Plan.t) (first : output) =
  let rec go at = function
    | Gate (_, p, _, _) :: _ when p.id = first.id -> Some at
    | Prefix (_, size) :: rest -> go (at + size) rest
    | (Test _ | Act _) :: rest -> go at rest
    | _ -> None
  in
  go 0 plan.nodes

(* The tag the default case of [sw] carries, an output of [plan]; none
   where [sw] has no default case. *)
let case_tag (plan : Plan.t) (sw : switch) path =
  if List.for_all (fun (a : arm) -> Option.is_some a.tag) sw.arms then None
  else
    match sw.on with
    | T.Ref (_, v) -> (
        match List.find_opt (fun (o : output) -> o.id = v) plan.outputs with
        | Some o -> Some { field = sw.tag; out = o }
        | None ->
            fail
              "the fold path %S names a casetype with a default case, whose \
               tag is a field of its own"
              path)
    | _ ->
        fail
          "the fold path %S names a union with a default case whose tag is an \
           expression"
          path

(* The case of [a], its body as the views [view_arms] hold it, at [at] bytes
   from the record's start. *)
let case_of (plan : Plan.t) (views : Records.t) view_arms ~at path (a : arm) =
  let output_named n =
    match List.find_opt (fun (o : output) -> o.name = n) plan.outputs with
    | Some o -> o
    | None -> fail "the fold path %S names a field no fold reads" path
  in
  let body =
    match List.find (fun ((b : arm), _) -> b.ctor = a.ctor) view_arms with
    | _, Records.Nothing -> No_body
    | _, Value ({ output = Some o; _ } as f) ->
        Scalar { field = f; out = output_named o.name }
    | _, Value _ -> fail "the fold path %S names a case no fold reads" path
    | _, Held sub ->
        if Records.carries_stop views (Records.record_of_sub views sub) then
          fail
            "the fold path %S names a case holding a record that reads to the \
             end of its window"
            path;
        let module_name =
          match (Records.record_of_sub views sub).module_name with
          | Some m -> m
          | None -> fail "the fold path %S names a case holding the root" path
        in
        View { sub; module_name; at }
    | _, Span_bytes { slice; _ } ->
        (* Sized by the fields before it, as this plan binds them. *)
        Bytes_at
          { slice; at; size = Option.get (Records.case_span plan.nodes a) }
  in
  {
    ctor = a.ctor;
    default_case = Option.is_none a.tag;
    present = a.presence;
    body;
  }

(* The argument of a fold for the casetype or union [m] of the root that
   [path] names: the case its tag selects, a constructor of its variant
   carrying the view of its body, as its accessor answers it. *)
let choice_arg (plan : Plan.t) (views : Records.t) path m =
  let name, md, path_of, view_arms =
    match m with
    | Records.Choice { name; module_name; switch; arms } ->
        (name, module_name, switch.path, arms)
    | _ -> assert false
  in
  let sw = List.find (fun (sw : switch) -> sw.path = path_of) plan.switches in
  let at =
    match case_offset plan (List.hd sw.arms).presence with
    | Some at -> at
    | None ->
        fail
          "the fold path %S names a casetype or a union after a field of \
           variable size"
          path
  in
  let tag = case_tag plan sw path in
  let arms = List.map (case_of plan views view_arms ~at path) sw.arms in
  ( Cases
      {
        label = name;
        value = (List.hd sw.arms).presence;
        cases = { variant = md; tag; arms };
      },
    name )

(* The outputs the walk binds for [a]: for a casetype or a union, the presence
   of each case but the last, which is the one left where no other holds. *)
let arg_outputs = function
  | Cases { cases = c; _ } ->
      let rec tested = function
        | [] | [ _ ] -> []
        | k :: rest -> k.present :: tested rest
      in
      let bodies =
        List.filter_map
          (fun k ->
            match k.body with
            | Scalar s -> Some s.out
            | No_body | View _ | Bytes_at _ -> None)
          c.arms
      in
      tested c.arms @ bodies @ List.map (fun s -> s.out) (Option.to_list c.tag)
  | Value { value; own; layer; _ } ->
      (value :: Option.to_list own) @ Option.to_list layer

(* The argument of a fold for the scalar [path], and the path by its
   accessors' names. *)
let scalar_arg (plan : Plan.t) (views : Records.t) path =
  let path, steps, fields = path_steps path in
  let name, layers, steps, cased = resolve_path ~fields views path steps in
  let o, f, around =
    match List.assoc_opt name (placed [] plan.nodes) with
    | Some x -> x
    | None -> fail "the fold path %S names a field no fold reads" path
  in
  let innermost p = List.find_opt p (List.rev around) in
  let is_layer (g : output) = List.mem g.name layers in
  let own =
    match (f.chosen, List.rev around) with
    | Some (_, p), _ -> Some p
    | None, g :: _ when not (is_layer g) -> Some g
    | None, _ -> None
  in
  ( Value
      {
        label = String.concat "_" steps;
        field = f;
        value = o;
        own;
        default = Option.is_some own && Option.is_some f.default;
        layered = (List.length steps > if cased then 2 else 1);
        layer = innermost is_layer;
      },
    String.concat "." steps )

(* The argument of a fold for [path], and the path by its accessors'
   names. *)
let fold_arg plan (views : Records.t) path =
  let text, steps, fields = path_steps path in
  match steps with
  | [ c ] -> (
      match List.find_opt (matches ~fields c) views.root.members with
      | Some (Records.Choice _ as m) -> choice_arg plan views text m
      | _ -> scalar_arg plan views path)
  | _ -> scalar_arg plan views path

let arg_label = function Value { label; _ } | Cases { label; _ } -> label

let fold_of (plan : Plan.t) views (spec : spec) =
  let args = List.map (fold_arg plan views) spec.paths in
  let paths = List.map snd args and args = List.map fst args in
  let rec distinct = function
    | [] -> ()
    | (p, a) :: rest -> (
        match List.find_opt (fun (_, b) -> arg_label b = arg_label a) rest with
        | Some (q, _) ->
            fail "the fold paths %S and %S define the same label ~%s" p q
              (arg_label a)
        | None -> distinct rest)
  in
  distinct (List.combine paths args);
  let used = List.concat_map arg_outputs args in
  let selected =
    List.filter
      (fun (o : output) -> List.exists (fun (u : output) -> u.id = o.id) used)
      plan.outputs
  in
  { name = spec.name; paths; args; selected }

(* {1 The reductions} *)

(* The fields at the top of [plan] that hand out a value, by codec name: a
   field of a record the codec holds is named after its path. *)
let rec top = function
  | [] -> []
  | Prefix (fields, _) :: rest ->
      List.filter_map
        (fun (f : field) ->
          match f.output with
          | Some (o : output) when o.name = label f.name -> Some (f.name, (f, o))
          | _ -> None)
        fields
      @ top rest
  | _ :: rest -> top rest

(* Each field [t] reads, by codec name, with its field and output in
   [plan]. *)
let reads (s : T.struct_) (plan : Plan.t) (t : reduce) =
  let (R r) = t.reduction in
  let ranges = Reduce.fields s in
  (try Reduce.check ~field:(fun n -> List.assoc_opt n ranges) r
   with Invalid_argument why -> fail "the reduction %s: %s" t.name why);
  let top = top plan.nodes in
  List.map
    (fun n ->
      match List.assoc_opt n top with
      | Some (f, o) -> (n, (f, o))
      | None ->
          fail "the reduction %s reads %S, which no walk hands out" t.name n)
    (Reduce.reads r)

(* {1 The module} *)

type walk = {
  plan : Plan.t;
  folds : resolved list;
  reduces : (reduce * (string * (field * output)) list) list;
  ranges : (string * (int * int)) list;
  views : Records.t;
}

type t = {
  codec : string;
  record : (Plan.t * int) option;
  walk : walk option;
  absent : (string * string) list;
}

let pp ppf t =
  let part ppf (name, has) = if has then Fmt.pf ppf "@,%s" name in
  let absent ppf (name, reason) = Fmt.pf ppf "@,no %s: %s" name reason in
  Fmt.pf ppf "@[<v 2>%s%a%a@]" t.codec
    Fmt.(list ~sep:nop part)
    [ ("record", Option.is_some t.record); ("walk", Option.is_some t.walk) ]
    Fmt.(list ~sep:nop absent)
    t.absent

(* The walk's folds, reductions and views. Accessors are named apart from the
   module's values and from the walks of its folds. *)
let checked_walk ~record ~folds ~reduces c = function
  | Error _ -> None
  | Ok plan ->
      let reserved =
        (if Option.is_none record then [] else record_values)
        @ List.concat_map fold_names folds
      in
      let s = Gen.to_struct c in
      let reduces = List.map (fun r -> (r, reads s plan r)) reduces in
      let views =
        match planned (fun () -> Records.v ~reserved c) with
        | views -> views
        | exception Unsupported reason -> raise (Refused reason)
      in
      let folds = List.map (fold_of plan views) folds in
      Some { plan; folds; reduces; ranges = Reduce.fields s; views }

(* A reduction's walks are named as a fold's of its name. *)
let reduce_spec (r : reduce) = { name = r.name; paths = [] }

let v ~by ?require ?(simd = false) ?maps ?(folds = []) ?(reduces = [])
    ?(before_walk = Fun.id) c =
  let codec = (Gen.to_struct c).name in
  let refuse reason = refuse ~by ~codec reason in
  let folds =
    List.map
      (fun (f : _ fold) ->
        {
          name = f.name;
          paths = (try f.paths c with Invalid_argument why -> refuse why);
        })
      folds
  in
  let require =
    match require with
    | _ when folds <> [] || reduces <> [] -> `Walk
    | Some r -> r
    | None when simd || Option.is_some maps -> `Record
    | None -> `Any
  in
  let maps = Option.value maps ~default:[] in
  let record = record_part ~maps c in
  let walk = walk_part ~maps c in
  (match (require, record, walk) with
  | `Record, Error reason, _ | `Walk, _, Error reason -> refuse reason
  | `Any, Error _, Error reason -> refuse reason
  | _ -> ());
  let absent =
    List.filter_map
      (fun (part, r) ->
        match r with Error why -> Some (part, why) | Ok () -> None)
      [ ("record", Result.map ignore record); ("walk", Result.map ignore walk) ]
  in
  let record = Result.to_option record in
  try
    Option.iter clash record;
    check_names ~record:(Option.is_some record)
      (folds @ List.map reduce_spec reduces);
    before_walk ();
    (match walk with
    | Ok plan when folds <> [] && plan.inputs <> [] ->
        fail "a fold of a record with input parameters"
    | Ok plan when reduces <> [] && plan.inputs <> [] ->
        fail "a reduction of a record with input parameters"
    | _ -> ());
    let walk = checked_walk ~record ~folds ~reduces c walk in
    { codec; record; walk; absent }
  with Refused reason -> refuse reason

let plan t =
  match (t.record, t.walk) with
  | Some (plan, _), _ -> plan
  | None, Some w -> w.plan
  | None, None -> assert false
