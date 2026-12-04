open Wire.Private
open Wire_gen.Plan
open Legacy_planner
open Record_module

(* {1 The module of a codec}

   One module per codec, whatever its shape. Its parts are written from the
   codec's plan, each where the plan has it: the fold, the check and the
   views of any codec the walk covers ([Scan_module], [View_module]), and the
   members a fixed record of named scalars adds ([Record_module]). *)

type target = [ `OCaml | `OxCaml ]
type require = [ `Record | `Walk | `Any ]

type spec = { name : string; paths : path list }
and path = Accessors of string | Fields of string list

(* A fold: how it was declared, and what its walk hands [f]. *)
type fold = {
  spec : spec;
  paths : string list;
  scan : Scan_module.fold;
  types : string list;
}

type walk = {
  plan : plan;
  folds : fold list;
  reduces : (Reduce_module.t * (string * (field * output)) list) list;
  ranges : (string * (int * int)) list;
      (** The range of each field a reduction may read. *)
  views : Wire_gen.Records.t;
}

type t = {
  codec : string;
  name : string;
  target : target;
  simd : bool;
  maps : (string * string * typ) list;
  record : (plan * int) option;
  walk : walk option;
}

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
    match Scan_module.scan_plan c with
    | exception Unsupported reason -> Error reason
    | plan -> Ok plan

(* Two fields whose labels are one OCaml name would define it twice, in the
   record type and as accessors. *)
let clash ~codec (plan, _) =
  let names =
    List.map (fun (f : field) -> (f.name, f.label)) (all_fields plan)
  in
  match Names.clash names with
  | Some (g, f, n) ->
      Fmt.kstr (refuse ~codec) "fields %S and %S both define %s" g f n
  | None -> ()

(* The values the record's members define; a type or a module takes no
   accessor's name. *)
let record_values =
  List.filter (fun n -> n <> "t" && n = String.uncapitalize_ascii n) own_names

(* The names a fold defines, which no accessor takes: its own, its iter's
   and those of its walks. *)
let fold_names (s : spec) =
  s.name :: Scan_module.iter_of s.name :: Scan_module.step_names s.name

(* The functions every fold calls to find the error of a refused record. *)
let fold_helpers = [ "window_error"; "window_ok"; "slot_error"; "frame_error" ]

(* Each fold has a name of its own, which no value of the module, no helper
   and no walk of another fold takes. *)
let check_names ~codec ~record specs =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let values =
    List.filter (fun n -> n <> "fold") Wire_gen.Records.root_names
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
      then refuse "the fold name %S is not an OCaml value name" s.name;
      if List.mem s.name values then
        refuse "the fold name %S is a value of the module" s.name;
      let iter = Scan_module.iter_of s.name in
      if List.mem iter values then
        refuse "the iter %S of the fold %S is a value of the module" iter s.name)
    specs;
  let names =
    List.concat
      (List.mapi
         (fun i (s : spec) ->
           List.map (fun n -> ((i, s.name), n)) (fold_names s))
         specs)
  in
  match Names.clash names with
  | Some ((_, a), (_, b), n) when a = b -> refuse "two folds are named %S" n
  | Some ((_, a), (_, b), n) ->
      refuse "the folds %S and %S both define %s" a b n
  | None -> ()

(* {2 The fold's fields}

   A path names a field by the accessor names from the codec down. The walk
   hands out its value, and the presences that make it an option: its own,
   when the field is optional, and one more through a layer, absent where the
   innermost optional layer of the path is. *)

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
  if not fields then Wire_gen.Records.member_name m = c
  else
    match m with
    | Wire_gen.Records.Scalar { field; _ } -> field.name = c
    | Sub { sub = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (Wire_gen.Plan.label c)
    | Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (Wire_gen.Plan.label c)
    | Present _ | Sub _ | Bytes _ | Elements _ | Choice _ | Result _ -> false

(* The output of the scalar body of the case of the casetype or union [m] a
   step names, by its constructor lower-cased. *)
let case_output ~codec ~path m leaf =
  let arms =
    match m with Wire_gen.Records.Choice { arms; _ } -> arms | _ -> []
  in
  match
    List.find_map
      (function
        | (a : arm), Wire_gen.Records.Value { output = Some o; _ }
          when String.lowercase_ascii a.ctor = leaf ->
            Some o
        | _ -> None)
      arms
  with
  | Some o -> o
  | None ->
      Fmt.kstr (refuse ~codec)
        "the fold path %S names no case %S with a scalar body" path leaf

(* The output a fold path names, the presence outputs of the optional layers
   it goes through, innermost first, and the accessors' names of its steps. *)
let resolve_path ~codec ~fields (views : Wire_gen.Records.t) path steps =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let global prefix n = if prefix = "" then n else prefix ^ "_" ^ n in
  let member (r : Wire_gen.Records.record) c =
    List.find_opt (matches ~fields c) r.members
  in
  let rec go prefix r layers names = function
    | [] -> refuse "the fold path %S names no field" path
    | [ c; leaf ]
      when match member r c with
           | Some (Wire_gen.Records.Choice _) -> true
           | _ -> false ->
        let m = Option.get (member r c) in
        ( global prefix (case_output ~codec ~path m leaf).name,
          layers,
          List.rev (leaf :: Wire_gen.Records.member_name m :: names),
          true )
    | [ leaf ] -> (
        match member r leaf with
        | Some
            (Wire_gen.Records.Scalar { field = { output = Some o; _ }; _ } as m)
          ->
            ( global prefix o.name,
              layers,
              List.rev (Wire_gen.Records.member_name m :: names),
              false )
        | Some _ -> refuse "the fold path %S names a field no fold reads" path
        | None -> refuse "the fold path %S names no field %S" path leaf)
    | c :: rest -> (
        match member r c with
        | Some
            (Wire_gen.Records.Sub
               { sub = { path = Some p; _ } as sub; presence; _ } as m) ->
            let layer =
              Option.map (fun (o : output) -> global prefix o.name) presence
            in
            go
              (global prefix (String.concat "_" p))
              (Wire_gen.Records.record_of_sub views sub)
              (Option.to_list layer @ layers)
              (Wire_gen.Records.member_name m :: names)
              rest
        | Some _ ->
            refuse "the fold path %S goes through %S, which holds no record"
              path c
        | None -> refuse "the fold path %S names no field %S" path c)
  in
  go "" views.root [] [] steps

(* The text of a path, its steps, and whether they are the codec's names. *)
let path_steps = function
  | Accessors p -> (p, String.split_on_char '.' p, false)
  | Fields names -> (String.concat "." names, names, true)

(* The bytes from the start of a record to the gate of its case [first],
   where only fields at constant offsets come before it. *)
let case_offset (plan : plan) (first : output) =
  let rec go at = function
    | Gate (_, p, _, _) :: _ when p.id = first.id -> Some at
    | Prefix (_, size) :: rest -> go (at + size) rest
    | (Test _ | Act _) :: rest -> go at rest
    | _ -> None
  in
  go 0 plan.nodes

(* A scalar output [o] of the field [f], as a fold hands it out. *)
let case_scalar (f : field) o =
  {
    Scan_module.out = o;
    carry = View_module.typed f;
    wide = Wire.Private.Layout.is_word f.store;
  }

(* The tag the default case of [sw] carries, an output of [plan]; none
   where [sw] has no default case. *)
let case_tag ~codec (plan : plan) (sw : switch) path =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  if List.for_all (fun (a : arm) -> Option.is_some a.tag) sw.arms then None
  else
    match sw.on with
    | Wire.Private.Types.Ref (_, v) -> (
        match List.find_opt (fun (o : output) -> o.id = v) plan.outputs with
        | Some o -> Some (case_scalar sw.tag o)
        | None ->
            refuse
              "the fold path %S names a casetype with a default case, whose \
               tag is a field of its own"
              path)
    | _ ->
        refuse
          "the fold path %S names a union with a default case whose tag is an \
           expression"
          path

(* The case of [a], its body as the views [view_arms] hold it, at [at] bytes
   from the record's start. *)
let case_of ~codec (plan : plan) (views : Wire_gen.Records.t) view_arms ~at path
    (a : arm) =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let output_named n =
    match List.find_opt (fun (o : output) -> o.name = n) plan.outputs with
    | Some o -> o
    | None -> refuse "the fold path %S names a field no fold reads" path
  in
  let body =
    match List.find (fun ((b : arm), _) -> b.ctor = a.ctor) view_arms with
    | _, Wire_gen.Records.Nothing -> Scan_module.No_body
    | _, Value ({ output = Some o; _ } as f) ->
        Scalar (case_scalar f (output_named o.name))
    | _, Value _ -> refuse "the fold path %S names a case no fold reads" path
    | _, Held sub ->
        if
          Wire_gen.Records.carries_stop views
            (Wire_gen.Records.record_of_sub views sub)
        then
          refuse
            "the fold path %S names a case holding a record that reads to the \
             end of its window"
            path;
        View { view = View_module.module_name views sub; at }
    | _, Span_bytes { slice; _ } ->
        (* Sized by the fields before it, as this plan binds them. *)
        Bytes_at
          {
            slice;
            at;
            size = Option.get (Wire_gen.Records.case_span plan.nodes a);
          }
  in
  {
    Scan_module.ctor = a.ctor;
    default_case = Option.is_none a.tag;
    present = a.presence;
    body;
  }

(* The argument of a fold for the casetype or union [m] of the root that
   [path] names: the case its tag selects, a constructor of its variant
   carrying the view of its body, as its accessor answers it. *)
let choice_arg ~codec (plan : plan) (views : Wire_gen.Records.t) path m =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let name, md, path_of, view_arms =
    match m with
    | Wire_gen.Records.Choice { name; module_name; switch; arms } ->
        (name, module_name, switch.path, arms)
    | _ -> assert false
  in
  let sw = List.find (fun (sw : switch) -> sw.path = path_of) plan.switches in
  let at =
    match case_offset plan (List.hd sw.arms).presence with
    | Some at -> at
    | None ->
        refuse
          "the fold path %S names a casetype or a union after a field of \
           variable size"
          path
  in
  let tag = case_tag ~codec plan sw path in
  let arms = List.map (case_of ~codec plan views view_arms ~at path) sw.arms in
  let arg =
    {
      Scan_module.label = name;
      value = (List.hd sw.arms).presence;
      typed = Fun.id;
      word = false;
      bit = false;
      own = None;
      default = None;
      layered = false;
      layer = None;
      cases = Some { variant = md; tag; arms };
    }
  in
  ((arg, name ^ ":" ^ md ^ ".t"), name)

(* The outputs the walk binds for [a]: for a casetype or a union, the presence
   of each case but the last, which is the one left where no other holds
   ([Scan_module.cases_text]). *)
let arg_outputs (a : Scan_module.arg) =
  let rec tested : Scan_module.case list -> _ = function
    | [] | [ _ ] -> []
    | k :: rest -> k.present :: tested rest
  in
  let bodies (c : Scan_module.cases) =
    List.filter_map
      (fun (k : Scan_module.case) ->
        match k.body with
        | Scalar s -> Some s.out
        | No_body | View _ | Bytes_at _ -> None)
      c.arms
  in
  let tag (c : Scan_module.cases) =
    List.map (fun (s : Scan_module.scalar) -> s.out) (Option.to_list c.tag)
  in
  (match a.cases with
    | Some c -> tested c.arms @ bodies c @ tag c
    | None -> [ a.value ])
  @ Option.to_list a.own @ Option.to_list a.layer

(* The argument of a fold for the scalar [path], its labelled type, and the
   path by its accessors' names. *)
let scalar_arg ~codec (plan : plan) (views : Wire_gen.Records.t) path =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let path, steps, fields = path_steps path in
  let name, layers, steps, cased =
    resolve_path ~codec ~fields views path steps
  in
  let o, f, around =
    match List.assoc_opt name (placed [] plan.nodes) with
    | Some x -> x
    | None -> refuse "the fold path %S names a field no fold reads" path
  in
  let innermost p = List.find_opt p (List.rev around) in
  let is_layer (g : output) = List.mem g.name layers in
  let own =
    match (f.chosen, List.rev around) with
    | Some (_, p), _ -> Some p
    | None, g :: _ when not (is_layer g) -> Some g
    | None, _ -> None
  in
  let default =
    match (own, f.default) with
    | Some _, Some _ -> Some (View_module.typed_zero f)
    | _ -> None
  in
  let layered = List.length steps > if cased then 2 else 1 in
  let arg =
    {
      Scan_module.label = String.concat "_" steps;
      value = o;
      typed = View_module.typed f;
      word = Wire.Private.Layout.is_word f.store;
      bit = f.bit;
      own;
      default;
      layered;
      layer = innermost is_layer;
      cases = None;
    }
  in
  let typ =
    arg.label ^ ":" ^ View_module.carrier_type f
    ^ (if Option.is_some own && Option.is_none default then " option" else "")
    ^ if layered then " option" else ""
  in
  ((arg, typ), String.concat "." steps)

(* The argument of a fold for [path], its labelled type, and the path by its
   accessors' names. *)
let fold_arg ~codec plan (views : Wire_gen.Records.t) path =
  let text, steps, fields = path_steps path in
  match steps with
  | [ c ] -> (
      match List.find_opt (matches ~fields c) views.root.members with
      | Some (Wire_gen.Records.Choice _ as m) ->
          choice_arg ~codec plan views text m
      | _ -> scalar_arg ~codec plan views path)
  | _ -> scalar_arg ~codec plan views path

let fold_of ~codec plan views (spec : spec) =
  let args = List.map (fold_arg ~codec plan views) spec.paths in
  let paths = List.map snd args and args = List.map fst args in
  let rec distinct = function
    | [] -> ()
    | (p, (a : Scan_module.arg)) :: rest -> (
        match
          List.find_opt
            (fun (_, (b : Scan_module.arg)) -> b.label = a.label)
            rest
        with
        | Some (q, _) ->
            Fmt.kstr (refuse ~codec)
              "the fold paths %S and %S define the same label ~%s" p q a.label
        | None -> distinct rest)
  in
  distinct (List.combine paths (List.map fst args));
  let used = List.concat_map (fun (a, _) -> arg_outputs a) args in
  let selected =
    List.filter
      (fun (o : output) -> List.exists (fun (u : output) -> u.id = o.id) used)
      plan.outputs
  in
  {
    spec;
    paths;
    scan = { name = spec.name; selected; args = List.map fst args };
    types = List.map snd args;
  }

(* The walk's fold and views. Accessors are named apart from the module's
   values and from the walks of its fold. *)
let checked_walk ~codec ~record ~folds ~reduces c = function
  | Error _ -> None
  | Ok plan ->
      let reserved =
        (if Option.is_none record then [] else record_values)
        @ List.concat_map fold_names folds
      in
      let s = Gen.to_struct c in
      let reduces =
        List.map (fun r -> (r, Reduce_module.check ~codec s plan r)) reduces
      in
      let views =
        match planned (fun () -> Wire_gen.Records.v ~reserved c) with
        | views -> views
        | exception Unsupported reason -> refuse ~codec reason
      in
      let folds = List.map (fold_of ~codec plan views) folds in
      Some
        { plan; folds; reduces; ranges = Wire.Private.Reduce.fields s; views }

(* A reduction's walks are named as a fold's of its name. *)
let reduce_spec (r : Reduce_module.t) = { name = r.name; paths = [] }

let v ?(target = `OCaml) ?(simd = false) ?(maps = []) ?(folds = [])
    ?(reduces = []) ~require ~codec c =
  let typs = List.map (fun (path, _, typ) -> (path, typ)) maps in
  let record = record_part ~maps:typs c in
  let walk = walk_part ~maps c in
  let require = if folds <> [] || reduces <> [] then `Walk else require in
  (match (require, record, walk) with
  | `Record, Error reason, _ | `Walk, _, Error reason -> refuse ~codec reason
  | `Any, Error _, Error reason -> refuse ~codec reason
  | _ -> ());
  let record = Result.to_option record in
  Option.iter (clash ~codec) record;
  check_names ~codec ~record:(Option.is_some record)
    (folds @ List.map reduce_spec reduces);
  if simd && target <> `OxCaml then
    refuse ~codec "~simd needs the OxCaml target";
  (match walk with
  | Ok plan when folds <> [] && plan.inputs <> [] ->
      refuse ~codec "a fold of a record with input parameters"
  | Ok plan when reduces <> [] && plan.inputs <> [] ->
      refuse ~codec "a reduction of a record with input parameters"
  | _ -> ());
  let walk = checked_walk ~codec ~record ~folds ~reduces c walk in
  let plan =
    match (record, walk) with
    | Some (plan, _), _ -> plan
    | None, Some w -> w.plan
    | None, None -> assert false
  in
  { codec; name = plan.record; target; simd; maps; record; walk }

let wide t =
  (match t.record with Some (plan, _) -> plan.wide | None -> false)
  || match t.walk with Some w -> w.plan.wide | None -> false

(* {1 The implementation} *)

let text f =
  let b = Buffer.create 4096 in
  let ppf = Format.formatter_of_buffer b in
  f ppf;
  Format.pp_print_flush ppf ();
  Buffer.contents b

(* The accessor of each field in a module with no walk. *)
let record_accessors plan =
  let names =
    accessors ~reserved:Wire_gen.Records.root_names (all_fields plan)
  in
  fun (f : field) -> List.assoc f.label names

(* The folds of the module, then its [check], which answers a view of the
   walk's [check']. *)
(* The lanes of the reductions: on OxCaml with [~simd:true], for a record
   every [min_size] bytes of which pass its check. *)
let reduce_lanes t w =
  match t.record with
  | Some (plan, _)
    when t.simd && t.target = `OxCaml
         && Sset.is_empty (Emitter.live plan ~outputs:[])
         && List.for_all
              (fun (f : field) ->
                f.checks = [] && Option.is_none f.enum
                && (Option.is_none f.map || f.bit))
              (all_fields plan) ->
      let field n = List.assoc_opt n w.ranges in
      Some (lane, fun e -> Wire.Private.Reduce.int_range ~field e)
  | _ -> None

let fold_and_check t w =
  let size = w.views.Wire_gen.Records.size in
  let lanes = reduce_lanes t w in
  text (fun ppf ->
      Scan_module.pp_fold ppf ~name:t.name ~size
        (List.map (fun f -> f.scan) w.folds);
      if w.folds = [] && w.reduces <> [] then
        Scan_module.pp_fold_errors ppf ~size;
      List.iter
        (fun (r, fields) ->
          Reduce_module.pp_ml ?lanes ppf ~module_name:t.name ~size r fields)
        w.reduces;
      View_check.pp_check ppf w.views)

(* [check'] has a reader unless [check] tests the frame itself, no fold finds
   an error and the record's members decode. *)
let reads_check t w =
  (not (View_check.frame_only w.views))
  || w.folds <> [] || w.reduces <> [] || Option.is_none t.record

(* The folds whose walks the module writes: its own, then its reductions'. *)
let walk_folds w =
  List.map (fun f -> f.scan) w.folds
  @ List.map (fun (r, fields) -> Reduce_module.fold r fields) w.reduces

(* Whether a fold hands [f] the case of a casetype or a union, whose
   constructors the views define. *)
let hands_cases (f : Scan_module.fold) =
  List.exists (fun (a : Scan_module.arg) -> Option.is_some a.cases) f.args

(* The walks of the module, those of the folds that hand cases apart, which
   are written after the views. *)
let walks ?decide t w ~taken =
  let late, early = List.partition hands_cases (walk_folds w) in
  let walk =
    Scan_module.walks ?decide ~target:t.target ~folds:early
      ~check:(reads_check t w) ?size:w.views.size ~taken w.plan
  in
  let late =
    if late = [] then ""
    else
      Scan_module.walks ?decide ~modules:false ~target:t.target ~folds:late
        ~check:false ?size:w.views.size ~taken w.plan
  in
  (walk, late)

(* The walks, then the record's members and the views, then the walks of the
   folds that hand cases, then the fold: the walks' functions come first, as
   in the F* rendering they are compared with, and are named apart from every
   name the record defines; those that build a case's view follow the views;
   the fold calls the module's [validate] and [check]. *)
let body ?decide t =
  (* A record's [size] is a function of the record, as for any shape, bound
     last: the module's own code reads the constant. *)
  let size =
    match t.record with
    | Some _ -> "let size (_ : record) = min_size\n"
    | None -> ""
  in
  let record =
    match t.record with
    | None -> ""
    | Some (plan, size) ->
        let maps = List.map (fun (path, ocaml, _) -> (path, ocaml)) t.maps in
        let views =
          if Option.is_some t.walk then None else Some (record_accessors plan)
        in
        text (fun ppf ->
            pp_maps ppf (all_fields plan);
            pp_body ~simd:t.simd ?views ~maps ppf ~target:t.target ~plan ~size)
  in
  let walk, views, fold =
    match t.walk with
    | None -> ("", "", "")
    | Some w ->
        let taken = Hashtbl.create 64 in
        let take n = Hashtbl.replace taken n () in
        if Option.is_some t.record then List.iter take own_names;
        List.iter take Wire_gen.Records.root_names;
        List.iter
          (fun m -> take (Wire_gen.Records.member_name m))
          w.views.root.members;
        let walk, late = walks ?decide t w ~taken in
        (* Without a record's members, the module decodes and encodes the
           codec's values through its views. *)
        let values =
          if Option.is_some t.record then None
          else
            Some
              (fun (r : Wire_gen.Records.record) ->
                text (fun ppf ->
                    if r.module_name = None then
                      Value_module.ml_root ppf ~target:t.target w.views r
                    else Value_module.ml_record ppf ~target:t.target w.views r))
        in
        let views, _ = View_module.ml ?values ~target:t.target w.views in
        let views =
          if Option.is_some values then
            Value_module.helpers ~uses:(uses views) ^ views
          else views
        in
        let fold = fold_and_check t w in
        (walk, Scan_module.without_dead_bindings views ^ late, fold)
  in
  walk ^ record ^ views ^ size ^ fold

let ml ?decide t =
  let all = body ?decide t in
  (* No accessor takes a helper's name. *)
  let uses name = uses all name in
  text (fun ppf ->
      pp_header ppf ~codec:t.codec ~name:t.name ~uses;
      (* On OxCaml a 32-bit or 64-bit value is held unboxed. *)
      List.iter
        (fun m ->
          if Scan_module.mentions (m ^ ".") all || Scan_module.mentions m all
          then Fmt.pf ppf "module %s = Wire_runtime.Target.%s@\n" m m)
        [ "Int32_u"; "Int64_u" ];
      Fmt.pf ppf "@\n";
      pp_wide ppf ~codec:t.codec ~wide:(wide t) ~uses;
      (* A 32-bit integer is an [int] where the module loads. *)
      List.iter
        (fun (name, m) ->
          if uses name then
            Fmt.pf ppf
              "let %s : (Wire_runtime.%s.t, int) Type.eq =@\n\
              \  match Wire_runtime.%s.int_eq with@\n\
              \  | Some eq -> eq@\n\
              \  | None -> invalid_arg \"%s: no 32-bit int\"@\n\
               @\n"
              name m m t.name)
        [ ("uint32_eq", "UInt32"); ("sint32_eq", "SInt32") ];
      Fmt.pf ppf "%s" all)

(* {1 The interface} *)

let mli t =
  text (fun ppf ->
      (match (t.record, t.walk) with
      | Some (plan, size), _ ->
          Interface.record_preamble ppf ~target:t.target ~simd:t.simd
            ~maps:t.maps ~codec:t.codec ~plan ~size
      | None, Some w -> Interface.scan_preamble ppf ~codec:t.codec ~plan:w.plan
      | None, None -> ());
      Option.iter
        (fun (plan, size) ->
          let accessor =
            if Option.is_some t.walk then None else Some (record_accessors plan)
          in
          Interface.record_members ?accessor ppf ~target:t.target ~simd:t.simd
            ~maps:t.maps ~codec:t.codec ~plan ~size)
        t.record;
      Option.iter
        (fun w ->
          let values =
            if Option.is_some t.record then None
            else
              Some
                (fun ppf (r : Wire_gen.Records.record) ->
                  if r.module_name = None then
                    Value_module.mli_root ppf ~target:t.target w.views r
                  else Value_module.mli_record ppf ~target:t.target w.views r)
          in
          View_interface.mli ?values ppf ~target:t.target w.views;
          if w.folds <> [] then Interface.pp_folds_section ppf;
          List.iter
            (fun f ->
              Interface.pp_fold ppf ~target:t.target ~name:f.spec.name
                ~paths:f.paths ~types:f.types;
              Interface.pp_iter ppf ~target:t.target ~name:f.spec.name
                ~paths:f.paths ~types:f.types)
            w.folds;
          if w.reduces <> [] then Interface.pp_reduces_section ppf;
          List.iter (fun (r, _) -> Reduce_module.pp_mli ppf r) w.reduces)
        t.walk)

let views t = Option.map (fun w -> w.views) t.walk
