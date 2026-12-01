open Wire.Private
open Planner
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
  views : View_module.t;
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
    List.filter (fun n -> n <> "fold") View_module.root_names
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
  if not fields then View_module.member_name m = c
  else
    match m with
    | View_module.Scalar { field; _ } -> field.name = c
    | Sub { sub = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (Planner.label c)
    | Choice { switch = { path = Some p; _ }; _ } ->
        List.nth_opt (List.rev p) 0 = Some (Planner.label c)
    | Present _ | Sub _ | Bytes _ | Elements _ | Choice _ | Result _ -> false

(* The output of the scalar body of the case of the casetype or union [m] a
   step names, by its constructor lower-cased. *)
let case_output ~codec ~path m leaf =
  let arms = match m with View_module.Choice { arms; _ } -> arms | _ -> [] in
  match
    List.find_map
      (function
        | (a : arm), View_module.Value { output = Some o; _ }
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
let resolve_path ~codec ~fields (views : View_module.t) path steps =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let global prefix n = if prefix = "" then n else prefix ^ "_" ^ n in
  let member (r : View_module.record) c =
    List.find_opt (matches ~fields c) r.members
  in
  let rec go prefix r layers names = function
    | [] -> refuse "the fold path %S names no field" path
    | [ c; leaf ]
      when match member r c with
           | Some (View_module.Choice _) -> true
           | _ -> false ->
        let m = Option.get (member r c) in
        ( global prefix (case_output ~codec ~path m leaf).name,
          layers,
          List.rev (leaf :: View_module.member_name m :: names),
          true )
    | [ leaf ] -> (
        match member r leaf with
        | Some (View_module.Scalar { field = { output = Some o; _ }; _ } as m)
          ->
            ( global prefix o.name,
              layers,
              List.rev (View_module.member_name m :: names),
              false )
        | Some _ -> refuse "the fold path %S names a field no fold reads" path
        | None -> refuse "the fold path %S names no field %S" path leaf)
    | c :: rest -> (
        match member r c with
        | Some
            (View_module.Sub { sub = { path = Some p; _ } as sub; presence; _ }
             as m) ->
            let layer =
              Option.map (fun (o : output) -> global prefix o.name) presence
            in
            go
              (global prefix (String.concat "_" p))
              (View_module.record_of_sub views sub)
              (Option.to_list layer @ layers)
              (View_module.member_name m :: names)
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

(* The argument of a fold for [path], its labelled type, and the path by its
   accessors' names. *)
let fold_arg ~codec (plan : plan) (views : View_module.t) path =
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
    }
  in
  let typ =
    arg.label ^ ":" ^ View_module.carrier_type f
    ^ (if Option.is_some own && Option.is_none default then " option" else "")
    ^ if layered then " option" else ""
  in
  ((arg, typ), String.concat "." steps)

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
  let used =
    List.concat_map
      (fun ((a : Scan_module.arg), _) ->
        (a.value :: Option.to_list a.own) @ Option.to_list a.layer)
      args
  in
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
        match View_module.of_codec ~reserved c with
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
  let names = accessors ~reserved:View_module.root_names (all_fields plan) in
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
  let size = w.views.View_module.size in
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
      View_module.pp_check ppf w.views)

(* [check'] has a reader unless [check] tests the frame itself, no fold finds
   an error and the record's members decode. *)
let reads_check t w =
  (not (View_module.frame_only w.views))
  || w.folds <> [] || w.reduces <> [] || Option.is_none t.record

(* The folds whose walks the module writes: its own, then its reductions'. *)
let walk_folds w =
  List.map (fun f -> f.scan) w.folds
  @ List.map (fun (r, fields) -> Reduce_module.fold r fields) w.reduces

(* The walks, then the record's members and the views, then the fold: the
   walks' functions come first, as in the F* rendering they are compared
   with, and are named apart from every name the record defines; the fold
   calls the module's [validate] and [check]. *)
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
        List.iter take View_module.root_names;
        List.iter
          (fun m -> take (View_module.member_name m))
          w.views.root.members;
        let walk =
          Scan_module.walks ?decide ~target:t.target ~folds:(walk_folds w)
            ~check:(reads_check t w) ?size:w.views.size ~taken w.plan
        in
        (* Without a record's members, the module decodes and encodes the
           codec's values through its views. *)
        let values =
          if Option.is_some t.record then None
          else
            Some
              (fun (r : View_module.record) ->
                text (fun ppf ->
                    if r.module_name = None then
                      Value_module.ml_root ppf ~target:t.target w.views r
                    else Value_module.ml_record ppf ~target:t.target w.views r))
        in
        let ends = walk_folds w <> [] && Option.is_none w.views.size in
        let views, _ = View_module.ml ?values ~ends ~target:t.target w.views in
        let views =
          if Option.is_some values then
            Value_module.helpers ~uses:(uses views) ^ views
          else views
        in
        let fold = fold_and_check t w in
        (walk, Scan_module.without_dead_bindings views, fold)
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
                (fun ppf (r : View_module.record) ->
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
