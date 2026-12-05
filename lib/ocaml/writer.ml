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

(* A fold: the paths it hands [f], as its walk writes them and as its
   interface types them. *)
type fold = {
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

(* {2 The fold's fields}

   [Wire_gen.Parts] finds what each path names; a fold hands it [f] as the
   text of its value in its carrier. *)

(* A scalar [s] as a fold hands it out. *)
let scalar (s : Wire_gen.Parts.scalar) =
  {
    Scan_module.out = s.out;
    carry = View_module.typed s.field;
    wide = Wire.Private.Layout.is_word s.field.store;
  }

let case views (k : Wire_gen.Parts.case) =
  let body : Scan_module.case_body =
    match k.body with
    | No_body -> No_body
    | Scalar s -> Scalar (scalar s)
    | View { sub; at; _ } ->
        View { view = View_module.module_name views sub; at }
    | Bytes_at { slice; at; size } -> Bytes_at { slice; at; size }
  in
  {
    Scan_module.ctor = k.ctor;
    default_case = k.default_case;
    present = k.present;
    body;
  }

(* The argument of a fold for [a], and its labelled type. *)
let arg views : Wire_gen.Parts.arg -> Scan_module.arg * string = function
  | Value { label; field = f; value; own; default; layered; layer } ->
      let arg =
        {
          Scan_module.label;
          value;
          typed = View_module.typed f;
          word = Wire.Private.Layout.is_word f.store;
          bit = f.bit;
          own;
          default = (if default then Some (View_module.typed_zero f) else None);
          layered;
          layer;
          cases = None;
        }
      in
      let typ =
        label ^ ":" ^ View_module.carrier_type f
        ^ (if Option.is_some own && not default then " option" else "")
        ^ if layered then " option" else ""
      in
      (arg, typ)
  | Cases { label; value; cases = c } ->
      let arg =
        {
          Scan_module.label;
          value;
          typed = Fun.id;
          word = false;
          bit = false;
          own = None;
          default = None;
          layered = false;
          layer = None;
          cases =
            Some
              {
                variant = c.variant;
                tag = Option.map scalar c.tag;
                arms = List.map (case views) c.arms;
              };
        }
      in
      (arg, label ^ ":" ^ c.variant ^ ".t")

let fold views (f : Wire_gen.Parts.resolved) =
  let args = List.map (arg views) f.args in
  {
    paths = f.paths;
    scan = { name = f.name; selected = f.selected; args = List.map fst args };
    types = List.map snd args;
  }

let v ?(target = `OCaml) ?(simd = false) ?maps ?folds ?reduces ?require c =
  let codec = (Gen.to_struct c).name in
  let parts =
    Wire_gen.Parts.v ~by:"Wire_ocaml" ?require ~simd
      ?maps:(Option.map (List.map (fun (path, _, typ) -> (path, typ))) maps)
      ?folds ?reduces
      ~before_walk:(fun () ->
        if simd && target <> `OxCaml then
          refuse ~codec "~simd needs the OxCaml target")
      c
  in
  let walk =
    Option.map
      (fun (w : Wire_gen.Parts.walk) ->
        {
          plan = w.plan;
          folds = List.map (fold w.views) w.folds;
          reduces = w.reduces;
          ranges = w.ranges;
          views = w.views;
        })
      parts.walk
  in
  {
    codec;
    name = (Wire_gen.Parts.plan parts).record;
    target;
    simd;
    maps = Option.value maps ~default:[];
    record = parts.record;
    walk;
  }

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
        if Option.is_some t.record then List.iter take Wire_gen.Parts.own_names;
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
              Interface.pp_fold ppf ~target:t.target ~name:f.scan.name
                ~paths:f.paths ~types:f.types;
              Interface.pp_iter ppf ~target:t.target ~name:f.scan.name
                ~paths:f.paths ~types:f.types)
            w.folds;
          if w.reduces <> [] then Interface.pp_reduces_section ppf;
          List.iter (fun (r, _) -> Reduce_module.pp_mli ppf r) w.reduces)
        t.walk)

let views t = Option.map (fun w -> w.views) t.walk
