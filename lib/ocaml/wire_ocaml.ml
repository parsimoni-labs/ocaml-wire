open Wire.Private
open Layout
module T = Types
open Planner
open Emitter
open Record_module
open Scan_module

(* The generator is built in phases, one module each, in dependency order:
   [Planner] (a codec read as a plan of nodes), [Emitter] (the checks and reads
   of a plan as OCaml text), then the parts of the one module of a codec,
   [Record_module] (a fixed record's members), [Scan_module] (the walks and
   folds) and [View_module] (the views), which [Writer] puts together with
   their interface ([Interface]). This module holds the interface. *)

type target = [ `OCaml | `OxCaml ]
type map = { path : string; ocaml : string; typ : Planner.typ }

let map path ~typ m = { path; ocaml = typ; typ = Typ m }
let named = Option.map (List.map (fun m -> (m.path, m.ocaml, m.typ)))
let outputs = scanner_fields

module Views = struct
  type t = { module_name : string option; members : member list }

  and member =
    | Int of { name : string; output : string; carrier : string option }
    | Num of { name : string; output : string; bits : string }
    | Bool of { name : string; output : string }
    | Record of { name : string; presence : string option; view : t }
    | Bytes of { name : string; slice : bool }
    | Uint of { name : string }
    | Elements of { name : string }
    | Cases of { name : string; module_name : string; arms : case list }

  and case = {
    ctor : string;
    tag : int option;
    present : string;
    body : member option;
  }

  (* The function from the value of a number, as its accessor answers it, to
     the [int64] a fold holds it as. *)
  let bits_of (kind : Layout.num) ~bytes =
    match (kind, bytes) with
    | Uint, _ -> "(fun x -> Int64.of_int (Wire_runtime.UInt63.to_int x))"
    | Uint64, _ -> "Wire_runtime.UInt64.to_int64"
    | Sint64, _ -> "Fun.id"
    | Float, 4 ->
        "(fun x -> Int64.logand (Int64.of_int32 (Wire_runtime.Float32.to_bits \
         x)) 0xFFFF_FFFFL)"
    | Float, _ -> "Int64.bits_of_float"

  (* The outputs of a record reached by the path [prefix] are named after it,
     with the field's name as the folds hand it out, unescaped. *)
  let v c =
    let t =
      Option.get
        (Writer.views (Writer.v ~require:`Walk ~codec:(Gen.to_struct c).name c))
    in
    let global prefix name =
      if prefix = "" then name else prefix ^ "_" ^ name
    in
    let scalar prefix name (field : field) =
      let o = Option.get field.output in
      match field with
      | { bit = true; _ } ->
          Int { name; output = global prefix o.name; carrier = Some "Bool" }
      | { store = Num { kind; bytes; _ }; _ } ->
          Num
            { name; output = global prefix o.name; bits = bits_of kind ~bytes }
      | _ ->
          Int
            {
              name;
              output = global prefix o.name;
              carrier = Option.map fst (View_module.carrier field);
            }
    in
    let rec view prefix (r : View_module.record) =
      {
        module_name = r.module_name;
        members =
          List.filter_map
            (function
              | View_module.Scalar { name; field } ->
                  Some (scalar prefix name field)
              | View_module.Bytes { name; uint = Some _; _ } ->
                  Some (Uint { name })
              | View_module.Elements { name; _ } -> Some (Elements { name })
              | View_module.Result _ ->
                  (* An output parameter, which no fold hands out. *)
                  None
              | View_module.Choice { name; module_name; arms; _ } ->
                  let case ((a : arm), body) =
                    {
                      ctor = a.ctor;
                      tag = a.tag;
                      present = global prefix a.presence.name;
                      body =
                        (match body with
                        | View_module.Nothing -> None
                        | Value f -> Some (scalar prefix "" f)
                        | Span_bytes { slice; _ } ->
                            Some (Bytes { name = ""; slice })
                        | Held sub ->
                            Some
                              (Record
                                 {
                                   name = "";
                                   presence = None;
                                   view =
                                     view
                                       (global prefix
                                          (String.concat "_"
                                             (Option.get sub.path)))
                                       (List.find
                                          (fun (r : View_module.record) ->
                                            r.id = sub.codec_id)
                                          t.records);
                                 }));
                    }
                  in
                  Some (Cases { name; module_name; arms = List.map case arms })
              | View_module.Bytes { name; slice; _ } ->
                  Some (Bytes { name; slice })
              | Present { name; presence } ->
                  Some (Bool { name; output = global prefix presence.name })
              | Sub { name; sub; presence } ->
                  let path = String.concat "_" (Option.get sub.path) in
                  Some
                    (Record
                       {
                         name;
                         presence =
                           Option.map
                             (fun (o : output) -> global prefix o.name)
                             presence;
                         view =
                           view (global prefix path)
                             (List.find
                                (fun (r : View_module.record) ->
                                  r.id = sub.codec_id)
                                t.records);
                       }))
            r.members;
      }
    in
    view "" t.root
end

let fstar ?fields ~codec c =
  try Fstar_module.modules ?fields ~codec c
  with Unsupported why -> refuse ~codec why

(* {1 The generator} *)

(* The compiler the generator runs on, which is the one that builds what it
   writes. *)
let building : target =
  match Sys.ocaml_release.extra with Some (_, "ox") -> `OxCaml | _ -> `OCaml

type 'r fold = {
  fold_name : string;
  paths : 'r Wire.Codec.t -> Writer.path list;
}

let fold_paths ?(name = "fold") paths =
  {
    fold_name = name;
    paths = (fun _ -> List.map (fun p -> Writer.Accessors p) paths);
  }

let fold ?(name = "fold") fields =
  {
    fold_name = name;
    paths = (fun c -> List.map (fun p -> Writer.Fields p) (Gen.paths c fields));
  }

let spec ~codec c fold =
  {
    Writer.name = fold.fold_name;
    paths = (try fold.paths c with Invalid_argument why -> refuse ~codec why);
  }

type reduce = Reduce_module.t

type reduction = Reduce_module.packed =
  | R : 'a Wire.Private.Reduce.t -> reduction

let reduce ?(name = "reduce") r =
  Reduce_module.v ~name (Wire.Private.Reduce.v r)

let reduction (r : reduce) = (r.name, r.reduction)

type t =
  | T : {
      name : string;
      target : target;
      simd : bool;
      folds : 'r fold list;
      reduces : reduce list;
      maps : map list option;
      codec : 'r Wire.Codec.t;
    }
      -> t

let writer (T t) =
  let require =
    if t.simd || Option.is_some t.maps then `Record
    else if t.folds <> [] || t.reduces <> [] then `Walk
    else `Any
  in
  let codec = (Gen.to_struct t.codec).name in
  Writer.v ~target:t.target ~simd:t.simd ?maps:(named t.maps)
    ~folds:(List.map (spec ~codec t.codec) t.folds)
    ~reduces:t.reduces ~require ~codec t.codec

let v ?name ?(target = building) ?(simd = false) ?(folds = []) ?(reduces = [])
    ?maps codec =
  let name =
    match name with
    | Some n -> n
    | None ->
        String.lowercase_ascii
          (View_module.module_of_codec (Gen.to_struct codec).name)
  in
  let t = T { name; target; simd; folds; reduces; maps; codec } in
  (* Refused when declared, not when printed. *)
  ignore (writer t : Writer.t);
  t

let declared = v
let name (T t) = t.name
let to_ml t = Writer.ml (writer t)
let to_mli t = Writer.mli (writer t)

(* {2 The generator's command line} *)

let usage =
  "usage: gen.exe FILE...\n\
   Writes each FILE, <name>.ml or <name>.mli, the module or the interface of \
   the module <name>."

let fail fmt =
  Fmt.kstr
    (fun msg ->
      Fmt.epr "%s: %s@.%s@." Sys.executable_name msg usage;
      exit 2)
    fmt

(* The module a file is written from and which of its texts it holds:
   [stack.mli] is the interface of [stack]. *)
let target_of file =
  let base = Filename.basename file in
  match String.split_on_char '.' base with
  | stem :: "ml" :: _ -> (stem, `Ml)
  | stem :: "mli" :: _ -> (stem, `Mli)
  | _ -> fail "%s: not a .ml or .mli file" file

let write file text =
  let oc = open_out_bin file in
  output_string oc text;
  close_out oc

let main ts =
  let files = List.tl (Array.to_list Sys.argv) in
  if files = [] then fail "no file to write";
  let texts =
    List.map
      (fun file ->
        let stem, kind = target_of file in
        match List.find_opt (fun t -> name t = stem) ts with
        | None ->
            fail "%s: no module %s among %s" file stem
              (String.concat ", " (List.map name ts))
        | Some t -> (
            match kind with `Ml -> (file, to_ml t) | `Mli -> (file, to_mli t)))
      files
  in
  List.iter (fun (file, text) -> write file text) texts

(* {1 The generated module} *)

module type RECORD = sig
  type t
  type record

  val size : record -> int
  val pp : Format.formatter -> record -> unit
end

module type S = sig
  include RECORD

  val min_size : int
  val validate : bytes -> off:int -> (unit, Wire.Error.t) result
  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  val encode : record -> bytes -> off:int -> unit
end

module type FIXED = sig
  include S

  val check : bytes -> off:int -> (t, Wire.Error.t) result
end

module type VARIABLE = sig
  include S

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
end

module type FOLD = sig
  type 'r visitor

  val fold :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    bytes ->
    init:'acc ->
    f:('acc -> 'acc visitor) ->
    ('acc, Wire.Error.t * 'acc) result

  val iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    f:unit visitor ->
    (unit, Wire.Error.t) result
end

(* {1 The plan, for other backends} *)

module Plan = struct
  type nonrec kind = kind = Constraint | Enum of int list | Tag | Where
  type nonrec check = check = { cond : bool T.expr; kind : kind }

  type nonrec output = output = {
    id : string;
    name : string;
    is_bool : bool;
    wire_width : int;
    signed : bool;
    num : Layout.num option;
  }

  type nonrec field = field = {
    id : string;
    name : string;
    label : string;
    offset : int;
    store : store;
    checks : check list;
    enum : (string * int list) option;
    map : string option;
    bit : bool;
    default : int64 option;
    chosen : (bool T.expr * output) option;
    output : output option;
  }

  type nonrec tail = tail = All | Zeros | Nul | Each of string * bool T.expr

  type nonrec sub = sub = {
    var : string;
    path : string list option;
    codec_id : int;
    codec_name : string;
    fixed_size : int option;
    codec : T.struct_;
  }

  type nonrec node = node =
    | Prefix of field list * int
    | Span of int T.expr
    | Gate of bool T.expr * output * output list * node list
    | Region of int T.expr * bool * node list
    | Test of bool T.expr
    | Tail of tail * string
    | Elems of elems
    | Act of act

  and elems = Planner.elems = {
    size : int T.expr;
    stride : int;
    body : node list;
    elem : sub option;
  }

  and act = Planner.act = {
    field : field;
    back : int;
    sets : string list;
    body : stmt list;
  }

  and stmt = Planner.stmt =
    | Bind of string * int T.expr
    | Return of bool T.expr
    | Abort
    | Cond of bool T.expr * stmt list * stmt list

  type nonrec arm = arm = {
    ctor : string;
    tag : int option;
    presence : output;
    span : bool option;
  }

  type nonrec switch = switch = {
    path : string list option;
    on : int T.expr;
    tag : field;
    own : bool;
    arms : arm list;
  }

  type t = plan

  let switches (t : t) = t.switches
  let case_span = View_module.case_span
  let switch_of = switch_of

  type nonrec syntax = syntax = {
    test : bool T.expr -> string;
    value : int T.expr -> string;
    ite : string -> string -> string -> string;
  }

  let act_ok = act_ok
  let act_value sx v stmts = fst (act_value sx v stmts)
  let without_acts (t : t) = { t with nodes = without_acts t.nodes }
  let inputs (t : t) = t.inputs
  let results (t : t) = t.results

  module Facts = struct
    type t = facts

    let empty = no_facts
    let assume = assume
    let simplify = simplify
  end

  let v c =
    match codec_plan c with
    | plan -> plan
    | exception Unsupported why -> invalid_arg why

  let nodes t = t.nodes
  let where_placed = where_placed
  let defaulted = defaulted
  let chooses = chooses
  let checked = checked
  let elems_checked = elems_checked
  let elems_whole = elems_whole
  let outputs t = t.outputs

  type nonrec pos = pos = { var : string option; at : int }
  type values = Decision.values

  type bound = Decision.bound =
    | Next
    | Hoisted
    | Checked of {
        negative : bool;
        cancelled : (int T.expr * int T.expr) option;
      }

  type choice = Decision.choice =
    | Run of int option
    | If of bool T.expr * choice * choice

  type join = Decision.join = Joined | Copied
  type short_frames = Decision.short_frames = Apart | Inline

  type decision = Decision.t =
    | Walk of { name : string; values : values; known : int }
    | Prefix_bound of { at : pos; window : string; bytes : int; tested : bool }
    | Span_bound of {
        size : int T.expr;
        at : pos;
        window : string;
        size_var : string;
        bound : bound;
      }
    | Shared_words of {
        at : int;
        constant : bool;
        lo : int;
        hi : int;
        window : string;
        fields : (int * int) list;
        held : int list;
        loads : int list;
      }
    | Word_range of {
        at : pos;
        window : string;
        first : string;
        second : string;
        lo : int;
        hi : int;
      }
    | Dispatch of {
        at : pos;
        window : string;
        cases : int;
        conditions : bool T.expr list;
        choice : choice;
        join : join;
        hoisted : int T.expr option;
      }
    | Cut of { name : string; window : string; known : int }
    | Frame_loop of {
        name : string;
        need : int;
        frames : int;
        short : short_frames option;
        ahead : (string * int * int) list;
      }

  let pp_decision = Decision.pp

  let decisions ?(target = `OCaml) ?folds c =
    let acc = ref [] in
    let decide d = acc := d :: !acc in
    ignore (Writer.ml ~decide (writer (declared ~target ?folds c)));
    List.rev !acc

  let select t names =
    match selected t names with
    | outputs -> outputs
    | exception Unsupported why -> invalid_arg why

  let slot_depth = slot_depth
  let slots t outputs = slots t outputs

  let live t outputs =
    let live = live t ~outputs:(List.map (fun (o : output) -> o.id) outputs) in
    fun v -> Sset.mem v live

  module Scope = struct
    type nonrec t = { ranges : (int * int) Smap.t; facts : facts }

    let v (plan : plan) = { ranges = plan.ranges; facts = no_facts }
    let facts s = s.facts

    let refine s conditions =
      let ranges, facts = refined s.ranges s.facts conditions in
      { ranges; facts }

    let range s e = range s.ranges e
    let wide s e = past_native s.ranges e
    let nonnegative s e = nonnegative_in s.ranges s.facts e

    let forget (plan : plan) s vars =
      {
        ranges =
          List.fold_left
            (fun r v ->
              match Smap.find_opt v plan.ranges with
              | Some range -> Smap.add v range r
              | None -> r)
            s.ranges vars;
        facts = no_facts;
      }
  end

  let conditions f = List.map (fun c -> c.cond) f.checks
  let word_range = word_range
  let range (t : t) e = range t.ranges e

  type tree = Dispatch_tree.tree = { tid : int; node : tnode }

  and tnode = Dispatch_tree.tnode =
    | Leaf of int option
    | Branch of bool T.expr * tree * tree

  let gates facts nodes =
    Dispatch_tree.gate_run ~lower:(simplify facts) facts nodes

  let decide = Dispatch_tree.decide

  let shared tree =
    let shared, case_shared, _ = Dispatch_tree.reach tree in
    (shared, case_shared)

  type member = View_module.member =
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
    | Result of { name : string; field : field }

  and bytes_at = View_module.bytes_at = Fixed of field | Sized of node

  and body = View_module.body =
    | Value of field
    | Held of sub
    | Span_bytes of { at : bytes_at; slice : bool }
    | Nothing

  type record = View_module.record = {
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

  type records = View_module.t = {
    root : record;
    records : record list;
    size : int option;
  }

  let records ?reserved c =
    match View_module.of_codec ?reserved c with
    | r -> r
    | exception Unsupported why -> invalid_arg why

  let settable = View_module.settable
  let carries_stop = View_module.carries_stop
end
