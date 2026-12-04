open Wire.Private
open Layout
module T = Types
open Wire_gen.Plan
open Legacy_planner
open Record_module
open Scan_module

(* The generator is built in phases, one module each, in dependency order:
   [Wire_gen.Plan] (a codec read as a plan of nodes), [Emitter] (the checks and reads
   of a plan as OCaml text), then the parts of the one module of a codec,
   [Record_module] (a fixed record's members), [Scan_module] (the walks and
   folds) and [View_module] (the views), which [Writer] puts together with
   their interface ([Interface]). This module holds the interface. *)

type target = [ `OCaml | `OxCaml ]
type map = { path : string; ocaml : string; typ : Wire_gen.Plan.typ }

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
    let t = Option.get (Writer.views (Writer.v ~require:`Walk c)) in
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
    let rec view prefix (r : Wire_gen.Records.record) =
      {
        module_name = r.module_name;
        members =
          List.filter_map
            (function
              | Wire_gen.Records.Scalar { name; field } ->
                  Some (scalar prefix name field)
              | Wire_gen.Records.Bytes { name; uint = Some _; _ } ->
                  Some (Uint { name })
              | Wire_gen.Records.Elements { name; _ } ->
                  Some (Elements { name })
              | Wire_gen.Records.Result _ ->
                  (* An output parameter, which no fold hands out. *)
                  None
              | Wire_gen.Records.Choice { name; module_name; arms; _ } ->
                  let case ((a : arm), body) =
                    {
                      ctor = a.ctor;
                      tag = a.tag;
                      present = global prefix a.presence.name;
                      body =
                        (match body with
                        | Wire_gen.Records.Nothing -> None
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
                                          (fun (r : Wire_gen.Records.record) ->
                                            r.id = sub.codec_id)
                                          t.records);
                                 }));
                    }
                  in
                  Some (Cases { name; module_name; arms = List.map case arms })
              | Wire_gen.Records.Bytes { name; slice; _ } ->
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
                                (fun (r : Wire_gen.Records.record) ->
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

(* A fold and a reduction as the writer reads them, and as declared for
   every language ({!gen}). *)
type 'r fold = { parts : 'r Wire_gen.Parts.fold; gen : 'r Wire_gen.fold }

let fold_paths ?name paths =
  {
    parts = Wire_gen.Parts.fold_paths ?name paths;
    gen = Wire_gen.fold_paths ?name paths;
  }

let fold ?name fields =
  { parts = Wire_gen.Parts.fold ?name fields; gen = Wire_gen.fold ?name fields }

type reduce = { reduce : Reduce_module.t; declared : Wire_gen.reduce }

type reduction = Reduce_module.packed =
  | R : 'a Wire.Private.Reduce.t -> reduction

let reduce ?name r =
  { reduce = Wire_gen.Parts.reduce ?name r; declared = Wire_gen.reduce ?name r }

let reduction r = (r.reduce.name, r.reduce.reduction)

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
  Writer.v ~target:t.target ~simd:t.simd ?maps:(named t.maps)
    ~folds:(List.map (fun f -> f.parts) t.folds)
    ~reduces:(List.map (fun r -> r.reduce) t.reduces)
    t.codec

let v ?name ?(target = building) ?(simd = false) ?(folds = []) ?(reduces = [])
    ?maps codec =
  let name =
    match name with
    | Some n -> n
    | None ->
        String.lowercase_ascii
          (Wire_gen.Records.module_of_codec (Gen.to_struct codec).name)
  in
  let t = T { name; target; simd; folds; reduces; maps; codec } in
  (* Refused when declared, not when printed. *)
  ignore (writer t : Writer.t);
  t

let declared = v
let name (T t) = t.name
let to_ml t = Writer.ml (writer t)

type codec = Codec : 'r Wire.Codec.t -> codec

let codec (T t) = Codec t.codec

let gen (T t) =
  let map m =
    let (Typ wire) = m.typ in
    Wire_gen.map m.path ~typ:m.ocaml wire
  in
  Wire_gen.v ~name:t.name ~simd:t.simd
    ~folds:(List.map (fun f -> f.gen) t.folds)
    ~reduces:(List.map (fun r -> r.declared) t.reduces)
    ?maps:(Option.map (List.map map) t.maps)
    t.codec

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

module Plan = Wire_gen.Plan

module Legacy_planner = struct
  type syntax = Legacy_planner.syntax = {
    test : bool T.expr -> string;
    value : int T.expr -> string;
    ite : string -> string -> string -> string;
  }

  let act_ok = Legacy_planner.act_ok
  let act_value sx v stmts = fst (Legacy_planner.act_value sx v stmts)

  type pos = Decision.pos = { var : string option; at : int }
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
end
