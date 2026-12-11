open Wire.Private
open Layout
module T = Types
open Wire_gen.Plan

(* The module of a codec is the code tree {!Wire_gen.ir} lowers for the
   target, printed by [Print_ocaml]. *)

type target = [ `OCaml | `OxCaml ]
type map = Wire_gen.map

let map = Wire_gen.map

let outputs c =
  match Wire_gen.Parts.walk_plan c with
  | plan -> List.map (fun (o : output) -> (o.name, o.is_bool)) plan.outputs
  | exception Unsupported why ->
      Wire_gen.Parts.refuse ~by:"Wire_ocaml" ~codec:(Gen.to_struct c).name why

module Views = struct
  type t = { module_name : string option; members : member list }

  and member =
    | Int of {
        name : string;
        output : string;
        carrier : string option;
        presence : string option;
      }
    | Num of {
        name : string;
        output : string;
        bits : string;
        presence : string option;
      }
    | Record of { name : string; presence : string option; view : t }
    | Bytes of { name : string; slice : bool; presence : string option }
    | Uint of { name : string; presence : string option }
    | Elements of { name : string; presence : string option }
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

  (* The module of the type of an integer field's accessor, where it is not
     [int]. *)
  let carrier (f : field) =
    match f.store with
    | Int { width = (8 | 16 | 32) as w; signed; _ } ->
        Fmt.kstr Option.some "Wire_runtime.%sInt%d"
          (if signed then "S" else "U")
          w
    | Int _ | Bits _ | Bytes _ | Num _ -> None

  (* The outputs of a record reached by the path [prefix] are named after it,
     with the field's name as the folds hand it out, unescaped. *)
  let v c =
    let t =
      (Option.get (Wire_gen.Parts.v ~by:"Wire_ocaml" ~require:`Walk c).walk)
        .views
    in
    let global prefix name =
      if prefix = "" then name else prefix ^ "_" ^ name
    in
    let scalar prefix name ?(presence : output option) (field : field) =
      let o = Option.get field.output in
      let output = global prefix o.name in
      let presence =
        Option.map (fun (p : output) -> global prefix p.name) presence
      in
      match field with
      | { bit = true; _ } ->
          Int { name; output; carrier = Some "Bool"; presence }
      | { store = Num { kind; bytes; _ }; _ } ->
          Num { name; output; bits = bits_of kind ~bytes; presence }
      | _ -> Int { name; output; carrier = carrier field; presence }
    in
    let rec view prefix (r : Wire_gen.Records.record) =
      let output = Option.map (fun (p : output) -> global prefix p.name) in
      {
        module_name = r.module_name;
        members =
          List.filter_map
            (function
              | Wire_gen.Records.Scalar { name; field; presence } ->
                  Some (scalar prefix name ?presence field)
              | Wire_gen.Records.Bytes { name; uint = Some _; presence; _ } ->
                  Some (Uint { name; presence = output presence })
              | Wire_gen.Records.Elements { name; presence; _ } ->
                  Some (Elements { name; presence = output presence })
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
                            Some (Bytes { name = ""; slice; presence = None })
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
              | Wire_gen.Records.Bytes { name; slice; presence; _ } ->
                  Some (Bytes { name; slice; presence = output presence })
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

(* {1 The generator} *)

(* The compiler the generator runs on, which is the one that builds what it
   writes. *)
let building : target =
  match Sys.ocaml_release.extra with Some (_, "ox") -> `OxCaml | _ -> `OCaml

let lang = function
  | `OCaml -> Wire_gen.Target.ocaml
  | `OxCaml -> Wire_gen.Target.oxcaml

type 'r fold = 'r Wire_gen.fold

let fold = Wire_gen.fold

type reduce = Wire_gen.reduce

let reduce = Wire_gen.reduce

type t = { gen : Wire_gen.t; target : target; tree : Wire_gen.Ir.modl }

(* [f ()], its refusal named after [by] where {!Wire_gen.v} names itself. *)
let refusing ~by f =
  let prefix = "Wire_gen:" in
  try f ()
  with Invalid_argument msg when String.starts_with ~prefix msg ->
    let n = String.length prefix in
    invalid_arg (by ^ ":" ^ String.sub msg n (String.length msg - n))

let v ?name ?(target = building) ?(simd = false) ?(folds = []) ?(reduces = [])
    ?maps codec =
  let gen =
    refusing ~by:"Wire_ocaml" (fun () ->
        Wire_gen.v ?name ~simd ~folds ~reduces ?maps codec)
  in
  if simd && target <> `OxCaml then
    Wire_gen.Parts.refuse ~by:"Wire_ocaml" ~codec:(Gen.to_struct codec).name
      "~simd needs the OxCaml target";
  { gen; target; tree = Wire_gen.ir (lang target) gen }

let name t = Wire_gen.name t.gen
let gen t = t.gen
let to_ml t = Print_ocaml.ml (lang t.target) t.tree
let to_mli t = Print_ocaml.mli (lang t.target) t.tree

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
module Print = Print_ocaml
