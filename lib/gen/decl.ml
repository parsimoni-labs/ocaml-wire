type path = Parts.path = Accessors of string | Fields of string list

type 'r fold = 'r Parts.fold = {
  name : string;
  paths : 'r Wire.Codec.t -> path list;
}

let fold = Parts.fold
let fold_paths = Parts.fold_paths

type reduction = Parts.reduction = R : 'a Wire.Private.Reduce.t -> reduction
type reduce = Parts.reduce = { name : string; reduction : reduction }

let reduce = Parts.reduce

type typ = Plan.typ = Typ : 'a Wire.typ -> typ
type map = { path : string; typ : string; wire : typ }

let map path ~typ m = { path; typ; wire = Typ m }

type t =
  | T : {
      name : string;
      simd : bool;
      folds : 'r fold list;
      reduces : reduce list;
      maps : map list option;
      codec : 'r Wire.Codec.t;
      parts : Parts.t;
    }
      -> t

let make ?name ?(simd = false) ?(folds = []) ?(reduces = []) ?maps codec =
  let name =
    match name with
    | Some n -> n
    | None ->
        String.lowercase_ascii
          (Records.module_of_codec (Wire.Private.Gen.to_struct codec).name)
  in
  let parts =
    Parts.make ~by:"Wire_gen" ~simd
      ?maps:(Option.map (List.map (fun m -> (m.path, m.wire))) maps)
      ~folds ~reduces codec
  in
  T { name; simd; folds; reduces; maps; codec; parts }

let map_types (T t) =
  List.map (fun m -> (m.path, m.typ)) (Option.value t.maps ~default:[])

let name (T t) = t.name
let pp ppf t = Format.pp_print_string ppf (name t)
