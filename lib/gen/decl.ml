type path = Fields of string list | Accessors of string list
type 'r fold = { name : string; paths : 'r Wire.Codec.t -> path list }

let fold ?name:_ _ = invalid_arg "Decl.fold: not written"
let fold_paths ?name:_ _ = invalid_arg "Decl.fold_paths: not written"

type reduction = R : 'a Wire.Private.Reduce.t -> reduction
type reduce = { name : string; reduction : reduction }

let reduce ?name:_ _ = invalid_arg "Decl.reduce: not written"

type typ = Typ : 'a Wire.typ -> typ
type map = { path : string; typ : string; wire : typ }

let map _ ~typ:_ _ = invalid_arg "Decl.map: not written"

type t =
  | T : {
      name : string;
      simd : bool;
      folds : 'r fold list;
      reduces : reduce list;
      maps : map list option;
      codec : 'r Wire.Codec.t;
    }
      -> t

let v ?name:_ ?simd:_ ?folds:_ ?reduces:_ ?maps:_ _ =
  invalid_arg "Decl.v: not written"

let name (T t) = t.name
let pp ppf t = Format.pp_print_string ppf (name t)
