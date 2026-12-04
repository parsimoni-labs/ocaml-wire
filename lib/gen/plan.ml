module T = Wire.Private.Types
module Smap = Map.Make (String)
module Sset = Set.Make (String)

type kind = Constraint | Enum of int list | Tag | Where
type check = { cond : bool T.expr; kind : kind }

type output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : Wire.Private.Layout.num option;
}

type field = {
  id : string;
  name : string;
  label : string;
  offset : int;
  store : Wire.Private.Layout.store;
  checks : check list;
  enum : (string * int list) option;
  map : string option;
  bit : bool;
  default : int64 option;
  chosen : (bool T.expr * output) option;
  output : output option;
}

type tail = All | Zeros | Nul | Each of string * bool T.expr

type sub = {
  var : string;
  path : string list option;
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}

type node =
  | Prefix of field list * int
  | Span of int T.expr
  | Gate of bool T.expr * output * output list * node list
  | Region of int T.expr * bool * node list
  | Test of bool T.expr
  | Tail of tail * string
  | Elems of elems
  | Act of act

and elems = {
  size : int T.expr;
  stride : int;
  body : node list;
  elem : sub option;
}

and act = { field : field; back : int; sets : string list; body : stmt list }

and stmt =
  | Bind of string * int T.expr
  | Return of bool T.expr
  | Abort
  | Cond of bool T.expr * stmt list * stmt list

type arm = {
  ctor : string;
  tag : int option;
  presence : output;
  span : bool option;
}

type switch = {
  path : string list option;
  on : int T.expr;
  tag : field;
  own : bool;
  arms : arm list;
}

type t = {
  record : string;
  nodes : node list;
  outputs : output list;
  ranges : (int * int) Smap.t;
  wide : bool;
  switches : switch list;
  inputs : field list;
  results : field list;
}

type maps = { find : 'a. 'a T.typ -> string option }

let todo fn = invalid_arg ("Plan." ^ fn ^ ": not written")
let pp _ _ = todo "pp"
let v ?maps:_ _ = todo "v"
let apart _ = todo "apart"
let label _ = todo "label"
let switch_of _ _ = todo "switch_of"
let case_span _ _ = todo "case_span"
let chooses _ _ = todo "chooses"
let defaulted _ = todo "defaulted"
let where_placed _ = todo "where_placed"
let checked _ = todo "checked"
let conditions _ = todo "conditions"
let elems_checked _ = todo "elems_checked"
let elems_whole _ = todo "elems_whole"
let references _ = todo "references"
let without_acts _ = todo "without_acts"
let stmt_refs _ = todo "stmt_refs"
let fields_of _ = todo "fields_of"
let select _ _ = todo "select"
let live _ _ _ = todo "live"
let slot_depth = 4
let slots _ = todo "slots"
let word_range _ _ = todo "word_range"
let beyond = Sys.max_string_length + 1
let extent _ _ = todo "extent"
let bits _ = todo "bits"
let corners _ _ _ = todo "corners"
let range _ _ = todo "range"
let holds_word _ _ = todo "holds_word"
let fits _ _ _ _ = todo "fits"
let past_native _ _ = todo "past_native"
let reads_word _ _ = todo "reads_word"
let as_int _ = todo "as_int"
let as_int64 _ = todo "as_int64"

type facts = { truths : (string * bool) list; integers : (string * int) list }

let no_facts = { truths = []; integers = [] }
let key _ = todo "key"
let assume _ _ _ = todo "assume"
let simplify _ _ = todo "simplify"
let specialise _ _ = todo "specialise"
let refined _ _ _ = todo "refined"
let nonnegative_in _ _ _ = todo "nonnegative_in"

type tree = { tid : int; node : tnode }
and tnode = Leaf of int option | Branch of bool T.expr * tree * tree

let gates _ _ = todo "gates"
let decide _ _ = todo "decide"
let shared _ = todo "shared"

type sum = { const : int; terms : (int * int T.expr) list }

let sum_of _ = todo "sum_of"
let sum_int const = { const; terms = [] }
let sum_atom e = { const = 0; terms = [ (1, e) ] }
let sum_add _ _ = todo "sum_add"
let sum_sub _ _ = todo "sum_sub"
let sum_size s = List.length s.terms + if s.const = 0 then 0 else 1
let sum_offset _ = todo "sum_offset"
let sum_fails _ = todo "sum_fails"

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
  | Result of { name : string; field : field }

and bytes_at = Fixed of field | Sized of node

and body =
  | Value of field
  | Held of sub
  | Span_bytes of { at : bytes_at; slice : bool }
  | Nothing

type record = {
  id : int;
  codec_name : string;
  module_name : string option;
  struct_ : T.struct_;
  plan : t;
  subs : sub list;
  fixed : int;
  fixed_size : int option;
  members : member list;
}

type records = { root : record; records : record list; size : int option }

let records ?reserved:_ _ = todo "records"
let settable _ = todo "settable"
let carries_stop _ _ = todo "carries_stop"
