(* What F* has no model for: each node, type or shape of a code tree the
   printer refuses, with the reason, in one list. A member that holds one
   is left out of the proof and named; a fold or a walk of a frame that
   holds one fails. Later work shrinks this list: a constructor goes when
   its model is in proofs/fstar-gen and F* checks a tree that holds it. *)

type t =
  | Float
  | String
  | Slice
  | Array
  | Ref
  | List
  | Closure
  | Lanes
  | Checked_op
  | Length_array
  | Index
  | Store_answers
  | Guard_rest
  | Each
  | Lambda
  | Rt
  | Extern
  | Apply_computed
  | Make
  | Match
  | Fail
  | Catch
  | Return_early
  | Invalid_arg
  | Join_assigns
  | Window_computed
  | Rec
  | Named
  | Variant
  | Sub
  | Rust

let all =
  [
    Float;
    String;
    Slice;
    Array;
    Ref;
    List;
    Closure;
    Lanes;
    Checked_op;
    Length_array;
    Index;
    Store_answers;
    Guard_rest;
    Each;
    Lambda;
    Rt;
    Extern;
    Apply_computed;
    Make;
    Match;
    Fail;
    Catch;
    Return_early;
    Invalid_arg;
    Join_assigns;
    Window_computed;
    Rec;
    Named;
    Variant;
    Sub;
    Rust;
  ]

let name = function
  | Float -> "Carrier F32/F64"
  | String -> "String"
  | Slice -> "Slice"
  | Array -> "Array"
  | Ref -> "Ref"
  | List -> "List"
  | Closure -> "Fun"
  | Lanes -> "Lane"
  | Checked_op -> "Checked"
  | Length_array -> "Length of an array"
  | Index -> "Index"
  | Store_answers -> "a Store in a function that answers a value"
  | Guard_rest -> "Guard.rest"
  | Each -> "Each"
  | Lambda -> "Lambda"
  | Rt -> "Rt"
  | Extern -> "Extern"
  | Apply_computed -> "Apply of a computed closure"
  | Make -> "Make"
  | Match -> "Match"
  | Fail -> "Fail"
  | Catch -> "Catch"
  | Return_early -> "Return before the end of its function"
  | Invalid_arg -> "Invalid_arg"
  | Join_assigns -> "a Join that assigns a mutable local"
  | Window_computed -> "a window of a computed term"
  | Rec -> "Rec"
  | Named -> "Named"
  | Variant -> "Variant"
  | Sub -> "Sub"
  | Rust -> "the Rust target"

let why = function
  | Float -> "F* has no model of a float"
  | String -> "F* has no model of an OCaml string"
  | Slice -> "F* has no model of a slice"
  | Array | Length_array | Index -> "F* has no model of an index of frames"
  | Ref -> "F* has no model of a reference a callee assigns"
  | List -> "F* has no model of a collected list"
  | Closure -> "F* has no model of a closure but the fold's visitor"
  | Lanes -> "F* has no model of a SIMD register"
  | Checked_op -> "no overflow test is modelled"
  | Store_answers -> "F* models a function that writes as the bytes it leaves"
  | Guard_rest -> "F* has no model of a slice a guard splits"
  | Each -> "F* has no model of the frames of an index"
  | Lambda -> "F* has no model of a closure the module passes on"
  | Rt -> "F* has no model of the runtime"
  | Extern -> "F* has no model of the caller's map"
  | Apply_computed -> "F* calls no closure but the fold's visitor"
  | Make | Match -> "F* has no model of the constructor"
  | Fail -> "F* has no model of a walk that leaves with an error"
  | Catch -> "F* has no model of an error raised and caught"
  | Return_early -> "F* has no model of an exception that answers"
  | Invalid_arg ->
      "its precondition is read only off tests, bindings and statements that \
       assign nothing"
  | Join_assigns -> "F* has no model of it"
  | Window_computed -> "a window is a position in the function's buffer"
  | Rec -> "mutually recursive functions have no measure"
  | Named -> "the type it names is not printed, refused for its own node"
  | Variant -> "F* has no model of a case's value"
  | Sub -> "an F* module holds no submodule"
  | Rust -> "the F* proof covers the modules of the OCaml and OxCaml targets"

let message ?detail r =
  match detail with
  | None -> Fmt.str "%s: %s" (name r) (why r)
  | Some d -> Fmt.str "%s %s: %s" (name r) d (why r)

let pp ppf r = Fmt.string ppf (message r)
let refuse ?detail r = raise (Flat.Refused (message ?detail r))
