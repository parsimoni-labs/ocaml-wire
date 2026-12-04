type rep = Int | I32 | I64 | U64
type width = W8 | W16 | W32 | W64
type endian = Big | Little
type sign = Signed | Unsigned
type carrier = U8 | U16 | U32 | U63 | U64 | F32 | F64
type label = Pos | Lab of string | Opt of string

type ty =
  | Rep of rep
  | Bool
  | Unit
  | Carrier of carrier
  | String
  | Slice
  | Window
  | Array of ty
  | Ref of ty
  | Option of ty
  | List of ty
  | Tuple of ty list
  | Result of ty * ty
  | Named of string
  | Poly of string
  | Fun of (label * ty) list * ty
  | Lanes of int * width

type var = { name : string; ty : ty; id : int }

let count = Atomic.make 0
let var name ty = { name; ty; id = Atomic.fetch_and_add count 1 }

type op =
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | And
  | Or
  | Xor
  | Shl
  | Shr
  | Sar
  | Min
  | Max

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type lane =
  | Lop of op
  | Lcmp of cmp
  | Load_lanes
  | Store_lanes
  | Gather
  | Gather8
  | Splat
  | Extract of int
  | Sum
  | Before
  | All_zero

type t =
  | Var of var
  | Int of rep * int64
  | Bool of bool
  | Op of rep * op * t * t
  | Checked of rep * op * t * t * t
  | Cmp of rep * sign * cmp * t * t
  | Not of t
  | And of t * t
  | Or of t * t
  | Conv of { from : rep; into : rep; sign : sign; e : t }
  | Wrap of carrier * t
  | Unwrap of carrier * t
  | Length of var
  | Index of var * t
  | Load of {
      win : var;
      at : int;
      width : width;
      endian : endian;
      sign : sign;
      into : rep;
    }
  | Store of { win : var; at : int; width : width; endian : endian; value : t }
  | Guard of {
      win : var;
      of_ : t;
      at : t;
      len : t;
      fails : t;
      rest : var option;
      ok : t;
      fail : t;
    }
  | Within of { win : var; of_ : t; at : t; known : int; in_ : t }
  | Let of var * t * t
  | Mut of var * t * t
  | Set of var * t
  | Seq of t list
  | If of t * t * t
  | Switch of t * (int * t) list * t
  | Match of t * (string * var list * t) list
  | While of t * t
  | Each of { vars : var list; over : over; body : t; collect : bool }
  | Join of { name : string; params : var list; body : t; in_ : t }
  | Jump of string * t list
  | Lambda of (label * var) list * t
  | Call of string * (label * t) list
  | Rt of string * (label * t) list
  | Extern of string
  | Apply of t * (label * t) list
  | Make of string * t list
  | Tuple of t list
  | Let_tuple of var list * t * t
  | Get of t * string
  | Err of { at : t; field : string list; error : error }
  | Fail of t
  | Catch of { body : t; err : var; eof : bool; handler : t }
  | Return of t
  | Invalid_arg of string
  | Lane of lane * t list

and over = Chunks of var * t | Pairs of var * var

and error =
  | Eof of { expected : t; got : t }
  | Enum of t * int list
  | Tag of t
  | Range of t
  | Constraint of Wire.Error.predicate * t option
  | Static of Wire.Error.kind

type attr =
  | Inline
  | Inline_always
  | Inline_never
  | Zero_alloc
  | Zero_alloc_assume_error
  | Local of var

type req = Holds of var * int | Is of var * t

type fn = {
  name : string;
  params : (label * var) list;
  requires : req list;
  ret : ty;
  attrs : attr list;
  body : t;
  doc : string option;
}

type item =
  | Fn of fn
  | Rec of fn list
  | Type of { name : string; def : ty; abstract : bool; doc : string }
  | Record of {
      name : string;
      fields : (string * ty) list;
      pp : bool;
      doc : string;
    }
  | Sub of string * item list

type modl = { name : string; doc : string; wide : bool; items : item list }

let pp _ _ = invalid_arg "Ir.pp: not written"
let wf _ = invalid_arg "Ir.wf: not written"
