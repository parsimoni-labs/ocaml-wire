(** The code of a generated module before it is text: one tree that every
    printer reads, so the OCaml, the OxCaml, the Rust and the F* proof are one
    program.

    Bytes are read through windows. A {!Guard} tests that a window's bytes lie
    in its buffer and binds the window in its [ok] branch; a load or store names
    a window and a constant offset inside it. Every elided bounds check is a
    load that reuses an outer guard or a {!Within}, so a check removed wrongly
    is a load outside its window, which {!wf} refuses and F* fails to prove. *)

type rep =
  | Int  (** The codec's 63-bit int: OCaml's [int], an [i64] in Rust. *)
  | I32
      (** [int32], which OCaml's 32-bit loads and stores take: [int32_u] on
          OxCaml. *)
  | I64  (** [int64]. *)
  | U64  (** OxCaml's unboxed [int64_u]. *)

type width = W8 | W16 | W32 | W64
type endian = Big | Little
type sign = Signed | Unsigned

(** The type a field's accessor answers: [Wire_runtime.UInt16.t], [u16],
    [Wire_runtime.SInt16.t]; a float from its 32 or 64 bits. Its value in the
    walk is an {!constructor-Int}, an {!constructor-I64} for [U64] and [F64], an
    {!constructor-I32} for [F32]. *)
type carrier = U8 | U16 | U32 | U63 | U64 | S8 | S16 | S32 | F32 | F64

(** How an argument is passed: positionally, labelled or optional. *)
type label = Pos | Lab of string | Opt of string

type ty =
  | Rep of rep
  | Bool
  | Unit
  | Carrier of carrier
  | String
  | Slice  (** Bytes of the buffer: [Bytesrw.Bytes.Slice.t], [&[u8]]. *)
  | Fixed of int * ty
      (** The [n] bytes of a field of constant size, held as
          {!constructor-String}, a copy ([[u8; n]] in Rust), or as
          {!constructor-Slice}, bytes of the buffer ([&[u8; n]]). *)
  | Window
      (** Bytes and a range of them: in OCaml a buffer and an offset, in Rust a
          slice. *)
  | Array of ty  (** An index of frames: [offs], [lens]. *)
  | Ref of ty  (** A mutable local a callee assigns: [~next] of a [_seq]. *)
  | Option of ty
  | List of ty
  | Tuple of ty list
  | Result of ty * ty
  | Named of string  (** A type the module defines: a record, a view. *)
  | Poly of string  (** A type the caller picks: a fold's ['acc]. *)
  | Fun of (label * ty) list * ty  (** The caller's [f] and [invalid]. *)
  | Local of ty
      (** A parameter of [f] that [f] cannot keep, as OxCaml's [local]: the view
          of a case a fold hands out again. *)
  | Lanes of int * width  (** A SIMD register of that many lanes. *)
  | Err  (** The codec's error: [Wire_runtime.Error.t]. *)

type var = private { name : string; ty : ty; id : int }

val var : string -> ty -> var
(** [var name ty] is a fresh variable; printers keep [name] where it is unique.
*)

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

(** An operation on {!Lanes}. *)
type lane =
  | Lop of op
  | Lcmp of cmp  (** Each lane all ones where it holds, zero otherwise. *)
  | Load_lanes
  | Store_lanes
  | Gather  (** The first four bytes of four records, a 32-bit lane each. *)
  | Gather8  (** One byte of sixteen records. *)
  | Splat
  | Extract of int
  | Sum
  | Before  (** Each lane the one of the record before: [previous]. *)
  | All_zero

type t =
  | Var of var
  | Int of rep * int64
  | Bool of bool
  | Op of rep * op * t * t
  | Checked of rep * op * t * t * t
      (** The operation, or the last term where its result leaves its
          {!type-rep}. *)
  | Cmp of rep * sign * cmp * t * t
  | Not of t
  | And of t * t
  | Or of t * t
  | Conv of { from : rep; into : rep; sign : sign; e : t }
  | Wrap of carrier * t  (** A value of the walk as its carrier. *)
  | Unwrap of carrier * t
  | Length of var
      (** The bytes of a window's buffer, of a string or of a slice, or the
          length of an array or a list. *)
  | Index of var * t  (** An element of an array a test before covers. *)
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
          (** The test that is [true] where the bytes leave [of_], as lowering
              writes it: shared terms cancelled, or one [lor] of signs. *)
      rest : var option;
          (** The bytes after the window, on {!Target.slices}. *)
      ok : t;
      fail : t;
    }
      (** [ok] with [win] the [len] bytes at [at] of the window [of_] where they
          lie in it, [fail] otherwise. *)
  | Within of { win : var; of_ : t; at : t; known : int; in_ : t }
      (** [in_] with [win] the window at [at] of [of_] that a test outside the
          function proved to hold [known] bytes: a view's check, a frame loop's
          bound, the caller's guard. At a position only the function's
          parameters make, {!wf} requires a {!constructor-Holds} of the function
          or a test of a [bool] parameter to state the window; elsewhere the
          loops' proofs cover it. *)
  | Let of var * t * t
  | Mut of var * t * t
      (** A mutable local: [let mutable], a [ref], [let mut]. *)
  | Set of var * t
  | Seq of t list
  | If of t * t * t
  | Switch of t * (int * t) list * t  (** On an integer tag, with a default. *)
  | Match of t * (string * var list * t) list
      (** On a constructor: [Some], [Ok], a case of Rust's [Records]. *)
  | While of t * t  (** One poll an iteration on OCaml. *)
  | Each of { vars : var list; over : over; body : t; collect : bool }
      (** [body] on each frame of [over]; with [collect] the list of its values.
          [vars] are the frame, a window, of {!Chunks}, or the offset and the
          length of {!Pairs}, after the frame's index where there is one more,
          or the element of {!Items}, after its index where there is one more.
      *)
  | Join of { name : string; params : var list; body : t; in_ : t }
      (** A local function the cases of a dispatch jump to; a loop where [body]
          jumps to [name]. *)
  | Jump of string * t list
  | Lambda of (label * var) list * t  (** A closure the module passes on. *)
  | Call of string * (label * t) list  (** A function of the module. *)
  | Rt of string * (label * t) list
      (** A function of the runtime, by its path in [Wire_runtime]. A window it
          takes is the bytes from the window's start: in OCaml its buffer and
          its offset, two arguments. *)
  | Extern of string  (** The caller's value at that path: a map. *)
  | Apply of t * (label * t) list  (** The caller's [f], by field path. *)
  | Make of string * t list
      (** [Ok], [Some], a list's [::] and [[]], an array's [[||]], a record or
          view of the module. *)
  | Tuple of t list  (** Unboxed on OxCaml: [#(acc, next)]. *)
  | Let_tuple of var list * t * t
  | Get of t * string
  | Set_field of t * string * t
      (** The mutable field of a view the module hands out again: on OxCaml, the
          offset of the view of a case a fold passes [f]. *)
  | Err of { at : t; field : string list; error : error }
      (** The codec's error, a value. *)
  | Fail of t  (** Leave the walk that names the error with it. *)
  | Catch of { body : t; err : var; eof : bool; handler : t }
      (** [body], or [handler] where it fails, only by the end of input with
          [eof]. *)
  | Return of t  (** Leave the function with that answer. *)
  | Invalid_arg of string  (** A misuse of the API: raise, panic. *)
  | Str of string
      (** A string literal: the codec's name in the message of a misuse. *)
  | Lane of lane * t list

and over =
  | Chunks of var * t  (** The slots of that size of a window. *)
  | Pairs of var * var  (** The frames an index's offsets and lengths give. *)
  | Items of var  (** The elements of a list, in order. *)

(** The codec's error, its values read at run time. *)
and error =
  | Eof of { expected : t; got : t }
  | Enum of t * int list
  | Tag of t
  | Range of t
  | Trailing of t  (** The bytes left after the record. *)
  | Constraint of Wire.Error.predicate * t option
  | Static of Wire.Error.kind  (** One no value read at run time is in. *)

type attr =
  | Inline
  | Inline_always
  | Inline_never
  | Zero_alloc
  | Zero_alloc_assume_error
  | Method
      (** A method of the type of its first parameter, which Rust calls as
          [v.apid()]; a function elsewhere. *)
  | Local of var
  | Brand of var
      (** The window [v] carries a brand that ties it to the proofs made on it,
          which hold of it alone: [Wire_runtime.Buf]'s ['b], at no cost at run
          time. Where a borrow ties a view to its window, as in Rust, the borrow
          is the brand. *)

(** What a caller establishes of a function's parameters, and what F* proves of
    its loops and its answer. *)
type req =
  | Holds of var * int
      (** The window holds that many bytes: a parameter, or the window a
          {!constructor-Within} of the body opens at a position the caller
          gives. *)
  | Spans of var * var
      (** The window holds the bytes the variable counts, as a frame holds its
          [stop]. *)
  | Reaches of var * var list * int
      (** The window, whose extent a {!constructor-Spans} states, holds the
          bytes the variables count together and the constant more: the end of
          what its caller read, past which the function takes the rest of the
          window. *)
  | Is of var * t
      (** The variable is the term, as [length] is [Length buf]: the term
          itself, a variable a {!constructor-Let} binds to it, or a parameter
          its function requires to be it. *)
  | Bounded of var * int * int
      (** The integer lies in that range, as a field's value lies in what its
          width holds ({!range}): a parameter, or a variable a loop of the
          function assigns, which each iteration of that loop keeps there. *)
  | Decreases of var * t
      (** The loop that steps the variable lowers the measure, at least [0],
          each iteration: a {!constructor-While} whose body sets it, or a
          {!constructor-Join} that takes it and jumps to itself. *)
  | Nat of t
      (** The sum is not negative. Over parameters, its caller establishes it,
          as [stride - 1] of a stride; where it reads a variable a loop of the
          function assigns, each iteration of that loop keeps it. *)
  | Under of var * t list
      (** Where the variable, a [bool] a loop of the function assigns, holds, no
          sum is negative: each iteration of that loop keeps it, as the frame a
          loop carries lies in the buffer where its test said so. *)
  | Ensures of t * t
      (** The integer the function answers, or the integer of the [Ok] it
          answers, lies between the two terms over its parameters, as a held
          record's end lies in its buffer ({!ensured}). *)

type fn = {
  name : string;
  params : (label * var) list;  (** [[]] for a value. *)
  requires : req list;
  ret : ty;
  attrs : attr list;
  body : t;
  doc : string option;  (** [None] for a function the interface hides. *)
}

(** A member of the module. *)
type item =
  | Fn of fn
  | Rec of fn list
  | Type of { name : string; def : ty; abstract : bool; doc : string }
  | Record of {
      name : string;
      fields : (string * ty) list;
      pp : bool;
      abstract : bool;
          (** Its fields hidden by the interface: a view, which only a check
              makes. *)
      mutable_ : string list;  (** The fields the module assigns. *)
      same : string option;
          (** The record of another module it is equal to, in the implementation
              alone: the views of the cases of a fold on OxCaml, which share the
              one view it hands out again. *)
      doc : string;
    }
  | Variant of { name : string; cases : (string * ty list) list; doc : string }
      (** A sum type: the cases of a casetype or a union, each a constructor and
          the types it holds. *)
  | Sub of string * item list  (** The submodule of a record a field holds. *)

type modl = {
  name : string;
  doc : string;
  wide : bool;
      (** Holds integers of more than 31 bits: refuses to load where ints have
          32 bits or fewer. *)
  items : item list;
}

val map : (t -> t) -> t -> t
(** [map f e] is [e] with each of its children through [f]. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf e] prints [e] as an S-expression, for tests. *)

val range : (var -> (int * int) option) -> t -> (int * int) option
(** [range env e] is an interval that holds every value the integer [e] takes
    where each variable [x] it reads lies in [env x], or [None] where none is
    known: a load holds what its width does, a buffer's length is at most
    [Sys.max_string_length], an operation spans the corners of its operands. An
    interval stays within [2^60] of 0. *)

type functions
(** The functions of a module, each by its path. *)

val functions : item list -> functions
(** [functions items] is each function of [items] by its path: [M.f] for the
    function [f] of the submodule [M]. *)

val callee : functions -> in_:string -> string -> fn option
(** [callee fns ~in_ name] is the function a call of [name] names from the
    submodule of path [in_], [""] at the top and ["M."] in [M]: a function of
    that submodule, else the one of that path. *)

val ensured :
  (var -> (int * int) option) -> fn -> (label * t) list -> (int * int) option
(** [ensured env f args] is the range of the integer of the [Ok] that a call of
    [f] with [args] answers, where an {!constructor-Ensures} of [f] states one:
    from [lo] to [hi] over [args], each of the range it takes over [env]; the
    meet of every such range. *)

val placed : t list -> int -> int -> (var * (int * int)) list
(** [placed terms c n] is the range a window of [n] bytes at the sum of [terms]
    and [c] in the window a parameter holds gives the variable [terms] is, where
    it is one: the window lies in that window, which lies in a buffer. *)

val assigned : t -> var list
(** [assigned e] is the variables [e] assigns, by {!constructor-Set}. *)

val jumped : string -> var list -> body:t -> in_:t -> (var * t list) list
(** [jumped name params ~body ~in_] is, for each of [params], the arguments each
    {!constructor-Jump} to the join [name] passes it, where none lies in [body]
    and none reads [params]; [[]] otherwise. *)

val checked : t -> (var * (int * int)) list
(** [checked e] is the range of each variable [e] checks where [e] returns:
    [Errors.check_unsigned ~bits x] raises unless [x] fits [bits] bits, and a
    {!constructor-Seq} returns where each of its terms does. *)

val tested :
  (var -> (int * int) option) -> holds:bool -> t -> (var * (int * int)) list
(** [tested env ~holds c] is the range the test [c] gives each variable it
    compares with a term of a known range ({!range} over [env]), where [c] is
    [holds]: an atom of a conjunction that holds or of a disjunction that fails.
    A bound on one side only leaves the other at [min_int] or [max_int]. *)

val wf : modl -> (unit, string) result
(** [wf m] checks that each variable is bound once and that each load and store
    lies inside its window. A {!constructor-Within} at a position the caller
    gives must hold the bytes the function's {!field-requires} state. A guard,
    and a {!constructor-Within} at a position the function makes, must lie in a
    window whose end a guard, a {!constructor-Spans} or the caller's test
    states. Each integer parameter that arithmetic reads is bounded by the
    function's {!field-requires}, a test of it or the {!constructor-Ensures} of
    the call it answers, and each call names a function of the module
    ({!callee}) and meets its {!field-requires}. The error names the first check
    that fails. *)
