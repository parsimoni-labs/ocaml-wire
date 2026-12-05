(* The Rust of the scalars of a code tree: their types and the operations
   on them, which need nothing of the module. *)

module Ir = Wire_gen.Ir

let rep_ty : Ir.rep -> string = function
  | Int | I64 -> "i64"
  | I32 -> "i32"
  | U64 -> "u64"

let carrier_ty : Ir.carrier -> string = function
  | U8 -> "u8"
  | U16 -> "u16"
  | U32 -> "u32"
  | U63 | U64 -> "u64"
  | S8 -> "i8"
  | S16 -> "i16"
  | S32 -> "i32"
  | F32 -> "f32"
  | F64 -> "f64"

(* [s] as the receiver of a method or a call: in parentheses unless it is a
   name or a literal. *)
let atom s =
  let simple = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  if String.for_all simple s || (s <> "" && s.[0] = '(') then s
  else "(" ^ s ^ ")"

let op_sym : Ir.op -> string = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Rem -> "%"
  | And -> "&"
  | Or -> "|"
  | Xor -> "^"
  | Shl -> "<<"
  | Shr | Sar -> ">>"
  | Min -> "min"
  | Max -> "max"

let cmp_sym : Ir.cmp -> string = function
  | Eq -> "=="
  | Ne -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="

let bits : Ir.rep -> int = function I32 -> 32 | Int | I64 | U64 -> 64

(* A shift by [y], [n] when it is a constant the type's width bounds: Rust's
   operator, or its wrapping method, which takes the count modulo the width
   as the machine and OCaml's [Int64] do. *)
let shift (rep : Ir.rep) sym meth x y n =
  match n with
  | Some n when Int64.compare n 0L >= 0 && Int64.to_int n < bits rep ->
      Fmt.str "(%s %s %Ld)" x sym n
  | _ -> Fmt.str "%s.%s(%s as u32)" (atom x) meth y

(* An operation: one on [Int] cannot leave its rep, and the shifts of [Int]
   are OCaml's, on the 63-bit int, as Walk.expr writes them where no range
   shows Rust's agree; a sum, difference or product of a word wraps, as
   OCaml's [Int32] and [Int64] do, where Rust's operator panics with overflow
   checks. *)
let op (rep : Ir.rep) (o : Ir.op) x y ~count =
  let unsigned = Fmt.str "u%d" (bits rep) in
  match (o, rep) with
  | Add, (I32 | I64 | U64) -> Fmt.str "%s.wrapping_add(%s)" (atom x) y
  | Sub, (I32 | I64 | U64) -> Fmt.str "%s.wrapping_sub(%s)" (atom x) y
  | Mul, (I32 | I64 | U64) -> Fmt.str "%s.wrapping_mul(%s)" (atom x) y
  | (Add | Sub | Mul | Div | Rem | And | Or | Xor), _ ->
      Fmt.str "(%s %s %s)" x (op_sym o) y
  | (Min | Max), _ -> Fmt.str "%s.%s(%s)" (atom x) (op_sym o) y
  | Shl, Int -> Fmt.str "lsl(%s, %s)" x y
  | Shr, Int -> Fmt.str "lsr(%s, %s)" x y
  | Shl, _ | Sar, (Int | I64 | I32) | Shr, U64 ->
      shift rep (op_sym o)
        (if o = Shl then "wrapping_shl" else "wrapping_shr")
        x y count
  | Shr, (I64 | I32) ->
      Fmt.str "(%s as %s)"
        (shift rep ">>" "wrapping_shr"
           (Fmt.str "(%s as %s)" x unsigned)
           y count)
        (rep_ty rep)
  | Sar, U64 ->
      Fmt.str "(%s as u64)"
        (shift rep ">>" "wrapping_shr" (Fmt.str "(%s as i64)" x) y count)

let cmp (rep : Ir.rep) (sign : Ir.sign) (c : Ir.cmp) x y =
  match (sign, rep) with
  | Unsigned, (Int | I64) ->
      Fmt.str "((%s as u64) %s (%s as u64))" x (cmp_sym c) y
  | Unsigned, I32 -> Fmt.str "((%s as u32) %s (%s as u32))" x (cmp_sym c) y
  | _ -> Fmt.str "(%s %s %s)" x (cmp_sym c) y

(* A conversion: a widening one extends the sign, or zeros past the source's
   width when unsigned; one into [Int] keeps the low 63 bits, as
   [Int64.to_int] does. *)
let conv ~(from : Ir.rep) ~(into : Ir.rep) (sign : Ir.sign) x =
  match (from, into, sign) with
  | a, b, _ when a = b -> x
  | (I64 | U64), Int, _ -> Fmt.str "(((%s as i64) << 1) >> 1)" x
  | Int, I64, Signed -> x
  | Int, (I64 | U64), Unsigned ->
      Fmt.str "(((%s as u64) & 0x7fff_ffff_ffff_ffff) as %s)" x (rep_ty into)
  | I32, _, Unsigned -> Fmt.str "((%s as u32) as %s)" x (rep_ty into)
  | _ -> Fmt.str "(%s as %s)" x (rep_ty into)

let wrap (c : Ir.carrier) x =
  match c with
  | F32 -> Fmt.str "f32::from_bits(%s as u32)" x
  | F64 -> Fmt.str "f64::from_bits(%s as u64)" x
  | c -> Fmt.str "(%s as %s)" x (carrier_ty c)

(* The plain value of a carrier, in the rep the walk holds it: a 32-bit
   float's bits as an [i32], as Print_ocaml holds them. *)
let unwrap (c : Ir.carrier) x =
  match c with
  | F32 -> Fmt.str "(%s.to_bits() as i32)" (atom x)
  | F64 -> Fmt.str "(%s.to_bits() as i64)" (atom x)
  | _ -> Fmt.str "(%s as i64)" x
