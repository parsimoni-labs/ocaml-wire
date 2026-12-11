(** The Rust of the scalars of a code tree: their types and the operations on
    them, which {!Print_rust} writes. *)

module Ir = Wire_gen.Ir

val rep_ty : Ir.rep -> string
(** [rep_ty r] is the Rust type that holds the rep [r]. *)

val carrier_ty : Ir.carrier -> string
(** [carrier_ty c] is the Rust type of the carrier [c]. *)

val atom : string -> string
(** [atom s] is [s] as the receiver of a method or a call: in parentheses unless
    it is a name or a literal. *)

val op_sym : Ir.op -> string
(** [op_sym o] is the Rust operator or method of [o]. *)

val op : Ir.rep -> Ir.op -> string -> string -> count:int64 option -> string
(** [op r o x y ~count] is [x o y] on the rep [r], [count] the constant count of
    a shift. *)

val cmp : Ir.rep -> Ir.sign -> Ir.cmp -> string -> string -> string
(** [cmp r sign c x y] is the comparison [c] of [x] and [y]. *)

val conv : from:Ir.rep -> into:Ir.rep -> Ir.sign -> string -> string
(** [conv ~from ~into sign x] is [x] converted from [from] into [into]. *)

val wrap : Ir.carrier -> string -> string
(** [wrap c x] is the carrier [c] of the plain value [x]. *)

val unwrap : Ir.carrier -> string -> string
(** [unwrap c x] is the plain value of the carrier [x]. *)
