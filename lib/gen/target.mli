(** What a language offers generated code. Lowering reads it; the language's
    spelling is the printer's alone. *)

type t = {
  pos : Ir.rep;
      (** How positions and sizes are held: [Int], [U64] on OxCaml. *)
  wide : Ir.rep;  (** How a 64-bit value is held: [I64], or [U64] on OxCaml. *)
  mutable_locals : bool;  (** [let mutable] on OxCaml, [let mut] in Rust. *)
  local : bool;  (** Views and buffers on the stack ([@ local]). *)
  labels : bool;  (** A fold's [f] takes labelled fields. *)
  simd : bool;  (** 128-bit lanes. *)
  slices : bool;
      (** A window is a slice a guard splits, so no bound is cancelled (Rust).
      *)
  fused : bool;
      (** The walk calls [f] at each leaf; otherwise it answers its outputs as a
          tuple the loop hands [f] (Rust's [fold_frame]). *)
  copies : bool;
      (** The code after a dispatch may be copied into its cases; otherwise it
          is joined, as Rust binds it in one [let]. *)
  cuts : bool;
      (** A long walk is cut into functions, which the compiler inlines up to a
          budget and calls past it: ocamlopt's register allocator takes memory
          faster than a function grows. A Rust walk stays one function, as
          [Wire_rust] writes it. *)
  sinks : bool;
      (** A [let] of a load moves down to the branch that reads it: ocamlopt and
          flambda2 compute a [let] where it stands, where LLVM places loads
          itself. *)
}

val ocaml : t
(** [ocaml] is stock OCaml: positions [int], values [int64] in the folds. *)

val oxcaml : t
(** [oxcaml] is OxCaml: unboxed [int64_u], mutable locals, buffers on the stack,
    SIMD lanes. *)

val rust : t
(** [rust] is Rust: slices, [let mut], positional closures. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] prints the capabilities of [t]. *)
