(** EverParse's SMT encoding of a 3D specification, as SMT-LIB a query can start
    with.

    [3d.exe --emit_smt_encoding] states the parsers over [Int], with the input
    bytes as [(choose 0 i)]. {!bitvectors} moves it to bit-vectors wide enough
    for every integer it computes, where Z3 decides the equivalence with the
    bit-vector code Wire_ocaml writes; {!integers} keeps it on integers. Both
    drop the encoding's two quantified axioms, which only loses unsat answers,
    never makes one. *)

type encoding = {
  name : string;  (** What the encoding states the parsers over. *)
  prelude : string;  (** The definitions of the parsers. *)
  accepts : parser:string -> size:string -> string;
      (** [accepts ~parser ~size] holds when [parser] accepts the [size] bytes
          of the window, a 64-bit term. *)
  link : index:int -> byte:string -> string;
      (** [link ~index ~byte] states that byte [index] of the window is the
          8-bit [byte]. *)
}
(** An encoding of the specification. *)

val bitvectors : string -> encoding
(** [bitvectors text] is the encoding [text] on bit-vectors of [max 66 (2w + 2)]
    bits, [w] the widest integer its parsers read: two of those multiply without
    overflow, with a sign bit to spare. *)

val integers : string -> encoding
(** [integers text] is the encoding [text] on integers, with [pow-2] a table of
    the amounts it uses. *)
