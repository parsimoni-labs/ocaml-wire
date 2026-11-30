(** An obligation restated in linear integer arithmetic, for Z3 queries that
    stall on bit-blasting products of 63-bit vectors.

    Each bit-vector term is read as the signed integer it holds. A sum, a
    difference or a product by a constant is then the integer operation,
    provided it does not wrap: that is a side condition, a bit-vector lemma of
    its own. A choice between two terms on a condition that reads this way is
    the same choice between their integers. Any other term is a leaf, an integer
    in the range of its width. A hypothesis that does not read this way is
    dropped, which only weakens the query. So when the side conditions hold
    under the path condition, or under a part of it, and the integer query is
    unsat, the obligation holds. *)

val query :
  defs:(string * Smt.t) list ->
  pc:Smt.t ->
  cond:Smt.t ->
  (string * (Smt.t * Smt.t) list) option
(** [query ~defs ~pc ~cond] is the integer script whose unsat answer, with the
    side conditions, proves [pc => cond]; [None] when [cond] does not read as
    linear arithmetic. Each side condition is a bit-vector formula with the
    premise to prove it under: the conjuncts of [pc] up to the first that reads
    its term, or all of [pc] for a term only [cond] reads. [defs] gives the
    terms the names of [pc] and [cond] stand for. *)
