(** What the loops answer with a visitor that stops.

    A fold with no [~invalid] passes its loop a closure that leaves it at the
    first window the walk refuses. The theorems here hold of every visitor and
    every predicate [stopped] of its accumulator that meet three laws: [invalid]
    answers a stopped accumulator, a stopped accumulator is answered as it is,
    and [valid] stops none. Under them a loop answers a stopped accumulator
    exactly where the search of a refused window finds one. *)

open Wire_gen

val text :
  ox:bool -> tys:string list -> (string, Ir.fn) Hashtbl.t -> string option
(** [text ~ox ~tys fns] is the laws and the theorems of the loops of [fns] whose
    search of a refused window is stated beside it, [tys] the type of each
    output the visitor's [valid] takes; [None] where [fns] has no such loop.
    [ox] is whether [fns] is of the OxCaml target. *)

val members : ox:bool -> (string, Ir.fn) Hashtbl.t -> string list
(** [members ~ox fns] is each function of [fns] {!text} states a theorem of: a
    loop, or the function that finds the error of the window it stops at. *)

val fold :
  ox:bool -> callees:string list -> (string, Ir.fn) Hashtbl.t -> Ir.fn -> string
(** [fold ~ox ~callees fns f] is the theorems of [f], the fold of a codec that
    calls [callees], with no [~invalid]: it answers the fold of every record
    where the search finds none refused, and otherwise an error with [invalid]
    of the fold of the records before the first one refused. It is empty where
    [f] is no such fold. *)
