(** The F* form of each codec of {!Diff_backend.codecs}: the proof {!Wire_fstar}
    prints of the tree {!Wire_gen.ir} lowers for one target, gating the OCaml
    form of the same codec. An operation whose F* modules verified runs as the
    OCaml form's; one whose proof fails raises on every input, as a mismatch
    fails; one F* refuses is refused with the node it has no model of. *)

val proved : bool
(** [proved] is whether F* ran on the modules of the index: only under
    BUILD_EVERPARSE=1. *)

val unproved : ox:bool -> (string * string) list
(** [unproved ~ox] is each F* module of the OxCaml trees, or with [ox] false of
    the OCaml trees and of what both share, that this shard's job was handed and
    F* did not verify, with the first error it gave: whether or not an operation
    the machine drives is stated by it. *)

val require_proved : ox:bool -> unit
(** [require_proved ~ox] prints {!unproved} and exits with 1 unless it is empty.
*)

(** The F* form of the tree of one target, [ox] for OxCaml, over the OCaml form
    of the index [O]. Without BUILD_EVERPARSE=1 no proof runs, and every
    operation is refused. *)
module Make
    (_ : Diff_backend.OCAML_INDEX)
    (_ : Fstar_case.INDEX)
    (_ : sig
      val ox : bool
    end) : Diff_backend.S
