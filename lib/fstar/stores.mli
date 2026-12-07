(** What a writer stores, read back: for a writer whose stores lie on one path,
    a lemma per store of the bytes each value it packs into the word lands in,
    and a lemma of the bytes the writer leaves, so that its theorem splits the
    reading with the writer folded. Internal to {!Wire_fstar}. *)

module Ir = Wire_gen.Ir

type writer = {
  name : string;  (** The writer, as F* names it. *)
  bs : string;  (** Its binders. *)
  args : string;  (** Its arguments. *)
  call : string;  (** Its call. *)
  req : string;  (** What its theorems require. *)
  unfold : string;  (** The writer, quoted. *)
  fits : string;  (** The facts its theorem states first. *)
  shifted : (Ir.t * bool) list -> string list;
      (** That each value shifted on a path of tests fits shifted. *)
  buf : string;  (** Its buffer. *)
  tm : Ir.t -> string;  (** A term over its parameters. *)
  stored : width:Ir.width -> Ir.t -> string;
      (** A value as the [R.set_be] or [R.set_le] of a store of [width] writes
          it. *)
  put :
    buf:string ->
    pos:string ->
    at:int ->
    width:Ir.width ->
    endian:Ir.endian ->
    Ir.t ->
    string;
      (** The store of a value in an order at an offset into the window at a
          position of some bytes. *)
}
(** A writer, as its theorems state it. *)

val lemmas : writer -> Ir.t -> (string * string) option
(** [lemmas w body] is the lemmas that read back what [w], of body [body],
    stores, the bytes it leaves equal to its stores in order, and the call its
    theorems make of them; [None] where [w] stores no word of several values
    whose bytes are each one value's, or stores off one path or in a loop. *)
