(** The state of the one walk over a plan, and the terms it builds from it: the
    codec's expressions, the loads of fields and the guards of their bytes.
    Internal to {!Lower_walk}. *)

open Plan

(** What a placing walk finds. *)
type target =
  | Field of string
  | Case of string
  | Sub of string
  | Node of node
  | Assigned of string
  | End

type mode = Check | Refused | Decode | Fold of output list | Place of target

type pos = { var : string option; at : int }
(** A position in the current window: the plan variable a span's end binds, plus
    a constant. *)

(** How a failed walk answers: the value of [check'], the caller's [invalid],
    or, in the walk that finds the error, the error at that place. *)
type failure =
  | Bounds
  | Error of { at : Ir.t; field : string list; error : Ir.error }
  | Check of field * check
  | Where
  | Action of field
  | Found of Ir.t
      (** The error, an [Ir.Err] term, that the walk of a record kept apart
          found in it. *)

type refuse =
  sub ->
  at:Ir.t ->
  room:Ir.t ->
  ok:(Ir.t -> Ir.t) ->
  error:(Ir.t -> Ir.t) ->
  Ir.t
(** The error walk's call of the walk of a record kept apart:
    [call s ~at ~room ~ok ~error] walks the record [s] at [at], an [int] from
    the start of the walk's first window, in the [room] bytes after it, then
    answers [ok e] with [e] where it ends, from that start, or [error x] with
    the error [x] it found, its field path through [s]. *)

type w = {
  t : Target.t;
  vr : Ir.rep;  (** How values are held. *)
  pr : Ir.rep;  (** How positions and sizes are held. *)
  env : Ir.t Smap.t;  (** The term of each variable of the plan. *)
  ranges : (int * int) Smap.t;
  planned : (int * int) Smap.t;  (** The ranges of the plan. *)
  facts : facts;
  sums : (string * sum) list;
  views : (string * int T.expr) list;  (** A bitfield over its word. *)
  words : (string * int) list;  (** A bitfield word and its mask. *)
  win : Ir.var;  (** The current window. *)
  disp : int;  (** Where its position 0 lies in {!field-win}. *)
  limit : string;  (** The variable of its length. *)
  guard : (Ir.var * pos * int) option;
      (** The last guard: its window, the position it starts at and the bytes it
          holds. *)
  bounded : string list;  (** The spans a dispatch checked before it. *)
  tail : bool;
  copies : int;
  settled : (string * bool) list;
  live : Sset.t;
  exported : Sset.t;
  ranged : bool;
  held : (int * Ir.var) list;  (** Shared words of the window, by offset. *)
  short : bool;
      (** Each field read in a guard of its own: the walk of a record its window
          cuts, which names the first field that fails in it. *)
  eofs : bool;
      (** Each end of input met named as the codec names it ({!Error}): where it
          is, the bytes it needs and the field, every field of a prefix tested
          whether it is read or not. *)
  named : Sset.t;
      (** The fields an end of input names: those with a check of their own, and
          the tags of casetypes; any other names its record. *)
  switched : Sset.t;  (** The presences of the cases of casetypes and unions. *)
  switches : switch list;  (** The casetypes and unions of the plan. *)
  tails : string list Smap.t;  (** The path of each tail, {!Plan.t.tails}. *)
  region : string list option;
      (** Inside a region of one scalar, in a walk that finds the error, the
          field an end of input names: the region's. *)
  base : Ir.t option;
      (** Where the window starts in the walk's first window, an [int]: inside a
          region or an element of a walk that finds the error. *)
  anchor : (Ir.t * Ir.var) option;
      (** A position as {!absolute} adds it, and the variable that holds where
          it lies in the buffer, where the walk bound one. *)
  naming : bool;
      (** Whether an element that fails is walked again to name its error: not
          in the check of the elements of an element, which fails as that
          element does. *)
  here : pos;  (** The start of the prefix being read. *)
  origin : (Ir.var * Ir.t) option;
      (** The buffer the walk's first window lies in and where that window
          starts in it, an [int]: what a fold's view of a case starts from. *)
  fail : w -> failure -> Ir.t;
  place : target option;
      (** What a placing walk finds: it makes no check of the record, reads only
          what places its target and answers there. *)
  found : w -> pos -> Ir.t;  (** What a placing walk answers at its target. *)
  subs : sub list;  (** The records the plan keeps apart, by their spans. *)
  ends : (sub -> at:Ir.t -> limit:Ir.t -> Ir.t) option;
      (** Where a record of variable size kept apart ends, or a negative [int].
      *)
  refuse : refuse option;
      (** In the walk that finds the error, the call of the walk of a record
          kept apart. *)
  placed : Ir.t option;  (** The size of the span a placing walk found. *)
  section : string;
      (** The case being walked, which names the functions cut in it. *)
  frames : frame list;  (** The records fields hold, {!Plan.t.frames}. *)
  records : bool;
      (** A fold's walk, marked where each record of {!field-frames} starts: cut
          there, it is one function per record. *)
  framed :
    (string list
    * (w -> failure -> Ir.t)
    * (Ir.var * Ir.var * (w -> failure -> Ir.t)))
    list;
      (** The records entered whose end of input is their frame's where they do
          not fit, innermost first: each with the failure outside it, whether it
          or a record around it does not fit, the error of the outermost that
          does not, and the failure outside them all. *)
  record : string list;
      (** The record of the field last read, or of the frame last entered: the
          record an end of input in a span names. *)
  joins : int ref;
      (** The join points the walk has named, which number the next: the same
          plan always gives the same names. *)
  slots : Ir.var Smap.t;
      (** The outputs a fold hands out under more than {!Plan.slot_depth}
          optional fields, by id: each a mutable local bound to its absent value
          where the walk starts, which the case of a dispatch that reads it
          assigns before it jumps to the join point, so that no join point takes
          it. *)
  raws : (string * Ir.t) list;
      (** The fields of 16 bits read big-endian where values are [int64_u], each
          with the load of its bytes little-endian: a test of the field against
          a constant tests those bytes against the constant's, one load and no
          swap. *)
}
(** The state of a walk. *)

val unsupported : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [unsupported fmt] raises {!Plan.Unsupported}. *)

val int : Ir.rep -> int -> Ir.t
(** [int rep n] is the constant [n] held as [rep]. *)

val var : string -> Ir.ty -> Ir.var
(** [var name ty] is a fresh variable. *)

(** {1 Expressions} *)

val conv : from:Ir.rep -> into:Ir.rep -> Ir.t -> Ir.t
(** [conv ~from ~into e] is [e] held as [into]. *)

val pos_term : w -> pos -> Ir.t
(** [pos_term w p] is the offset of [p] in the window of [w]. *)

val as_rep : Ir.rep -> Ir.t -> Ir.t
(** [as_rep rep e] is [e] held as [rep], where the term says how it is held. *)

val word_rep : w -> Ir.rep
(** [word_rep w] is the rep a word of 8 bytes is held as: [int64], [int64_u] on
    OxCaml. *)

val lookup : w -> string -> [ `Settled of bool | `Term of Ir.t ]
(** [lookup w v] is the term [w] binds the variable [v] to, or its truth where a
    copied case settled it. Where values are [int64_u], a variable a test on the
    way fixed is that constant. *)

val wide : w -> int T.expr -> Ir.t
(** [wide w e] is [e] on the 64 bits of a word, held as {!word_rep}: where [e]
    reads a field of 8 bytes, every bit of its value, unsigned. *)

val expr : w -> 'a T.expr -> Ir.t
(** [expr w e] is [e] over the variables [w] binds, held as {!type-w.field-vr}.
*)

val to_pos : w -> Ir.t -> Ir.t
(** [to_pos w e] is the value [e], held as {!type-w.field-vr}, as a position. *)

(** {1 State} *)

val bind : w -> string -> Ir.t -> w
(** [bind w name e] is [w] where the variable [name] is [e]. *)

val field_label : w -> field -> string
(** [field_label w f] names a function cut out of [w] at the field [f]. *)

val case_label : output -> string
(** [case_label o] names a function cut out of a walk at the case whose presence
    is [o]. *)

val node_label : w -> node -> string
(** [node_label w n] names a function cut out of [w] at the node [n]. *)

val refine : w -> bool T.expr list -> w
(** [refine w conds] is [w] knowing that [conds] hold. *)

val check : ?owner:string -> w -> failure -> bool T.expr -> (w -> Ir.t) -> Ir.t
(** [check w failure cond k] is [k w] where [cond] holds, [w]'s [failure]
    otherwise; no test where what [w] knows decides it. *)

(** {1 Loads} *)

val bytes_of_base : T.bitfield_base -> int
(** [bytes_of_base b] is the bytes of the word [b]. *)

val base_endian : T.bitfield_base -> Ir.endian
(** [base_endian b] is the byte order of the word [b]. *)

val endian : T.endian -> Ir.endian
(** [endian e] is [e] in the code tree. *)

val mask : int -> int
(** [mask bits] is the mask of the low [bits] bits. *)

val u16_word :
  Ir.rep ->
  held:int option ->
  k:int ->
  endian:Ir.endian ->
  (Ir.var -> Ir.t) option
(** [u16_word vr ~held ~k ~endian] reads the 16-bit value at [k] of a window
    holding [held] bytes through the 32-bit load that ends or starts on it,
    where values of rep [vr] are [int64_u] and that load stays in those bytes:
    one load and one byte swap, with no 16-bit swap's sign and zero extensions.
    It is [None] otherwise. *)

val unsigned :
  w ->
  Ir.var ->
  words:(int * Ir.var) list ->
  k:int ->
  bytes:int ->
  endian:Ir.endian ->
  Ir.t
(** [unsigned w g ~words ~k ~bytes ~endian] is the unsigned value of [bytes]
    bytes at [k] of the guard window [g], from a shared word of [words] that
    holds them where one does. *)

(** {1 Bounds} *)

val room : w -> pos -> Ir.rep * Ir.t
(** [room w p] is the bytes of the window past [p], and how they are held: as
    its limit is. *)

val bound :
  ?failure:failure -> w -> pos -> int -> (w -> Ir.var -> int -> Ir.t) -> Ir.t
(** [bound w p need k] is [k w g d] with the guard [g] of [need] bytes at [p],
    [d] where [p] lies in it: the window [p] starts in a guard already, or a new
    one, which fails with [failure], {!Bounds} by default. *)

val absolute : w -> Ir.t -> Ir.t
(** [absolute w at] is [at], a position in [w]'s window, from the start of the
    walk's first window, as an [int]. *)

val in_buffer : w -> off:Ir.t -> Ir.t -> Ir.t
(** [in_buffer w ~off at] is where [at], a position {!absolute} made, lies in
    the buffer of a record at [off]: counted from the variable of the walk's
    anchor where [at] is counted from its position. *)

val field_at : w -> int -> Ir.t
(** [field_at w k] is the offset [k] of the prefix [w] reads, from the start of
    the walk's first window, as an [int]. *)

val eof :
  w -> at:Ir.t -> expected:Ir.t -> got:Ir.t -> field:string list -> failure
(** [eof w ~at ~expected ~got ~field] is what a walk that names the end of input
    answers where the [expected] bytes at [at] leave its window, of which it
    holds [got], naming [field]: the codec's end of input there. Any other walk
    fails on its bounds. *)

val short_at : w -> pos -> expected:Ir.t -> field:string list -> failure
(** [short_at w p ~expected ~field] is what a walk that names the end of input
    answers where the [expected] bytes at [p] leave its window, naming [field]:
    the codec's end of input there. Any other walk fails on its bounds. *)

val frame_starts : w -> node -> frame list
(** [frame_starts w n] are the records held inline whose nodes start at [n]. *)

val starting_at : w -> field -> frame list
(** [starting_at w f] are the records held inline whose first field is [f]. *)

val body_of : w -> output -> frame list
(** [body_of w p] is the optional record whose gate has the presence [p]. *)

val leave : w -> string list -> w
(** [leave w path] is [w] past the records it entered that do not hold the field
    of [path]. *)

val enter : w -> frame list -> pos -> (w -> Ir.t) -> Ir.t
(** [enter w frames p k] is [k] in the records [frames] that start at [p], as
    the codec frames them, in a walk that reads each field in a guard of its
    own: an optional record of fixed size is measured first, and in a walk that
    names the end of input, every end of input in any other that does not fit is
    its frame's. *)

val record_of : field -> string list
(** [record_of f] is the path of the record that holds [f]. *)

val named_by : w -> field -> string list
(** [named_by w f] is the field an end of input in [f] names: [f] itself where
    it has a check of its own or is a casetype's tag, its record otherwise. *)
